//! A program's surface text (`Parser.render`, docs/specs/jlvm.md section 1): exact, so [`crate::parse`] reads it back
//! as the same program. A single-key map expression is written `{"object": ...}`, a literal array or map, a literal
//! path and an array or map default are quoted (`{"literal": ...}`), and a literal holding `0x`-hex text (which reads
//! back as bytes) or a non-terminating rational has no surface form.
//!
//! The text is written as the tree is walked, in the reference's order (an operation's arguments, a map's fields and a
//! `let`'s pairs from the first; a path before its default), so the first literal that has no surface form is the one
//! refused. The walk recurses on the expression, whose depth [`Program`]'s bound has limited to
//! [`crate::MAX_DEPTH`]; values are rendered by core's non-recursive renderer.

use alloc::string::String;
use alloc::vec::Vec;

use dilf4s_core::generated::codec_errors::RenderError;
use dilf4s_core::{Value, json};

use crate::ast::{Expr, Program};
use crate::error::{JlvmError, MalformedReason as M, Raise};
use crate::op::{Op, call_name};
use crate::values::{hex_bytes, map_leaves};

/// The longest rendering of one value, in UTF-8 bytes: 2^29 - 24, the reference's `CanonicalJson.MaxRenderBytes` and
/// the TypeScript SDK's `json.MAX_RENDER_BYTES`. A program's literals are far lighter (a program's size bounds their
/// weight), so no program reaches it.
pub const MAX_RENDER_BYTES: usize = 536_870_888;

/// The surface text of `program` (`Parser.render`): [`crate::parse`] reads it back as the same program, and rendering
/// that is a fixed point. A literal or default holding `0x`-hex text is `Malformed` `HexTextSurface`; one with no JSON
/// rendering (a non-terminating rational) is `Malformed` `Render`, with core's refusal of its rendering. A value with
/// both is refused for its rendering: it is rendered before it is searched for hex text.
pub fn render(program: &Program) -> Result<String, JlvmError> {
    let mut out = String::new();
    expr(&mut out, &program.expr)?;
    Ok(out)
}

fn refused(e: RenderError) -> JlvmError {
    JlvmError::malformed(M::Render(e))
}

/// A name, key or path as a JSON string (`Parser.text`): never searched for hex text, since it never reads back as
/// bytes.
fn text(out: &mut String, s: &str) -> Result<(), JlvmError> {
    out.push_str(&json::render_within(&Value::text(s), MAX_RENDER_BYTES).map_err(refused)?);
    Ok(())
}

/// `{"name":`, a member whose argument the caller writes before closing it.
fn open(out: &mut String, name: &str) -> Result<(), JlvmError> {
    out.push('{');
    text(out, name)?;
    out.push(':');
    Ok(())
}

/// A value as JSON text that reads back as the same value (`JsonSurface.render`): bytes in `0x`-hex form. Its rendering
/// is bounded by [`MAX_RENDER_BYTES`], refused from the weight when the weight is over it; a non-terminating rational
/// has none; and neither has text in `0x`-hex form, looked for once the rendering is written.
fn literal(out: &mut String, v: &Value) -> Result<(), JlvmError> {
    let limit = dilf4s_core::generated::limits::as_u32::CANONICAL_MAX_RENDER_BYTES;
    if v.weight() > u64::from(limit) {
        return Err(refused(RenderError::TooLarge { limit }));
    }
    let surface = map_leaves(v.clone(), &|x| match x {
        Value::Bytes(b) => {
            let mut s = String::from("0x");
            s.push_str(&dilf4s_core::hex::encode(&b));
            Value::text(s)
        }
        other => other,
    })
    .map_err(|cause| refused(RenderError::Canonical { cause }))?;
    let rendered = json::render_within(&surface, MAX_RENDER_BYTES).map_err(refused)?;
    if has_hex_text(v) {
        return Err(JlvmError::malformed(M::HexTextSurface));
    }
    out.push_str(&rendered);
    Ok(())
}

/// Whether a text value in `v` (a map's values included, never its keys) has the `0x`-hex form. An explicit stack.
fn has_hex_text(v: &Value) -> bool {
    let mut todo: Vec<&Value> = alloc::vec![v];
    while let Some(x) = todo.pop() {
        match x {
            Value::Text(s) if hex_bytes(s).is_some() => return true,
            Value::Array(a) => todo.extend(a.items()),
            Value::Map(m) => todo.extend(m.values()),
            _ => {}
        }
    }
    false
}

/// `{"literal": v}`.
fn quoted(out: &mut String, v: &Value) -> Result<(), JlvmError> {
    open(out, "literal")?;
    literal(out, v)?;
    out.push('}');
    Ok(())
}

/// A default as written: an array or map is quoted, anything else plain.
fn default(out: &mut String, d: &Value) -> Result<(), JlvmError> {
    match d {
        Value::Array(_) | Value::Map(_) => quoted(out, d),
        other => literal(out, other),
    }
}

/// Items between `[` and `]`, each written by `write`.
fn items<T>(
    out: &mut String,
    xs: impl IntoIterator<Item = T>,
    mut write: impl FnMut(&mut String, T) -> Result<(), JlvmError>,
) -> Result<(), JlvmError> {
    out.push('[');
    for (i, x) in xs.into_iter().enumerate() {
        if i > 0 {
            out.push(',');
        }
        write(out, x)?;
    }
    out.push(']');
    Ok(())
}

/// Recursion is bounded by [`crate::MAX_DEPTH`], which [`Program`] has checked.
fn expr(out: &mut String, e: &Expr) -> Result<(), JlvmError> {
    match e {
        Expr::Lit(v @ (Value::Array(_) | Value::Map(_))) => quoted(out, v),
        Expr::Lit(v) => literal(out, v),
        Expr::Var(r, d) => {
            open(out, "var")?;
            match d {
                None => text(out, &r.render())?,
                Some(d) => {
                    out.push('[');
                    text(out, &r.render())?;
                    out.push(',');
                    default(out, d)?;
                    out.push(']');
                }
            }
            out.push('}');
            Ok(())
        }
        Expr::VarAt(path, d) => {
            // a literal path is quoted, or it would read as a static one; an object path with no default is written
            // bare, so a computed path adds one JSON level, as in the canonical form; a bare array would read as
            // [path, default]
            let bare = d.is_none() && !matches!(**path, Expr::Arr(_));
            open(out, "var")?;
            if !bare {
                out.push('[');
            }
            match &**path {
                Expr::Lit(v) => quoted(out, v)?,
                other => expr(out, other)?,
            }
            if let Some(d) = d {
                out.push(',');
                default(out, d)?;
            }
            if !bare {
                out.push(']');
            }
            out.push('}');
            Ok(())
        }
        Expr::Apply(Op::Let, args) if matches!(args.as_slice(), [Expr::Arr(_), _]) => {
            let (pairs, body) = match args.as_slice() {
                [Expr::Arr(pairs), body] => (pairs.as_slice(), body),
                _ => (&[][..], e),
            };
            open(out, Op::Let.wire())?;
            out.push('[');
            // binding names are written plainly: the parser reads them back as names, whatever they spell
            items(out, pairs, |out, pair| match pair {
                Expr::Arr(nx) if matches!(nx.as_slice(), [Expr::Lit(Value::Text(_)), _]) => items(out, nx, expr),
                other => expr(out, other),
            })?;
            out.push(',');
            expr(out, body)?;
            out.push_str("]}");
            Ok(())
        }
        Expr::Apply(op, args) => {
            open(out, op.wire())?;
            items(out, args, expr)?;
            out.push('}');
            Ok(())
        }
        Expr::Spread(op, arg) => {
            open(out, op.wire())?;
            expr(out, arg)?;
            out.push('}');
            Ok(())
        }
        Expr::Arr(xs) => items(out, xs.iter().enumerate(), |out, (i, x)| match x {
            // a leading text naming a call is quoted: unquoted, the array would not parse
            Expr::Lit(t @ Value::Text(s)) if i == 0 && call_name(s) => quoted(out, t),
            other => expr(out, other),
        }),
        Expr::Obj(fields) => match fields.as_slice() {
            [(k, x)] if !k.starts_with('_') => {
                open(out, "object")?;
                open(out, k)?;
                expr(out, x)?;
                out.push_str("}}");
                Ok(())
            }
            fs => {
                out.push('{');
                for (i, (k, x)) in fs.iter().enumerate() {
                    if i > 0 {
                        out.push(',');
                    }
                    text(out, k)?;
                    out.push(':');
                    expr(out, x)?;
                }
                out.push('}');
                Ok(())
            }
        },
    }
}
