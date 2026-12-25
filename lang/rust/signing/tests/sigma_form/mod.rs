//! The sigma vector files' forms (`shared/schemas/sigma-vectors.cddl`), as the sigma tests read them.

#![allow(dead_code, reason = "each test crate uses some of these")]
#![allow(clippy::unwrap_used, clippy::panic, reason = "tests fail by panicking")]

use dilf4s_core::Value;
use dilf4s_vectors::generated::sigma_vectors::{SigmaProposition, SigmaType};

use crate::common::bytes;

/// Bytes from the vectors' `0x`-prefixed hex (`hex0x` in the schema).
pub fn hex0x(text: &str) -> Vec<u8> {
    bytes(text.strip_prefix("0x").unwrap_or_else(|| panic!("not 0x-hex: {text}")))
}

/// The canonical form of a vector proposition: its hex fields as bytes, as the JLVM holds them.
pub fn to_value(p: &SigmaProposition) -> Value {
    let ty = match p.r#type {
        SigmaType::Dlog => "dlog",
        SigmaType::Dhtuple => "dhtuple",
        SigmaType::And => "and",
        SigmaType::Or => "or",
        SigmaType::Threshold => "threshold",
    };
    let mut entries = vec![("type".to_owned(), Value::text(ty))];
    for (key, field) in [("pk", &p.pk), ("g", &p.g), ("h", &p.h), ("u", &p.u), ("v", &p.v)] {
        if let Some(hex) = field {
            entries.push((key.to_owned(), Value::bytes(hex0x(hex))));
        }
    }
    if let Some(k) = p.k {
        entries.push(("k".to_owned(), Value::int(k)));
    }
    if let Some(children) = &p.children {
        entries.push(("children".to_owned(), Value::array(children.iter().map(to_value).collect()).unwrap()));
    }
    Value::map(entries).unwrap()
}
