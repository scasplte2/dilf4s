//! The evaluator's and the proved call's errors are typed (AGENTS.md): every failure is a closed reason with structured
//! payloads and its typed cause, and a message exists only as a reason's `Display`. The source guard parses `src/` and
//! the proved call (`zk/cases/src/call.rs`), resolves every type by its full path, and refuses string-valued errors; the
//! cases below assert exact reasons, payloads and retained causes.

#![allow(clippy::panic, reason = "tests fail by panicking")]

extern crate alloc;

use alloc::collections::BTreeMap;
use core::error::Error as _;
use std::path::{Path, PathBuf};

use dilf4s_core::Preview;
use dilf4s_core::generated::codec_errors::NotJson;
use dilf4s_core::generated::proofs_errors::PoseidonMerkleError;
use dilf4s_jlvm::{
    ArgumentCount, ArithmeticReason, Config, CryptoCause, CryptoReason, DomainReason, Gas, GasLimit, GasSchedule, Jlvm,
    JlvmError, JlvmErrorView, LimitReason, MalformedReason, Native, Op, RemovedOp, Role, Site, TypeReason, Value,
    ValueKind, parse,
};
use syn::visit::{self, Visit};
use syn::{
    Expr, ExprCall, ExprMethodCall, Field, GenericArgument, Generics, Ident, ImplItem, Item, ItemImpl, ItemMod,
    PathArguments, Stmt, Type, TypeImplTrait, TypeParamBound, TypePath, UseTree,
};

/// A path from its crate's name, as the guard resolves it: `["dilf4s_jlvm", "crypto", "Result"]`.
type FullPath = Vec<String>;

/// How deep the guard follows imports and aliases: past it, a name resolves to nothing.
const FUEL: u8 = 32;

fn join(path: &[String], name: &str) -> FullPath {
    path.iter().cloned().chain([name.to_owned()]).collect()
}

fn segments(path: &syn::Path) -> FullPath {
    path.segments.iter().map(|segment| segment.ident.to_string()).collect()
}

/// The type arguments of a path's last segment.
fn type_args(path: &syn::Path) -> Vec<&Type> {
    match path.segments.last().map(|segment| &segment.arguments) {
        Some(PathArguments::AngleBracketed(args)) => args
            .args
            .iter()
            .filter_map(|arg| match arg {
                GenericArgument::Type(ty) => Some(ty),
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// How a type is text.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Text {
    /// `alloc::string::String`, however named (`std`'s, the prelude's, an import's), or a reference to it
    String,
    /// `str`, behind a reference
    Str,
    /// a type alias of text, by its full path
    Alias(FullPath),
    /// an `impl`'s associated type of text (`Self::Error`), by its name
    Associated(String),
}

/// What builds an error's text where it is raised.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Built {
    /// `format!`
    Format,
    /// `String::from` or `String::new`
    StringFn,
    /// `.to_string()`
    ToString,
}

/// A field whose name says it carries an error's text.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum TextField {
    Message,
    Reason,
}

impl TextField {
    fn of(name: &Ident) -> Option<Self> {
        match name.to_string().as_str() {
            "message" => Some(Self::Message),
            "reason" => Some(Self::Reason),
            _ => None,
        }
    }
}

/// A string-valued error the guard refuses.
#[derive(Debug, PartialEq, Eq)]
enum StringError {
    /// a `Result`, or an alias of one, whose error type is text
    Channel(Text),
    /// `Err(..)` of text built where it is raised
    RaisedText(Built),
    /// `map_err` to text built from the error
    MappedText(Built),
    /// a `message` or `reason` field of text
    Field(TextField, Text),
    /// a parameter of `impl Into<..>` text
    IntoText(Text),
    /// a tuple field of `&'static` text: `Variant(&'static str)`
    StaticPayload(Text),
}

/// The paths outside the scanned crates the guard knows.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Known {
    String,
    Str,
    Result,
    Err,
    Into,
}

impl Known {
    fn of(path: &[String]) -> Option<Self> {
        match path.iter().map(String::as_str).collect::<Vec<_>>().as_slice() {
            ["alloc" | "std", "string", "String"] => Some(Self::String),
            ["str"] | ["core" | "std", "primitive", "str"] => Some(Self::Str),
            ["core" | "std", "result", "Result"] => Some(Self::Result),
            ["core" | "std", "result", "Result", "Err"] => Some(Self::Err),
            ["core" | "std", "convert", "Into"] => Some(Self::Into),
            _ => None,
        }
    }

    /// The prelude's path for a name nothing in scope binds.
    fn prelude(name: &str) -> Option<FullPath> {
        let path: &[&str] = match name {
            "String" => &["alloc", "string", "String"],
            "Result" => &["core", "result", "Result"],
            "Err" => &["core", "result", "Result", "Err"],
            "Into" => &["core", "convert", "Into"],
            _ => return None,
        };
        Some(path.iter().map(|segment| (*segment).to_owned()).collect())
    }
}

/// What a name denotes in a module.
enum Def<'a> {
    /// a module, by its full path
    Module(FullPath),
    /// a type alias: its parameters and its type, read in its module
    Alias(&'a Generics, &'a Type),
    /// an import of `path`, read in its module (`global`: written `::path`)
    Import { global: bool, path: FullPath },
    /// any other item: a struct, enum, union, trait, function, constant or static
    Item,
}

/// A module's names and glob imports.
#[derive(Default)]
struct Module<'a> {
    names: BTreeMap<String, Def<'a>>,
    globs: Vec<(bool, FullPath)>,
}

/// The scanned modules, by full path.
#[derive(Default)]
struct Crates<'a> {
    modules: BTreeMap<FullPath, Module<'a>>,
}

impl<'a> Crates<'a> {
    fn module_mut(&mut self, module: &[String]) -> &mut Module<'a> {
        self.modules.entry(module.to_vec()).or_default()
    }

    fn index(&mut self, module: &[String], items: &'a [Item]) {
        self.module_mut(module);
        for item in items {
            let (name, def) = match item {
                Item::Mod(m) => {
                    let path = join(module, &m.ident.to_string());
                    if let Some((_, items)) = &m.content {
                        self.index(&path, items);
                    }
                    (&m.ident, Def::Module(path))
                }
                Item::Type(t) => (&t.ident, Def::Alias(&t.generics, &t.ty)),
                Item::Struct(s) => (&s.ident, Def::Item),
                Item::Enum(e) => (&e.ident, Def::Item),
                Item::Union(u) => (&u.ident, Def::Item),
                Item::Trait(t) => (&t.ident, Def::Item),
                Item::Fn(f) => (&f.sig.ident, Def::Item),
                Item::Const(c) => (&c.ident, Def::Item),
                Item::Static(s) => (&s.ident, Def::Item),
                Item::ExternCrate(c) => {
                    let name = c.rename.as_ref().map_or(&c.ident, |(_, rename)| rename);
                    (name, Def::Import { global: true, path: vec![c.ident.to_string()] })
                }
                Item::Use(u) => {
                    self.imports(module, u.leading_colon.is_some(), &[], &u.tree);
                    continue;
                }
                _ => continue,
            };
            self.module_mut(module).names.insert(name.to_string(), def);
        }
    }

    fn imports(&mut self, module: &[String], global: bool, prefix: &[String], tree: &UseTree) {
        match tree {
            UseTree::Path(p) => self.imports(module, global, &join(prefix, &p.ident.to_string()), &p.tree),
            UseTree::Group(g) => g.items.iter().for_each(|tree| self.imports(module, global, prefix, tree)),
            UseTree::Glob(_) => self.module_mut(module).globs.push((global, prefix.to_vec())),
            UseTree::Name(n) => self.import(module, global, prefix, &n.ident, &n.ident),
            UseTree::Rename(r) => self.import(module, global, prefix, &r.ident, &r.rename),
        }
    }

    /// `use prefix::ident as name;`, where `self` is the prefix itself.
    fn import(&mut self, module: &[String], global: bool, prefix: &[String], ident: &Ident, name: &Ident) {
        let path = if ident == "self" { prefix.to_vec() } else { join(prefix, &ident.to_string()) };
        let bound = if name == "self" { prefix.last().cloned() } else { Some(name.to_string()) };
        if let Some(bound) = bound.filter(|bound| bound != "_") {
            self.module_mut(module).names.insert(bound, Def::Import { global, path });
        }
    }

    /// The full path `path` names in `module`: through `crate`, `self`, `super`, the module's own items (which a glob
    /// import cannot shadow), its imports, its glob imports, then the prelude. Past the scanned modules a path
    /// continues as written.
    fn resolve(&self, module: &[String], global: bool, path: &[String], fuel: u8) -> Option<FullPath> {
        let fuel = fuel.checked_sub(1)?;
        let (first, rest) = path.split_first()?;
        let start = match first.as_str() {
            _ if global => vec![first.clone()],
            "crate" => vec![module.first()?.clone()],
            "self" => module.to_vec(),
            "super" => module.split_last()?.1.to_vec(),
            name => {
                self.name(module, name, fuel).or_else(|| Known::prelude(name)).unwrap_or_else(|| vec![first.clone()])
            }
        };
        rest.iter().try_fold(start, |at, segment| match segment.as_str() {
            "super" => Some(at.split_last()?.1.to_vec()),
            name if self.modules.contains_key(&at) => {
                Some(self.name(&at, name, fuel).unwrap_or_else(|| join(&at, name)))
            }
            name => Some(join(&at, name)),
        })
    }

    /// What `name` denotes in a scanned module: its own item or import, else a glob import's.
    fn name(&self, module: &[String], name: &str, fuel: u8) -> Option<FullPath> {
        let fuel = fuel.checked_sub(1)?;
        let scope = self.modules.get(module)?;
        match scope.names.get(name) {
            Some(Def::Import { global, path }) => self.resolve(module, *global, path, fuel),
            Some(Def::Module(path)) => Some(path.clone()),
            Some(Def::Alias(..) | Def::Item) => Some(join(module, name)),
            None => scope.globs.iter().find_map(|(global, path)| {
                let from = self.resolve(module, *global, path, fuel)?;
                self.name(&from, name, fuel)
            }),
        }
    }

    fn def<'p>(&'p self, path: &'p [String]) -> Option<(&'p [String], &'p Def<'a>)> {
        let (name, module) = path.split_last()?;
        Some((module, self.modules.get(module)?.names.get(name)?))
    }

    /// How `ty`, read in `module` (and the impl whose associated types `associated` holds), is text.
    fn text(&self, module: &[String], associated: Option<&Associated<'a>>, ty: &Type, fuel: u8) -> Option<Text> {
        let fuel = fuel.checked_sub(1)?;
        match ty {
            Type::Paren(t) => self.text(module, associated, &t.elem, fuel),
            Type::Group(t) => self.text(module, associated, &t.elem, fuel),
            Type::Reference(t) => self.text(module, associated, &t.elem, fuel),
            Type::Path(t) => self.path_text(module, associated, t, fuel),
            _ => None,
        }
    }

    fn path_text(
        &self,
        module: &[String],
        associated: Option<&Associated<'a>>,
        ty: &TypePath,
        fuel: u8,
    ) -> Option<Text> {
        if let Some(name) = associated_name(ty) {
            let inner = associated?.get(&name)?;
            return self.text(module, associated, inner, fuel).map(|_| Text::Associated(name));
        }
        if ty.qself.is_some() {
            return None;
        }
        let path = self.resolve(module, ty.path.leading_colon.is_some(), &segments(&ty.path), fuel)?;
        match Known::of(&path) {
            Some(Known::String) => Some(Text::String),
            Some(Known::Str) => Some(Text::Str),
            Some(Known::Result | Known::Err | Known::Into) => None,
            None => match self.def(&path)? {
                (alias_module, Def::Alias(_, inner)) => {
                    self.text(alias_module, None, inner, fuel).map(|_| Text::Alias(path.clone()))
                }
                _ => None,
            },
        }
    }

    /// The error type of a `Result`, or of an alias of one whose error is one of the alias's parameters (its argument,
    /// else its default), with the module it is read in.
    fn error_type(&self, module: &[String], ty: &'a TypePath, fuel: u8) -> Option<(FullPath, &'a Type)> {
        let fuel = fuel.checked_sub(1)?;
        if ty.qself.is_some() {
            return None;
        }
        let args = type_args(&ty.path);
        let path = self.resolve(module, ty.path.leading_colon.is_some(), &segments(&ty.path), fuel)?;
        if Known::of(&path) == Some(Known::Result) {
            return args.get(1).map(|error| (module.to_vec(), *error));
        }
        let (alias_module, Def::Alias(generics, aliased)) = self.def(&path)? else { return None };
        let (generics, aliased): (&'a Generics, &'a Type) = (generics, aliased);
        let Type::Path(inner) = aliased else { return None };
        let (at, error) = self.error_type(alias_module, inner, fuel)?;
        let Type::Path(error) = error else { return None };
        let name = error.path.get_ident().filter(|_| at == alias_module && error.qself.is_none())?;
        let index = generics.type_params().position(|param| param.ident == *name)?;
        match args.get(index) {
            Some(arg) => Some((module.to_vec(), *arg)),
            None => generics.type_params().nth(index)?.default.as_ref().map(|default| (alias_module.to_vec(), default)),
        }
    }

    fn is(&self, module: &[String], path: &syn::Path, known: Known) -> bool {
        self.resolve(module, path.leading_colon.is_some(), &segments(path), FUEL).and_then(|p| Known::of(&p))
            == Some(known)
    }
}

/// An impl's associated types, by name.
type Associated<'a> = BTreeMap<String, &'a Type>;

/// `Self::Name` or `<Self as Trait>::Name`: the associated type's name.
fn associated_name(ty: &TypePath) -> Option<String> {
    let last = ty.path.segments.last()?;
    let is_self = |t: &Type| matches!(t, Type::Path(p) if p.qself.is_none() && p.path.is_ident("Self"));
    match &ty.qself {
        None => {
            (ty.path.segments.len() == 2 && ty.path.segments.first()?.ident == "Self").then(|| last.ident.to_string())
        }
        Some(q) => is_self(&q.ty).then(|| last.ident.to_string()),
    }
}

/// The visitor over one scanned file: its module (through inline modules) and the impls it is in.
struct Guard<'s, 'a> {
    crates: &'s Crates<'a>,
    module: FullPath,
    associated: Vec<Associated<'a>>,
    found: Vec<StringError>,
}

impl Guard<'_, '_> {
    fn text(&self, ty: &Type) -> Option<Text> {
        self.crates.text(&self.module, self.associated.last(), ty, FUEL)
    }

    /// What builds text in `expr`, an error raised or mapped.
    fn built(&self, expr: &Expr) -> Option<Built> {
        match expr {
            Expr::Macro(m) => m.mac.path.segments.last().filter(|s| s.ident == "format").map(|_| Built::Format),
            Expr::Call(c) => match &*c.func {
                Expr::Path(f) => {
                    let path =
                        self.crates.resolve(&self.module, f.path.leading_colon.is_some(), &segments(&f.path), FUEL)?;
                    let (function, owner) = path.split_last()?;
                    (Known::of(owner) == Some(Known::String) && (function == "from" || function == "new"))
                        .then_some(Built::StringFn)
                }
                _ => None,
            },
            Expr::MethodCall(m) if m.method == "to_string" && m.args.is_empty() => Some(Built::ToString),
            Expr::Paren(e) => self.built(&e.expr),
            Expr::Group(e) => self.built(&e.expr),
            Expr::Block(b) => match b.block.stmts.as_slice() {
                [Stmt::Expr(e, None)] => self.built(e),
                _ => None,
            },
            _ => None,
        }
    }
}

impl<'a> Visit<'a> for Guard<'_, 'a> {
    fn visit_item_mod(&mut self, node: &'a ItemMod) {
        self.module.push(node.ident.to_string());
        visit::visit_item_mod(self, node);
        self.module.pop();
    }

    fn visit_item_impl(&mut self, node: &'a ItemImpl) {
        let types = node.items.iter().filter_map(|item| match item {
            ImplItem::Type(t) => Some((t.ident.to_string(), &t.ty)),
            _ => None,
        });
        self.associated.push(types.collect());
        visit::visit_item_impl(self, node);
        self.associated.pop();
    }

    fn visit_type_path(&mut self, node: &'a TypePath) {
        let channel = self.crates.error_type(&self.module, node, FUEL).and_then(|(module, error)| {
            let associated = (module == self.module).then(|| self.associated.last()).flatten();
            self.crates.text(&module, associated, error, FUEL)
        });
        self.found.extend(channel.map(StringError::Channel));
        visit::visit_type_path(self, node);
    }

    fn visit_type_impl_trait(&mut self, node: &'a TypeImplTrait) {
        let into: Vec<StringError> = node
            .bounds
            .iter()
            .filter_map(|bound| match bound {
                TypeParamBound::Trait(t) if self.crates.is(&self.module, &t.path, Known::Into) => Some(&t.path),
                _ => None,
            })
            .filter_map(|path| type_args(path).first().and_then(|arg| self.text(arg)))
            .map(StringError::IntoText)
            .collect();
        self.found.extend(into);
        visit::visit_type_impl_trait(self, node);
    }

    fn visit_field(&mut self, node: &'a Field) {
        let found = match (&node.ident, &node.ty) {
            (Some(name), ty) => {
                TextField::of(name).zip(self.text(ty)).map(|(field, text)| StringError::Field(field, text))
            }
            (None, Type::Reference(r)) if r.lifetime.as_ref().is_some_and(|l| l.ident == "static") => {
                self.text(&r.elem).map(StringError::StaticPayload)
            }
            (None, _) => None,
        };
        self.found.extend(found);
        visit::visit_field(self, node);
    }

    fn visit_expr_call(&mut self, node: &'a ExprCall) {
        let raised = match (&*node.func, node.args.first()) {
            (Expr::Path(f), Some(arg)) if node.args.len() == 1 && self.crates.is(&self.module, &f.path, Known::Err) => {
                self.built(arg)
            }
            _ => None,
        };
        self.found.extend(raised.map(StringError::RaisedText));
        visit::visit_expr_call(self, node);
    }

    fn visit_expr_method_call(&mut self, node: &'a ExprMethodCall) {
        let mapped = match node.args.first() {
            Some(Expr::Closure(c)) if node.method == "map_err" && node.args.len() == 1 => self.built(&c.body),
            _ => None,
        };
        self.found.extend(mapped.map(StringError::MappedText));
        visit::visit_expr_method_call(self, node);
    }
}

/// A source the guard reads: its module's full path (`"dilf4s_jlvm::crypto"`) and its text.
struct Source<'t> {
    module: &'t str,
    text: &'t str,
}

/// The guard over the sources of one or more crates, resolved together: each source's findings, in order.
fn guard(sources: &[Source<'_>]) -> Vec<Vec<StringError>> {
    let files: Vec<syn::File> =
        sources.iter().map(|s| syn::parse_file(s.text).unwrap_or_else(|e| panic!("{}: {e}", s.module))).collect();
    let modules: Vec<FullPath> = sources.iter().map(|s| s.module.split("::").map(str::to_owned).collect()).collect();
    let mut crates = Crates::default();
    for (module, file) in modules.iter().zip(&files) {
        crates.index(module, &file.items);
    }
    modules
        .into_iter()
        .zip(&files)
        .map(|(module, file)| {
            let mut guard = Guard { crates: &crates, module, associated: Vec::new(), found: Vec::new() };
            guard.visit_file(file);
            guard.found
        })
        .collect()
}

fn sources() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files: Vec<PathBuf> = std::fs::read_dir(root.join("src"))
        .unwrap_or_else(|e| panic!("src: {e}"))
        .map(|entry| entry.unwrap_or_else(|e| panic!("src: {e}")).path())
        .filter(|p| p.extension().is_some_and(|x| x == "rs"))
        .collect();
    files.push(root.join("../zk/cases/src/call.rs"));
    files.sort();
    files
}

/// The module a scanned file is: `src/lib.rs` the evaluator's root, `src/name.rs` its `name`, and the proved call.
fn module_of(file: &Path) -> String {
    let stem = file.file_stem().and_then(|stem| stem.to_str()).unwrap_or_else(|| panic!("{}", file.display()));
    match (file.ends_with("zk/cases/src/call.rs"), stem) {
        (true, _) => String::from("dilf4s_zk_cases::call"),
        (false, "lib") => String::from("dilf4s_jlvm"),
        (false, name) => format!("dilf4s_jlvm::{name}"),
    }
}

#[test]
fn no_string_valued_error_remains() {
    let files = sources();
    assert_eq!(files.len(), 17, "the sixteen evaluator sources and the proved call: {files:?}");
    let read: Vec<(String, String)> = files
        .iter()
        .map(|file| {
            (module_of(file), std::fs::read_to_string(file).unwrap_or_else(|e| panic!("{}: {e}", file.display())))
        })
        .collect();
    let scanned: Vec<Source<'_>> = read.iter().map(|(module, text)| Source { module, text }).collect();
    let found: Vec<(&PathBuf, Vec<StringError>)> =
        files.iter().zip(guard(&scanned)).filter(|(_, errors)| !errors.is_empty()).collect();
    assert!(found.is_empty(), "string-valued errors: {found:#?}");
}

/// The guard applied to one source on its own, the root of crate `k`.
fn scan(text: &str) -> Vec<StringError> {
    guard(&[Source { module: "k", text }]).into_iter().flatten().collect()
}

fn alias(path: &str) -> Text {
    Text::Alias(path.split("::").map(str::to_owned).collect())
}

#[test]
fn the_guard_refuses_text_in_a_results_error_position() {
    for (source, text) in [
        ("fn f() -> Result<u8, alloc::string::String> {}", Text::String),
        ("fn f() -> Result<u8, &'static str,> {}", Text::Str),
        ("fn f() -> core::result::Result<\n    u8,\n    String, // why\n> {}", Text::String),
        ("fn f() -> std::result::Result<u8, std::string::String> {}", Text::String),
        ("fn f() -> ::core::result::Result<u8, ::alloc::string::String> {}", Text::String),
        ("fn f<'a>() -> Result<u8, &'a mut str> {}", Text::Str),
        ("fn f() -> Result<Vec<u8>, &str> {}", Text::Str),
        ("fn f() -> Result<(), &core::primitive::str> {}", Text::Str),
        ("fn f() -> Result<(), /* diagnostic */ String> {}", Text::String),
        // a comment opener inside a string literal is text, not a comment
        ("const S: &str = \"/*\";\nfn f() -> Result<(), String> {}\nconst T: &str = \"*/\";", Text::String),
        ("use alloc::string::String as Message;\nfn f() -> Result<(), Message> {}", Text::String),
        ("fn f() -> Option<Result<u8, String>> {}", Text::String),
        ("fn f() {\n    let x = v.iter().collect::<Result<Vec<u8>, String>>();\n}", Text::String),
        ("type Res<T> = Result<T, String>;", Text::String),
        ("type Res<T, E = String> = Result<T, E>;\nfn f() -> Res<u8> {}", Text::String),
        ("type Res<T, E> = Result<T, E>;\nfn f() -> Res<u8, &'static str> {}", Text::Str),
        (
            "type Msg = std::string::String;\ntype Note<'a> = &'a Msg;\nfn f() -> Result<u8, Note<'static>> {}",
            alias("k::Note"),
        ),
        (
            "impl TryFrom<u8> for X {\n    type Error = String;\n    fn try_from(v: u8) -> Result<Self, Self::Error> {}\n}",
            Text::Associated(String::from("Error")),
        ),
        (
            "impl TryFrom<u8> for X {\n    type Error = &'static str;\n    fn f() -> Result<Self, <Self as TryFrom<u8>>::Error> {}\n}",
            Text::Associated(String::from("Error")),
        ),
    ] {
        assert_eq!(scan(source), [StringError::Channel(text)], "{source}");
    }
}

#[test]
fn the_guard_refuses_text_built_or_carried_as_an_error() {
    for (source, error) in [
        ("fn f() -> Result<u8, E> { Err(format!(\"{x}\")) }", StringError::RaisedText(Built::Format)),
        ("fn f() -> Result<u8, E> { Err(alloc::format!(\"{x}\")) }", StringError::RaisedText(Built::Format)),
        ("fn f() -> Result<u8, E> { Result::Err(format!(\"{x}\")) }", StringError::RaisedText(Built::Format)),
        ("fn f() -> Result<u8, E> { Err(String::from(\"x\")) }", StringError::RaisedText(Built::StringFn)),
        ("fn f() -> Result<u8, E> { Err(std::string::String::new()) }", StringError::RaisedText(Built::StringFn)),
        ("fn f() -> Result<u8, E> { Err(e.to_string()) }", StringError::RaisedText(Built::ToString)),
        ("fn f() -> R { g().map_err(|e| format!(\"{e}\")) }", StringError::MappedText(Built::Format)),
        ("fn f() -> R { g().map_err(|_| alloc::format!(\"x\")) }", StringError::MappedText(Built::Format)),
        ("fn f() -> R { g().map_err(|e| e.to_string()) }", StringError::MappedText(Built::ToString)),
        ("fn f() -> R { g().map_err(|e| { e.to_string() }) }", StringError::MappedText(Built::ToString)),
        ("struct E {\n    message: String,\n}", StringError::Field(TextField::Message, Text::String)),
        ("enum E {\n    Bad { reason: &'static str },\n}", StringError::Field(TextField::Reason, Text::Str)),
        ("enum E {\n    Bad(&'static str),\n}", StringError::StaticPayload(Text::Str)),
        ("fn bad(why: impl Into<String>) -> E {}", StringError::IntoText(Text::String)),
    ] {
        assert_eq!(scan(source), [error], "{source}");
    }
}

#[test]
fn the_guard_accepts_text_as_data() {
    for source in [
        "fn f() -> Option<alloc::string::String> {}",
        "fn f() -> Option<String> {}",
        "fn f() -> Result<Vec<alloc::string::String>, JlvmError> {}",
        "fn f() -> Result<String, JlvmError> {}",
        "fn f() -> Result<(String, &'static str), JlvmError> {}",
        "fn f() -> Result<fn(&str) -> String, JlvmError> {}",
        "fn f() -> BTreeMap<u32, String> {}",
        "fn f() -> std::io::Result<String> {}",
        "type Name = String;\nfn f() -> Result<Name, JlvmError> {}",
        "type Res<T, E> = Result<T, E>;\nfn f() -> Res<String, JlvmError> {}",
        "type Result<T> = core::result::Result<T, JlvmError>;\nfn f() -> Result<String> {}",
        "struct String;\nfn f() -> Result<(), String> {}",
        "fn f(e: E) -> Result<u8, E> { Err(e) }",
        "struct S<'a> {\n    name: String,\n    view: &'a str,\n}",
        "struct Key<'a>(&'a str);",
        "fn f() -> impl Into<u64> {}",
        "/* fn f() -> Result<u8, String> {} */\nfn f() -> u8 {}",
        "/* outer /* inner */ Result<u8, String> */\nfn f() -> u8 {}",
        "const S: &str = \"Result<u8, String>\";",
    ] {
        assert_eq!(scan(source), Vec::<StringError>::new(), "{source}");
    }
}

#[test]
fn a_name_resolves_by_its_full_path_through_imports_and_a_local_item_shadows_a_glob() {
    let sources = [
        Source { module: "k", text: "mod a;\npub use a::Error as Reexported;" },
        Source { module: "k::a", text: "pub type Error = String;\nfn f() -> Result<(), Error> {}" },
        Source { module: "k::b", text: "enum Error {\n    A,\n}\nfn g() -> Result<(), Error> {}" },
        Source { module: "k::c", text: "struct Error;\nfn g() -> Result<(), self::Error> {}" },
        Source { module: "k::d", text: "type Error = crate::Typed;\nfn g() -> Result<(), Error> {}" },
        Source { module: "k::e", text: "use crate::a::Error;\nfn h() -> Result<(), Error> {}" },
        // a local `Error` does not hide another module's alias named by its full path
        Source {
            module: "k::f",
            text: "struct Error;\nfn h() -> Result<(), crate::a::Error> {}\nfn i() -> Result<(), Error> {}",
        },
        Source { module: "k::g", text: "use crate::a::*;\nfn h() -> Result<(), Error> {}" },
        Source { module: "k::h", text: "use crate::a::*;\nstruct Error;\nfn h() -> Result<(), Error> {}" },
        Source { module: "k::i", text: "use super::a::Error as Message;\nfn h() -> Result<(), Message> {}" },
        Source {
            module: "k::j",
            text: "mod inner {\n    use super::super::a::Error;\n    fn h() -> Result<(), Error> {}\n}\n\
                   mod tests {\n    use super::*;\n    fn t() -> Result<(), Error> {}\n}\nstruct Error;",
        },
        Source { module: "other::m", text: "fn h() -> Result<(), k::Reexported> {}" },
    ];
    let a = || vec![StringError::Channel(alias("k::a::Error"))];
    assert_eq!(
        guard(&sources),
        [vec![], a(), vec![], vec![], vec![], a(), a(), a(), vec![], a(), a(), a()],
        "k, k::a .. k::j, other::m"
    );
}

fn run(source: &str) -> JlvmError {
    let program = parse(source).unwrap_or_else(|e| panic!("{source}: {e}"));
    let jlvm = Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}")));
    match jlvm.evaluate(&program, &Value::Null, &BTreeMap::new(), &Config::default()).result {
        Err(e) => e,
        Ok(v) => panic!("{source}: accepted as {v:?}"),
    }
}

#[test]
fn each_kind_carries_its_typed_reason() {
    assert_eq!(
        run(r#"{"upper": [1]}"#),
        JlvmError::Type {
            op: Site::JlvmOp(Op::Upper),
            reason: TypeReason::Expected { expected: &[ValueKind::Text], actual: ValueKind::Int, role: Role::Argument },
        }
    );
    assert_eq!(
        run(r#"{"upper": [1, 2]}"#),
        JlvmError::Arity { op: Site::JlvmOp(Op::Upper), expected: ArgumentCount::Exactly(1), actual: 2 }
    );
    assert_eq!(
        run(r#"{"split": ["a", ""]}"#),
        JlvmError::Domain { op: Site::JlvmOp(Op::Split), reason: DomainReason::EmptySeparator }
    );
    assert_eq!(
        run(r#"{"bn254_add": [{"unhex": "0x00"}, {"unhex": "0x00"}]}"#),
        JlvmError::Crypto {
            op: Site::JlvmOp(Op::Bn254Add),
            reason: CryptoReason::ByteWidth { role: Role::A, expected: 64, actual: 1 },
        }
    );
    assert_eq!(
        parse(r#"{"noop": []}"#).map(drop),
        Err(JlvmError::Malformed(MalformedReason::RemovedOperation(RemovedOp::Noop)))
    );
    assert_eq!(
        dilf4s_jlvm::Compiled::new(parse(r#"{"let": [[["a", 1], ["a", 2]], 0]}"#).unwrap_or_else(|e| panic!("{e}")))
            .map(drop),
        Err(JlvmError::Malformed(MalformedReason::DuplicateBinding))
    );
}

#[test]
fn a_crypto_refusal_keeps_its_cause_as_the_source() {
    let e = run(r#"{"ed25519_verify": [{"unhex": "0x01"}, {"unhex": "0x"}, {"unhex": "0x00"}]}"#);
    let JlvmError::Crypto { op, reason: CryptoReason::Refused { cause, role } } = &e else {
        panic!("not a refusal: {e:?}")
    };
    assert_eq!((*op, *role), (Site::JlvmOp(Op::Ed25519Verify), Role::Argument));
    let CryptoCause::Signing { error } = cause else { panic!("not a signing refusal: {cause:?}") };
    assert_eq!(
        *error,
        dilf4s_signing::CryptoError::InvalidEncoding {
            what: String::from("Ed25519 verifying key"),
            reason: String::from("expected 32 bytes, got 1"),
        }
    );
    assert_eq!(e.cause(), Some(cause), "the normative cause is the refusal's");
    let source = e.source().unwrap_or_else(|| panic!("no source: {e:?}"));
    assert_eq!(
        source.downcast_ref::<dilf4s_signing::CryptoError>(),
        Some(error),
        "the source is the family's own error"
    );
}

#[test]
fn a_computed_path_keeps_its_parse_error() {
    let e = run(r#"{"var": {"cat": ["a..b"]}}"#);
    let JlvmError::Domain { op: Site::Var, reason: DomainReason::ComputedPath(inner) } = &e else {
        panic!("not a computed path's refusal: {e:?}")
    };
    assert_eq!(**inner, JlvmError::Malformed(MalformedReason::EmptyPathSegment(Preview::of("a..b"))));
    let source = e.source().unwrap_or_else(|| panic!("no source: {e:?}"));
    assert_eq!(source.downcast_ref::<JlvmError>(), Some(&**inner));
}

#[test]
fn a_gas_limit_past_the_largest_keeps_the_limit_asked_for() {
    let max = GasLimit::MAX.0.value();
    let program = parse(r#"{"+": [1, 2]}"#).unwrap_or_else(|e| panic!("{e}"));
    let jlvm = Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}")));
    // a Gas holds at most i64::MAX, so that is the widest limit a caller can ask for
    for requested in [max.saturating_add(1), i64::MAX.unsigned_abs()] {
        let config = Config { limit: GasLimit(Gas::new(requested)), schedule: GasSchedule::LATEST };
        let o = jlvm.evaluate(&program, &Value::Null, &BTreeMap::new(), &config);
        assert_eq!(o.result, Err(JlvmError::Limit(LimitReason::GasRange { requested, max })), "{requested}");
    }
}

#[test]
fn pmt_verify_refuses_its_depth_and_path_length_with_scalas_roles() {
    let zero = format!("0x{}", "00".repeat(32));
    let pmt = |rest: &str| run(&format!(r#"{{"pmt_verify": ["{zero}", "{zero}", 0, ["{zero}"]{rest}]}}"#));
    let op = Site::JlvmOp(Op::PmtVerify);
    let refused = |error, role| JlvmError::Crypto {
        op,
        reason: CryptoReason::Refused { cause: CryptoCause::PoseidonMerkle { error }, role },
    };
    assert_eq!(pmt(""), JlvmError::Arity { op, expected: ArgumentCount::Exactly(5), actual: 4 });
    assert_eq!(pmt(", 1, 1"), JlvmError::Arity { op, expected: ArgumentCount::Exactly(5), actual: 6 });
    assert_eq!(
        pmt(r#", "1""#),
        JlvmError::Type {
            op,
            reason: TypeReason::Expected { expected: &[ValueKind::Int], actual: ValueKind::Text, role: Role::Depth },
        }
    );
    assert_eq!(pmt(", 0"), refused(PoseidonMerkleError::Depth { depth: 0 }, Role::Depth));
    assert_eq!(pmt(", 257"), refused(PoseidonMerkleError::Depth { depth: 257 }, Role::Depth));
    assert_eq!(pmt(", -1"), refused(PoseidonMerkleError::Depth { depth: -1 }, Role::Depth));
    assert_eq!(
        pmt(", 2"),
        refused(PoseidonMerkleError::DepthMismatch { expected: 2, actual: 1 }, Role::Siblings),
        "the program's depth is expected, the path's length is actual"
    );
}

#[test]
fn a_non_terminating_rational_keeps_its_sizes_and_the_renderer_refusal() {
    assert_eq!(
        run(r#"{"cat": [{"/": [1, 3]}]}"#),
        JlvmError::Arithmetic {
            op: Site::JlvmOp(Op::Cat),
            reason: ArithmeticReason::NonTerminatingDecimal {
                numerator_bits: 1,
                denominator_bits: 2,
                cause: NotJson::NonTerminatingRational,
            },
        }
    );
}

#[test]
fn the_view_renders_the_reason_and_keeps_the_normative_fields() {
    let e = JlvmError::Limit(LimitReason::GasRange { requested: 1 << 53, max: (1 << 53) - 1 });
    assert_eq!(e.view(), JlvmErrorView::Limit { message: String::from("a gas limit of 54 bits is over 2^53 - 1") });
    let e = run(r#"{"upper": [1]}"#);
    assert_eq!(
        e.view(),
        JlvmErrorView::Type { op: Site::JlvmOp(Op::Upper), message: String::from("argument: expected text, got int") }
    );
}
