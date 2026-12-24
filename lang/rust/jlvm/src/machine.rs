//! The evaluation rules as small steps, run by an explicit continuation stack (`Machine.scala`: `Semantics` and the
//! `direct` driver).
//!
//! The reference writes each node's behaviour as `Step`s whose continuations are closures. Here every closure is a
//! named variant: [`Then`] for the work a `Charge` pays for, [`Kont`] for what `Eval` does with a value. Each variant
//! cites the reference line it ports, so the order of charges (which decides the gas of an out-of-gas run) can be read
//! off side by side. The driver keeps the continuations on a `Vec`; nothing recurses on the program or the data.

use alloc::collections::BTreeMap;
use alloc::string::String;
use alloc::vec::Vec;

use dilf4s_core::{Preview, Value};

use dilf4s_core::value::{Array, MapShape, Text};

use crate::ast::VarRef;
use crate::crypto::{self, CryptoBackend};
use crate::error::{
    ArgumentCount, Construct, DomainReason, JlvmError, LimitReason, MalformedReason, OperationForm, Raise, Role, Site,
    ValueKind,
};
use crate::gas::{Gas, GasSchedule};
use crate::node::{self, Checked, Iteration, Logical, NameId, Node};
use crate::op::Op;
use crate::ops::{self, Joining};
use crate::ratio::Ratio;
use crate::values::{
    self, ComputedPath, Searches, Segment, Unpaid, path_segments, segment_count, truthy, walk, written,
};

/// Gas used so far, against the limit.
struct Meter {
    used: Gas,
    limit: Gas,
}

// ------------------------------------------------------------------------------------------------ scope

/// A `$` binding of a `let` or a callback in scope: its value, the name it binds, and the binding of that name it
/// shadows, which is innermost again once it goes out of scope.
struct Binding {
    value: Value,
    name: NameId,
    shadows: Option<usize>,
}

// ------------------------------------------------------------------------------------------------ steps

/// The nodes `all` evaluates left to right: arguments or items, or an object's field values.
#[derive(Clone, Copy)]
enum Args<'a> {
    Nodes(&'a [Node]),
}

impl<'a> Args<'a> {
    fn get(self, i: usize) -> Option<&'a Node> {
        match self {
            Self::Nodes(ns) => ns.get(i),
        }
    }
}

/// What `all` continues with once every argument is evaluated.
#[derive(Clone, Copy)]
enum AllThen<'a> {
    /// `Machine.scala:145`
    Array,
    /// `Machine.scala:150`
    Object(&'a MapShape),
    /// `Machine.scala:156`
    Strict(Op),
    /// `Machine.scala:222-225`
    Lookup(Op),
    /// `Machine.scala:233-234`
    Crypto(Op),
}

/// What a callback form does with its evaluated collection (`Machine.scala:186`, `:192`, `:210`).
#[derive(Clone, Copy)]
enum CollThen<'a> {
    Each { kind: Iteration, body: &'a Node },
    Quorum { body: &'a Node, min: Option<&'a Node> },
    Fold { body: &'a Node, init: Option<&'a Node> },
}

/// A callback's collection: the array itself, shared (cloning it is O(1)).
type Elements = dilf4s_core::value::Array;

/// The work a `Charge` pays for: each is the reference's `() => Step` thunk at the cited line.
enum Then<'a> {
    /// `Machine.scala:113`
    Done(Value),
    /// Reads a written path already paid for, with its `$name`'s number if the program binds the name.
    Lookup { path: &'a VarRef, name: Option<NameId>, default: Option<&'a Value> },
    /// Reads a computed text path, a data path already paid for.
    LookupData { path: Vec<String>, default: Option<&'a Value> },
    /// `Machine.scala:126`: parses a computed text path, already paid for.
    ParsePath { text: Text, default: Option<&'a Value> },
    /// `Machine.scala:138`: converts a computed array path's segments, already paid for.
    SegmentPath { segments: Array, default: Option<&'a Value> },
    /// `Machine.scala:145`, `:150`, `:156`, `:222`, `:233`: evaluates the arguments.
    All { args: Args<'a>, then: AllThen<'a> },
    /// `Machine.scala:156`, `:167`: the operation, after its size charge.
    Operate { op: Op, vs: Vec<Value> },
    /// `Machine.scala:167`: a spread's operation, after its size charge, on its array's elements.
    OperateOn { op: Op, array: Array },
    /// `Machine.scala:163`
    SpreadArg { op: Op, arg: &'a Node },
    /// `Machine.scala:173`
    Cond { branches: &'a [(Node, Node)], otherwise: &'a Node },
    /// `Machine.scala:335`: tests condition `j`, after its element charge.
    CondTest { branches: &'a [(Node, Node)], j: usize, otherwise: &'a Node },
    /// `Machine.scala:175`
    Logic { kind: Logical, args: &'a [Node] },
    /// `Machine.scala:182`
    Bind { node: &'a node::Bindings, body: &'a Node },
    /// `Machine.scala:186`, `:192`, `:210`: evaluates the collection.
    Collection { op: Op, over: &'a Node, then: CollThen<'a> },
    /// `Machine.scala:375`: the collection's elements, after their charge.
    Proceed { then: CollThen<'a>, vs: Elements },
    /// `Machine.scala:399`: one run of a `map`/`filter`/`all`/`none`/`find`/`count` body.
    IterRun { kind: Iteration, vs: Elements, body: &'a Node, i: usize, acc: Vec<Value>, picked: Vec<usize>, n: u64 },
    /// `Machine.scala:427`
    QuorumRun { vs: Elements, body: &'a Node, min: u64, i: usize, n: u64 },
    /// `Machine.scala:438`
    FoldRun { vs: Elements, body: &'a Node, i: usize, acc: Value },
    /// `Machine.scala:325-326`: one step of `+` or `*`, after its accumulator's charge.
    Accumulate { op: Op, rest: Vec<Ratio>, i: usize, acc: Ratio },
    /// `Machine.scala` `extremum`: one comparison of `min` or `max`, after its accumulator's charge.
    Extremum { op: Op, rest: Vec<(Ratio, Value)>, i: usize, acc: (Ratio, Value) },
    /// `Machine.scala:308`: renders `join`'s pieces, after the rendering charge.
    JoinPieces { vs: Vec<Value> },
    /// `Machine.scala:308`: builds a `join`, after its separators' charge.
    JoinBuild { j: Joining },
    /// `Machine.scala:310`
    Cat { vs: Vec<Value> },
    /// `Machine.scala:225`
    LookupRun { op: Op, vs: Vec<Value> },
    /// `Machine.scala:234`
    CryptoRun { op: Op, vs: Vec<Value> },
}

/// What `Eval` does with the value: each is the reference's `CanonicalValue => Step` at the cited line.
enum Kont<'a> {
    /// `Eval(n, s, Done(_))`: the value is the result.
    Return,
    /// `Machine.scala:122-141`
    ReadAt { default: Option<&'a Value> },
    /// `Machine.scala:107`
    All { args: Args<'a>, i: usize, acc: Vec<Value>, then: AllThen<'a> },
    /// `Machine.scala:166-169`
    Spread { op: Op },
    /// `Machine.scala:335`
    CondTest { branches: &'a [(Node, Node)], j: usize, otherwise: &'a Node },
    /// `Machine.scala:351-358`
    Logic { kind: Logical, args: &'a [Node], i: usize },
    /// `Machine.scala:363`: binding `i`'s value, of the name numbered `name`.
    BindValue { node: &'a node::Bindings, body: &'a Node, name: NameId, i: usize },
    /// The `let` body's value: its bindings go out of scope.
    BindDone { node: &'a node::Bindings },
    /// `Machine.scala:374-378`
    Collection { op: Op, then: CollThen<'a> },
    /// `Machine.scala:197-200`
    QuorumMin { vs: Elements, body: &'a Node },
    /// `Machine.scala:212`
    FoldInit { vs: Elements, body: &'a Node },
    /// `Machine.scala:403-414`
    IterBody { kind: Iteration, vs: Elements, body: &'a Node, i: usize, acc: Vec<Value>, picked: Vec<usize>, n: u64 },
    /// `Machine.scala:427`
    QuorumBody { vs: Elements, body: &'a Node, min: u64, i: usize, n: u64 },
    /// `Machine.scala:438`
    FoldBody { vs: Elements, body: &'a Node, i: usize },
}

/// One step of evaluation (`Machine.scala` `Step`).
enum Step<'a> {
    Done(Value),
    Fail(JlvmError),
    /// Pay, then do the work: nothing is done before it is paid for.
    Charge(Gas, Then<'a>),
    /// Evaluate the node, then continue with its value.
    Eval(&'a Node, Kont<'a>),
}

fn result<'a>(r: Result<Value, JlvmError>) -> Step<'a> {
    r.map_or_else(Step::Fail, Step::Done)
}

fn len_u64(n: usize) -> u64 {
    u64::try_from(n).unwrap_or(u64::MAX)
}

// ------------------------------------------------------------------------------------------------ the machine

/// One evaluation's state: the inputs, the meter, and the `$` bindings in scope. Those of `let`s and callbacks are a
/// stack, outermost first: a `let`'s bindings go out of scope when its body returns, a callback's when a run of its body
/// does, and evaluation is depth-first. Beside it, each name the program binds ([`NameId`]) has its innermost binding,
/// so a read finds it in one step at any depth; a binding going out of scope restores the one it shadowed.
pub(crate) struct Machine<'a> {
    schedule: GasSchedule,
    backend: &'a dyn CryptoBackend,
    data: &'a Value,
    env: &'a BTreeMap<String, Value>,
    bound: Vec<Binding>,
    innermost: Vec<Option<usize>>,
    meter: Meter,
}

/// What an evaluation ends with: the gas used, and the value or error.
pub(crate) struct Ran {
    pub(crate) used: Gas,
    pub(crate) result: Result<Value, JlvmError>,
}

impl<'a> Machine<'a> {
    pub(crate) fn run(
        schedule: GasSchedule,
        backend: &'a dyn CryptoBackend,
        program: &'a Checked,
        data: &'a Value,
        env: &'a BTreeMap<String, Value>,
        limit: Gas,
        inputs: Gas,
    ) -> Ran {
        let mut m = Machine {
            schedule,
            backend,
            data,
            env,
            bound: Vec::new(),
            innermost: Vec::new(),
            meter: Meter { used: inputs, limit },
        };
        let result = m.drive(&program.root);
        Ran { used: m.meter.used, result }
    }

    /// The direct driver (`Machine.direct`): the step, an explicit stack of continuations, and the meter.
    fn drive(&mut self, root: &'a Node) -> Result<Value, JlvmError> {
        let mut ks: Vec<Kont<'a>> = Vec::new();
        let mut step = self.start(root);
        loop {
            step = match step {
                Step::Done(v) => match ks.pop() {
                    Some(k) => self.resume(k, v),
                    None => return Ok(v),
                },
                Step::Fail(e) => return Err(e),
                Step::Charge(g, then) => {
                    self.pay(g)?;
                    self.after(then)
                }
                Step::Eval(n, k) => {
                    if !matches!(k, Kont::Return) {
                        ks.push(k);
                    }
                    self.start(n)
                }
            };
        }
    }

    /// The gas left: what a charge can still be paid from.
    fn left(&self) -> Gas {
        Gas::new(self.meter.limit.value().saturating_sub(self.meter.used.value()))
    }

    /// Takes `g` from the gas left, or refuses it, leaving none.
    fn pay(&mut self, g: Gas) -> Result<(), JlvmError> {
        let total = self.meter.used.plus(g);
        if total <= self.meter.limit {
            self.meter.used = total;
            Ok(())
        } else {
            Err(self.exhausted(total))
        }
    }

    /// What `searches` read, once they are paid for (`Step.Metered`): work whose cost is known only as it goes, which
    /// stops before the first search the gas left cannot pay for, so nothing unpaid is searched. Unpaid work is refused
    /// for what it needed so far, and has no value to go on with.
    fn metered<T>(&mut self, searches: &Searches, read: Result<T, Unpaid>) -> Result<T, JlvmError> {
        match read {
            Ok(v) => self.pay(searches.spent()).map(|()| v),
            Err(Unpaid { needed }) => Err(self.exhausted(self.meter.used.plus(needed))),
        }
    }

    /// The refusal of a run that needed `total`, more than its limit: the whole limit is used.
    fn exhausted(&mut self, total: Gas) -> JlvmError {
        self.meter.used = self.meter.limit;
        JlvmError::OutOfGas { required: total.value(), available: self.meter.limit.value() }
    }

    /// The searches a path may pay for with the gas left, at `get`'s rates.
    fn searches(&self) -> Searches {
        Searches::new(self.schedule.cost(Op::Get).search, self.left())
    }

    fn base(&self, op: Op) -> Gas {
        self.schedule.base(op)
    }

    fn sized(&self, op: Op, vs: &[Value]) -> Gas {
        self.schedule.sized(op, vs)
    }

    /// `Semantics.start` (`Machine.scala:111-237`).
    fn start(&self, node: &'a Node) -> Step<'a> {
        let s = &self.schedule;
        match node {
            Node::Const(v) => Step::Charge(s.literal, Then::Done(v.clone())),
            Node::Read(r, d, segments, name) => self.read_static(r, d.as_deref(), *segments, *name),
            Node::ReadAt(path, d) => Step::Eval(path, Kont::ReadAt { default: d.as_ref() }),
            Node::ArrayOf(items) => Step::Charge(
                s.literal.plus(s.element.times(len_u64(items.len()))),
                Then::All { args: Args::Nodes(items), then: AllThen::Array },
            ),
            Node::ObjectOf(shape, fields) => Step::Charge(
                s.literal.plus(s.element.times(len_u64(fields.len()))),
                Then::All { args: Args::Nodes(fields), then: AllThen::Object(shape) },
            ),
            Node::Strict(op, args) => {
                Step::Charge(self.base(*op), Then::All { args: Args::Nodes(args), then: AllThen::Strict(*op) })
            }
            Node::Spread(op, arg) => Step::Charge(self.base(*op), Then::SpreadArg { op: *op, arg }),
            Node::Cond(branches, otherwise) => Step::Charge(self.base(Op::If), Then::Cond { branches, otherwise }),
            Node::Logic(kind, args) => Step::Charge(self.base(kind.op()), Then::Logic { kind: *kind, args }),
            // each binding is an insertion into the scope, paid like a field of an object literal, and like a path
            // segment once more per KeyBlock of its name
            Node::Bind(b, body) => {
                Step::Charge(self.base(Op::Let).plus(s.element.times(b.name_segments)), Then::Bind { node: b, body })
            }
            Node::Each(kind, over, body) => Step::Charge(
                self.base(kind.op()),
                Then::Collection { op: kind.op(), over, then: CollThen::Each { kind: *kind, body } },
            ),
            Node::Quorum(over, body, min) => Step::Charge(
                self.base(Op::Some),
                Then::Collection { op: Op::Some, over, then: CollThen::Quorum { body, min: min.as_deref() } },
            ),
            Node::Fold(over, body, init) => Step::Charge(
                self.base(Op::Reduce),
                Then::Collection { op: Op::Reduce, over, then: CollThen::Fold { body, init: init.as_deref() } },
            ),
            Node::Lookup(op, args) => {
                Step::Charge(self.base(*op), Then::All { args: Args::Nodes(args), then: AllThen::Lookup(*op) })
            }
            Node::Crypto(op, args) => {
                Step::Charge(self.base(*op), Then::All { args: Args::Nodes(args), then: AllThen::Crypto(*op) })
            }
        }
    }

    /// The work after a charge.
    #[allow(clippy::too_many_lines, reason = "one arm per continuation, each citing the reference")]
    fn after(&mut self, then: Then<'a>) -> Step<'a> {
        match then {
            Then::Done(v) => Step::Done(v),
            Then::Lookup { path, name, default } => self.lookup(path, name, default),
            Then::LookupData { path, default } => self.read_data(written(&path), default),
            Then::ParsePath { text, default } => match VarRef::computed(&text) {
                Ok(path) => {
                    let segments = path.iter().fold(0u64, |n, s| n.saturating_add(segment_count(s)));
                    Step::Charge(self.read_cost(segments), Then::LookupData { path, default })
                }
                Err(r) => Step::Fail(JlvmError::domain(Site::Var, DomainReason::ComputedPath(r))),
            },
            Then::SegmentPath { segments, default } => self.read_segments(&segments, default),
            Then::All { args, then } => self.all(args, 0, Vec::new(), then),
            Then::Operate { op, vs } => self.operate(op, vs),
            Then::OperateOn { op, array } => self.operate(op, array.into_items()),
            Then::SpreadArg { op, arg } => Step::Eval(arg, Kont::Spread { op }),
            Then::Cond { branches, otherwise } => self.cond(branches, 0, otherwise),
            Then::CondTest { branches, j, otherwise } => match branches.get(j) {
                Some((c, _)) => Step::Eval(c, Kont::CondTest { branches, j, otherwise }),
                None => Step::Eval(otherwise, Kont::Return),
            },
            Then::Logic { kind, args } => Self::logic(kind, args, 0),
            Then::Bind { node, body } => Self::bind(node, body, 0),
            Then::Collection { op, over, then } => Step::Eval(over, Kont::Collection { op, then }),
            Then::Proceed { then, vs } => self.proceed(then, vs),
            Then::IterRun { kind, vs, body, i, acc, picked, n } => {
                self.enter_element(&vs, i);
                Step::Eval(body, Kont::IterBody { kind, vs, body, i, acc, picked, n })
            }
            Then::QuorumRun { vs, body, min, i, n } => {
                self.enter_element(&vs, i);
                Step::Eval(body, Kont::QuorumBody { vs, body, min, i, n })
            }
            Then::FoldRun { vs, body, i, acc } => {
                self.enter_element(&vs, i);
                self.enter_binding(NameId::ACCUMULATOR, acc);
                Step::Eval(body, Kont::FoldBody { vs, body, i })
            }
            Then::Accumulate { op, rest, i, acc } => self.combine(op, rest, i, &acc),
            Then::Extremum { op, rest, i, acc } => self.compare(op, rest, i, acc),
            Then::JoinPieces { vs } => match ops::joining(vs) {
                Ok(j) => {
                    let g = self.schedule.per_unit(Op::Join).times(j.separator_bytes());
                    Step::Charge(g, Then::JoinBuild { j })
                }
                Err(e) => Step::Fail(e),
            },
            Then::JoinBuild { j } => result(ops::joined(&j)),
            Then::Cat { vs } => result(ops::apply(Op::Cat, vs)),
            Then::LookupRun { op, vs } => {
                let data = self.data;
                let asked = match requested(op, &vs) {
                    Ok(asked) => asked,
                    Err(e) => return Step::Fail(e),
                };
                let mut searches = self.searches();
                let per_segment = self.schedule.per_path_segment;
                let gone = absent(asked.keys(), |key| {
                    // the key's segments, then the maps it is looked up in
                    searches.pay_segments(per_segment, key_path(key))?;
                    walk(data, key_path(key), &mut searches).map(|v| *v == Value::Null)
                });
                match self.metered(&searches, gone) {
                    Ok(gone) => result(asked.result(&gone)),
                    Err(e) => Step::Fail(e),
                }
            }
            Then::CryptoRun { op, vs } => result(crypto::apply(self.backend, op, &vs)),
        }
    }

    /// What a continuation does with a value.
    #[allow(clippy::too_many_lines, reason = "one arm per continuation, each citing the reference")]
    fn resume(&mut self, k: Kont<'a>, v: Value) -> Step<'a> {
        match k {
            Kont::Return => Step::Done(v),
            Kont::ReadAt { default } => match v {
                // the path stays shared until its charge is paid
                Value::Text(ref t) => {
                    let g = self.schedule.path_text(&v);
                    Step::Charge(g, Then::ParsePath { text: t.clone(), default })
                }
                // each segment's count is O(1) (text caches its UTF-16 length), and the segments are counted only as far
                // as the gas left can pay for
                Value::Array(ss) => {
                    let g = if ss.is_empty() {
                        self.read_cost(0)
                    } else {
                        let left = self.left();
                        ss.items()
                            .iter()
                            .try_fold(self.read_cost(0), |g, s| {
                                let next = g.plus(self.schedule.per_path_segment.times(path_segments(s)));
                                if next > left { Err(next) } else { Ok(next) }
                            })
                            .unwrap_or_else(|over| over)
                    };
                    Step::Charge(g, Then::SegmentPath { segments: ss, default })
                }
                other => {
                    Step::Fail(JlvmError::expected(Site::Var, Role::Path, &[ValueKind::Text, ValueKind::Array], &other))
                }
            },
            Kont::All { args, i, mut acc, then } => {
                acc.push(v);
                self.all(args, i.saturating_add(1), acc, then)
            }
            // the elements are sized where they are, and taken out of the array only once that is paid
            Kont::Spread { op } => match v {
                // each element is an argument: it pays `element` first, so sizing a long spread is paid for
                Value::Array(a) => {
                    let per = self.schedule.element.times(u64::try_from(a.items().len()).unwrap_or(u64::MAX));
                    let left = self.left();
                    let g = if per > left {
                        per
                    } else {
                        per.plus(self.schedule.sized_within(
                            op,
                            a.items(),
                            Gas::new(left.value().saturating_sub(per.value())),
                        ))
                    };
                    Step::Charge(g, Then::OperateOn { op, array: a })
                }
                other => Step::Fail(JlvmError::expected(op, Role::Spread, &[ValueKind::Array], &other)),
            },
            Kont::CondTest { branches, j, otherwise } => {
                if truthy(&v) {
                    match branches.get(j) {
                        Some((_, t)) => Step::Eval(t, Kont::Return),
                        None => Step::Eval(otherwise, Kont::Return),
                    }
                } else {
                    self.cond(branches, j.saturating_add(1), otherwise)
                }
            }
            Kont::Logic { kind, args, i } => {
                let decisive = if kind == Logical::And { !truthy(&v) } else { truthy(&v) };
                let last = i.saturating_add(1) == args.len();
                if decisive || (last && kind != Logical::Default) {
                    Step::Done(v)
                } else {
                    Self::logic(kind, args, i.saturating_add(1))
                }
            }
            Kont::BindValue { node, body, name, i } => {
                self.enter_binding(name, v);
                Self::bind(node, body, i.saturating_add(1))
            }
            Kont::BindDone { node } => {
                self.leave_bindings(node.bindings.len());
                Step::Done(v)
            }
            Kont::Collection { op, then } => match v {
                Value::Array(a) => {
                    let vs: Elements = a;
                    let g = self.schedule.per_unit(op).times(len_u64(vs.len()));
                    Step::Charge(g, Then::Proceed { then, vs })
                }
                Value::Null => match dilf4s_core::value::Array::new(Vec::new()) {
                    Ok(empty) => self.proceed(then, empty),
                    Err(cause) => Step::Fail(JlvmError::limit(LimitReason::Canonical { at: op.into(), cause })),
                },
                other => Step::Fail(JlvmError::expected(op, Role::Argument, &[ValueKind::Array], &other)),
            },
            Kont::QuorumMin { vs, body } => match values::integer(Op::Some, &v) {
                Ok(n) => {
                    let min = if num_traits::Signed::is_negative(n) {
                        0
                    } else {
                        num_traits::ToPrimitive::to_i64(n).map_or(i64::MAX.unsigned_abs(), i64::unsigned_abs)
                    };
                    self.quorum(vs, body, min, 0, 0)
                }
                Err(e) => Step::Fail(e),
            },
            Kont::FoldInit { vs, body } => self.fold(vs, body, 0, v),
            Kont::IterBody { kind, vs, body, i, mut acc, mut picked, n } => {
                self.leave_bindings(ELEMENT_BINDINGS);
                let t = truthy(&v);
                let next = i.saturating_add(1);
                match kind {
                    Iteration::Map => {
                        // the result weighs 1 plus its elements' weights: `n` keeps their sum, refused at the first excess
                        let held = n.saturating_add(v.weight());
                        if held.saturating_add(1) > values::MAX_WEIGHT {
                            return Step::Fail(values::over_weight(kind.op()));
                        }
                        acc.push(v);
                        self.iterate(kind, vs, body, next, acc, picked, held)
                    }
                    Iteration::Filter => {
                        if t {
                            picked.push(i);
                        }
                        self.iterate(kind, vs, body, next, acc, picked, n)
                    }
                    Iteration::All if !t => Step::Done(Value::Bool(false)),
                    Iteration::None if t => Step::Done(Value::Bool(false)),
                    Iteration::Find if t => Step::Done(vs.items().get(i).cloned().unwrap_or(Value::Null)),
                    Iteration::Count => {
                        let n = if t { n.saturating_add(1) } else { n };
                        self.iterate(kind, vs, body, next, acc, picked, n)
                    }
                    Iteration::All | Iteration::None | Iteration::Find => {
                        self.iterate(kind, vs, body, next, acc, picked, n)
                    }
                }
            }
            Kont::QuorumBody { vs, body, min, i, n } => {
                self.leave_bindings(ELEMENT_BINDINGS);
                let n = if truthy(&v) { n.saturating_add(1) } else { n };
                self.quorum(vs, body, min, i.saturating_add(1), n)
            }
            Kont::FoldBody { vs, body, i } => {
                self.leave_bindings(ACCUMULATING_BINDINGS);
                self.fold(vs, body, i.saturating_add(1), v)
            }
        }
    }

    // ---- variables

    /// The access, and each segment.
    fn read_cost(&self, segments: u64) -> Gas {
        self.schedule.var_access.plus(self.schedule.per_path_segment.times(segments))
    }

    /// A static read: its segments were counted at compilation.
    fn read_static(&self, r: &'a VarRef, default: Option<&'a Value>, segments: u64, name: Option<NameId>) -> Step<'a> {
        Step::Charge(self.read_cost(segments), Then::Lookup { path: r, name, default })
    }

    /// Reads a path whose access and segments are paid for (`Machine.scala` `lookup`), paying for each map it
    /// searches as it goes; a `$name` by its number, if the program binds the name.
    fn lookup(&mut self, r: &VarRef, id: Option<NameId>, default: Option<&'a Value>) -> Step<'a> {
        match r {
            VarRef::Data(path) => self.read_data(written(path), default),
            VarRef::Bound(name, path) => match self.binding(id, name) {
                Some(v) => {
                    let mut searches = self.searches();
                    // a read that reached its value is one the gas left pays for
                    let read = walk(v, written(path), &mut searches).map(|v| or_default(v, default));
                    result(self.metered(&searches, read))
                }
                None => match default {
                    Some(d) => Step::Done(d.clone()),
                    None => Step::Fail(JlvmError::malformed(MalformedReason::UnboundBinding(Preview::of(name)))),
                },
            },
        }
    }

    /// Reads a computed array path, paid for as [`Machine::lookup`]'s is (`Machine.scala` `readComputed`): every value must be a segment, the
    /// first that is not refused before anything is looked up.
    fn read_segments(&mut self, segments: &Array, default: Option<&'a Value>) -> Step<'a> {
        match ComputedPath::checked(segments.items()) {
            Ok(path) => self.read_data(path.segments(), default),
            Err(e) => Step::Fail(e),
        }
    }

    /// Reads a data path whose access and segments are paid for, paying for each map it searches as it goes.
    fn read_data<'p>(&mut self, path: impl Iterator<Item = Segment<'p>>, default: Option<&'a Value>) -> Step<'a> {
        let mut searches = self.searches();
        let read = walk(self.data, path, &mut searches).map(|v| or_default(v, default));
        result(self.metered(&searches, read))
    }

    /// The value `$name` reads: the innermost binding of a `let` or a callback, else the host's.
    fn binding(&self, id: Option<NameId>, name: &str) -> Option<&Value> {
        match id.and_then(|id| self.innermost.get(id.position()).copied().flatten()) {
            Some(at) => self.bound.get(at).map(|b| &b.value),
            None => self.env.get(name),
        }
    }

    /// Binds the name numbered `name` to `value`, innermost, shadowing its binding until then. A name's place in
    /// `innermost` is made the first time it is bound, so a `let` that never runs costs nothing.
    fn enter_binding(&mut self, name: NameId, value: Value) {
        let at = self.bound.len();
        let position = name.position();
        if self.innermost.len() <= position {
            self.innermost.resize(position.saturating_add(1), None);
        }
        let shadows = self.innermost.get_mut(position).and_then(|innermost| innermost.replace(at));
        self.bound.push(Binding { value, name, shadows });
    }

    /// Ends the innermost `n` bindings, innermost first: each name's binding is the one they shadowed again.
    fn leave_bindings(&mut self, n: usize) {
        for _ in 0..n {
            if let Some(b) = self.bound.pop()
                && let Some(innermost) = self.innermost.get_mut(b.name.position())
            {
                *innermost = b.shadows;
            }
        }
    }

    // ---- strict operations

    /// `Machine.scala:105-109`: evaluates the arguments from `i` on, then continues with all their values.
    fn all(&self, args: Args<'a>, i: usize, acc: Vec<Value>, then: AllThen<'a>) -> Step<'a> {
        match args.get(i) {
            Some(n) => Step::Eval(n, Kont::All { args, i, acc, then }),
            None => self.all_done(then, acc),
        }
    }

    fn all_done(&self, then: AllThen<'a>, vs: Vec<Value>) -> Step<'a> {
        match then {
            AllThen::Array => result(values::array(Construct::ArrayLiteral, vs)),
            AllThen::Object(shape) => result(
                shape
                    .map(&vs)
                    .map_err(|cause| JlvmError::limit(LimitReason::Canonical { at: Construct::ObjectLiteral, cause }))
                    .and_then(|m| values::bounded(Construct::ObjectLiteral, Value::Map(m))),
            ),
            AllThen::Strict(op) => Step::Charge(self.sized(op, &vs), Then::Operate { op, vs }),
            // each key is a path parsed at run time: paid before resolving
            AllThen::Lookup(op) => {
                // each key's charge is O(1), and the keys are priced only as far as the gas left can pay for
                let keys = lookup_paths(op, &vs);
                let left = self.left();
                let g = keys
                    .iter()
                    .try_fold(self.sized(op, &vs), |g, k| {
                        let next = g.plus(self.schedule.path_text(k));
                        if next > left { Err(next) } else { Ok(next) }
                    })
                    .unwrap_or_else(|over| over);
                Step::Charge(g, Then::LookupRun { op, vs })
            }
            AllThen::Crypto(op) => Step::Charge(self.sized(op, &vs), Then::CryptoRun { op, vs }),
        }
    }

    /// An operation after its size charge (`Machine.scala:292-312`): `+` and `*` fold in charged steps; `cat` and
    /// `join` pay for rendering numbers before they render them, and `join` for its separators before building.
    fn operate(&self, op: Op, vs: Vec<Value>) -> Step<'a> {
        match op {
            Op::Add | Op::Mul => match ops::operands(op, &vs) {
                Ok(rs) => {
                    let mut it = rs.into_iter();
                    match it.next() {
                        Some(first) => self.accumulate(op, it.collect(), 0, first),
                        None => Step::Done(ops::identity(op)),
                    }
                }
                Err(e) => Step::Fail(e),
            },
            Op::Min | Op::Max => match ops::operands(op, &vs) {
                Ok(rs) => {
                    let mut it = rs.into_iter().zip(vs);
                    match it.next() {
                        Some(first) => self.extremum(op, it.collect(), 0, first),
                        // no operand: refused as the operation refuses it
                        None => result(ops::apply(op, Vec::new())),
                    }
                }
                Err(e) => Step::Fail(e),
            },
            Op::Join => {
                let g = self.schedule.rendered(ops::rendered(op, &vs));
                Step::Charge(g, Then::JoinPieces { vs })
            }
            Op::Cat => {
                let g = self.schedule.rendered(ops::rendered(op, &vs));
                Step::Charge(g, Then::Cat { vs })
            }
            _ => result(ops::apply(op, vs)),
        }
    }

    /// `+` or `*`, left to right (`Machine.scala:322-327`): each step after the first pays the size charge of its
    /// accumulator before it runs.
    fn accumulate(&self, op: Op, rest: Vec<Ratio>, i: usize, acc: Ratio) -> Step<'a> {
        if i >= rest.len() {
            result(values::num(op, &acc))
        } else if i == 0 {
            self.combine(op, rest, i, &acc)
        } else {
            // the accumulator was checked against the number bound when it was made, so this is its value
            match values::num(op, &acc) {
                Ok(a) => Step::Charge(self.sized(op, core::slice::from_ref(&a)), Then::Accumulate { op, rest, i, acc }),
                Err(e) => Step::Fail(e),
            }
        }
    }

    fn combine(&self, op: Op, rest: Vec<Ratio>, i: usize, acc: &Ratio) -> Step<'a> {
        let Some(x) = rest.get(i) else {
            return result(values::num(op, acc));
        };
        match ops::combine(op, acc, x) {
            Ok(r) => self.accumulate(op, rest, i.saturating_add(1), r),
            Err(e) => Step::Fail(e),
        }
    }

    /// `min` or `max`, left to right, keeping the first of equal operands (`Machine.scala` `extremum`): each comparison
    /// after the first pays [`GasSchedule::compared`] on the accumulator before it runs.
    fn extremum(&self, op: Op, rest: Vec<(Ratio, Value)>, i: usize, acc: (Ratio, Value)) -> Step<'a> {
        if i >= rest.len() {
            Step::Done(acc.1)
        } else if i == 0 {
            self.compare(op, rest, i, acc)
        } else {
            Step::Charge(self.schedule.compared(op, &acc.1), Then::Extremum { op, rest, i, acc })
        }
    }

    fn compare(&self, op: Op, rest: Vec<(Ratio, Value)>, i: usize, acc: (Ratio, Value)) -> Step<'a> {
        let Some(x) = rest.get(i) else {
            return Step::Done(acc.1);
        };
        let keep = if op == Op::Min { acc.0.cmp(&x.0).is_le() } else { acc.0.cmp(&x.0).is_ge() };
        let next = if keep { acc } else { x.clone() };
        self.extremum(op, rest, i.saturating_add(1), next)
    }

    // ---- lazy forms

    /// Each condition tested is charged one element (`Machine.scala:332-337`).
    fn cond(&self, branches: &'a [(Node, Node)], j: usize, otherwise: &'a Node) -> Step<'a> {
        if j < branches.len() {
            Step::Charge(self.schedule.element, Then::CondTest { branches, j, otherwise })
        } else {
            Step::Eval(otherwise, Kont::Return)
        }
    }

    /// `and` stops at the first falsy value, `or` and `default` at the first truthy one (`Machine.scala:340-359`).
    fn logic(kind: Logical, args: &'a [Node], i: usize) -> Step<'a> {
        match args.get(i) {
            None => Step::Done(match kind {
                Logical::And => Value::Bool(true),
                Logical::Or => Value::Bool(false),
                Logical::Default => Value::Null,
            }),
            Some(n) => Step::Eval(n, Kont::Logic { kind, args, i }),
        }
    }

    /// Binding `i`, seeing the ones before it; then the body, seeing all (`Machine.scala:361-365`). Each binding is
    /// bound once its value is ([`Kont::BindValue`]).
    fn bind(node: &'a node::Bindings, body: &'a Node, i: usize) -> Step<'a> {
        match node.bindings.get(i) {
            Some((name, x)) => Step::Eval(x, Kont::BindValue { node, body, name: *name, i }),
            None => Step::Eval(body, Kont::BindDone { node }),
        }
    }

    // ---- callbacks

    /// The callback form, once its collection is evaluated and paid for.
    fn proceed(&self, then: CollThen<'a>, vs: Elements) -> Step<'a> {
        match then {
            CollThen::Each { kind, body } => self.iterate(kind, vs, body, 0, Vec::new(), Vec::new(), 0),
            CollThen::Quorum { body, min } => match min {
                None => self.quorum(vs, body, 1, 0, 0),
                Some(m) => Step::Eval(m, Kont::QuorumMin { vs, body }),
            },
            CollThen::Fold { body, init } => match init {
                None => match vs.items().first().cloned() {
                    None => Step::Done(Value::Null),
                    Some(first) => self.fold(vs, body, 1, first),
                },
                Some(x) => Step::Eval(x, Kont::FoldInit { vs, body }),
            },
        }
    }

    #[allow(clippy::too_many_arguments, reason = "the reference's `go(i, acc, n)` over the callback's context")]
    fn iterate(
        &self,
        kind: Iteration,
        vs: Elements,
        body: &'a Node,
        i: usize,
        acc: Vec<Value>,
        picked: Vec<usize>,
        n: u64,
    ) -> Step<'a> {
        if i < vs.len() {
            return Step::Charge(self.schedule.callback_run, Then::IterRun { kind, vs, body, i, acc, picked, n });
        }
        match kind {
            Iteration::Map => result(values::array(kind.op(), acc)),
            Iteration::Filter => {
                let mut keep = picked.into_iter().peekable();
                let kept = vs
                    .items()
                    .iter()
                    .enumerate()
                    .filter(|(j, _)| keep.next_if_eq(j).is_some())
                    .map(|(_, v)| v.clone())
                    .collect();
                result(values::array(kind.op(), kept))
            }
            Iteration::All => Step::Done(Value::Bool(!vs.is_empty())),
            Iteration::None => Step::Done(Value::Bool(true)),
            Iteration::Find => Step::Done(Value::Null),
            Iteration::Count => Step::Done(values::count(n)),
        }
    }

    /// Stops as soon as `min` elements satisfy the body (`Machine.scala:421-428`).
    fn quorum(&self, vs: Elements, body: &'a Node, min: u64, i: usize, n: u64) -> Step<'a> {
        if n >= min {
            Step::Done(Value::Bool(true))
        } else if i >= vs.len() {
            Step::Done(Value::Bool(false))
        } else {
            Step::Charge(self.schedule.callback_run, Then::QuorumRun { vs, body, min, i, n })
        }
    }

    /// `Machine.scala:433-439`
    fn fold(&self, vs: Elements, body: &'a Node, i: usize, acc: Value) -> Step<'a> {
        if i < vs.len() {
            Step::Charge(self.schedule.callback_run, Then::FoldRun { vs, body, i, acc })
        } else {
            Step::Done(acc)
        }
    }
}

/// How many bindings a run of a callback body makes: `$current` and `$index`; in `reduce` also `$accumulator`.
const ELEMENT_BINDINGS: usize = 2;
const ACCUMULATING_BINDINGS: usize = 3;

impl Machine<'_> {
    /// Element `i` bound as `$current`, and `i` as `$index`, until the run of the body ends ([`ELEMENT_BINDINGS`],
    /// [`ACCUMULATING_BINDINGS`]).
    fn enter_element(&mut self, vs: &Elements, i: usize) {
        let current = vs.items().get(i).cloned().unwrap_or(Value::Null);
        self.enter_binding(NameId::CURRENT, current);
        self.enter_binding(NameId::INDEX, values::count(len_u64(i)));
    }
}

/// A read's value, or its default when it reads null.
fn or_default(v: &Value, default: Option<&Value>) -> Value {
    if *v == Value::Null { default.cloned().unwrap_or(Value::Null) } else { v.clone() }
}

/// The segments of a lookup's key, a path written as text: `""` is the empty path.
fn key_path(key: &str) -> impl Iterator<Item = Segment<'_>> {
    (!key.is_empty()).then(|| key.split('.').map(Segment::Text)).into_iter().flatten()
}

// ---- lookups (Lookups.scala)

/// The values a lookup reads as paths, unchecked: what its charge is computed from, before any is parsed.
fn lookup_paths(op: Op, args: &[Value]) -> &[Value] {
    match (op, args) {
        (Op::Missing, [Value::Array(ks)]) | (Op::MissingSome, [_, Value::Array(ks)]) => ks.items(),
        (Op::Missing, ks) => ks,
        _ => &[],
    }
}

/// A lookup whose arguments are checked: the keys it looks up, shared, not copied, and what it returns given those that
/// are absent.
enum Request<'v> {
    Missing {
        keys: Vec<&'v Text>,
    },
    /// Empty when at least `minimum` keys are present, else the missing keys.
    MissingSome {
        minimum: dilf4s_core::BigInt,
        keys: Vec<&'v Text>,
    },
}

impl<'v> Request<'v> {
    fn keys(&self) -> &[&'v Text] {
        match self {
            Self::Missing { keys } | Self::MissingSome { keys, .. } => keys,
        }
    }

    fn result(&self, gone: &[&Text]) -> Result<Value, JlvmError> {
        let (op, enough) = match self {
            Self::Missing { .. } => (Op::Missing, false),
            Self::MissingSome { minimum, keys } => {
                let present = len_u64(keys.len()).saturating_sub(len_u64(gone.len()));
                (Op::MissingSome, dilf4s_core::BigInt::from(present) >= *minimum)
            }
        };
        let out = if enough { Vec::new() } else { gone.iter().map(|k| Value::Text((*k).clone())).collect() };
        values::array(op, out)
    }
}

/// The lookup `op` asks for: its arguments checked before any path is read, `missing_some`'s minimum before its keys, and
/// those in order.
fn requested(op: Op, args: &[Value]) -> Result<Request<'_>, JlvmError> {
    fn keys(op: Op, ks: &[Value]) -> Result<Vec<&Text>, JlvmError> {
        let list = match ks {
            [Value::Array(inner)] => inner.items(),
            other => other,
        };
        list.iter()
            .map(|k| match k {
                Value::Text(t) => Ok(t),
                other => Err(JlvmError::expected(op, Role::Key, &[ValueKind::Text], other)),
            })
            .collect()
    }
    match op {
        Op::Missing => Ok(Request::Missing { keys: keys(op, args)? }),
        Op::MissingSome => match args {
            [min, ks @ Value::Array(_)] => {
                let minimum = values::integer(op, min)?.clone();
                Ok(Request::MissingSome { minimum, keys: keys(op, core::slice::from_ref(ks))? })
            }
            _ => Err(JlvmError::arity(op, ArgumentCount::Exactly(2), args.len())),
        },
        other => {
            Err(JlvmError::malformed(MalformedReason::UnsupportedOperation { op: other, form: OperationForm::Lookup }))
        }
    }
}

/// The keys `is_absent` says are absent, in order; the first it could not pay to look up ends the lookup, and no later
/// key is read.
fn absent<'v>(
    keys: &[&'v Text],
    mut is_absent: impl FnMut(&str) -> Result<bool, Unpaid>,
) -> Result<Vec<&'v Text>, Unpaid> {
    keys.iter()
        .filter_map(|k| match is_absent(k.as_str()) {
            Ok(true) => Some(Ok(*k)),
            Ok(false) => None,
            Err(unpaid) => Some(Err(unpaid)),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use alloc::vec::Vec;
    use core::cell::Cell;

    use super::{Request, absent, requested};
    use crate::error::{JlvmError, Raise, Role, ValueKind};
    use crate::gas::Gas;
    use crate::op::Op;
    use crate::values::{Searches, Segment, Unpaid};
    use dilf4s_core::Value;
    use dilf4s_core::value::Text;

    const PER_SEGMENT: Gas = Gas::new(69);

    fn keys(texts: &[&str]) -> Vec<Value> {
        texts.iter().map(|t| Value::text(*t)).collect()
    }

    fn asked(vs: &[Value]) -> Vec<&Text> {
        match requested(Op::Missing, vs) {
            Ok(Request::Missing { keys }) => keys,
            Ok(Request::MissingSome { .. }) | Err(_) => Vec::new(),
        }
    }

    /// `key`'s segments, counting in `split` each one read.
    fn counted<'k>(key: &'k str, split: &'k Cell<usize>) -> impl Iterator<Item = Segment<'k>> {
        key.split('.').map(Segment::Text).inspect(|_| split.set(split.get().saturating_add(1)))
    }

    /// Three keys of one, two and four segments: the first charge the gas left cannot pay ends the lookup, so no later
    /// key is read, and it has no result.
    #[test]
    fn a_lookup_reads_no_key_after_the_first_charge_the_gas_left_cannot_pay() {
        let vs = keys(&["a", "b.c", "d.e.f.g"]);
        let ks = asked(&vs);
        assert_eq!(ks.len(), 3);
        // the gas left, what the lookup needed, and how many keys and segments are read
        for (left, needed, read, segments) in [
            (68, 69, 1, 1),
            (69, 3 * 69, 2, 3),
            (3 * 69 - 1, 3 * 69, 2, 3),
            (3 * 69, 7 * 69, 3, 7),
            (7 * 69 - 1, 7 * 69, 3, 7),
        ] {
            let (visited, split) = (Cell::new(0usize), Cell::new(0usize));
            let mut searches = Searches::new(None, Gas::new(left));
            let gone = absent(&ks, |key| {
                visited.set(visited.get().saturating_add(1));
                searches.pay_segments(PER_SEGMENT, counted(key, &split)).map(|()| true)
            });
            assert_eq!(gone, Err(Unpaid { needed: Gas::new(needed) }), "{left} gas left");
            assert_eq!((visited.get(), split.get()), (read, segments), "keys and segments read with {left} gas left");
        }
        let mut searches = Searches::new(None, Gas::new(7 * 69));
        let gone = absent(&ks, |key| searches.pay_segments(PER_SEGMENT, counted(key, &Cell::new(0))).map(|()| true));
        assert_eq!(gone, Ok(ks));
        assert_eq!(searches.spent(), Gas::new(7 * 69));
    }

    /// Once unpaid, a meter reads no segment of another path and keeps what it needed.
    #[test]
    fn an_exhausted_meter_counts_no_segment() {
        let split = Cell::new(0usize);
        let mut searches = Searches::new(None, Gas::new(68));
        let unpaid = Err(Unpaid { needed: PER_SEGMENT });
        assert_eq!(searches.pay_segments(PER_SEGMENT, counted("a", &split)), unpaid);
        assert_eq!(searches.pay_segments(PER_SEGMENT, counted("b.c.d", &split)), unpaid);
        assert_eq!(split.get(), 1);
    }

    /// `missing_some`'s minimum is checked before its keys: both refused, the minimum is the refusal.
    #[test]
    fn a_minimum_is_refused_before_a_key() {
        let ks = Value::array([Value::int(1)].into()).unwrap_or(Value::Null);
        let refusal = |min: Value| requested(Op::MissingSome, &[min, ks.clone()]).map(|_| ());
        let bad_minimum = JlvmError::expected(Op::MissingSome, Role::Argument, &[ValueKind::Int], &Value::text("1"));
        assert_eq!(refusal(Value::text("1")), Err(bad_minimum));
        let bad_key = JlvmError::expected(Op::MissingSome, Role::Key, &[ValueKind::Text], &Value::int(1));
        assert_eq!(refusal(Value::int(1)), Err(bad_key));
    }
}
