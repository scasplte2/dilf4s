# The JLVM: what it is, how it runs, and what can be claimed for it

This guide explains the JLVM to someone deciding whether to use it, or writing about it. `docs/specs/jlvm.md` is the
normative definition; where this guide and the spec disagree, the spec wins. Paths use `parity.md`'s shorthand
(`<module>/m/` is the Scala module's `src/main/scala/xyz/kd5ujc/<module>/`, `rs/` is `lang/rust/`, `ts/` is
`lang/ts/packages/`).

## 1. What it is

The JLVM is a strict, metered, total expression language for ledgers, written in JsonLogic syntax. A result (a value
or a typed refusal, with the gas used) is a function of exactly the program, the input data, the host bindings, the gas
limit, the language version and the gas-schedule version (`jlvm.md`, introduction). Scala is the reference
implementation; Rust and TypeScript implement it independently; Java binds Scala and Python binds Rust. The shared
vectors (`shared/vectors/jlvm_v9.json`) pin every value, refusal and gas amount across them.

A program is a JSON expression:

```json
{"if": [
  {"sigma_verify": [{"var": "proposition"}, {"var": "proof"}, {"var": "message"}]},
  {"merge": [{"var": "state"}, {"object": {"owner": {"var": "newOwner"}}}]},
  {"var": "state"}
]}
```

Values are the canonical data model (`canonical-encoding.md` §1): null, booleans, exact integers and rationals (no
floating point), text, byte strings, arrays and text-keyed maps.

## 2. The program is its text

A JLVM program has two spellings of one syntax tree:

- the **surface**: the JSON above, which people and agents write and read;
- the **canonical form**: the same tree as a tagged CBOR record (`shared/schemas/jlvm.cddl`), whose tagged hash is the
  program's identity, and which hosts store, sign and prove.

Parsing the surface gives the tree; rendering the tree gives the surface; and each reads back as the other
(`jlvm.md` §1, "Rendering" and "Every program has a surface form"). The steps between the text and evaluation are
checks, never a translation into another language:

1. `CanonicalJson.parse` reads the text strictly: bounded depth, no repeated member, exact numbers.
2. The text is read as the syntax tree. Aliases (`getKey`, `size`, ...) become the operation's own name, so an alias
   never changes the identity.
3. `Program.from`, the only way to make a program in every implementation, checks the size and depth bounds, the
   shapes no surface text writes, the rendered depth and the canonical form, and last that every literal and default
   has a surface form (`lang/scala/jlvm/src/main/scala/xyz/kd5ujc/jlvm/Ast.scala:252`,
   `lang/rust/jlvm/src/ast.rs:202`, `lang/ts/packages/jlvm/src/ast.ts:491`).
4. Compilation checks each special form's shape and the bindings in scope, giving an evaluation tree of the same shape
   (`Node.compile`, `lang/scala/jlvm/src/main/scala/xyz/kd5ujc/jlvm/Node.scala:106`). It does no constant folding, no
   inlining and no lowering into another instruction set, and its result is never stored, hashed or shipped.

Names survive into the hashed form: `var` paths, `let` names, map keys and operation names are fields of the
canonical record. The operations are domain-level (`sigma_verify`, `trie_verify`, `merge`), not encodings of them.

So no compiler or decompiler sits between the program that was reviewed and the program that runs. A reviewer, human
or agent, can render any program identity's canonical form back to its exact text, including the identity an SP1
proof commits to (`zk-jlvm.md`). A deployed program needs no source verification or reproducible build to be read.

Canonical forms that no JSON text writes are refused, not read: a literal holding text in `0x`-hex form (which the
surface reads as bytes), a rational with no terminating decimal (`1/3`), or a number past the JSON digit or scale
bound. Nothing the surface can say is lost: a program computes hex text or a non-terminating rational where it needs
one (`{"cat": ["0", "xab"]}`, `{"/": [1, 3]}`), and no program computes a number past the JSON bounds, which is past
the JLVM's 4096-bit number bound too.

## 3. How it runs

The evaluator is a small-step machine with an explicit continuation stack (`Machine.direct`,
`lang/scala/jlvm/src/main/scala/xyz/kd5ujc/jlvm/Machine.scala:537`):

- **control**: the checked node being evaluated;
- **environment**: the input data, which every plain path reads, and the `Scope`, holding the `$` bindings (host
  bindings, `let` names, `$current`, `$index`, `$accumulator`);
- **continuation**: a stack of what to do with each value once it is computed;
- **meter**: the gas used, against the limit.

Each step returns one of five outcomes, which the loop interprets (`Step`: `Done`, `Fail`, `Charge`, `Eval`, `Note`).
The work left is held as continuations (host functions of the next value) on that explicit stack, never on the host's
call stack, so the host's stack stays constant whatever the program's nesting. A charge is paid before the work it
pays for, so no work happens past the limit.

This is the same family of machine as Cardano's CEK machine (control, environment, continuation), though not the same
machine: the CEK machine's environment binds variables to values that include closures, and its continuation is a
stack of frames held as data, while the JLVM's environment holds only data and its continuations are host functions.
The difference that matters is the language each machine runs (below).

## 4. What the language can and cannot express

The JLVM is first-order and total:

- **No user-defined functions.** There is no lambda, no closure, and no function value: every value is data. The
  callback forms' bodies (`map`, `filter`, `reduce`, `all`, `some`, `none`, `find`, `count`) are syntax, run once per
  element; they cannot be stored, passed or returned.
- **No recursion and no unbounded loop.** Iteration is only a callback over an array that has already been evaluated,
  and every array is finite. There is no `while`, no fixpoint and no self-application.
- **Every program terminates on every input**, whatever the gas limit. Gas prices the work, which still grows with the
  input (a `reduce` over a long array costs more), and bounds it; it is not what guarantees termination.
- **Expressiveness.** A `reduce` body transforms data into data, and folds nest only as deep as the program's text.
  This is iteration at base type, the fragment of Gödel's System T that gives the primitive recursive functions, so
  the JLVM cannot express a function that is not primitive recursive (Ackermann's, for one). The practical limit is
  narrower and more useful to know: nothing recurses to a depth the data chooses, so walking a tree of unknown depth
  must be a built-in operation. That is why proofs over trees are operations (`merkle_verify`, `trie_verify`,
  `pmt_verify`, `sigma_verify`), each with its own bounds.
- **Bounds checked before or during evaluation**: a program's size (2^18) and depth, a value's depth (256), a result's
  weight (2^24), a number's width (4096 bits), and the gas limit (`jlvm.md` §1, §2, §7).

## 5. Compared with the EVM and Untyped Plutus Core

| | EVM | Untyped Plutus Core on the CEK machine | JLVM |
|---|---|---|---|
| What runs | linear bytecode, with a program counter | a lambda-calculus term | a first-order expression tree |
| Control flow | jumps to any `JUMPDEST` | function application, `case` | nested expressions; `if`, `and`, `or`, `default` |
| Functions as values | no (internal calls are jumps) | yes: closures | no: values are data only |
| Iteration | jumping backwards | recursion through fixpoint combinators | callbacks over a finite array |
| Termination | the gas limit only | the execution budget only | every program terminates; gas prices the work |
| Metering | gas per opcode, plus dynamic costs: memory expansion, per word copied or hashed, cold and warm state access, storage writes (partly refunded), calls and contract creation; and per transaction, a base charge and per byte of calldata | a CPU and a memory budget, charged a constant per CEK machine step (by kind of step) and, per builtin call, cost-model functions of its arguments' sizes | gas at each node evaluated, with an operation's charge scaled by its arguments' sizes (weight, elements, squared limbs), from a versioned schedule; every charge covers the work's measured time on a validating node (below) |
| State and effects | persistent and (from Cancun) transient storage, reads of the block context and of other accounts' state, value transfers, calls to and creation of contracts, logs | none: a script is a pure function of its arguments (in V1 and V2, the redeemer and the script context, and a datum for a spending script; from Plutus V3, one script context that carries them all), and it succeeds or fails | none: a result is a function of the program, the input data, the host bindings, the gas limit and the language and gas-schedule versions (section 1); an evaluation ends with a value or a typed refusal, and any effect is the host's (a host may act on `_`-prefixed keys of the result, such as `_emit`) |
| On-chain form | opcodes | `flat`-encoded term: de Bruijn indices, names erased, data types lowered to `constr`/`case` (Plutus V3) or to functions | canonical CBOR of the syntax tree, names kept |
| Written by people? | rarely: compiled from Solidity, Vyper | rarely: compiled from Plutus Tx, Aiken, Plutarch | yes: the text is the program |
| Turing-complete language? | yes, bounded by gas | yes, bounded by the budget | no, by construction |

Both comparison targets have a source language that is compiled, and what runs is a lowering of what was written. For
the EVM the gap is from structured source to jump-based bytecode. For Plutus it is not "text versus bytes": Untyped
Plutus Core is itself a tree with a textual form that matches its binary form, but it is a compilation target. Names
are erased, data types are lowered to constructor tags or to functions, and recursion is a fixpoint, so reading
on-chain UPLC is decompiling it. Both are Turing-complete languages whose executions are bounded from outside, by gas
or by a budget; the JLVM is total as a language.

JLVM gas is priced against one anchor, `secp256k1_verify`: each charge is at least the work's time as a ratio to the
anchor's on the same backend, times the anchor's charge, at the higher of the JVM's and Rust's ratios, so neither node
backend is underpaid (`jlvm.md` §7).

## 6. Claims, stated so they hold

These hold, and the sections above say why:

- **What is reviewed is what runs.** A JLVM program has no compiled form that is deployed, stored or hashed:
  compilation only checks the tree and gives an evaluation tree of the same shape (section 2). Its JSON text and its
  canonical form, whose hash is its identity, are two spellings of one syntax tree, and each reads back as the other,
  so any program identity can be shown as the exact text that runs. EVM contracts run as bytecode compiled from
  Solidity or Vyper, and Cardano scripts as Untyped Plutus Core compiled from Plutus Tx, Aiken or Plutarch.
- **Readable by people and agents without tooling.** Operations, paths, bindings and keys keep their names on chain.
- **Total.** No user-defined functions, recursion or unbounded loops: every program terminates on every input, and gas
  prices work rather than standing in for a termination guarantee. Computations that recurse to a depth the data
  chooses are built-in operations.
- **Deterministic and portable.** Exact numbers, no floating point, one canonical encoding per value
  (`canonical-encoding.md` §2: definite lengths only, shortest forms, sorted map keys), and gas from a versioned
  schedule, the same in every implementation and pinned by shared vectors.

Avoid these, which a careful reader will reject:

- **"Structured English."** The term means constrained natural-language pseudocode. The JLVM is JSON with English
  operation names (JsonLogic syntax).
- **"Declarative,"** unqualified. The language is a pure expression language, but its evaluation order is specified
  and observable (it decides the gas used and which refusal comes first, `jlvm.md` §3, §4). "A pure, first-order
  expression language" is exact.
- **"UPLC is bytecode."** It is a term language, as the JLVM is; its distance from source is the point, not its
  encoding.
- **"The only smart-contract language without compilation."** Tezos's Michelson is written by hand and runs as
  written, and Bitcoin Script's assembly maps one to one onto its bytes. The comparison holds against the EVM and
  UPLC; the combination of readable names, domain-level operations and totality is what sets the JLVM apart.
- **"No loops."** The JLVM iterates, over finite data. It has no unbounded loop and no recursion.

## 7. Bringing over older programs

A program written for metakit, or for dilf4s before version 7 of the shared vectors, may still load here and give
another answer with no error. Its text does not say which rules it was written for, and the language is still version 1.
So check each older program before using it: first its callbacks, with the tool below, then the differences the tool
does not look for.

**What changed in callbacks.** In the body of `map`, `filter`, `reduce`, `all`, `some`, `none`, `find` or `count`, a plain
path used to look in the element first. It now reads the program's data (`jlvm.md` §4.1), and a key the data does not have
is null. This check asks whether the sender has voted:

```json
{"some": [{"var": "votes"}, {"==": [{"var": "voter"}, {"var": "sender"}]}]}
```

On `{"sender": "bob", "votes": [{"voter": "bob"}]}` metakit gives `true`. Here it gives `false`, as the data has no
`voter`. Written for the element, it gives `true` again:

```json
{"some": [{"var": "votes"}, {"==": [{"var": "$current.voter"}, {"var": "sender"}]}]}
```

The element is `$current`, its index `$index`, and `reduce`'s accumulator `$accumulator`. An outer callback's element is
bound with `let` first (`jlvm.md` §4.1).

**The tool** lists the reads that an older version may have given another value:
- in a callback's body, every read of the data: written paths, computed paths, the whole data (`{"var": ""}`), and the
  keys of `missing` and `missing_some`, which an earlier dilf4s looked up in the element;
- under a `let`, the whole data and computed paths, as metakit kept the `let`'s names in the data;
- anywhere, `{"var": ["", x]}`, and a `$` path with a default whose name only the host can bind.

With Node 22.12 or later, from the repository root:

```sh
npm ci && npm run build:ts
node --experimental-strip-types tools/callback-reads/src/main.ts before.json
```

For the first program above it prints:

```
before.json: programs 1, reads 2, refusals 0
  read     $.some[1]["=="][0]: path "voter", in some at $
  read     $.some[1]["=="][1]: path "sender", in some at $
```

It cannot know which reads meant the element, so it changes nothing: a person decides each one. Here `voter` did and
`sender` did not. A converted program still lists the reads that mean the data.

- **Files.** It takes several. Each outermost call in a file, `{"operation": ...}`, is checked as a program, so programs
  may sit inside a larger document. Any other object with one key is refused as an unknown operation, even when it is
  only data, unless the key starts with `_`, which makes it a map. A program quoted by `literal` is data, and is checked
  only when `--member` names it.
- **Members.** `--member guard --member effect` checks only the values of members with those names, at any depth, each as
  one program. One inside another is checked, counted and listed on its own as well, so a read in both is listed twice.
  A name that none of the files has is refused.
- **Refusals** are listed with their place, beside the reads. Every expression the parser refuses is listed, a `let`'s
  names included, each with its first fault. Once it refuses none, each program's first refusal of compilation is, such
  as `BindingShadow`, and then the bounds of the whole file or member. So correct what is listed and run the tool again,
  until nothing is refused.
- **Exit code.** 0: nothing to review. 1: reads to review. 2: something was refused, with or without reads. The tool also
  compares its list with the tree the JLVM parsed, and a difference is a refusal: a fault of the tool, to be reported.
- **Limits.** A file that is not strict JSON (a repeated key, or more than 256 levels) is refused whole. The tool does not
  list `$current`, `$index`, `$accumulator` or a `let`'s `$name`, as a converted program is full of them, so an older
  program with such a key in its data (#27 below) needs a search for `"$`. A path that is a number is listed as the key
  read here, with its text beside it where that differs. The tool does not look for the other differences below.

**Other silent differences from metakit.** `jlvm.md` §8 lists the deliberate changes. Most make an older program fail
with an error. These can change its answer instead. Metakit 1.8.0-rc.7 was run beside this version for each. The table is
what was measured, and it is not complete:

| In the program | metakit | Here | §8 |
|---|---|---|---|
| `==` and `!=` between kinds: `{"==": ["1", 1]}`, `{"==": [false, 0]}`, `{"==": [[1], 1]}` | `true` | `false` | #1 |
| `<`, `<=`, `>` and `>=` of two texts of digits: `{"<": ["10", "9"]}` | `false`, as numbers | `true`, as text | #25 |
| one array argument: `{"exists": [[1, null]]}` | `false` | `true` | #2 |
| one array argument: `{"merge": [[[1], [2]]]}` | `[1, 2]` | `[[1], [2]]` | #2 |
| a computed whole number: `{"===": [{"+": [1.5, 0.5]}, 2]}`, and so in `in` and `unique` | `false` | `true` | #3 |
| `{"round": [2.5]}` | `3` | `2` | #4 |
| `length`, `substr`, `trim`, `lower` and `upper` outside ASCII: `{"length": ["😀"]}`, `{"upper": ["é"]}` | `2`, `"É"` | `1`, `"é"` | #7 |
| a comparison with `typeof`: `{"typeof": [1]}` | `"int"` | `"number"` | #15 |
| a null in a map: `{"has": [{"var": "o"}, "a"]}` on `{"o": {"a": null}}`, and so in `get` with a default, `keys` and truthiness | `true` | `false` | #18 |
| a string of `0x` and an even number of lowercase hex digits, in the program or the data, is bytes: `{"length": ["0xabcd"]}`, `{"!!": ["0x"]}` | `6`, `true` | `2`, `false` | #26 |
| a data key that starts with `$`, read with a default that is not null: `{"var": ["$x", 5]}` on `{"$x": 1}` | `1` | `5`, unless the host binds `$x` | #27 |
| a data key named as a binding: `{"map": [[1], {"var": "$current"}]}` on `{"$current": 7}` | `[7]` | `[1]` | #27 |
| an array index with a leading zero or a sign: `{"var": "xs.01"}`, `{"var": "xs.+1"}` on `{"xs": [1, 2]}` | `2` | `null` | #28 |
| a map whose one key is `literal` or `object`: `{"object": {"a": 1}}` | `{"object": {"a": 1}}` | `{"a": 1}` | #29 |
| a map whose one key is an operation or alias metakit did not have: `{"size": "abc"}` | `{"size": "abc"}` | `3` | #29 |
| the order of `keys`, `values` and `entries`: `{"keys": {"z": 2, "a": 1}}` | `["z", "a"]`; no stated order | `["a", "z"]`, by code point | #30 |
| `{"!==": [null, null]}` | `true` | `false` | #32 |
| the whole data under a `let`: `{"let": [[["a", 1]], {"var": ""}]}` on `{}` | `{"a": 1}` | `{}` | #33 |
| a computed path to a `let`'s name: `{"let": [[["a", 1]], {"var": {"cat": ["a"]}}]}` on `{}` | `1` | `null` | #33 |
| the whole of null data, with a default: `{"var": ["", 7]}` | `null` | `7` | #33 |
| a path that is an array: `{"var": [["a", "b"]]}` on `{"a": {"b": 7}}` | `{"b": 7}` | `7` | #12 |
| a path that is a number: `{"var": 1e1}` on `{"1e1": 8, "10": 7}`; `-0` likewise | `8` | `7` | #34 |

Some calls that failed in metakit now give a value, so a check that relied on the failure no longer has it:
- `and` and `or` stop early, so `{"and": [false, {"/": [1, 0]}]}` is `false` (#5);
- `cat` joins arrays (#9), and `+` and `*` of nothing are 0 and 1 (#13);
- a null collection is an empty one: `{"none": [null, true]}` is `true` (#24);
- text that is not a number can be ordered: `{">": ["b", "a"]}` is `true` (#25);
- `length` of an object, `get` of an array, `entries` of null and `missing_some` with a minimum of 0 or less (#31).

**Before relying on an older program**, run it on both versions with the same inputs and compare the answers. Include
unusual inputs: missing keys, nulls, empty arrays and maps, zero, numbers given as text, text outside ASCII, `0x` strings,
and elements with keys the data also has. Neither the tool nor the table can show that a program is unchanged.

**From an earlier dilf4s.** `vectors-v7.md` lists what changed since version 6: the names rules above, which can change an
answer silently, and `get`, which now reads an array where it used to fail. `vectors-v2.md` to `vectors-v6.md` do the same
for the versions before.
