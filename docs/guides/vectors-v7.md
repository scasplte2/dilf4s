# Shared vectors, version 7

Version 7 of the shared vectors (`shared/vectors`) changes `jlvm` for the names rules of `jlvm.md` §4.1 and §4.2, for
`get` of an array (§5.4), and for gas schedule 5 (§7, "Schedules"):
- a plain path always reads the data, inside a callback too. An element is read as `$current`, its index as `$index`
  and `reduce`'s accumulator as `$accumulator`. Before, a plain path looked in the enclosing callbacks' elements first,
  so whoever supplied an element could change what a program's names meant;
- a written plain path headed by a callback's name in its body is `BindingShadow`, and computed text that starts with
  `$` is a `Domain` error, `ComputedBinding`;
- the JLVM gives no warnings: the only one recorded a path that an element and the data both bound;
- `===` and `!==` are aliases of `==` and `!=`, so the language has 92 operations;
- `get` also reads an array at an integer index. It pays `perPathSegment` for it, and refuses a first argument that is
  neither a map nor an array with both kinds;
- schedule 5 is schedule 4 without the charges for the enclosing callbacks and without the two operations' rows. Every
  rate stays.

The previous version is the file on `main` at b19c106c (#333).

Status: complete. Both files carry their new names and content, and the guest was proved again for `zk_jlvm_v7.json`
(program key `0x00584c84…`, below).

This note says what changes from the previous version, file by file. The repository has no changelog, so this note is
the record. `vectors-v6.md` records version 6.

## What a version is

The rule is the one in `vectors-v2.md`. A file whose rows changed takes the next version's name, and its schema's
`"version"` literal is the same number. A file whose bytes did not change keeps its name and version.

## The files

| File | Version 7 | What changes |
|---|---|---|
| `jlvm_v6.json` → `jlvm_v7.json` | renamed | `"schedule"` 4 → 5, and no case has `warnings`. `cases` 3615 → 3630: 71 rows removed and 86 added (below). Of the 3544 rows in both, 3454 did not change, 64 have another program, and 26 have the same program with another gas or outcome. `aliases` 4 → 6: `===` and `!==`. `decodings` 37 → 38: `===` as an operation of a canonical form is `Malformed` `Decode`. |
| `jlvm_parse_refusals_v3.tsv` | unchanged | The parser refuses none of the added rows: `BindingShadow` is found when a program is compiled. Its 77 rows stay as they were. |
| `zk_jlvm_v6.json` → `zk_jlvm_v7.json` | renamed, proved again | The same 10 calls. Every statement's `schedule` is 5; every `gasUsed` and outcome stays. The program key, the ELF digest and the proof are the new guest's (below). |
| every other file | unchanged | No row changed. |

`jlvm-vectors.cddl` changes its literals (`"version"` 7, `"schedule"` 5) and loses the field `warnings`.
`zk-jlvm-vectors.cddl` changes its `"version"` literal to 7.
`jlvm-errors.cddl` loses `jlvm-warning` and gains `ComputedBinding`. `jlvm.cddl` loses the two operations, and
`limits.cddl` the bound on warnings.

## `jlvm_v7.json`: the rows in both versions

- **64 rows read an element by a plain path**, and now read it as `$current` or `$accumulator`. Each keeps its name. 61
  keep their outcome, and 3 are `OutOfGas` rows whose limit and `available` moved with the gas. The gas moves with the longer program text, the longer path and the charges that are gone.
- **10 rows keep their program** and pay less, by the charges that are gone. Nine are
  rows of the operation sweep, a callback over two or three arrays. The tenth, `dilf4s path search: a computed path in a
  callback pays as the written one does`, reads a key only the element has, so its value goes from `[1]` to `[null]`.

- **16 rows of `get`** keep their program and gas, and expect other kinds. 14 give it neither a map nor an array and now
  expect `["map", "array"]`: `metakit AllOperatorsComparisonSuite: get: 3-arg default for missing key`, `metakit
  AllOperatorsComparisonSuite: get: property from data`, and the sweep's rows of 2 and 3 nulls, booleans, integers,
  rationals, strings and byte strings. The sweep's rows of 2 and 3 arrays now expect an index, `["int"]`.

Under these rules 143 of version 6's rows would give another outcome or gas if their programs had stayed as they were:
65 because a plain path reads the data, 16 as `BindingShadow`, 34 because an `Arity` error names `==` or `!=`, 16 by the
kinds `get` expects, and 12 by the charges alone.

## `jlvm_v7.json`: 71 removed rows

- **50 rows of the operation sweep**, 25 each of `===` and `!==`. The sweep runs each operation of the language, and
  `==` and `!=` have the same rows.
- **8 `warning:` rows.** There are no warnings. The `names:` rows cover what a path reads when an element and the data
  hold the same key.
- **13 rows about the search of the enclosing elements**: 5 `dilf4s frames:`, 4 `dilf4s frame search:` and 4 `dilf4s path
  search:`. A row under a new name replaces each: `dilf4s nested callbacks:`, `dilf4s callback reads:` and `dilf4s path
  search:`.

## `jlvm_v7.json`: 86 added rows

| Row | Outcome | Gas |
|---|---|---|
| `dilf4s path search: one gas short, a key in a callback is OutOfGas at the data's search for it` | `OutOfGas`, the whole limit | 9329 |
| `dilf4s nested callbacks: a static path the data and the outer element hold, with a 70-character first key` | `[[3]]` | 44056 |
| `dilf4s nested callbacks: a static path only the outer element holds, with a 70-character first key` | `[[null]]` | 44056 |
| `dilf4s nested callbacks: a computed text path, with a 70-character first key` | `[[3]]` | 46988 |
| `dilf4s nested callbacks: a computed array path, with a 70-character first key` | `[[3]]` | 46978 |
| `dilf4s nested callbacks: missing, with a 70-character first key` | a value | 61822 |
| `dilf4s callback reads: a $current path searches a 64-entry element` | `[7,7]` | 85862 |
| `dilf4s callback reads: a plain path two callbacks deep searches the data once, and neither element` | `[[9,9],[9,9]]` | 55537 |
| `dilf4s callback reads: a $current path sharing a 300-unit prefix with a 64-entry element's keys` | `[7]` | 1125604 |
| `dilf4s callback reads: a missing key is looked up in the data, not the element; the empty key is the whole data, unsearched` | `[["k0001"]]` | 50137 |
| `dilf4s path search: a key only the element holds pays the data's search alone` | `[null]` | 93657 |
| `dilf4s path search: a key only the data holds pays the data's search once` | `[1]` | 94450 |
| `dilf4s path search: a missing key in a callback pays its segments and the data's searches` | `[["k.v","z.y"]]` | 13076 |
| `names: a plain path reads the data's key, which an element also has` | `[{"amount":5}]` | 21357 |
| `names: a plain path reads the data's key, which no element has` | `[0,0]` | 9107 |
| `names: a plain path reads null for a key only an element has` | `[null]` | 8396 |
| `names: a default replaces the data's null, whatever the element has` | `[7,7]` | 9623 |
| `names: $current reads the element's key, which the data also has` | `[1,null]` | 11401 |
| `names: the empty path is the whole data inside a callback` | `[{"xs":[1,2]},{"xs":[1,2]}]` | 8230 |
| `names: the empty path of null data takes its default inside a callback` | `[7,7]` | 6837 |
| `names: nested callbacks: the outer element is read through a let, $current is the inner one, and a plain path the data` | `[[111,121]]` | 37556 |
| `names: $index is the inner callback's` | `[[0],[0,1]]` | 16975 |
| `names: $accumulator is read in a callback nested in reduce's body` | `[2]` | 18897 |
| `names: missing looks its keys up in the data inside a callback` | `[["a"],["a"]]` | 12938 |
| `names: missing_some looks its keys up in the data inside a callback` | `[["a"],["a"]]` | 14268 |
| `names: a plain path headed by current in map's body is BindingShadow` | `BindingShadow` of `current` | 7663 |
| `names: a plain path headed by current in filter's body is BindingShadow` | `BindingShadow` of `current` | 8287 |
| `names: a plain path headed by current in all's body is BindingShadow` | `BindingShadow` of `current` | 7663 |
| `names: a plain path headed by current in some's body is BindingShadow` | `BindingShadow` of `current` | 7871 |
| `names: a plain path headed by current in none's body is BindingShadow` | `BindingShadow` of `current` | 7871 |
| `names: a plain path headed by current in find's body is BindingShadow` | `BindingShadow` of `current` | 7871 |
| `names: a plain path headed by current in count's body is BindingShadow` | `BindingShadow` of `current` | 8079 |
| `names: a plain path headed by current in reduce's body is BindingShadow` | `BindingShadow` of `current` | 8703 |
| `names: a plain path headed by index in a callback's body is BindingShadow` | `BindingShadow` of `index` | 6407 |
| `names: a plain path headed by accumulator in reduce's body is BindingShadow` | `BindingShadow` of `accumulator` | 9013 |
| `names: a plain path headed by accumulator in a callback nested in reduce's body is BindingShadow` | `BindingShadow` of `accumulator` | 11717 |
| `names: a plain path headed by accumulator reads the data in a callback outside reduce` | `[1]` | 8515 |
| `names: a nested callback's collection is inside the outer body: BindingShadow` | `BindingShadow` of `current` | 9531 |
| `names: a collection is outside its callback's body: a plain path headed by current reads the data` | `[1,2]` | 11113 |
| `names: reduce's initial value is outside its body: a plain path headed by accumulator reads the data` | `6` | 19908 |
| `names: some's minimum is outside its body: a plain path headed by current reads the data` | `true` | 8692 |
| `names: a key that only starts with a callback's name is no shadow` | `[3]` | 7732 |
| `names: the exact segments read the data's current inside a callback` | `[2]` | 8334 |
| `names: missing keys named as a callback's names are looked up in the data` | `[["index"]]` | 10662 |
| `names: === is an alias of ==` | `true` | 5445 |
| `names: !== is an alias of !=` | `false` | 5445 |
| `names: computed text an element holds may not name a binding: ComputedBinding` | `Domain` `ComputedPath`, `ComputedBinding` of `$limit` | 18133 |
| `names: a computed $ alone is ComputedBinding, not EmptyBindingName` | `Domain` `ComputedPath`, `ComputedBinding` of `$` | 4687 |
| `names: a computed path naming an unbound name is ComputedBinding, whatever its default` | `Domain` `ComputedPath`, `ComputedBinding` of `$nope` | 7032 |
| `names: a computed path naming a binding is ComputedBinding before its empty segment` | `Domain` `ComputedPath`, `ComputedBinding` of `$a..b` | 5547 |
| `names: a computed path with an empty segment is EmptyPathSegment` | `Domain` `ComputedPath`, `EmptyPathSegment` of `a..b` | 5332 |
| `names: a computed path headed by a callback's name reads the data` | `[2]` | 10353 |
| `names: exact segments read a data key that starts with $` | `3` | 5027 |
| `names: a missing key that starts with $ is looked up in the data` | `["$other"]` | 7565 |
| `names: a computed path's text is paid for before it is refused: one gas short is OutOfGas` | `OutOfGas`, the whole limit | 4686 |
| `names: get of an array: the first element` | `10` | 6212 |
| `names: get of an array: the last element` | `30` | 6214 |
| `names: get of an array: one past the end is null` | `null` | 6212 |
| `names: get of an array: a negative index is null, it doesn't count from the end` | `null` | 6420 |
| `names: get of an array: an index of 2^32 is null` | `null` | 8084 |
| `names: get of an array: an index of 2^64 is null` | `null` | 10164 |
| `names: get of an array: an index of 1 - 2^64 is null` | `null` | 10372 |
| `names: get of an array: an index past the number bound is null, as nothing computes with it` | `null` | 74156 |
| `names: get of an array: the widest integer, of 33219 bits, is an absent index: the default` | `"d"` | 539598 |
| `names: get of an array: the lowest integer is an absent index: null` | `null` | 538807 |
| `names: get of an empty array is null` | `null` | 5788 |
| `names: get of an array: a null element is null` | `null` | 6212 |
| `names: get of an array: a default replaces a null element` | `"d"` | 7056 |
| `names: get of an array: a default replaces an absent element` | `"d"` | 7056 |
| `names: get of an array: a default replaces a huge index's absent element` | `"d"` | 11008 |
| `names: get of an array: a default leaves a false element` | `false` | 7107 |
| `names: get of an array: a rational index is a type error` | `Type`, `Expected` `["int"]`, not `rational` | 8817 |
| `names: get of an array: a quotient that is an integer is an index` | `30` | 8648 |
| `names: get of an array: a text of digits is a type error` | `Type`, `Expected` `["int"]`, not `text` | 6532 |
| `names: get of an array: a null index is a type error, with a default too` | `Type`, `Expected` `["int"]`, not `null` | 9201 |
| `names: get of a map: an integer key is a type error` | `Type`, `Expected` `["text"]`, not `int` | 5749 |
| `names: get of text: neither a map nor an array` | `Type`, `Expected` `["map", "array"]`, not `text` | 3808 |
| `names: get of a number and a boolean: the first argument is refused` | `Type`, `Expected` `["map", "array"]`, not `int` | 3600 |
| `names: get of an array and four arguments is an arity error, its index paid for` | `Arity`, 4 arguments of 2 to 3 | 7037 |
| `names: get of an array and four arguments: one gas short of its index is OutOfGas, not Arity` | `OutOfGas`, the whole limit | 7036 |
| `names: get of an array of arrays, twice` | `3` | 8986 |
| `names: getKey of an array is get` | `20` | 6836 |
| `names: get of a bound array at an index computed in a callback` | `[11,22,33]` | 29607 |
| `names: get of $accumulator at an index computed in a callback` | `[1,2,4,7]` | 34135 |
| `names: has of an array and an integer is a type error` | `Type`, `Expected` `["map"]`, not `array` | 6116 |
| `names: get of an array pays for its index before it reads: one gas short is OutOfGas` | `OutOfGas`, the whole limit | 6184 |

## `zk_jlvm_v7.json`: the guest

The same 10 calls, with the same programs, data and gas limits as in version 6. In every statement `schedule` goes from
4 to 5. Every `gasUsed` and every outcome stays: the calls' callbacks read `$` names alone, and none
uses `===`, `!==` or `get` on an array.

The guest links the evaluator, so the names rules, `get` on arrays and schedule 5 move its ELF and its key. It was proved
again on euler's CPU for `contract multisig_wallet: 2 of 3 owners sign` (6,477,041 cycles), under:
- `programVKey` `0x00584c84dfa73dfe68b18b8cb9a9a4db0dd1d3ad79114e0366f7bac215be10ba`;
- `elfSha256` `e5fe510255c58b895caa445d164a7096409d774b9de40f8d587d4bb4b74b3cbe`.
