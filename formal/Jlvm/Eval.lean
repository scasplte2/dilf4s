import Jlvm.Ops

/-
Metered evaluation (docs/specs/jlvm.md sections 2, 4, 5 and 7; the reference is `Machine.scala`'s
`Semantics`, `PureOps.scala` and `Gas.scala`).

The evaluator is big-step and defined by well-founded recursion on the program: a callback runs its body, a
subterm, once per element of a finite list, so no fuel is needed. Its monad `Ev` carries, as part of every
computation, the proof that it keeps the meter sound (`Sound`): only `pure`, `bind`, `charge`, `chargeStep`, `fail`
and `warn` build one, and each is proved sound once. So every evaluation is sound by construction (Theorems.lean).
-/

namespace Jlvm

/-! ### Gas schedule v4 -/

def literalGas : Nat := 10
def elementGas : Nat := 11
def varAccess : Nat := 70
def perPathSegment : Nat := 69
def callbackRun : Nat := 18
def renderingGas : Nat := 2
/-- `perUnit(split)`, the rate a path parsed at run time pays per unit of its weight. -/
def splitPerUnit : Nat := 6

def maxWarnings : Nat := 64

/-- Saturating gas arithmetic (`Gas.scala`). -/
def gasAdd (a b : Nat) : Nat := min (a + b) satMax
def gasMul (g n : Nat) : Nat := min (g * n) satMax

/-- The base charges of the forms that are not families of operations. -/
def ifBase : Nat := 20
def letBase : Nat := 30
def someBase : Nat := 40
def reduceBase : Nat := 40

/-- A logic operation's base charge. -/
def LogicOp.base : LogicOp → Nat
  | .and | .or | .«default» => 15

/-- A callback's base charge. -/
def EachOp.base : EachOp → Nat
  | .map | .filter | .all | .«none» | .find => 40
  | .count => 45

/-- A cryptographic operation's base charge. -/
def cryptoBase : Crypto.CryptoOp → Nat
  | .hash (.digest .sha256) => 95
  | .hash (.digest .sha3_256) => 130
  | .hash (.digest .keccak256) => 150
  | .hash (.digest .blake2b256) => 115
  | .hash .poseidon => 1800
  | .hash .pmtVerify | .hash .merkleVerify => 1000
  | .hash .merkleConsistencyVerify | .hash .trieVerify => 500
  | .hash .triePrefixVerify | .hash .trieRangeVerify => 20000
  | .curve .ed25519Verify => 20000
  | .curve .ed25519VerifyStrict => 21000
  | .curve .secp256k1Verify => 7200
  | .curve .bip340Verify => 9000
  | .curve .ecrecover => 32500
  | .curve .blsVerify => 290000
  | .curve .blsAggregateVerify => 250000
  | .curve .groth16Verify => 480000
  | .curve .ecvrfVerify => 130000
  | .curve .bn254Add => 700
  | .curve .bn254Mul => 14500
  | .curve .bn254Pairing => 135000
  | .curve .schnorrVerify | .curve .sigmaVerify => 5000

/-- A strict operation's base charge. -/
def StrictOp.base : StrictOp → Nat
  | .not | .truthy => 25
  | .eq | .ne | .strictEq | .strictNe => 50
  | .lt | .le | .gt | .ge => 65
  | .add | .sub | .mul => 40
  | .div | .mod => 340
  | .min | .max => 30
  | .abs | .round | .floor | .ceil => 60
  | .roundHalfUp => 140
  | .pow => 20000
  | .cat => 65
  | .merge => 210
  | .count | .length => 45
  | .«in» | .flatten => 70
  | .intersect => 50
  | .unique | .set | .unset | .«exists» | .typeOf => 60
  | .slice => 120
  | .reverse => 55
  | .keys => 130
  | .substr | .trim => 75
  | .lower | .hex | .bytesToInt => 45
  | .upper | .startsWith | .endsWith => 50
  | .join => 110
  | .split => 85
  | .unhex | .hexToInt => 80
  | .intToBytes => 70
  | .values => 80
  | .entries => 160
  | .get | .has => 40
  | .crypto op => cryptoBase op

/-- A lookup's base charge, and its rate per element of each argument. -/
def LookupOp.base : LookupOp → Nat
  | .missing => 65
  | .missingSome => 80
def lookupPerElement : Nat := 20

/-- Every operation's base is at least the smallest node charge, 10. -/
theorem LogicOp.base_ge (op : LogicOp) : 10 ≤ op.base := by cases op <;> decide
theorem EachOp.base_ge (op : EachOp) : 10 ≤ op.base := by cases op <;> decide
theorem LookupOp.base_ge (op : LookupOp) : 10 ≤ op.base := by cases op <;> decide
theorem cryptoBase_ge (op : Crypto.CryptoOp) : 10 ≤ cryptoBase op := by unfold cryptoBase; split <;> decide
theorem StrictOp.base_ge (op : StrictOp) : 10 ≤ op.base := by cases op <;> first | exact cryptoBase_ge _ | decide

inductive SizeUnit where
  | elements | weight | nodes | limbs2 | rationalLimbs2 | rationalWeight | arguments

/-- `(8 + L)^2` for a rational whose two parts have `L` whole 64-bit limbs together: what its gcd costs. -/
def gcdUnits (q : Rat) : Nat :=
  let limbs := 8 + bitLength q.num / 64 + natBits q.den / 64
  limbs * limbs

/-- One argument's size in a unit (jlvm.md section 7, "Size units"). -/
def units : SizeUnit → Value → Nat
  | .elements, v => v.elements
  | .weight, v => v.weight
  | .nodes, v => v.nodes
  | .limbs2, .num q =>
    if q.den = 1 then (bitLength q.num / 64) * (bitLength q.num / 64) else gcdUnits q
  | .limbs2, _ => 0
  | .rationalLimbs2, .num q => if q.den = 1 then 0 else gcdUnits q
  | .rationalLimbs2, _ => 0
  | .rationalWeight, .num q => if q.den = 1 then 0 else (Value.num q).weight
  | .rationalWeight, _ => 0
  | .arguments, _ => 1

/-- The rates charged on a cryptographic operation's argument, by its position from 0. `pmt_verify`'s depth (4) is free, and
`merkle_verify`'s leaf (1) is walked, so 5 of the 13 per unit of weight its head and proof pay is per node there. A
message pays the hashing rate, 1 per unit of weight, where the other arguments pay a curve's: `schnorr_verify`'s and
`bls_aggregate_verify`'s (1), and `sigma_verify`'s (2). -/
def cryptoRates (op : Crypto.CryptoOp) (argument : Nat) : List (Nat × SizeUnit) :=
  match op with
  | .hash (.digest _) => [(1, .weight)]
  | .hash .poseidon => [(3900, .elements)]
  | .hash .pmtVerify => if argument = 4 then [] else [(11000, .elements)]
  | .hash .merkleVerify => [(5, if argument = 1 then .nodes else .weight), (8, .weight)]
  | .hash .merkleConsistencyVerify => [(8, .weight)]
  | .hash .trieVerify => [(15, .weight)]
  | .hash .triePrefixVerify | .hash .trieRangeVerify => [(17, .weight)]
  | .curve .ed25519Verify | .curve .ed25519VerifyStrict | .curve .secp256k1Verify | .curve .bip340Verify
  | .curve .blsVerify | .curve .groth16Verify | .curve .ecvrfVerify => [(1, .weight)]
  | .curve .ecrecover | .curve .bn254Add | .curve .bn254Mul => []
  | .curve .blsAggregateVerify => if argument = 1 then [(1, .weight)] else [(33000, .elements)]
  | .curve .bn254Pairing => [(470, .weight)]
  | .curve .schnorrVerify => [(if argument = 1 then 1 else 450, .weight)]
  | .curve .sigmaVerify => [(if argument = 2 then 1 else 450, .weight)]

/-- The rates charged on a strict operation's argument, by its position from 0, which only `cryptoRates` reads. -/
def rates (op : StrictOp) (argument : Nat) : List (Nat × SizeUnit) :=
  match op with
  | .not | .truthy => []
  | .eq | .ne | .strictEq | .strictNe => [(14, .nodes), (1, .weight)]
  | .lt | .le | .gt | .ge => [(1, .weight), (14, .rationalWeight)]
  | .add => [(4, .weight), (7, .rationalLimbs2), (40, .elements)]
  | .sub => [(3, .weight), (7, .rationalLimbs2), (60, .elements)]
  | .mul => [(10, .weight), (7, .rationalLimbs2), (40, .elements)]
  | .div => [(2, .weight), (9, .limbs2)]
  | .mod => [(2, .weight), (9, .limbs2), (8, .rationalLimbs2)]
  | .min | .max => [(1, .weight), (14, .rationalWeight), (40, .elements)]
  | .abs => [(2, .rationalLimbs2)]
  | .round | .roundHalfUp | .floor | .ceil => [(19, .weight)]
  | .pow => []
  | .cat => [(1, .weight), (4, .elements), (14, .arguments)]
  | .merge => [(8, .weight)]
  | .count => [(2, .elements)]
  | .«in» => [(22, .nodes), (1, .weight), (1, .elements)]
  | .intersect => [(462, .elements), (20, .nodes), (4, .weight)]
  | .unique => [(711, .elements), (20, .nodes), (4, .weight)]
  | .slice => [(7, .elements)]
  | .reverse => [(12, .elements)]
  | .flatten | .values => [(7, .weight)]
  | .length | .substr | .lower | .upper | .trim | .startsWith | .endsWith | .hex | .bytesToInt => [(1, .weight)]
  | .join => [(1, .weight), (14, .elements)]
  | .split => [(6, .weight)]
  | .unhex | .intToBytes => [(2, .weight)]
  | .hexToInt => [(4, .weight)]
  | .keys => [(5, .weight)]
  | .entries => [(11, .weight)]
  | .get | .has | .set | .unset | .typeOf => []
  | .«exists» => [(1, .elements)]
  | .crypto op => cryptoRates op argument

/-- A callback's per-element charge on its collection. -/
def perElement : EachOp → Nat
  | .map => 18
  | .filter => 15
  | .all | .«none» | .find => 8
  | .count => 2

/-- `some`'s and `reduce`'s per-element charges. -/
def somePerElement : Nat := 8
def reducePerElement : Nat := 8

/-- `⌈log2(n + 1)⌉ + 1`: a map search's levels. -/
def levels (n : Nat) : Nat := natBits n + 1

/-- `merge`'s charge for merging maps: 0 unless every argument is a map. -/
def merging (vs : List Value) : Nat :=
  let maps := vs.filterMap (fun | .map es => some es | _ => none)
  if vs.isEmpty ∨ maps.length ≠ vs.length then 0 else
    let total := (maps.map List.length).sum
    let later := maps.drop 1
    let entries := (later.map List.length).sum
    let weight := (later.map (fun es => (Value.map es).weight)).foldl gasAdd 0
    gasMul (gasAdd (gasMul 12 entries) (gasMul 2 (weight / 128))) (levels total)

/-- Searching a map of `entries` for `key`: `perLevel` a level, and `perBlock` more for each 128 UTF-16 units of the key. -/
def searchGas (perLevel perBlock : Nat) (key : String) (entries : Nat) : Nat :=
  gasMul (gasAdd perLevel (gasMul perBlock (utf16Length key / 128))) (levels entries)

/-- `get`'s search rates, which `has` and every path pay too, and `set`'s and `unset`'s. -/
def getPerLevel : Nat := 17
def getPerBlock : Nat := 1
def setPerLevel : Nat := 18
def setPerBlock : Nat := 2

/-- A map operation's search of its first argument for its second: 0 unless they are a map and text. -/
def searching (perLevel perBlock : Nat) : List Value → Nat
  | .map es :: .text k :: _ => searchGas perLevel perBlock k es.length
  | _ => 0

/-- `total` and the size charge of the argument at a position. -/
def withSize (op : StrictOp) (argument total : Nat) (v : Value) : Nat :=
  (rates op argument).foldl (fun t (r, u) => gasAdd t (gasMul r (units u v))) total

/-- `each`, the arguments' size charges summed, and the charge for the maps the operation searches: `merge`'s for merging
them, or the search of a map operation. -/
def withMaps (op : StrictOp) (vs : List Value) (each : Nat) : Nat :=
  match op with
  | .merge => gasAdd each (merging vs)
  | .get | .has => gasAdd each (searching getPerLevel getPerBlock vs)
  | .set | .unset => gasAdd each (searching setPerLevel setPerBlock vs)
  | .not | .truthy | .eq | .ne | .strictEq | .strictNe | .lt | .le | .gt | .ge | .add | .sub | .mul | .div | .mod | .min
  | .max | .abs | .round | .roundHalfUp | .floor | .ceil | .pow | .cat | .count | .«in» | .intersect | .unique
  | .slice | .reverse | .flatten | .length | .keys | .values | .entries | .«exists» | .typeOf | .substr
  | .lower | .upper | .join | .split | .trim | .startsWith | .endsWith | .hex | .unhex | .hexToInt | .bytesToInt
  | .intToBytes | .crypto _ => each

/-- The size charge of `op` on its evaluated arguments. -/
def sized (op : StrictOp) (vs : List Value) : Nat := withMaps op vs (go vs 0 0)
where
  go : List Value → Nat → Nat → Nat
    | [], _, total => total
    | v :: rest, argument, total => go rest (argument + 1) (withSize op argument total v)

/-- `sized`, stopping at the first sum above `left`, the gas left: the sum so far, already more than can be paid, is then
the charge (`GasSchedule.sizedWithin`). -/
def sizedWithin (op : StrictOp) (vs : List Value) (left : Nat) : Nat :=
  go vs 0 0
where
  go : List Value → Nat → Nat → Nat
    | [], _, total => withMaps op vs total
    | v :: rest, argument, total =>
      let sum := withSize op argument total v
      if sum ≤ left then go rest (argument + 1) sum else sum

/-- The bits of a number's decimal expansion, bounded from its size (`Values.renderedBits`). -/
def renderedBits : Value → Nat
  | .num q => if q.den = 1 then bitLength q.num else bitLength q.num + (7 * natBits q.den + 2) / 3
  | _ => 0

/-- `rendering` per unit of `(6 + ⌊b/64⌋)^2`, for each number rendered. -/
def renderCharge (numbers : List Value) : Nat :=
  numbers.foldl (fun g v => gasAdd g (gasMul renderingGas ((6 + renderedBits v / 64) * (6 + renderedBits v / 64)))) 0

/-! ### The meter and the evaluation monad -/

/-- Gas used, the limit, the distinct warnings (as previews), and a ghost count of evaluation steps. -/
structure Meter where
  used : Nat
  limit : Nat
  warnings : List (String × Nat)
  steps : Nat

/-- How an evaluation fails: an error of the program, or running out of gas, which only `charge` raises. -/
inductive Fault where
  | err (e : Err)
  | outOfGas (required available : Nat)

inductive Res (α : Type) where
  | ok (a : α) (m : Meter)
  | fail (f : Fault) (m : Meter)

def Res.meter {α : Type} : Res α → Meter
  | .ok _ m => m
  | .fail _ m => m

/-- The meter's invariant: within the limit, and at least 10 gas per step. -/
def Inv (m : Meter) : Prop := m.used ≤ m.limit ∧ 10 * m.steps ≤ m.used

/-- A sound step of evaluation, for a limit under the saturation point: it keeps the invariant and the limit, never
lowers the gas used, and runs out of gas only with the whole limit used. -/
def Sound {α : Type} (f : Meter → Res α) : Prop :=
  ∀ m, Inv m → m.limit < satMax →
    Inv (f m).meter ∧ (f m).meter.limit = m.limit ∧ m.used ≤ (f m).meter.used ∧
    (∀ r a m', f m = .fail (.outOfGas r a) m' → m'.used = m'.limit)

structure Ev (α : Type) where
  run : Meter → Res α
  sound : Sound run

def Ev.pure {α : Type} (a : α) : Ev α :=
  ⟨fun m => .ok a m, by
    intro m hm _
    refine ⟨hm, rfl, Nat.le_refl _, ?_⟩
    intro r a m' h; cases h⟩

def Ev.bind {α β : Type} (x : Ev α) (f : α → Ev β) : Ev β :=
  ⟨fun m => match x.run m with
    | .ok a m' => (f a).run m'
    | .fail e m' => .fail e m', by
    intro m hm hl
    have hx := x.sound m hm hl
    cases h : x.run m with
    | ok a m1 =>
      simp only [h, Res.meter] at hx ⊢
      obtain ⟨hi, hlim, hle, _⟩ := hx
      have hf := (f a).sound m1 hi (hlim ▸ hl)
      obtain ⟨hi', hlim', hle', hoog'⟩ := hf
      exact ⟨hi', hlim'.trans hlim, Nat.le_trans hle hle', hoog'⟩
    | fail e m1 =>
      simp only [h, Res.meter] at hx ⊢
      obtain ⟨hi, hlim, hle, hoog⟩ := hx
      refine ⟨hi, hlim, hle, ?_⟩
      intro r a m' he
      cases he
      exact hoog r a m1 rfl⟩

instance : Monad Ev where
  pure := Ev.pure
  bind := Ev.bind

/-- Refuses with a program error (never `OutOfGas`). -/
def fail {α : Type} (e : Err) : Ev α :=
  ⟨fun m => .fail (.err e) m, by
    intro m hm _
    refine ⟨hm, rfl, Nat.le_refl _, ?_⟩
    intro r a m' h; cases h⟩

/-- The gas left under the limit, read without a charge. -/
def gasLeft : Ev Nat :=
  ⟨fun m => .ok (m.limit - m.used) m, by
    intro m hm _
    refine ⟨hm, rfl, Nat.le_refl _, ?_⟩
    intro r a m' h; cases h⟩

/-- Pays `g` before the work it pays for (jlvm.md section 7): past the limit, stops with the whole limit used. -/
def charge (g : Nat) : Ev Unit :=
  ⟨fun m =>
    if gasAdd m.used g ≤ m.limit then .ok () { m with used := gasAdd m.used g }
    else .fail (.outOfGas (gasAdd m.used g) m.limit) { m with used := m.limit }, by
    intro m hm hl
    obtain ⟨hu, hs⟩ := hm
    have hle : m.used ≤ gasAdd m.used g := by unfold gasAdd satMax at *; omega
    dsimp only
    split
    · rename_i ht
      exact ⟨⟨ht, Nat.le_trans hs hle⟩, rfl, hle, fun r a m' h => by cases h⟩
    · exact ⟨⟨Nat.le_refl _, Nat.le_trans hs hu⟩, rfl, hu, fun r a m' h => by cases h; rfl⟩⟩

/-- `charge`, counting one evaluation step: a node's own charge, at least 10. -/
def chargeStep (g : Nat) (hg : 10 ≤ g) : Ev Unit :=
  ⟨fun m =>
    if gasAdd m.used g ≤ m.limit then .ok () { m with used := gasAdd m.used g, steps := m.steps + 1 }
    else .fail (.outOfGas (gasAdd m.used g) m.limit) { m with used := m.limit }, by
    intro m hm hl
    obtain ⟨hu, hs⟩ := hm
    dsimp only
    split
    · rename_i ht
      have hnosat : gasAdd m.used g = m.used + g := by unfold gasAdd at *; omega
      have hstep : 10 * (m.steps + 1) ≤ gasAdd m.used g := by rw [hnosat]; omega
      exact ⟨⟨ht, hstep⟩, rfl, (by rw [hnosat]; omega : m.used ≤ gasAdd m.used g), fun r a m' h => by cases h⟩
    · exact ⟨⟨Nat.le_refl _, Nat.le_trans hs hu⟩, rfl, hu, fun r a m' h => by cases h; rfl⟩⟩

/-- A warning's preview of caller text (conformance.md section 8). -/
def preview (s : String) : String × Nat := let p := Preview.of s; (p.head, p.length)

/-- Records a distinct warning, at most 64; costs nothing. -/
def warn (w : String × Nat) : Ev Unit :=
  ⟨fun m => .ok () (if m.warnings.length ≥ maxWarnings ∨ m.warnings.contains w then m
    else { m with warnings := m.warnings ++ [w] }), by
    intro m hm _
    dsimp only
    split
    · exact ⟨hm, rfl, Nat.le_refl _, fun r a m' h => by cases h⟩
    · exact ⟨hm, rfl, Nat.le_refl _, fun r a m' h => by cases h⟩⟩

def liftE {α : Type} : Except Err α → Ev α
  | .ok a => Ev.pure a
  | .error e => fail e

/-! ### Paths -/

/-- An index segment: `0` or a decimal of at most 9 digits without a leading zero (`Values.index`). -/
def indexOf (seg : String) : Option Nat :=
  let cs := seg.toList
  if cs = ['0'] then some 0
  else match cs with
    | c :: _ => if c ≠ '0' ∧ cs.length ≤ 9 ∧ cs.all Json.isDigit then some (Json.digitValue cs) else none
    | [] => none

/-- What a segment names in a value: in a map its key, in an array the element at its index. -/
def valueStep (v : Value) (seg : String) : Option Value :=
  match v with
  | .map es => Value.lookup es seg
  | .arr xs => (indexOf seg).bind (fun i => xs[i]?)
  | _ => none

/-! ### Scope -/

/-- What an enclosing callback gives plain paths: its element, or in `reduce` the element as `current` beside the
`accumulator` (jlvm.md section 4.1). -/
inductive Frame where
  | element (v : Value)
  | accumulating (current accumulator : Value)

/-- What the empty path reads in a frame. -/
def Frame.current : Frame → Value
  | .element v => v
  | .accumulating c _ => c

/-- The value a frame binds a path's first segment to, if it binds it. `reduce`'s two names are bound even to null. -/
def Frame.lookup (key : String) : Frame → Option Value
  | .element (.map es) => Value.lookup es key
  | .element _ => none
  | .accumulating c a => if key = "current" then some c else if key = "accumulator" then some a else none

/-- What a node sees: the data, the `$` bindings (innermost first), and the enclosing callbacks' frames. -/
structure Scope where
  data : Value
  bindings : List (String × Value)
  frames : List Frame

/-- Inside a callback's body, on its element at an index. -/
def Scope.onElement (sc : Scope) (v : Value) (index : Nat) : Scope :=
  { sc with bindings := ("current", v) :: ("index", .num (index : Int)) :: sc.bindings,
            frames := .element v :: sc.frames }

/-- Inside `reduce`'s body, on its element at an index and the accumulator so far. -/
def Scope.onReduction (sc : Scope) (v : Value) (index : Nat) (acc : Value) : Scope :=
  { sc with bindings := ("current", v) :: ("index", .num (index : Int)) :: ("accumulator", acc) :: sc.bindings,
            frames := .accumulating v acc :: sc.frames }

/-- A segment's count: one, and one more per 32 UTF-16 units. -/
def segmentCount (s : String) : Nat := 1 + utf16Length s / 32

def readCost (segments : Nat) : Nat := gasAdd varAccess (gasMul perPathSegment segments)

/-- The levels a lookup in a frame searches: a map element's, as `get` pays; any other frame's is constant work. -/
def frameLevels : Frame → Nat
  | .element (.map es) => levels es.length
  | .element _ | .accumulating _ _ => 0

/-- Each enclosing frame compares the first segment, of count `first`, and when the path `searches`, each map element is
searched for it as `get` searches. The empty path has no first key and searches no frame. -/
def frameCost (sc : Scope) (first : Nat) (searches : Bool) : Nat :=
  gasAdd (gasMul (gasMul perPathSegment sc.frames.length) first)
    (if !searches then 0
     else gasMul (gasAdd getPerLevel (gasMul getPerBlock first)) (sc.frames.foldl (fun n f => gasAdd n (frameLevels f)) 0))

theorem readCost_ge (n x : Nat) : 10 ≤ gasAdd (readCost n) x := by
  unfold readCost gasAdd varAccess satMax; omega

/-- What looking a segment up in a value costs besides the segment's own charge: a map's search, as `get` pays for
one, and nothing for anything else (`GasSchedule.stepped`). -/
def searchCharge (v : Value) (seg : String) : Nat :=
  match v with
  | .map es => searchGas getPerLevel getPerBlock seg es.length
  | _ => 0

/-- The value at a path, each map paid for before it is searched; anything absent is null (`Values.walk`). -/
def walk (v : Value) : List String → Ev Value
  | [] => Ev.pure v
  | seg :: rest => do
    charge (searchCharge v seg)
    match valueStep v seg with
    | some x => walk x rest
    | none => Ev.pure .null

/-- A plain data path: the innermost frame binding its first key, else the data; ambiguous when it is not the only
place that binds it (`Scope.resolve`). The data's search for the first key is paid for wherever the key is found, since
a frame binding it is checked against the data. -/
def resolve (sc : Scope) : List String → Ev (Value × Bool)
  | [] => Ev.pure ((sc.frames.head?.map Frame.current).getD sc.data, false)
  | key :: rest => do
    charge (searchCharge sc.data key)
    let found := (valueStep sc.data key).getD .null
    let hits := sc.frames.filterMap (Frame.lookup key)
    match hits with
    | inner :: outer => do
      let v ← walk inner rest
      Ev.pure (v, !outer.isEmpty || found != .null)
    | [] => do
      let v ← walk found rest
      Ev.pure (v, false)

/-- Reads a path whose access, segments and frames are paid for, paying for each map it searches as it goes. -/
def lookupRef (ref : VarRef) (dflt : Option Value) (sc : Scope) : Ev Value :=
  let orDefault (v : Value) : Value := if v = .null then dflt.getD .null else v
  match ref with
  | .data p => do
    let (v, ambiguous) ← resolve sc p
    if ambiguous then do warn (preview ref.render); Ev.pure (orDefault v) else Ev.pure (orDefault v)
  | .bound n p =>
    match Value.lookup sc.bindings n with
    | some v => do
      let w ← walk v p
      Ev.pure (orDefault w)
    | none => match dflt with
      | some d => Ev.pure d
      | none => fail (.malformed (.unboundBinding (.of n)))

def pathCount (p : List String) : Nat := p.foldl (fun n s => n + segmentCount s) 0

/-- `var`'s charge: the access and each segment (a binding name counts as one), and for a plain path each frame it may
search. -/
def readCharge (ref : VarRef) (sc : Scope) : Nat :=
  match ref with
  | .data (first :: rest) => gasAdd (readCost (pathCount (first :: rest))) (frameCost sc (segmentCount first) true)
  | .data [] => gasAdd (readCost 0) 0
  | .bound n p => gasAdd (readCost (segmentCount n + pathCount p)) 0

theorem readCharge_ge (ref : VarRef) (sc : Scope) : 10 ≤ readCharge ref sc := by
  unfold readCharge; split <;> exact readCost_ge _ _

/-- `var`: its charge, then the read. -/
def read (ref : VarRef) (dflt : Option Value) (sc : Scope) : Ev Value := do
  chargeStep (readCharge ref sc) (readCharge_ge ref sc)
  lookupRef ref dflt sc

/-- A computed path's segment: text is a key, an integer within 64 bits an index (or its decimal key). -/
def segment : Value → Except Err String
  | .text t => .ok t
  | .num q =>
    if q.den = 1 then
      if -(2 ^ 63 : Int) ≤ q.num ∧ q.num < 2 ^ 63 then .ok (toString q.num)
      else .error (.domain .var .pathSegmentWidth)
    else .error (.type .var (.expected [.text, .int] .rational .segment))
  | v => .error (.type .var (.expected [.text, .int] (.of v) .segment))

def segCountOf : Value → Nat
  | .text t => segmentCount t
  | _ => 1

/-- `total` and the `cost` of each of `ss`, summed only until the sum exceeds `left`, the gas left
(`GasSchedule.within`): the sum so far, already more than can be paid, is then the charge. -/
def within (left : Nat) (cost : Value → Nat) : List Value → Nat → Nat
  | [], total => total
  | s :: ss, total =>
    let sum := gasAdd total (cost s)
    if sum ≤ left then within left cost ss sum else sum

theorem within_ge (left : Nat) (cost : Value → Nat) (ss : List Value) (total : Nat) (h : 10 ≤ total) :
    10 ≤ within left cost ss total := by
  induction ss generalizing total with
  | nil => exact h
  | cons s ss ih =>
    have hs : 10 ≤ gasAdd total (cost s) := by unfold gasAdd satMax; omega
    unfold within
    dsimp only
    split
    · exact ih _ hs
    · exact hs

/-! ### Lookups -/

/-- What a key of a lookup pays before any is checked or parsed: its parsing, and the frames it may search, its whole text
standing for its first segment. The key `""` is the empty path, which searches none. A key that is not text, refused
once the charge is paid, counts as one segment. -/
def keyCharge (sc : Scope) (key : Value) : Nat :=
  gasAdd (gasMul splitPerUnit key.weight) (frameCost sc (segCountOf key) (key != .text ""))

/-- The keys whose data path is absent, in order: each pays for its segments, then for each map it is looked up in, before
the next is read. A key is split on `.` as it stands: one no `var` could write (`a..b`, `$x`) names those keys of the
data. -/
def absent (sc : Scope) : List String → Ev (List String)
  | [] => Ev.pure []
  | key :: rest => do
    let path := if key.isEmpty then [] else key.splitOn "."
    charge (gasMul perPathSegment (pathCount path))
    let (v, _) ← resolve sc path
    let gone ← absent sc rest
    Ev.pure (if v.isNull then key :: gone else gone)

/-- A lookup on its evaluated arguments: one charge for their sizes and the keys, then the arguments checked, then the
keys read. -/
def lookUp (op : LookupOp) (vs : List Value) (sc : Scope) : Ev Value := do
  let sizes := vs.foldl (fun t v => gasAdd t (gasMul lookupPerElement v.elements)) 0
  let left ← gasLeft
  charge (within left (keyCharge sc) (op.paths vs) sizes)
  let asked ← liftE (op.requested vs)
  let gone ← absent sc asked.keys
  liftE (asked.result op gone)

/-! ### Strict operations, metered -/

/-- `+` or `*` (`op`, whose step is `step`), left to right: every intermediate within the number bound, and each step
after the first paying the size charge of its accumulator. -/
def accumulate (op : StrictOp) (step : Rat → Rat → Rat) : List Rat → Nat → Rat → Ev Value
  | [], _, acc => liftE (numResult op.op acc)
  | x :: xs, i, acc => do
    if i ≠ 0 then
      let a ← liftE (numResult op.op acc)
      charge (sized op [a])
    let r := step acc x
    let _ ← liftE (numResult op.op r)
    accumulate op step xs (i + 1) r

/-- `+` or `*` over its arguments: `unit` for none. -/
def fold (op : StrictOp) (step : Rat → Rat → Rat) (unit : Rat) (vs : List Value) : Ev Value := do
  let qs ← liftE (vs.mapM (numeric op.op))
  match qs with
  | first :: rest => accumulate op step rest 0 first
  | [] => Ev.pure (.num unit)

/-- `min` or `max` (`keeps` tells whether the accumulator stays), left to right, keeping the first of equal operands. Each
comparison after the first pays the operation's own rate on the accumulator again: 1 per unit of its weight (jlvm.md
section 7, "Comparisons"). -/
def extremum (keeps : Rat → Rat → Bool) : List (Rat × Value) → Nat → Rat × Value → Ev Value
  | [], _, acc => Ev.pure acc.2
  | x :: xs, i, acc => do
    if i ≠ 0 then charge acc.2.weight
    extremum keeps xs (i + 1) (if keeps acc.1 x.1 then acc else x)

/-- `min` or `max` of at least one operand, each read as a number before any comparison; the operand chosen is returned
as it is. -/
def choose (op : StrictOp) (keeps : Rat → Rat → Bool) (vs : List Value) : Ev Value := do
  let qs ← liftE (vs.mapM (fun v => do pure (← numeric op.op v, v)))
  match qs with
  | first :: rest => extremum keeps rest 0 first
  | [] => fail (.arity (.op op.op) (.atLeast 1) 0)

/-- An operation after its size charge. -/
def operate (op : StrictOp) (vs : List Value) : Ev Value :=
  match op with
  | .add => fold op (· + ·) 0 vs
  | .mul => fold op (· * ·) 1 vs
  | .min => choose op (· ≤ ·) vs
  | .max => choose op (· ≥ ·) vs
  | .cat => do
    charge (renderCharge (catRendered vs))
    liftE (cat vs)
  | .not => liftE (unary op.op vs (fun v => .ok (.bool !v.truthy)))
  | .truthy => liftE (unary op.op vs (fun v => .ok (.bool v.truthy)))
  | .eq | .strictEq => liftE (binary op.op vs (fun a b => .ok (.bool (a == b))))
  | .ne | .strictNe => liftE (binary op.op vs (fun a b => .ok (.bool (a != b))))
  | .lt => liftE (ordering op.op vs (· == .lt) true)
  | .le => liftE (ordering op.op vs (· != .gt) true)
  | .gt => liftE (ordering op.op vs (· == .gt) false)
  | .ge => liftE (ordering op.op vs (· != .lt) false)
  | .sub => liftE (subtract vs)
  | .div => liftE (numBinary op.op vs divide)
  | .mod => liftE (numBinary op.op vs remainder)
  | .pow => liftE (numBinary op.op vs power)
  | .abs => liftE (numUnary op.op vs (fun q => if q < 0 then -q else q))
  | .round => liftE (numUnary op.op vs (roundHalfEven ·))
  | .roundHalfUp => liftE (numUnary op.op vs (roundHalfUp ·))
  | .floor => liftE (numUnary op.op vs (floorOf ·))
  | .ceil => liftE (numUnary op.op vs (ceilOf ·))
  | .merge => liftE (merge vs)
  | .count => liftE (unary op.op vs countOf)
  | .«in» => liftE (binary op.op vs member)
  | .intersect => liftE (binary op.op vs intersect)
  | .unique => liftE (unary op.op vs unique)
  | .slice => liftE (slice vs)
  | .reverse => liftE (unary op.op vs (fun v => do result op.op (.arr (← arrayOf op.op v).reverse)))
  | .flatten => liftE (unary op.op vs (fun v => do result op.op (.arr ((← arrayOf op.op v).flatMap spreadOne))))
  | .length => liftE (unary op.op vs lengthOf)
  | .keys => liftE (unary op.op vs keysOf)
  | .values => liftE (unary op.op vs valuesOf)
  | .entries => liftE (unary op.op vs pairsOf)
  | .get => liftE (get vs)
  | .has => liftE (binary op.op vs has)
  | .set => liftE (set vs)
  | .unset => liftE (binary op.op vs (fun m k => update op.op m k .null))
  | .«exists» => Ev.pure (.bool (vs.all (!·.isNull)))
  | .typeOf => liftE (unary op.op vs (fun v => .ok (.text v.kind)))
  | .substr => liftE (substr vs)
  | .lower => liftE (unary op.op vs (mapText op.op (·.map lowerAscii)))
  | .upper => liftE (unary op.op vs (mapText op.op (·.map upperAscii)))
  | .trim => liftE (unary op.op vs (mapText op.op trimmed))
  | .startsWith => liftE (binary op.op vs (affix op.op List.isPrefixOf))
  | .endsWith => liftE (binary op.op vs (affix op.op List.isSuffixOf))
  | .join => do
    charge (renderCharge (joinRendered vs))
    let j ← liftE (joining vs)
    charge j.separatorBytes
    liftE (result op.op (.text j.text))
  | .split => liftE (binary op.op vs split)
  | .hex => liftE (unary op.op vs hex)
  | .unhex => liftE (unary op.op vs (fun v => do result op.op (.bytes (← hexOrBytes op.op v))))
  | .hexToInt => liftE (unary op.op vs (fun v => do unsigned op.op (← hexOrBytes op.op v)))
  | .bytesToInt => liftE (unary op.op vs (fun v => do unsigned op.op (← rawBytes op.op v)))
  | .intToBytes => liftE (intToBytes vs)
  | .crypto op => liftE ((op.run (vs.map .of)).mapError .crypto)

/-! ### Evaluation -/

theorem le_gasAdd (a b : Nat) (h : 10 ≤ a) : 10 ≤ gasAdd a b := by unfold gasAdd satMax; omega

/-- `let`'s charge: the base, and for each binding an element per segment count of its name. -/
def letCharge (bindings : List (String × Node)) : Nat :=
  gasAdd letBase (gasMul elementGas ((bindings.map (fun b => segmentCount b.1)).sum))

/-- A callback's collection, its elements paid for before any body runs: an array, or null, which is empty. -/
def collected (op : Op) (rate : Nat) : Value → Ev (List Value)
  | .arr vs => do
    charge (gasMul rate vs.length)
    Ev.pure vs
  | .null => Ev.pure []
  | v => liftE (wrongKind op [.array] v)

mutual
/-- Evaluates a node: every node charges first (a computed path once its path is evaluated), then its parts left to
right, depth first. -/
def eval (n : Node) (sc : Scope) : Ev Value :=
  match n with
  | .const v => do
    chargeStep literalGas (by decide)
    Ev.pure v
  | .read ref d => read ref d sc
  | .readAt p d => do
    let pv ← eval p sc
    match pv with
    | .text t => do
      charge (gasMul splitPerUnit (Value.text t).weight)
      match VarRef.parse t with
      | .ok r => read r d sc
      | .error e => fail (.domain .var (.computedPath e))
    | .arr ss => do
      let first := (ss.head?.map segCountOf).getD 0
      let left ← gasLeft
      chargeStep (within left (fun s => gasMul perPathSegment (segCountOf s)) ss (gasAdd (readCost 0) (frameCost sc first !ss.isEmpty)))
        (within_ge _ _ _ _ (readCost_ge _ _))
      let p ← liftE (ss.mapM segment)
      lookupRef (.data p) d sc
    | v => fail (.type .var (.expected [.text, .array] (.of v) .path))
  | .arrayOf items => do
    chargeStep (gasAdd literalGas (gasMul elementGas items.length)) (le_gasAdd _ _ (by decide))
    let vs ← evalAll items sc
    liftE (bounded .arrayLiteral (.arr vs))
  | .objectOf fields => do
    chargeStep (gasAdd literalGas (gasMul elementGas fields.length)) (le_gasAdd _ _ (by decide))
    let vs ← evalFields fields sc
    liftE (bounded .objectLiteral (Value.mapOf vs))
  | .strict op args => do
    chargeStep op.base op.base_ge
    let vs ← evalAll args sc
    charge (sized op vs)
    operate op vs
  | .lookup op args => do
    chargeStep op.base op.base_ge
    lookUp op (← evalAll args sc) sc
  | .spread op a => do
    chargeStep op.base op.base_ge
    let v ← eval a sc
    match v with
    | .arr vs => do
      charge (gasMul elementGas vs.length)
      let left ← gasLeft
      charge (sizedWithin op vs left)
      operate op vs
    | v => liftE (wrongKind op.op [.array] v .spread)
  | .cond branches otherwise => do
    chargeStep ifBase (by decide)
    cond branches otherwise sc
  | .logic op args => do
    chargeStep op.base op.base_ge
    logic op args sc
  | .each op over body => do
    chargeStep op.base op.base_ge
    let vs ← collected op.op (perElement op) (← eval over sc)
    iterate op body sc vs 0 (!vs.isEmpty) 1 []
  | .bind bindings body => do
    chargeStep (letCharge bindings) (le_gasAdd _ _ (by decide))
    bind bindings body sc
  | .quorum over body least => do
    chargeStep someBase (by decide)
    let vs ← collected .«some» somePerElement (← eval over sc)
    match least with
    | none => quorum body sc vs 0 1 0
    | some m => do
      let n ← liftE (integral .«some» (← eval m sc))
      quorum body sc vs 0 n.toNat 0
  | .fold over body init => do
    chargeStep reduceBase (by decide)
    let vs ← collected .reduce reducePerElement (← eval over sc)
    match init with
    | some i => do
      let acc ← eval i sc
      reduce body sc vs 0 acc
    | none =>
      match vs with
      | [] => Ev.pure .null
      | first :: rest => reduce body sc rest 1 first
termination_by (sizeOf n, 0)
/-- Arguments left to right. -/
def evalAll (ns : List Node) (sc : Scope) : Ev (List Value) :=
  match ns with
  | [] => Ev.pure []
  | x :: xs => do
    let v ← eval x sc
    let vs ← evalAll xs sc
    Ev.pure (v :: vs)
termination_by (sizeOf ns, 0)
def evalFields (fs : List (String × Node)) (sc : Scope) : Ev (List (String × Value)) :=
  match fs with
  | [] => Ev.pure []
  | (k, x) :: rest => do
    let v ← eval x sc
    let vs ← evalFields rest sc
    Ev.pure ((k, v) :: vs)
termination_by (sizeOf fs, 0)
/-- `if`: each condition tested pays one element; only the branch taken is evaluated. -/
def cond (bs : List (Node × Node)) (otherwise : Node) (sc : Scope) : Ev Value :=
  match bs with
  | (c, t) :: rest => do
    charge elementGas
    let v ← eval c sc
    if v.truthy then eval t sc else cond rest otherwise sc
  | [] => eval otherwise sc
termination_by (sizeOf bs + sizeOf otherwise, 0)
/-- `and` stops at the first falsy value, `or` and `default` at the first truthy one. -/
def logic (op : LogicOp) (args : List Node) (sc : Scope) : Ev Value :=
  match args with
  | [] => Ev.pure (match op with
    | .and => .bool true
    | .or => .bool false
    | .«default» => .null)
  | x :: rest => do
    let v ← eval x sc
    -- `and` and `or` give their last value; `default` gives null when no value is truthy
    let (decisive, last) := match op with
      | .and => (!v.truthy, rest.isEmpty)
      | .or => (v.truthy, rest.isEmpty)
      | .«default» => (v.truthy, false)
    if decisive || last then Ev.pure v else logic op rest sc
termination_by (sizeOf args, 0)
/-- `let`: each binding sees those before it, and the body sees all. -/
def bind (bs : List (String × Node)) (body : Node) (sc : Scope) : Ev Value :=
  match bs with
  | (name, x) :: rest => do
    let v ← eval x sc
    bind rest body { sc with bindings := (name, v) :: sc.bindings }
  | [] => eval body sc
termination_by (sizeOf bs + sizeOf body, 0)
/-- A callback's body, once per element, with `$current`, `$index` and the element's frame. `kept` holds what the result
is made of, last first: `map`'s values, or the elements `filter` and `count` keep; `weight` is that of the array of
`map`'s values so far. -/
def iterate (op : EachOp) (body : Node) (sc : Scope) (vs : List Value) (i : Nat) (nonEmpty : Bool) (weight : Nat)
    (kept : List Value) : Ev Value :=
  match vs with
  | [] =>
    match op with
    | .map | .filter => liftE (result op.op (.arr kept.reverse))
    | .all => Ev.pure (.bool nonEmpty)
    | .«none» => Ev.pure (.bool true)
    | .find => Ev.pure .null
    | .count => Ev.pure (.num (kept.length : Int))
  | x :: rest => do
    charge callbackRun
    let r ← eval body (sc.onElement x i)
    match op with
    | .map =>
      -- refused at the first value that takes the result past the bound
      let grown := weight + r.weight
      if maxWeight < grown then fail (tooHeavy (.operation op.op))
      else iterate op body sc rest (i + 1) nonEmpty grown (r :: kept)
    | .filter | .count => iterate op body sc rest (i + 1) nonEmpty weight (if r.truthy then x :: kept else kept)
    | .all => if r.truthy then iterate op body sc rest (i + 1) nonEmpty weight kept else Ev.pure (.bool false)
    | .«none» => if r.truthy then Ev.pure (.bool false) else iterate op body sc rest (i + 1) nonEmpty weight kept
    | .find => if r.truthy then Ev.pure x else iterate op body sc rest (i + 1) nonEmpty weight kept
termination_by (sizeOf body, vs.length + 1)
/-- `some`: whether at least `least` elements satisfy the body, `held` so far, stopping as soon as they do. -/
def quorum (body : Node) (sc : Scope) (vs : List Value) (i least held : Nat) : Ev Value :=
  if least ≤ held then Ev.pure (.bool true) else
    match vs with
    | [] => Ev.pure (.bool false)
    | x :: rest => do
      charge callbackRun
      let r ← eval body (sc.onElement x i)
      quorum body sc rest (i + 1) least (if r.truthy then held + 1 else held)
termination_by (sizeOf body, vs.length + 1)
/-- `reduce`: the body's value is the next accumulator. -/
def reduce (body : Node) (sc : Scope) (vs : List Value) (i : Nat) (acc : Value) : Ev Value :=
  match vs with
  | [] => Ev.pure acc
  | x :: rest => do
    charge callbackRun
    let next ← eval body (sc.onReduction x i acc)
    reduce body sc rest (i + 1) next
termination_by (sizeOf body, vs.length + 1)
end

/-- The result of an evaluation: the gas used (whether it succeeded or failed), the outcome and the warnings. -/
structure Outcome where
  gasUsed : Nat
  result : Except Fault Value
  warnings : List (String × Nat)
  steps : Nat

def initial (limit : Nat) : Meter := ⟨0, limit, [], 0⟩

/-- The largest gas limit, `2^53 - 1` (`jlvm-max-gas-limit`): every language holds it exactly. -/
def maxGasLimit : Nat := 2 ^ 53 - 1

/-- A gas limit past the largest, by its bits. -/
def gasRange (limit : Nat) : Err := .limit (.gasRange (natBits limit) maxGasLimit)

/-- Evaluates a compiled program against the data and the host bindings, with a gas limit. A limit over
`maxGasLimit` is `Limit`, with no gas used (jlvm.md section 7). -/
def evaluate (root : Node) (data : Value) (env : List (String × Value)) (limit : Nat) : Outcome :=
  if limit ≤ maxGasLimit then
    match (eval root ⟨data, env, []⟩).run (initial limit) with
    | .ok v m => ⟨m.used, .ok v, m.warnings, m.steps⟩
    | .fail f m => ⟨m.used, .error f, m.warnings, m.steps⟩
  else ⟨0, .error (.err (gasRange limit)), [], 0⟩

/-! ### Inputs and results (jlvm.md section 7) -/

/-- Schedule v4's rates for what an evaluation reads and returns: a literal's exponents are charged in text, and a
rational's limbs in canonical CBOR. The result pays
`resultNode` per node from its count, then `resultByte` per byte: two charges, which have the reference's outcome and
gas, since `OutOfGas` uses the whole limit whichever of them crosses it. -/
def programByte : Nat := 208
def dataByte : Nat := 53
def literalExponent : Nat := 6
def inputRationalLimbs2 : Nat := 5
def resultNode : Nat := 25
def resultByte : Nat := 2

/-- The byte part of the result charge, for an encoding of `len` bytes and `left` gas after the node charge. With `p` the
bytes `left` pays for, an encoding no longer than `p` and than `Cbor.maxEncodedBytes` pays `resultByte` a byte; a longer one is
charged for `p + 1` bytes, the first unpaid, which passes `left` (jlvm.md section 7, "The result"). The model measures the
whole encoding, where the SDKs measure at most `min p maxEncodedBytes + 1` bytes: the outcome and gas are the same. -/
def resultBytesCharge (len left : Nat) : Nat :=
  let p := left / resultByte
  if len ≤ p ∧ len ≤ Cbor.maxEncodedBytes then gasMul resultByte len else gasMul resultByte (p + 1)

/-- A read of text with the exponent units it spent: their charge, then the read's value or its refusal. One charge of
the units together, where the parser charges each literal as it reaches it, has the same outcome and gas: the charges
only add up, so the sum is over the limit exactly when one of them crosses it, and `OutOfGas` uses the whole limit. -/
def readCharged {α : Type} (r : Except (Err × Nat) (α × Nat)) : Ev α :=
  match r with
  | .ok (a, units) => do charge (gasMul literalExponent units); Ev.pure a
  | .error (e, units) => do charge (gasMul literalExponent units); fail e

/-- Canonical CBOR decoded, each rational charged as the decoder reaches it, before its gcd. -/
def decodeCharged (bytes : List UInt8) : Ev (Except Cbor.Error Value) :=
  (Cbor.decodePaying (fun units => charge (gasMul inputRationalLimbs2 units)) bytes).run

/-- A program read as it is given, a refusal of its bytes as `programRefusal` has it. -/
def Input.program : Input → Ev Expr
  | .text s => readCharged (readProgramSpent s)
  | .cbor b => do
    match ← decodeCharged b with
    | .ok v => liftE (ofCanonical v)
    | .error e => fail (programRefusal e)

/-- Data read as they are given: any refusal is `Malformed`, its depth included. -/
def Input.data : Input → Ev Value
  | .text s => readCharged (readDataSpent s)
  | .cbor b => do
    match ← decodeCharged b with
    | .ok v => Ev.pure v
    | .error e => fail (.malformed (.data e))

/-- An evaluation of a program and data as they are given, the bindings read, after the limit's range: in jlvm.md section
7's order ("The order of an evaluation"), `programByte` per byte of the program, then `dataByte` per byte of the
data, from the lengths alone; the program read, then the data, each with its numbers' charges; compilation; the
run; `resultNode` per node of the result, from its count alone, then `resultByte` per byte of its canonical CBOR, as
`resultBytesCharge`: an encoding longer than the bytes the gas left pays for, or than the encoding ceiling, is charged for
its first byte unpaid, which is the `required` of its `OutOfGas` (jlvm.md section 7, "The result"). -/
def inputEv (program data : Input) (env : List (String × Value)) : Ev Value := do
  charge (gasMul programByte program.size)
  charge (gasMul dataByte data.size)
  let e ← program.program
  let d ← data.data
  let root ← liftE (compileProgram e)
  let v ← eval root ⟨d, env, []⟩
  charge (gasMul resultNode v.nodes)
  let left ← gasLeft
  charge (resultBytesCharge (Cbor.encodedLength v) left)
  Ev.pure v

/-- Evaluates a program and data as they are given against the host bindings, with a gas limit: a limit over
`maxGasLimit` is `Limit`, with no gas used, before anything is read (jlvm.md section 7); then `inputEv`. -/
def evaluateInputs (program data : Input) (env : List (String × Value)) (limit : Nat) : Outcome :=
  if limit ≤ maxGasLimit then
    match (inputEv program data env).run (initial limit) with
    | .ok v m => ⟨m.used, .ok v, m.warnings, m.steps⟩
    | .fail f m => ⟨m.used, .error f, m.warnings, m.steps⟩
  else ⟨0, .error (.err (gasRange limit)), [], 0⟩

/-- `evaluateInputs` of a program and data both given as text. -/
def evaluateText (program data : String) (env : List (String × Value)) (limit : Nat) : Outcome :=
  evaluateInputs (.text program) (.text data) env limit

/-- The `required` and `available` of an `OutOfGas` outcome, and its gas used; `none` for any other. -/
def Outcome.outOfGas? (o : Outcome) : Option (Nat × Nat × Nat) :=
  match o.result with
  | .error (.outOfGas required available) => some (required, available, o.gasUsed)
  | _ => none

/- The result charge of `"abc"` on null data, one node of four encoded bytes after 1262 gas: the node part alone over
the limit requires its node charge; a limit 2 bytes past the node charge requires the first byte unpaid, not all four;
one byte short requires the whole encoding; the whole encoding paid is the value. -/
#guard (evaluateText "\"abc\"" "null" [] 1286).outOfGas? == some (1287, 1286, 1286)
#guard (evaluateText "\"abc\"" "null" [] 1287).outOfGas? == some (1289, 1287, 1287)
#guard (evaluateText "\"abc\"" "null" [] 1294).outOfGas? == some (1295, 1294, 1294)
#guard (evaluateText "\"abc\"" "null" [] 1295).outOfGas? == none
#guard (evaluateText "\"abc\"" "null" [] 1295).gasUsed == 1295
/- 2/4 in CBOR, not in lowest terms: its 64 units are paid before its gcd is taken, so a gas short is `OutOfGas`, and
`Malformed` only at the whole charge. -/
#guard 4 * programByte + 5 * dataByte + 64 * inputRationalLimbs2 == 1417
#guard
  let unreduced : Input := .cbor [0xd8, 0x1e, 0x82, 0x02, 0x04]
  (evaluateInputs (.text "true") unreduced [] 1416).outOfGas? == some (1417, 1416, 1416) &&
    (evaluateInputs (.text "true") unreduced [] 1417).result matches
      .error (.err (.malformed (.data (.nonCanonical 0 .rationalNotReduced))))
/- Two rationals: each is paid as it is reached, the first's 64 units and then the second's. -/
#guard 4 * programByte + 11 * dataByte + 64 * inputRationalLimbs2 == 1735
#guard
  let halves : Input := .cbor [0x82, 0xd8, 0x1e, 0x82, 0x01, 0x02, 0xd8, 0x1e, 0x82, 0x01, 0x02]
  (evaluateInputs (.text "true") halves [] 1734).outOfGas? == some (1735, 1734, 1734) &&
    (evaluateInputs (.text "true") halves [] 1735).outOfGas? == some (1735 + 320, 1735, 1735)
/- A computed array path of three segments, after the inputs' bytes, the array expression and its literals: the access and
each segment, summed only until the gas left cannot pay. One gas short of the first requires the first alone, 5208, not all
three; and at it, the second. -/
#guard 23 * programByte + 4 * dataByte + (literalGas + 3 * elementGas) + 3 * literalGas + varAccess + perPathSegment == 5208
#guard (evaluateText "{\"var\":[[\"a\",\"b\",\"c\"]]}" "null" [] 5207).outOfGas? == some (5208, 5207, 5207)
#guard (evaluateText "{\"var\":[[\"a\",\"b\",\"c\"]]}" "null" [] 5208).outOfGas? ==
  some (5208 + perPathSegment, 5208, 5208)
/- A spread of three elements, each paying `element` before any is sized: one gas short of the first's size requires the
first's alone. An affordable spread of maps pays `sized`, merge's own charge in it once. -/
#guard 16 * programByte + 7 * dataByte + StrictOp.base .add + varAccess + 3 * elementGas == 3842
#guard (evaluateText "{\"+\":{\"var\":\"\"}}" "[1,1,1]" [] (3842 + sized .add [.num 1] - 1)).outOfGas? ==
  some (3842 + sized .add [.num 1], 3842 + sized .add [.num 1] - 1, 3842 + sized .add [.num 1] - 1)
#guard
  let maps := [Value.map [("a", .num 1)], Value.map [("b", .num 2)]]
  merging maps > 0 && sizedWithin .merge maps satMax == sized .merge maps
/- The arguments with rates of their own: a Merkle leaf of two nodes and weight 4 between two of weight 3, and a depth of
`pmt_verify`, which is free. -/
#guard sized (.crypto (.hash .merkleVerify)) [.text "ab", .arr [.text "ab"], .text "ab"] == 13 * 3 + (5 * 2 + 8 * 4) + 13 * 3
#guard sized (.crypto (.hash .pmtVerify)) [.null, .null, .null, .arr [.null, .null], .num 2] == 11000 * 5
/- The byte charge at the encoding ceiling, from lengths alone: with gas for far more bytes, an encoding of the ceiling
pays per byte, and one byte past it is charged for the first byte the gas left does not pay for. -/
#guard resultBytesCharge 4 0 == 2
#guard resultBytesCharge 4 8 == 8
#guard resultBytesCharge 4 7 == 8
#guard resultBytesCharge Cbor.maxEncodedBytes (2 ^ 40) == resultByte * Cbor.maxEncodedBytes
#guard resultBytesCharge (Cbor.maxEncodedBytes + 1) (2 ^ 40) == resultByte * (2 ^ 39 + 1)
#guard match (evaluateText "\"abc\"" "null" [] 1295).result with
  | .ok (.text s) => s == "abc"
  | _ => false

end Jlvm
