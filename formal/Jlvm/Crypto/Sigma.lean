import Jlvm.Crypto.Blake2b
import Jlvm.Crypto.Refusal
import Jlvm.Crypto.Secp256k1
import Jlvm.Crypto.Weighed

/-
Sigma protocols over secp256k1 (docs/specs/sigma.md): propositions, their transcript, and the verification of a proof.
-/

namespace Jlvm.Crypto.Sigma

open Secp256k1 (Affine Point)

/-! ### Refusals (`sigma-error` of shared/schemas/crypto-errors.cddl) -/

/-- `sigma-point-role`. -/
inductive PointRole where
  | pk | g | h | u | v
  deriving DecidableEq, Repr

/-- `sigma-proposition-type`. -/
inductive PropositionType where
  | dlog | dhtuple | and | or | threshold
  deriving DecidableEq, Repr

/-- `group-decode-reason`. -/
inductive GroupReason where
  | width (expected actual : Nat)
  | invalidPrefix (actual : UInt8)
  | coordinateRange
  | notOnCurve
  deriving DecidableEq, Repr

/-- `sigma-proposition-reason`. -/
inductive PropositionReason where
  | identity (role : PointRole)
  | depth (max : Nat)
  | leaves (max : Nat)
  | threshold (k : Int) (children : Nat)
  | emptyChildren
  | children (max : Nat)
  | weight (max : Nat)
  | pointBytes (role : PointRole) (actual : Option ValueKind)
  | childrenArray
  | thresholdInteger
  | unknownType
  | expectedObject
  | fields (proposition : PropositionType) (count : Nat)
  deriving DecidableEq, Repr

inductive SigmaError where
  | invalidProposition (reason : PropositionReason)
  | invalidPoint (role : PointRole) (reason : GroupReason)
  | proofLength (expected actual : Nat)
  | responseOutOfRange
  deriving DecidableEq, Repr

/-! ### Group elements (section 1) -/

/-- An element's 33 bytes. The identity's are zeros. -/
def encodeElement (e : Option (Secp256k1.Fp × Secp256k1.Fp)) : List UInt8 :=
  match e with
  | none => List.replicate 33 0
  | some (x, y) => (if y.val % 2 = 1 then 0x03 else 0x02) :: toBe 32 x.val

/-- An element from its own encoding alone, `none` for the identity: the width, the prefix, `x`'s range, the curve. -/
def decodeElement (bytes : List UInt8) : Except GroupReason (Option Affine) :=
  if bytes.length ≠ 33 then .error (.width 33 bytes.length)
  else if bytes.all (· = 0) then .ok none
  else
    let point (odd : Bool) (x : List UInt8) := match member Secp256k1.p (ofBe x) with
      | none => .error .coordinateRange
      | some x => match Secp256k1.lift x odd with
        | none => .error .notOnCurve
        | some q => .ok (some q)
    match bytes with
    | 0x02 :: x => point false x
    | 0x03 :: x => point true x
    | other :: _ => .error (.invalidPrefix other)
    | [] => .error (.width 33 0)

/-! ### Propositions (section 3) -/

def maxChildren : Nat := 255
def maxDepth : Nat := 64
def maxLeaves : Nat := 4096
def maxWeight : Nat := 7900416

mutual
/-- A proposition. No statement point is the identity, a connective has 1 to 255 children, and a threshold asks for at
least one of them and at most all. -/
inductive Node where
  | dlog (pk : Affine)
  | dhtuple (g h u v : Affine)
  | and (more : Fin maxChildren) (children : Nodes (more.val + 1))
  | or (more : Fin maxChildren) (children : Nodes (more.val + 1))
  /-- `k` of `more + 1`, with `k = needed + 1`. -/
  | threshold (more : Fin maxChildren) (needed : Fin (more.val + 1)) (children : Nodes (more.val + 1))
/-- So many propositions, in order. -/
inductive Nodes : Nat → Type where
  | nil : Nodes 0
  | cons {n : Nat} (first : Node) (rest : Nodes n) : Nodes (n + 1)
end

/-- What a decoded part adds to the walk: its depth, and the leaves met so far. -/
structure Extent where
  depth : Nat
  leaves : Nat

theorem sizeOf_lookup {es : List (String × Value)} {k : String} {v : Value} (h : Value.lookup es k = some v) :
    sizeOf v < sizeOf (Value.map es) := by
  simp only [Value.lookup, Option.map_eq_some_iff] at h
  obtain ⟨⟨k', v'⟩, hfind, rfl⟩ := h
  have h1 := List.sizeOf_lt_of_mem (List.mem_of_find?_eq_some hfind)
  simp only [Prod.mk.sizeOf_spec, Value.map.sizeOf_spec] at *
  omega

def refuse {α : Type} (reason : PropositionReason) : Except SigmaError α := .error (.invalidProposition reason)

/-- A type and its fields, `type` aside. -/
def typeNamed : String → Option (PropositionType × List String)
  | "dlog" => some (.dlog, ["pk"])
  | "dhtuple" => some (.dhtuple, ["g", "h", "u", "v"])
  | "and" => some (.and, ["children"])
  | "or" => some (.or, ["children"])
  | "threshold" => some (.threshold, ["k", "children"])
  | _ => none

/-- A statement point before its check against the identity. -/
def statementPoint (role : PointRole) (field : Option Value) : Except SigmaError (Option Affine) :=
  match field with
  | some (.bytes b) => (decodeElement b).mapError (.invalidPoint role)
  | some v => refuse (.pointBytes role (some (.of v)))
  | none => refuse (.pointBytes role none)

def notIdentity (role : PointRole) : Option Affine → Except SigmaError Affine
  | some q => .ok q
  | none => refuse (.identity role)

/-- An integer of 32 bits. -/
def thresholdInteger : Option Value → Except SigmaError Int
  | some (.num q) => if q.den = 1 ∧ -2 ^ 31 ≤ q.num ∧ q.num < 2 ^ 31 then .ok q.num else refuse .thresholdInteger
  | _ => refuse .thresholdInteger

mutual
/-- A node and what is below it, in the order section 3 gives. -/
def decodeNode (leaves : Nat) (v : Value) : Except SigmaError (Node × Extent) :=
  match v with
  | .map es => do
    let some (.text name) := Value.lookup es "type" | refuse .unknownType
    let some (type, fields) := typeNamed name | refuse .unknownType
    if es.length ≠ fields.length + 1 ∨ fields.any (fun k => (Value.lookup es k).isNone) then
      refuse (.fields type es.length)
    let leaf : Except SigmaError Extent := if leaves ≥ maxLeaves then refuse (.leaves maxLeaves) else .ok ⟨1, leaves + 1⟩
    let point (role : PointRole) (key : String) := statementPoint role (Value.lookup es key)
    -- a connective's children, decoded, for what it makes of them
    let connective (make : (cs : List Value) → Nodes cs.length → cs.length ≤ maxChildren → Except SigmaError Node) := do
      match h : Value.lookup es "children" with
      | some (.arr cs) =>
        if width : cs.length ≤ maxChildren then
          let (children, extent) ← decodeNodes ⟨0, leaves⟩ cs
          let node ← make cs children width
          if extent.depth + 1 > maxDepth then refuse (.depth maxDepth)
          pure (node, { extent with depth := extent.depth + 1 })
        else refuse (.children maxChildren)
      | _ => refuse .childrenArray
    match type with
    | .dlog => do
      let extent ← leaf
      pure (.dlog (← notIdentity .pk (← point .pk "pk")), extent)
    | .dhtuple => do
      let extent ← leaf
      let g ← point .g "g"
      let h ← point .h "h"
      let u ← point .u "u"
      let v ← point .v "v"
      pure (.dhtuple (← notIdentity .g g) (← notIdentity .h h) (← notIdentity .u u) (← notIdentity .v v), extent)
    | .and => connective fun cs children width => match cs with
      | [] => refuse .emptyChildren
      | _ :: rest => .ok (.and ⟨rest.length, width⟩ children)
    | .or => connective fun cs children width => match cs with
      | [] => refuse .emptyChildren
      | _ :: rest => .ok (.or ⟨rest.length, width⟩ children)
    | .threshold => do
      let k ← thresholdInteger (Value.lookup es "k")
      connective fun cs children width => match cs with
        | [] => refuse (.threshold k 0)
        | _ :: rest =>
          if h : 1 ≤ k ∧ k ≤ rest.length + 1 then
            .ok (.threshold ⟨rest.length, width⟩ ⟨(k - 1).toNat, by simp only; omega⟩ children)
          else refuse (.threshold k (rest.length + 1))
  | _ => refuse .expectedObject
termination_by sizeOf v
decreasing_by
  have := sizeOf_lookup h
  simp only [Value.arr.sizeOf_spec] at this
  omega
/-- Children in array order; `extent` holds the greatest depth among those before them. -/
def decodeNodes (extent : Extent) (vs : List Value) : Except SigmaError (Nodes vs.length × Extent) :=
  match vs with
  | [] => .ok (.nil, extent)
  | v :: rest => do
    let (first, e) ← decodeNode extent.leaves v
    let (others, last) ← decodeNodes ⟨max extent.depth e.depth, e.leaves⟩ rest
    pure (.cons first others, last)
termination_by sizeOf vs
end

/-- The proposition's weight, then its nodes. -/
def decode (v : Weighed) : Except SigmaError Node := do
  if v.weight > maxWeight then refuse (.weight maxWeight)
  pure (← decodeNode 0 v.value).1

/-! ### Challenges (section 1) -/

/-- A challenge as an element of GF(2^192): bit `i` is the coefficient of `x^i`, and the bytes are little-endian. -/
abbrev Challenge := BitVec 192

def Challenge.ofBytes (b : List UInt8) : Challenge := .ofNat 192 (ofLe b)
def Challenge.bytes (e : Challenge) : List UInt8 := toLe 24 e.toNat

/-- As a scalar: the same bytes, big-endian. -/
def Challenge.scalar (e : Challenge) : Nat := ofBe e.bytes

/-- The product modulo `x^192 + x^7 + x^2 + x + 1`, by the bits of `b` from the highest. -/
def Challenge.times (a b : Challenge) : Challenge :=
  (List.range 192).foldr (init := 0) fun i acc =>
    let doubled := (acc <<< 1) ^^^ (if acc.msb then 0x87 else 0)
    if b.getLsbD i then doubled ^^^ a else doubled

/-- A polynomial's value at `x`, its coefficients lowest first. -/
def evaluate (coefficients : List Challenge) (x : Challenge) : Challenge :=
  coefficients.foldr (fun c acc => acc.times x ^^^ c) 0

/-- How a node's challenge gives its children's (section 5). -/
inductive Split where
  /-- An `and`'s: the node's own. -/
  | same (e : Challenge)
  /-- An `or`'s: the node's XOR those already read. -/
  | exclusive (left : Challenge)
  /-- A `threshold`'s: `Q` at the child's number, from 1. -/
  | polynomial (coefficients : List Challenge) (child : Nat)

/-- The next child's challenge, the split after it, and the proof after what it read. -/
def Split.next (proof : List UInt8) (last : Bool) : Split → Challenge × Split × List UInt8
  | .same e => (e, .same e, proof)
  | .exclusive left =>
    if last then (left, .exclusive 0, proof)
    else
      let e := Challenge.ofBytes (proof.take 24)
      (e, .exclusive (left ^^^ e), proof.drop 24)
  | .polynomial cs i => (evaluate cs (.ofNat 192 i), .polynomial cs (i + 1), proof)

/-! ### Verification (sections 4 to 6) -/

mutual
/-- The bytes a node's proof takes after its own challenge. -/
def Node.proofLength : Node → Nat
  | .dlog _ => 32
  | .dhtuple _ _ _ _ => 32
  | .and _ cs => cs.proofLength
  | .or more cs => 24 * more.val + cs.proofLength
  | .threshold more needed cs => 24 * (more.val - needed.val) + cs.proofLength
def Nodes.proofLength {n : Nat} : Nodes n → Nat
  | .nil => 0
  | .cons c cs => c.proofLength + cs.proofLength
end

/-- `z base - e image`, a commitment: possibly the identity. -/
def commitment (base image : Affine) (e : Challenge) (z : Secp256k1.Scalar) : List UInt8 :=
  encodeElement <| Weierstrass.affine <|
    Secp256k1.add (Secp256k1.mul z.val base.point) (Secp256k1.mul (Secp256k1.n - e.scalar) image.point)

def Affine.encode (q : Affine) : List UInt8 := encodeElement (some (q.x, q.y))

def framed (b : List UInt8) : List UInt8 := toBe 2 b.length ++ b

/-- A leaf in the transcript: its statement as Ergo writes it, then its commitment. -/
def leafBytes (tag : UInt8) (statement : List Affine) (commitment : List UInt8) : List UInt8 :=
  0x01 :: (framed ([0x10, 0x01, 0x08, tag] ++ statement.flatMap Affine.encode ++ [0x73, 0x00]) ++ framed commitment)

/-- A leaf's response, and the proof after it. -/
def response (proof : List UInt8) : Except SigmaError (Secp256k1.Scalar × List UInt8) :=
  match member Secp256k1.n (ofBe (proof.take 32)) with
  | some z => .ok (z, proof.drop 32)
  | none => .error .responseOutOfRange

mutual
/-- A node's part of the transcript, from its challenge and the proof, and the proof after it. -/
def Node.transcript (e : Challenge) (proof : List UInt8) : Node → Except SigmaError (List UInt8 × List UInt8)
  | .dlog pk => do
    let (z, proof) ← response proof
    pure (leafBytes 0xcd [pk] (commitment Secp256k1.generator pk e z), proof)
  | .dhtuple g h u v => do
    let (z, proof) ← response proof
    pure (leafBytes 0xce [g, h, u, v] (commitment g u e z ++ commitment h v e z), proof)
  | .and more cs => do
    let (below, proof) ← cs.transcript (.same e) proof
    pure (0x00 :: 0x00 :: (toBe 2 (more.val + 1) ++ below), proof)
  | .or more cs => do
    let (below, proof) ← cs.transcript (.exclusive e) proof
    pure (0x00 :: 0x01 :: (toBe 2 (more.val + 1) ++ below), proof)
  | .threshold more needed cs => do
    let degree := more.val - needed.val
    let coefficients := (List.range degree).map fun i => Challenge.ofBytes ((proof.drop (24 * i)).take 24)
    let (below, proof) ← cs.transcript (.polynomial (e :: coefficients) 1) (proof.drop (24 * degree))
    pure (0x00 :: 0x02 :: (toBe 1 (needed.val + 1) ++ (toBe 2 (more.val + 1) ++ below)), proof)
def Nodes.transcript {n : Nat} (split : Split) (proof : List UInt8) :
    Nodes n → Except SigmaError (List UInt8 × List UInt8)
  | .nil => .ok ([], proof)
  | .cons (n := others) c cs => do
    let (e, split, proof) := split.next proof (others = 0)
    let (first, proof) ← c.transcript e proof
    let (below, proof) ← cs.transcript split proof
    pure (first ++ below, proof)
end

/-- A proof of a proposition for a message: its length, its responses, then the challenge its transcript gives. -/
def verify (proposition : Node) (proof message : List UInt8) : Except SigmaError Bool := do
  let expected := 24 + proposition.proofLength
  if proof.length ≠ expected then throw (.proofLength expected proof.length)
  let root := Challenge.ofBytes (proof.take 24)
  let (transcript, _) ← proposition.transcript root (proof.drop 24)
  pure (Challenge.ofBytes ((Blake2b.hash (transcript ++ message)).val.take 24) = root)

/-- `sigma_verify`. -/
def sigmaVerify (proposition : Weighed) (proof message : List UInt8) : Except SigmaError Bool := do
  verify (← decode proposition) proof message

/-- `schnorr_verify`: a proof of one `dlog` leaf, its key given as an element's bytes. -/
def schnorrVerify (key message proof : List UInt8) : Except SigmaError Bool := do
  let pk ← notIdentity .pk (← (decodeElement key).mapError (.invalidPoint .pk))
  verify (.dlog pk) proof message

end Jlvm.Crypto.Sigma
