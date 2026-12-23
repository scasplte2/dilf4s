import Jlvm.CborTheorems
import Jlvm.Identity

/-
What equal tagged hashes and equal program identities say (formal/README.md states it in plain words).
-/

namespace Jlvm

namespace Crypto

/-- The bytes a tagged hash hashes: the tag's digest twice, then the message (canonical-encoding.md section 4). -/
def taggedPreimage (a : Algorithm) (tag : DomainTag) (msg : List UInt8) : List UInt8 :=
  (tag.hash a).val ++ ((tag.hash a).val ++ msg)

/-- For a fixed tag, the framing keeps two messages apart. -/
theorem taggedPreimage_injective (a : Algorithm) (tag : DomainTag) {x y : List UInt8}
    (h : taggedPreimage a tag x = taggedPreimage a tag y) : x = y :=
  List.append_cancel_left (List.append_cancel_left h)

/-- Two different inputs with one digest. -/
def Collision (a : Algorithm) (x y : List UInt8) : Prop := x ≠ y ∧ a.hash x = a.hash y

/-- Two messages with one tagged hash under one tag are one message, or what was hashed for them is a collision. -/
theorem tagged_eq_or_collision (a : Algorithm) (tag : DomainTag) {x y : List UInt8}
    (h : tagged a tag x = tagged a tag y) :
    x = y ∨ Collision a (taggedPreimage a tag x) (taggedPreimage a tag y) := by
  by_cases e : x = y
  · exact .inl e
  · exact .inr ⟨fun p => e (taggedPreimage_injective a tag p), h⟩

end Crypto

/-- **Identity.** Two programs with one identity have the same canonical bytes, or the two inputs hashed for them are a
collision of the hash function. -/
theorem identity_eq_or_collision (a : Crypto.Algorithm) {e f : Expr} (h : identity a e = identity a f) :
    Cbor.encode (canonicalForm e) = Cbor.encode (canonicalForm f) ∨
      Crypto.Collision a (Crypto.taggedPreimage a programTag (Cbor.encode (canonicalForm e)))
        (Crypto.taggedPreimage a programTag (Cbor.encode (canonicalForm f))) :=
  Crypto.tagged_eq_or_collision a programTag h

end Jlvm

#print axioms Jlvm.identity_eq_or_collision
