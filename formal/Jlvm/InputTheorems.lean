import Jlvm.CborTheorems
import Jlvm.Eval

/-
An evaluation reads its canonical CBOR as `Cbor.decode` does, so the theorems of `CborTheorems.lean` are about it.
-/

namespace Jlvm

theorem Ev.ext {α : Type} {x y : Ev α} (h : x.run = y.run) : x = y := by
  cases x; cases y; cases h; rfl

instance : LawfulMonad Ev := LawfulMonad.mk'
  (id_map := fun x => Ev.ext (funext fun m => by
    show (match x.run m with | .ok a m' => .ok a m' | .fail e m' => .fail e m') = x.run m
    cases x.run m <;> rfl))
  (pure_bind := fun _ _ => rfl)
  (bind_assoc := fun x f g => Ev.ext (funext fun m => by
    show (match (match x.run m with | .ok a m' => (f a).run m' | .fail e m' => .fail e m') with
      | .ok b m' => (g b).run m' | .fail e m' => .fail e m') =
      (match x.run m with
      | .ok a m' => (match (f a).run m' with | .ok b m'' => (g b).run m'' | .fail e m'' => .fail e m'')
      | .fail e m' => .fail e m')
    cases x.run m <;> rfl))

theorem lift_run {α β : Type} (p : Ev α) (f : α → Cbor.Decoder Ev β) (m : Meter) :
    (liftM p >>= f : Cbor.Decoder Ev β).run.run m =
      match p.run m with
      | .ok a m' => (f a).run.run m'
      | .fail e m' => .fail e m' := by
  show (Ev.bind (Ev.bind p fun a => Ev.pure (Except.ok a)) _).run m = _
  simp only [Ev.bind, Ev.pure]
  cases p.run m <;> rfl

theorem payAll_run (pay : Nat → Ev Unit) (x : Except Cbor.Error Value) (r : Except Cbor.Error Value) (m' : Meter) :
    ∀ (us : List Nat) (m : Meter),
      (do Cbor.payAll pay us; liftM x : Cbor.Decoder Ev Value).run.run m = .ok r m' → r = x
  | [], m, h => by cases h; rfl
  | u :: us, m, h => by
    rw [show u :: us = [u] ++ us from rfl, Cbor.payAll_append, bind_assoc,
      show Cbor.payAll pay [u] = liftM (pay u) by simp [Cbor.payAll]] at h
    have h' := (lift_run (pay u) _ m).symm.trans h
    split at h'
    · exact payAll_run pay x r m' us _ h'
    · cases h'

/-- What an evaluation reads of its canonical CBOR, when the gas pays for reading it, is what `decode` gives, value or
refusal. -/
theorem decodeCharged_ok {bytes : List UInt8} {m m' : Meter} {r : Except Cbor.Error Value}
    (h : (decodeCharged bytes).run m = .ok r m') : r = Cbor.decode bytes := by
  obtain ⟨us, hu⟩ := Cbor.decodePaying_eq bytes
  rw [decodeCharged, hu] at h
  exact payAll_run _ _ r m' us m h

end Jlvm

#print axioms Jlvm.decodeCharged_ok
