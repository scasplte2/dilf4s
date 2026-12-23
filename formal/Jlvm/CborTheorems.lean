import Jlvm.Cbor

/-
The canonical CBOR encoder and decoder undo each other (formal/README.md states the theorems in plain words).
-/

namespace Jlvm.Cbor

open Value

/-! ### Bytes and numbers -/

theorem beValue_append_singleton (bs : List UInt8) (b : UInt8) : beValue (bs ++ [b]) = beValue bs * 256 + b.toNat := by
  simp [beValue, List.foldl_append]

theorem toNat_ofNat_mod (n : Nat) : (UInt8.ofNat (n % 256)).toNat = n % 256 := by
  simp [UInt8.toNat_ofNat']

theorem ofNat_toNat_mod (k : Nat) (b : UInt8) : UInt8.ofNat ((k * 256 + b.toNat) % 256) = b := by
  apply UInt8.toNat_inj.1
  have := UInt8.toNat_lt b
  rw [toNat_ofNat_mod]; omega

theorem beValue_beBytes : ∀ k n : Nat, n < 256 ^ k → beValue (beBytes k n) = n
  | 0, n, h => by simp only [Nat.pow_zero] at h; simp only [beBytes, beValue, List.foldl_nil]; omega
  | k + 1, n, h => by
    rw [Nat.pow_succ] at h
    rw [beBytes, beValue_append_singleton, beValue_beBytes k (n / 256) (by omega), toNat_ofNat_mod]; omega

theorem beValue_magnitude (n : Nat) : beValue (magnitude n) = n := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    unfold magnitude
    split
    · simp_all [beValue]
    · rw [beValue_append_singleton, ih (n / 256) (by omega), toNat_ofNat_mod]; omega

/-- Induction on a list from its last element. -/
theorem reverseInduction {α : Type} {P : List α → Prop} (nil : P []) (snoc : ∀ xs x, P xs → P (xs ++ [x])) :
    ∀ xs, P xs := by
  intro xs
  rw [← List.reverse_reverse xs]
  induction xs.reverse with
  | nil => exact nil
  | cons x ys ih => rw [List.reverse_cons]; exact snoc _ _ ih

theorem beValue_lt (bs : List UInt8) : beValue bs < 256 ^ bs.length := by
  induction bs using reverseInduction with
  | nil => simp [beValue]
  | snoc bs b ih =>
    have := UInt8.toNat_lt b
    rw [beValue_append_singleton, List.length_append, List.length_singleton, Nat.pow_succ]; omega

theorem beBytes_beValue (bs : List UInt8) : beBytes bs.length (beValue bs) = bs := by
  induction bs using reverseInduction with
  | nil => rfl
  | snoc bs b ih =>
    have := UInt8.toNat_lt b
    rw [List.length_append, List.length_singleton, beBytes, beValue_append_singleton, ofNat_toNat_mod]
    rw [show (beValue bs * 256 + b.toNat) / 256 = beValue bs by omega, ih]

theorem beValue_pos (b : UInt8) (bs : List UInt8) (h : b ≠ 0) : 256 ^ bs.length ≤ beValue (b :: bs) := by
  induction bs using reverseInduction with
  | nil =>
    have : b.toNat ≠ 0 := fun e => h (UInt8.toNat_inj.1 e)
    simp only [beValue, List.foldl_cons, List.foldl_nil, List.length_nil, Nat.pow_zero]; omega
  | snoc bs c ih =>
    rw [← List.cons_append, beValue_append_singleton, List.length_append, List.length_singleton, Nat.pow_succ]; omega

theorem magnitude_beValue (b : UInt8) (bs : List UInt8) (h : b ≠ 0) : magnitude (beValue (b :: bs)) = b :: bs := by
  induction bs using reverseInduction with
  | nil =>
    have hb : b.toNat ≠ 0 := fun e => h (UInt8.toNat_inj.1 e)
    have := UInt8.toNat_lt b
    have hv : beValue [b] = b.toNat := by simp [beValue]
    rw [hv, magnitude, dite_eq_right hb, show b.toNat / 256 = 0 by omega, magnitude, dite_eq_left rfl]
    have := ofNat_toNat_mod 0 b
    simp only [Nat.zero_mul, Nat.zero_add] at this
    rw [this]; rfl
  | snoc bs c ih =>
    have hp := beValue_pos b bs h
    have : 0 < 256 ^ bs.length := Nat.pow_pos (by omega)
    have := UInt8.toNat_lt c
    rw [← List.cons_append, beValue_append_singleton, magnitude, dite_eq_right (by omega), ofNat_toNat_mod,
      show (beValue (b :: bs) * 256 + c.toNat) / 256 = beValue (b :: bs) by omega, ih]

theorem magnitude_head_ne_zero (n : Nat) (h : n ≠ 0) : ∃ b bs, magnitude n = b :: bs ∧ b ≠ 0 := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    unfold magnitude
    rw [dite_eq_right h]
    by_cases h' : n / 256 = 0
    · refine ⟨UInt8.ofNat (n % 256), [], ?_, ?_⟩
      · rw [h', magnitude, dite_eq_left rfl]; rfl
      · intro e
        have := congrArg UInt8.toNat e
        rw [toNat_ofNat_mod] at this
        have h0 : (0 : UInt8).toNat = 0 := rfl
        omega
    · obtain ⟨b, bs, hb, hne⟩ := ih (n / 256) (by omega) h'
      exact ⟨b, bs ++ [UInt8.ofNat (n % 256)], by rw [hb]; rfl, hne⟩

theorem natBits_eq {n k : Nat} (lo : 2 ^ k ≤ n) (hi : n < 2 ^ (k + 1)) : natBits n = k + 1 := by
  have hp : 0 < 2 ^ k := Nat.pow_pos (by omega)
  have h0 : n ≠ 0 := by omega
  unfold natBits
  rw [ite_eq_right h0, (Nat.log2_eq_iff h0).2 ⟨lo, hi⟩]

theorem natBits_mul_add (a r k : Nat) (ha : a ≠ 0) (hr : r < 2 ^ k) : natBits (a * 2 ^ k + r) = natBits a + k := by
  have hlo := Nat.log2_self_le ha
  have hhi : a < 2 ^ (a.log2 + 1) := Nat.lt_log2_self
  have e : natBits a = a.log2 + 1 := by unfold natBits; rw [ite_eq_right ha]
  rw [e, show a.log2 + 1 + k = (a.log2 + k) + 1 by omega]
  apply natBits_eq
  · rw [Nat.pow_add]; exact Nat.le_trans (Nat.mul_le_mul_right _ hlo) (Nat.le_add_right _ _)
  · rw [show a.log2 + k + 1 = (a.log2 + 1) + k by omega, Nat.pow_add]
    calc a * 2 ^ k + r < a * 2 ^ k + 2 ^ k := by omega
      _ = (a + 1) * 2 ^ k := by rw [Nat.add_mul, Nat.one_mul]
      _ ≤ _ := Nat.mul_le_mul_right _ hhi

/-- A magnitude's width, as the decoder reads it from its length and first byte. -/
theorem natBits_beValue (b : UInt8) (bs : List UInt8) (h : b ≠ 0) :
    natBits (beValue (b :: bs)) = 8 * bs.length + natBits b.toNat := by
  induction bs using reverseInduction with
  | nil => simp [beValue]
  | snoc bs c ih =>
    have hp := beValue_pos b bs h
    have : 0 < 256 ^ bs.length := Nat.pow_pos (by omega)
    have := UInt8.toNat_lt c
    rw [← List.cons_append, beValue_append_singleton,
      show beValue (b :: bs) * 256 = beValue (b :: bs) * 2 ^ 8 by rfl, natBits_mul_add _ _ 8 (by omega) (by omega), ih,
      List.length_append, List.length_singleton]
    omega

/-! ### Heads -/

theorem span_append (xs ys : List UInt8) : span xs.length (xs ++ ys) = .ok (xs, ys) := by
  simp [span]

theorem span_ok {n : Nat} {bs b after : List UInt8} (h : span n bs = .ok (b, after)) :
    bs = b ++ after ∧ b.length = n := by
  unfold span at h
  split at h
  · cases h; exact ⟨(List.take_append_drop n bs).symm, by simp; omega⟩
  · cases h

theorem readHead_head (major arg : Nat) (rest : List UInt8) (hm : major < 8) (ha : arg < 2 ^ 64)
    (h7 : major = 7 → arg < 24) : readHead (head major arg ++ rest) = .ok (major, arg, rest) := by
  have first (info : Nat) (hi : info < 32) : (UInt8.ofNat (major * 32 + info)).toNat = major * 32 + info := by
    rw [UInt8.toNat_ofNat']; omega
  have sized (k : Nat) (hk : arg < 256 ^ k) : span k (beBytes k arg ++ rest) = .ok (beBytes k arg, rest) := by
    have := span_append (beBytes k arg) rest
    rwa [length_beBytes] at this
  unfold head
  split
  · simp only [List.singleton_append, readHead, first arg (by omega)]
    rw [show (major * 32 + arg) / 32 = major by omega, show (major * 32 + arg) % 32 = arg by omega,
      ite_eq_left (by omega)]
  · have h7' : major ≠ 7 := fun e => by have := h7 e; omega
    split
    · simp only [List.cons_append, readHead, first 24 (by omega)]
      rw [show (major * 32 + 24) / 32 = major by omega, show (major * 32 + 24) % 32 = 24 by omega]
      simp [h7', sized 1 (by omega), beValue_beBytes 1 arg (by omega), bind, Except.bind, pure, Except.pure]
      omega
    · split
      · simp only [List.cons_append, readHead, first 25 (by omega)]
        rw [show (major * 32 + 25) / 32 = major by omega, show (major * 32 + 25) % 32 = 25 by omega]
        simp [h7', sized 2 (by omega), beValue_beBytes 2 arg (by omega), bind, Except.bind, pure, Except.pure]
        omega
      · split
        · simp only [List.cons_append, readHead, first 26 (by omega)]
          rw [show (major * 32 + 26) / 32 = major by omega, show (major * 32 + 26) % 32 = 26 by omega]
          simp [h7', sized 4 (by omega), beValue_beBytes 4 arg (by omega), bind, Except.bind, pure, Except.pure]
          omega
        · simp only [List.cons_append, readHead, first 27 (by omega)]
          rw [show (major * 32 + 27) / 32 = major by omega, show (major * 32 + 27) % 32 = 27 by omega]
          simp [h7', sized 8 (by omega), beValue_beBytes 8 arg (by omega), bind, Except.bind, pure, Except.pure]
          omega

theorem readHead_ok {bs rest : List UInt8} {major arg : Nat} (h : readHead bs = .ok (major, arg, rest)) :
    bs = head major arg ++ rest ∧ major < 8 ∧ arg < 2 ^ 64 ∧ (major = 7 → arg < 24) := by
  unfold readHead at h
  split at h
  · cases h
  · rename_i b tail
    have hb := UInt8.toNat_lt b
    have first {info : Nat} (e : b.toNat % 32 = info) : UInt8.ofNat (b.toNat / 32 * 32 + info) = b := by
      apply UInt8.toNat_inj.1; rw [UInt8.toNat_ofNat']; omega
    have sized {len minimum : Nat}
        (h : (do let (arg, after) ← span len tail
                 if beValue arg ≥ minimum then pure (b.toNat / 32, beValue arg, after) else throw .nonCanonical :
              Except Error (Nat × Nat × List UInt8)) = .ok (major, arg, rest)) :
        major = b.toNat / 32 ∧ minimum ≤ arg ∧ arg < 256 ^ len ∧ tail = beBytes len arg ++ rest := by
      cases hs : span len tail with
      | error e => simp [hs, bind, Except.bind] at h
      | ok p =>
        obtain ⟨x, after⟩ := p
        obtain ⟨h1, h2⟩ := span_ok hs
        simp only [hs, bind, Except.bind] at h
        split at h
        · simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          obtain ⟨rfl, rfl, rfl⟩ := h
          subst h2
          exact ⟨rfl, by assumption, beValue_lt x, by rw [beBytes_beValue]; exact h1⟩
        · cases h
    simp only at h
    split at h
    · cases h
      refine ⟨?_, by omega, by omega, fun _ => by assumption⟩
      rw [head, ite_eq_left (by assumption), first rfl]; rfl
    · split at h
      · cases h
      · split at h
        · obtain ⟨rfl, h1, h2, rfl⟩ := sized h
          refine ⟨?_, by omega, by omega, fun e => absurd e (by assumption)⟩
          rw [head, ite_eq_right (by omega), ite_eq_left (by omega), first (by assumption)]; rfl
        · split at h
          · obtain ⟨rfl, h1, h2, rfl⟩ := sized h
            refine ⟨?_, by omega, by omega, fun e => absurd e (by assumption)⟩
            rw [head, ite_eq_right (by omega), ite_eq_right (by omega), ite_eq_left (by omega),
              first (by assumption)]; rfl
          · split at h
            · obtain ⟨rfl, h1, h2, rfl⟩ := sized h
              refine ⟨?_, by omega, by omega, fun e => absurd e (by assumption)⟩
              rw [head, ite_eq_right (by omega), ite_eq_right (by omega), ite_eq_right (by omega),
                ite_eq_left (by omega), first (by assumption)]; rfl
            · split at h
              · obtain ⟨rfl, h1, h2, rfl⟩ := sized h
                refine ⟨?_, by omega, by omega, fun e => absurd e (by assumption)⟩
                rw [head, ite_eq_right (by omega), ite_eq_right (by omega), ite_eq_right (by omega),
                  ite_eq_right (by omega), first (by assumption)]; rfl
              · cases h

/-! ### Text -/

theorem toList_loop (bs : ByteArray) (i : Nat) (r : List UInt8) :
    ByteArray.toList.loop bs i r = r.reverse ++ bs.data.toList.drop i := by
  unfold ByteArray.toList.loop
  split
  · rename_i h
    have h' : i < bs.data.toList.length := h
    rw [toList_loop bs (i + 1), List.reverse_cons, List.append_assoc, List.drop_eq_getElem_cons h']
    have e : bs.get! i = bs.data.toList[i] := getElem!_pos bs.data i h
    rw [e]; rfl
  · rename_i h
    rw [List.drop_eq_nil_of_le (by simp only [Array.length_toList]; exact Nat.le_of_not_lt h), List.append_nil]
termination_by bs.size - i

theorem toList_toUTF8 (s : String) : s.toUTF8.toList = s.toByteArray.data.toList := by
  rw [ByteArray.toList, toList_loop]; rfl

theorem fromUTF8?_toUTF8 (s : String) : String.fromUTF8? ⟨s.toUTF8.toList.toArray⟩ = some s := by
  rw [toList_toUTF8]
  have : (⟨s.toByteArray.data.toList.toArray⟩ : ByteArray) = s.toByteArray := by simp
  rw [this, String.fromUTF8?, dite_eq_left s.isValidUTF8]
  rfl

theorem toUTF8_fromUTF8? {b : List UInt8} {s : String} (h : String.fromUTF8? ⟨b.toArray⟩ = some s) :
    s.toUTF8.toList = b ∧ s.utf8ByteSize = b.length := by
  unfold String.fromUTF8? at h
  split at h
  · cases h; rw [toList_toUTF8]; exact ⟨rfl, rfl⟩
  · cases h

theorem encodeText_eq {b : List UInt8} {s : String} (h : String.fromUTF8? ⟨b.toArray⟩ = some s) :
    encodeText s = head 3 b.length ++ b := by
  obtain ⟨h1, h2⟩ := toUTF8_fromUTF8? h
  rw [encodeText, h1, h2]

/-! ### Results -/

theorem bind_ok {α β : Type} {x : Except Error α} {f : α → Except Error β} {b : β} :
    (x >>= f) = .ok b ↔ ∃ a, x = .ok a ∧ f a = .ok b := by
  cases x <;> simp [bind, Except.bind]

theorem readText_encode (s : String) (r : List UInt8) :
    readText s.utf8ByteSize (s.toUTF8.toList ++ r) = .ok (s, r) := by
  have h : s.toUTF8.toList.length = s.utf8ByteSize := by rw [toList_toUTF8]; rfl
  have hs := span_append s.toUTF8.toList r
  rw [h] at hs
  simp only [readText, hs, bind, Except.bind, fromUTF8?_toUTF8]; rfl

theorem readText_ok {len : Nat} {bs r : List UInt8} {s : String} (h : readText len bs = .ok (s, r)) :
    head 3 len ++ bs = encodeText s ++ r := by
  obtain ⟨⟨b, after⟩, h1, h2⟩ := bind_ok.1 h
  obtain ⟨rfl, rfl⟩ := span_ok h1
  simp only at h2
  split at h2
  · cases h2; rw [encodeText_eq (by assumption), List.append_assoc]
  · cases h2

/-! ### Integers -/

theorem lt_length_magnitude {m : Nat} (h : 2 ^ 64 ≤ m) : 8 < (magnitude m).length := by
  have h1 := Nat.lt_of_le_of_lt h (lt_pow_length_magnitude m)
  have := (Nat.pow_lt_pow_iff_right (by omega : 1 < 2)).1 h1
  omega

theorem readBignum_magnitude (tooWide : Error) (m : Nat) (r : List UInt8) (lo : 2 ^ 64 ≤ m)
    (hi : natBits m ≤ maxIntegerBits) :
    readBignum tooWide (head 2 (magnitude m).length ++ magnitude m ++ r) =
      .ok (m, ((magnitude m).length + 7) / 8, r) := by
  obtain ⟨b, bs, hb, hne⟩ := magnitude_head_ne_zero m (by omega)
  have hlen := lt_length_magnitude lo
  have hv := beValue_magnitude m
  have hw := natBits_beValue b bs hne
  rw [← hb, hv] at hw
  have hbs : (magnitude m).length = bs.length + 1 := by rw [hb]; rfl
  have hh := readHead_head 2 (magnitude m).length (magnitude m ++ r) (by omega)
    (by unfold maxIntegerBits at hi; omega) (by omega)
  have hs := span_append (magnitude m) r
  rw [List.append_assoc, readBignum]
  simp only [hh, bind, Except.bind, hs]
  rw [hb] at hv ⊢
  rw [hb] at hlen
  have hwide : ¬ 8 * ((b :: bs).length - 1) + natBits b.toNat > maxIntegerBits := by
    rw [List.length_cons]; omega
  simp only [ne_eq, not_true_eq_false, ite_false, hne, Nat.not_le.2 hlen, hwide, hv]
  rfl

theorem readBignum_ok {tooWide : Error} {bs r : List UInt8} {m limbs : Nat}
    (h : readBignum tooWide bs = .ok (m, limbs, r)) :
    bs = head 2 (magnitude m).length ++ magnitude m ++ r ∧ 2 ^ 64 ≤ m ∧ natBits m ≤ maxIntegerBits := by
  replace h := bind_ok.1 h
  obtain ⟨⟨major, len, body⟩, h1, h⟩ := h
  obtain ⟨rfl, _⟩ := readHead_ok h1
  dsimp only at h
  split at h
  · cases h
  rename_i hmajor
  replace h := bind_ok.1 h
  obtain ⟨⟨b, after⟩, h2, h⟩ := h
  obtain ⟨rfl, rfl⟩ := span_ok h2
  simp only at h
  split at h
  · cases h
  rename_i first tail _
  split at h
  · cases h
  rename_i hne
  split at h
  · cases h
  rename_i hlen
  split at h
  · cases h
  rename_i hwide
  cases h
  have hp := beValue_pos first tail hne
  have hw := natBits_beValue first tail hne
  rw [List.length_cons] at hlen hwide
  refine ⟨?_, ?_, by omega⟩
  · rw [magnitude_beValue first tail hne, Decidable.not_not.1 hmajor, List.append_assoc]
  · have : 256 ^ 8 ≤ 256 ^ tail.length := Nat.pow_le_pow_right (by omega) (by omega)
    omega

/-- The limbs a rational's part is paid for: a bignum's, and 0 for a part its head holds. -/
def partLimbs (i : Int) : Nat :=
  let n := match i with
    | .ofNat n => n
    | .negSucc n => n
  if n < 2 ^ 64 then 0 else ((magnitude n).length + 7) / 8

theorem neg_one_sub (n : Nat) : -1 - (n : Int) = Int.negSucc n := by omega

theorem readPart_encodeInt (i : Int) (r : List UInt8) (h : bitLength i ≤ maxIntegerBits) :
    readPart (encodeInt i ++ r) = .ok (i, partLimbs i, r) := by
  cases i with
  | ofNat n =>
    simp only [encodeInt, partLimbs]
    split
    · simp only [readPart, readHead_head 0 n r (by omega) (by assumption) (by omega), bind, Except.bind]; rfl
    · simp only [bignum, List.append_assoc, readPart,
        readHead_head 6 2 _ (by omega) (by omega) (by omega), bind, Except.bind]
      have := readBignum_magnitude .rationalTooWide n r (by omega) h
      rw [List.append_assoc] at this
      simp [this]; rfl
  | negSucc n =>
    simp only [encodeInt, partLimbs]
    split
    · simp only [readPart, readHead_head 1 n r (by omega) (by assumption) (by omega), bind, Except.bind,
        neg_one_sub]; rfl
    · simp only [bignum, List.append_assoc, readPart,
        readHead_head 6 3 _ (by omega) (by omega) (by omega), bind, Except.bind]
      have := readBignum_magnitude .rationalTooWide n r (by omega) h
      rw [List.append_assoc] at this
      simp [this, neg_one_sub]; rfl

theorem readPart_ok {bs r : List UInt8} {i : Int} {limbs : Nat} (h : readPart bs = .ok (i, limbs, r)) :
    bs = encodeInt i ++ r ∧ bitLength i ≤ maxIntegerBits := by
  have small {n : Nat} (h : n < 2 ^ 64) : natBits n ≤ maxIntegerBits := by
    have := natBits_le h; unfold maxIntegerBits; omega
  replace h := bind_ok.1 h
  obtain ⟨⟨major, n, after⟩, h1, h⟩ := h
  obtain ⟨rfl, _, hn, _⟩ := readHead_ok h1
  dsimp only at h
  split at h
  · cases h; subst major
    exact ⟨by rw [show ((n : Int)) = Int.ofNat n from rfl, encodeInt, ite_eq_left hn], small hn⟩
  split at h
  · cases h; subst major
    rw [neg_one_sub]
    exact ⟨by rw [encodeInt, ite_eq_left hn], small hn⟩
  split at h
  · rename_i ht
    replace h := bind_ok.1 h
    obtain ⟨⟨m, l, after'⟩, h2, h⟩ := h
    obtain ⟨rfl, lo, hi⟩ := readBignum_ok h2
    obtain ⟨rfl, rfl | rfl⟩ := ht
    · cases h
      exact ⟨by rw [ite_eq_left rfl, show ((m : Int)) = Int.ofNat m from rfl, encodeInt,
        ite_eq_right (by omega), bignum]; simp only [List.append_assoc], hi⟩
    · cases h
      rw [ite_eq_right (by omega), neg_one_sub]
      exact ⟨by rw [encodeInt, ite_eq_right (by omega), bignum]; simp only [List.append_assoc], hi⟩
  · cases h

/-! ### Values -/

mutual
/-- The units a decoder pays for, one number for each non-integer rational, in encoding order. -/
def units : Value → List Nat
  | .num q => if q.den = 1 then [] else [rationalUnits (partLimbs q.num) (partLimbs q.den)]
  | .arr xs => unitsList xs
  | .map es => unitsEntries es
  | .null | .bool _ | .text _ | .bytes _ => []
def unitsList : List Value → List Nat
  | [] => []
  | x :: xs => units x ++ unitsList xs
def unitsEntries : List (String × Value) → List Nat
  | [] => []
  | (_, v) :: es => units v ++ unitsEntries es
end

theorem one_le_length_encode (v : Value) : 1 ≤ (encode v).length := by
  have h1 := one_le_rawNodes v
  have h2 := rawWeight_eq_rawNodes_add_rawPayload v
  have h3 := rawWeight_le_encodedLength v
  rw [encodedLength_eq] at h3; omega

theorem length_le_encodeList : ∀ xs : List Value, xs.length ≤ (encodeList xs).length
  | [] => Nat.le_refl _
  | x :: xs => by
    have := one_le_length_encode x; have := length_le_encodeList xs
    simp only [encodeList, List.length_append, List.length_cons]; omega

theorem length_le_encodeEntries : ∀ es : List (String × Value), 2 * es.length ≤ (encodeEntries es).length
  | [] => Nat.le_refl _
  | (k, v) :: es => by
    have := one_le_length_encode v; have := length_le_encodeEntries es
    have := one_le_headLength k.utf8ByteSize
    simp only [encodeEntries, List.length_append, List.length_cons, length_encodeText]; omega

theorem rat_neg_one_sub (n : Nat) : (-1 - ((n : Int) : Rat)) = ((Int.negSucc n : Int) : Rat) := by
  rw [← neg_one_sub, Rat.intCast_sub]; rfl

theorem rat_of_den_one {q : Rat} (h : q.den = 1) : q = (q.num : Rat) := by
  apply Rat.ext
  · simp
  · simpa using h

section
variable {m : Type → Type} [Monad m] [LawfulMonad m] (pay : Nat → m Unit)

omit [LawfulMonad m] in
theorem lift_ok {α : Type} (a : α) : (liftM (Except.ok a : Except Error α) : Decoder m α) = pure a := rfl

/-- Pays each of `us`, in order. -/
def payAll (us : List Nat) : Decoder m Unit := us.forM (fun u => (liftM (pay u) : Decoder m Unit))

omit [LawfulMonad m] in
theorem payAll_nil : payAll pay [] = pure () := rfl

theorem payAll_append (us vs : List Nat) : payAll pay (us ++ vs) = (do payAll pay us; payAll pay vs) := by
  simp [payAll, List.forM_append]

theorem item_encodeText (d : Nat) (s : String) (r : List UInt8) (h : s.utf8ByteSize < 2 ^ 64) :
    item pay d (encodeText s ++ r) = pure (.text s, r) := by
  rw [encodeText, List.append_assoc, item]
  simp only [readHead_head 3 _ _ (by omega) h (by omega), lift_ok, pure_bind, readText_encode]
  rfl

theorem item_encodeNum (d : Nat) (q : Rat) (r : List UInt8) (hn : bitLength q.num ≤ maxIntegerBits)
    (hd : natBits q.den ≤ maxIntegerBits) :
    item pay d (encodeNum q ++ r) = (do payAll pay (units (.num q)); pure (.num q, r)) := by
  unfold encodeNum units
  split
  · rename_i h1
    rw [payAll_nil, pure_bind]
    have e := rat_of_den_one h1
    cases hq : q.num with
    | ofNat n =>
      rw [hq] at e hn
      simp only [encodeInt]
      split
      · rw [item]
        simp only [readHead_head 0 n r (by omega) (by assumption) (by omega), lift_ok, pure_bind, e]
        rfl
      · simp only [bignum, List.append_assoc]
        rw [item]
        have := readBignum_magnitude .integerTooWide n r (by omega) hn
        rw [List.append_assoc] at this
        simp [readHead_head 6 2 _ (by omega) (by omega) (by omega), lift_ok, readTagged, this, e]
    | negSucc n =>
      rw [hq] at e hn
      simp only [encodeInt]
      split
      · rw [item]
        simp only [readHead_head 1 n r (by omega) (by assumption) (by omega), lift_ok, pure_bind, e, ← rat_neg_one_sub]
        rfl
      · simp only [bignum, List.append_assoc]
        rw [item]
        have := readBignum_magnitude .integerTooWide n r (by omega) hn
        rw [List.append_assoc] at this
        simp [readHead_head 6 3 _ (by omega) (by omega) (by omega), lift_ok, readTagged, this, e, ← rat_neg_one_sub]
  · rename_i h1
    have h0 := q.den_nz
    have h2 := readPart_encodeInt q.num (encodeInt q.den ++ r) hn
    have h3 := readPart_encodeInt q.den r hd
    simp only [List.append_assoc]
    rw [item]
    simp [readHead_head 6 30 _ (by omega) (by omega) (by omega),
      readHead_head 4 2 _ (by omega) (by omega) (by omega), lift_ok, readTagged, h2, h3, payAll]
    have h4 : ¬ (q.den : Int) < 2 := by omega
    have h5 : q.num.natAbs.Coprime q.den ∧ 0 < q.den := ⟨q.reduced, by omega⟩
    simp only [h4, ite_false, dite_eq_left h5, map_eq_pure_bind]

mutual
/-- What the decoder does with a value's encoding, at any depth and whatever follows it. -/
theorem item_encode (d : Nat) (r : List UInt8) : ∀ v : Value, WF v → v.depth + d ≤ maxDepth →
    (encode v).length < 2 ^ 64 → item pay d (encode v ++ r) = (do payAll pay (units v); pure (v, r))
  | .null, _, _, _ => by
    rw [item, show readHead (encode (.null) ++ r) = .ok (7, 22, r) from rfl]; simp [lift_ok, units, payAll_nil]
  | .bool false, _, _, _ => by
    rw [item, show readHead (encode (.bool false) ++ r) = .ok (7, 20, r) from rfl]; simp [lift_ok, units, payAll_nil]
  | .bool true, _, _, _ => by
    rw [item, show readHead (encode (.bool true) ++ r) = .ok (7, 21, r) from rfl]; simp [lift_ok, units, payAll_nil]
  | .num q, h, _, _ => by cases h; exact item_encodeNum pay d q r (by assumption) (by assumption)
  | .text s, _, _, hl => by
    rw [encode, item_encodeText pay d s r (by rw [encode, length_encodeText] at hl; omega), units,
      payAll_nil, pure_bind]
  | .bytes b, _, _, hl => by
    rw [encode, List.length_append] at hl
    rw [encode, List.append_assoc, item]
    simp only [readHead_head 2 b.length _ (by omega) (by omega) (by omega), lift_ok, pure_bind, span_append,
      units, payAll_nil]
    rfl
  | .arr xs, h, hd, hl => by
    cases h with | arr _ hx =>
    rw [encode, List.length_append] at hl
    have := length_le_encodeList xs
    rw [Value.depth] at hd
    rw [encode, List.append_assoc, item, units]
    simp only [readHead_head 4 xs.length _ (by omega) (by omega) (by omega), lift_ok, pure_bind]
    simp [show ¬ (encodeList xs).length + r.length < xs.length by omega, show ¬ maxDepth ≤ d by omega,
      items_encode (d + 1) r xs [] hx (by omega) (by omega)]
  | .map es, h, hd, hl => by
    cases h with | map _ hx hnull ho =>
    rw [encode, List.length_append] at hl
    have := length_le_encodeEntries es
    rw [Value.depth] at hd
    rw [encode, List.append_assoc, item, units]
    simp only [readHead_head 5 es.length _ (by omega) (by omega) (by omega), lift_ok, pure_bind]
    simp [show ¬ (encodeEntries es).length + r.length < 2 * es.length by omega, show ¬ maxDepth ≤ d by omega,
      entries_encode (d + 1) r es [] none hx hnull ho (by simp) (by omega) (by omega)]
theorem items_encode (d : Nat) (r : List UInt8) : ∀ (xs acc : List Value), (∀ x ∈ xs, WF x) →
    Value.depth.depthList xs + d ≤ maxDepth → (encodeList xs).length < 2 ^ 64 →
    items pay d xs.length (encodeList xs ++ r) acc =
      (do payAll pay (unitsList xs); pure (.arr (acc.reverse ++ xs), r))
  | [], acc, _, _, _ => by simp [items, encodeList, unitsList, payAll_nil]
  | x :: xs, acc, h, hd, hl => by
    rw [encodeList, List.length_append] at hl
    rw [Value.depth.depthList] at hd
    rw [encodeList, List.append_assoc, List.length_cons, items,
      item_encode d _ x (h x (by simp)) (by omega) (by omega), unitsList, payAll_append]
    simp [items_encode d r xs (x :: acc) (fun y hy => h y (by simp [hy])) (by omega) (by omega)]
theorem entries_encode (d : Nat) (r : List UInt8) : ∀ (es acc : List (String × Value)) (last : Option String),
    (∀ e ∈ es, WF e.2) → (∀ e ∈ es, e.2 ≠ .null) →
    List.Pairwise (fun a b => lexLt (keyBytes a.1) (keyBytes b.1) = true) es →
    (∀ l ∈ last, ∀ e ∈ es, lexLt (keyBytes l) (keyBytes e.1) = true) →
    Value.depth.depthEntries es + d ≤ maxDepth → (encodeEntries es).length < 2 ^ 64 →
    entries pay d es.length (encodeEntries es ++ r) last acc =
      (do payAll pay (unitsEntries es); pure (.map (acc.reverse ++ es), r))
  | [], acc, _, _, _, _, _, _, _ => by simp [entries, encodeEntries, unitsEntries, payAll_nil]
  | (k, v) :: es, acc, last, h, hnull, ho, hlast, hd, hl => by
    rw [encodeEntries, List.length_append, List.length_append, length_encodeText] at hl
    rw [Value.depth.depthEntries] at hd
    rw [List.pairwise_cons] at ho
    have hk : last.any (fun l => !lexLt (keyBytes l) (keyBytes k)) = false := by
      cases last with
      | none => rfl
      | some l => simp [hlast l rfl (k, v) (by simp)]
    have hv : v ≠ .null := hnull (k, v) (by simp)
    rw [encodeEntries, List.append_assoc, List.append_assoc, List.length_cons, entries,
      item_encodeText pay d k _ (by omega), unitsEntries, payAll_append]
    simp [hk, hv, item_encode d _ v (h (k, v) (by simp)) (by omega) (by omega),
      entries_encode d r es ((k, v) :: acc) (some k) (fun e he => h e (by simp [he]))
        (fun e he => hnull e (by simp [he])) ho.2 (fun l hl e he => by cases hl; exact ho.1 e he)
        (by omega) (by omega)]
end
end

/-! ### The round trip -/

/-- The payment `decode` makes: none. -/
abbrev free : Nat → Id Unit := fun _ => pure ()

theorem payAll_free (us : List Nat) : payAll free us = pure () := by
  induction us with
  | nil => rfl
  | cons u us ih => rw [show u :: us = [u] ++ us from rfl, payAll_append, ih]; rfl

/-- Decoding a canonical value's encoding, in the monad of any caller, pays for the value's non-integer rationals in
encoding order and gives the value. -/
theorem decodePaying_encode {m : Type → Type} [Monad m] [LawfulMonad m] (pay : Nat → m Unit) (v : Value) (h : WF v)
    (hd : v.depth ≤ maxDepth) (hl : (encode v).length ≤ maxEncodedBytes) :
    decodePaying pay (encode v) = (do payAll pay (units v); pure v) := by
  have := item_encode pay 0 [] v h hd (by unfold maxEncodedBytes at hl; omega)
  rw [List.append_nil] at this
  simp [decodePaying, this]

/-- **Round trip.** Decoding a canonical value's encoding gives back that value, for a value the data model
allows (`WF`: numbers at most 33219 bits wide, map keys in order, no null map value; canonical-encoding.md section 1)
nested at most 256 deep (section 2, "Decoders"), whose encoding is within the encoding ceiling, 2^31 - 9 bytes, past
which nothing is encoded (section 2, "The encoding ceiling"). -/
theorem decode_encode (v : Value) (h : WF v) (hd : v.depth ≤ maxDepth) (hl : (encode v).length ≤ maxEncodedBytes) :
    decode (encode v) = .ok v := by
  have := decodePaying_encode free v h hd hl
  rw [payAll_free, pure_bind] at this
  exact this

end Jlvm.Cbor

#print axioms Jlvm.Cbor.decode_encode
