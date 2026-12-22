module

public import UnivariateML.Family.AsymmetricGeneralPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two close excesses with equal held shapes

Compute the difference of the excesses exactly. Dividing it by the larger
and smaller excess respectively bounds the log gap from below and above.
This retains relative accuracy even when both excesses round to one.
Compare the exact squared scale with the squared binary64 rounding cuts.

## Deviations
A sufficient test for two distinct positive excesses and equal positive
shapes. Both outputs must be finite and the scale cuts nonnegative.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open Weibull.Check (rational cast_rational lowerCut upperCut)

def gapBox (x y : ℚ) : Box :=
  let u := min x y
  let v := max x y
  ⟨(v - u) / v, (v - u) / u⟩

private theorem gap_has {x y : ℚ} (hx : 0 < x) (hy : 0 < y) :
    (gapBox x y).Has (max (log x) (log y) - min (log x) (log y)) := by
  have ordered {u v : ℚ} (hu : 0 < u) (huv : u ≤ v) :
      (gapBox u v).Has (max (log u) (log v) - min (log u) (log v)) := by
    have pu : (0 : ℝ) < u := Rat.cast_pos.mpr hu
    have pv : (0 : ℝ) < v := Rat.cast_pos.mpr (hu.trans_le huv)
    have le := log_le_log pu (Rat.cast_le.mpr huv)
    have h₁ := log_le_sub_one_of_pos (div_pos pu pv)
    have h₂ := log_le_sub_one_of_pos (div_pos pv pu)
    rw [log_div pu.ne' pv.ne'] at h₁
    rw [log_div pv.ne' pu.ne'] at h₂
    simp only [gapBox, Box.Has, Set.mem_Icc, min_eq_left huv, max_eq_right huv,
      min_eq_left le, max_eq_right le, Rat.cast_div, Rat.cast_sub, sub_div,
      div_self pu.ne', div_self pv.ne']
    constructor <;> linarith
  rcases le_total x y with h | h
  · exact ordered hx h
  · simpa only [gapBox, min_comm y x, max_comm y x, min_comm (log y) (log x),
      max_comm (log y) (log x)] using ordered hy h

def SquareFits (q : ℚ) (b : ℕ) :=
  0 ≤ lowerCut b ∧ 0 ≤ upperCut b ∧
  (lowerCut b ^ 2 < q ∨ lowerCut b ^ 2 = q ∧ mag b % 2 = 0) ∧
  (q < upperCut b ^ 2 ∨ q = upperCut b ^ 2 ∧ ownsRight b)

instance (q : ℚ) (b : ℕ) : Decidable (SquareFits q b) := by
  unfold SquareFits ownsRight
  infer_instance

private theorem square_rounds {q : ℚ} {b : ℕ} {s : ℝ} (fb : finite b)
    (hs : 0 < s) (he : s ^ 2 = q) (test : SquareFits q b) : rounds s b := by
  obtain ⟨pl, pu, hl, hu⟩ := test
  have l : (0 : ℝ) ≤ lowerCut b := Rat.cast_nonneg.mpr pl
  have u : (0 : ℝ) ≤ upperCut b := Rat.cast_nonneg.mpr pu
  apply signed_cell fb
  have left_eq : (lowerCut b : ℝ) = left b * unit := by
    unfold lowerCut unit
    push_cast
    rfl
  have right_eq : (upperCut b : ℝ) = right b * unit := by
    unfold upperCut unit
    push_cast
    rfl
  rw [← left_eq, ← right_eq]
  constructor
  · rcases hl with h | ⟨h, even⟩
    · have lt : (lowerCut b : ℝ) ^ 2 < q := by exact_mod_cast h
      exact Or.inl (by nlinarith)
    · have eq : (lowerCut b : ℝ) ^ 2 = q := by exact_mod_cast h
      exact Or.inr ⟨by nlinarith, even⟩
  · rcases hu with h | ⟨h, even⟩
    · have lt : (q : ℝ) < (upperCut b : ℝ) ^ 2 := by exact_mod_cast h
      exact Or.inl (by nlinarith)
    · have eq : (q : ℝ) = (upperCut b : ℝ) ^ 2 := by exact_mod_cast h
      exact Or.inr ⟨by nlinarith, even⟩

def Scaled (f : Model) (xs : Fin 2 → ℕ) (H : Box) (a b : ℕ) :=
  let x := rational (xs 0) - f.threshold
  let y := rational (xs 1) - f.threshold
  let d := half (gapBox x y)
  (∀ i, finite (xs i)) ∧ 0 < x ∧ 0 < y ∧ x ≠ y ∧
  f.upper = f.lower ∧ 0 < f.upper ∧ Check f.upper f.lower H ∧
  0 < d.lo ∧ finite a ∧ Fits (product H (inverse d)) a ∧
  finite b ∧ SquareFits (x * y) b

instance (f : Model) (xs : Fin 2 → ℕ) (H : Box) (a b : ℕ) :
    Decidable (Scaled f xs H a b) := by
  unfold Scaled finite
  infer_instance

theorem scaled_certified {f : Model} {xs : Fin 2 → ℕ} {H : Box} {a b : ℕ}
    (h : Scaled f xs H a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨fin, x0, x1, diffx, eq, ha, chk, pd, fa, fp, fb, fs⟩ := h
  have hb : 0 < f.lower := eq ▸ ha
  have hx (i : Fin 2) : (f.threshold : ℝ) < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    apply Rat.cast_lt.mpr
    fin_cases i
    · exact sub_pos.mp x0
    · exact sub_pos.mp x1
  have ne : (decode ∘ xs) 0 ≠ (decode ∘ xs) 1 := by
    simp only [Function.comp_apply, ← cast_rational, ne_eq, Rat.cast_inj]
    exact fun he ↦ diffx (congrArg (· - f.threshold) he)
  let z := logs f (decode ∘ xs)
  have nz : z 0 ≠ z 1 := by
    intro he
    exact ne (sub_left_inj.mp (log_injOn_pos (sub_pos.mpr (hx 0)) (sub_pos.mpr (hx 1)) he))
  have d : (half (gapBox (rational (xs 0) - f.threshold)
      (rational (xs 1) - f.threshold))).Has ((max (z 0) (z 1) - min (z 0) (z 1)) / 2) := by
    simpa only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational] using
      half_has (gap_has x0 x1)
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx ⟨0, 1, ne⟩ ha hb
  have scores := general_pair_scores nz ht
  simp only [transform, inv_inv] at scores
  obtain ⟨hh, plus, minus⟩ := scores
  have hc := general_pair_location (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)
    (show 0 < p.1 from hp.1) plus minus
  rw [one_div] at plus minus
  have bh := checked ha hb hh plus minus (by ring) chk
  have pos := (Rat.cast_pos.mpr pd).trans_le d.1
  have bk := product_has bh (inverse_has pd d)
  rw [mul_inv_cancel_right₀ pos.ne'] at bk
  refine ⟨fin, p, hp, hm, hu, fits_correct fa fp bk, square_rounds fb hp.2 ?_ fs⟩
  simp only [eq, ite_true, min_add_max] at hc
  have hlog : log (p.2 ^ 2) = z 0 + z 1 := by
    rw [log_pow, Nat.cast_ofNat, hc]
    ring
  apply log_injOn_pos (pow_pos (show 0 < p.2 from hp.2) 2)
    (Rat.cast_pos.mpr (mul_pos x0 x1))
  rw [hlog, Rat.cast_mul, log_mul (Rat.cast_pos.mpr x0).ne' (Rat.cast_pos.mpr x1).ne']
  simp only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational]

end UnivariateML.AsymmetricLogistic.Pair
