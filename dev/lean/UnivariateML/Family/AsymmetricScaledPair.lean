module

public import UnivariateML.Family.AsymmetricGeneralPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two close excesses with held shapes

Compute the difference of the excesses exactly. Dividing it by the larger
and smaller excess respectively bounds the log gap from below and above.
This retains relative accuracy even when both excesses round to one.
Equal shapes use squared scale cuts. Unequal shapes use the response zero.

## Deviations
A sufficient test for two distinct positive excesses and positive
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

def drift (A B : ℚ) (K : Box) : ℚ := max (A / B) (B / A) / K.lo

def shifted (x y e : ℚ) : Box := ⟨min x y * (1-e), max x y / (1-e)⟩

-- The response vanishes at log(B/A). The two endpoint responses
-- straddle zero, bounding the displacement from the log range.
private theorem shifted_has {A B x y : ℚ} {K : Box} {s k h : ℝ}
    (ha : 0 < A) (hb : 0 < B) (hx : 0 < x) (hy : 0 < y) (hs : 0 < s)
    (hh : 0 < h) (pk : 0 < K.lo) (bk : K.Has k) (small : drift A B K < 1)
    (plus : psi A B (k * (max (log x) (log y) - log s)) = 1 / h)
    (minus : psi A B (k * (min (log x) (log y) - log s)) = -(1 / h)) :
    (shifted x y (drift A B K)).Has s := by
  have a : (0 : ℝ) < A := Rat.cast_pos.mpr ha
  have b : (0 : ℝ) < B := Rat.cast_pos.mpr hb
  have px : (0 : ℝ) < x := Rat.cast_pos.mpr hx
  have py : (0 : ℝ) < y := Rat.cast_pos.mpr hy
  have zero : psi A B (log (B/A)) = 0 := by
    rw [psi_eq, exp_log (div_pos b a), mul_div_cancel₀ _ a.ne', sub_self, zero_div]
  have l := (psi_strict a b).lt_iff_lt.mp
    (show psi A B (k * (min (log x) (log y) - log s)) < psi A B (log (B/A)) by
      rw [zero, minus]; exact neg_neg_of_pos (by positivity))
  have r := (psi_strict a b).lt_iff_lt.mp
    (show psi A B (log (B/A)) < psi A B (k * (max (log x) (log y) - log s)) by
      rw [zero, plus]; positivity)
  let e : ℝ := drift A B K
  have pe : 0 < (K.lo : ℝ) := Rat.cast_pos.mpr pk
  have hk := pe.trans_le bk.1
  have cap : max ((A : ℝ)/B) ((B : ℝ)/A) ≤ k * e := by
    simp only [e, drift, Rat.cast_div, Rat.cast_max]
    rw [mul_div_assoc', le_div_iff₀ pe, mul_comm k]
    exact mul_le_mul_of_nonneg_left bk.1 (by positivity)
  have ll := log_le_sub_one_of_pos (div_pos b a)
  have rr := log_le_sub_one_of_pos (div_pos a b)
  rw [← inv_div, log_inv, inv_div] at rr
  have low : min (log x) (log y) - log s ≤ e :=
    le_of_mul_le_mul_left (by linarith [(le_max_right _ _).trans cap]) hk
  have high : log s - max (log x) (log y) ≤ e :=
    le_of_mul_le_mul_left (by linarith [(le_max_left _ _).trans cap]) hk
  have ep : 0 < 1 - e := sub_pos.mpr (by exact_mod_cast small : (drift A B K : ℝ) < 1)
  have hlog := log_le_sub_one_of_pos ep
  have ml := lt_min px py
  have mh : (0 : ℝ) < max (x : ℝ) y := px.trans_le (le_max_left _ _)
  have lm : log (min (x : ℝ) y) ≤ min (log x) (log y) :=
    le_min (log_le_log ml (min_le_left _ _)) (log_le_log ml (min_le_right _ _))
  have hm : max (log x) (log y) ≤ log (max (x : ℝ) y) :=
    max_le (log_le_log px (le_max_left _ _)) (log_le_log py (le_max_right _ _))
  simp only [shifted, Box.Has, Set.mem_Icc, Rat.cast_mul, Rat.cast_sub, Rat.cast_one,
    Rat.cast_min, Rat.cast_max, Rat.cast_div]
  change min (x : ℝ) y * (1-e) ≤ s ∧ s ≤ max (x : ℝ) y / (1-e)
  constructor
  · apply (log_le_log_iff (mul_pos (lt_min px py) ep) hs).mp
    rw [log_mul (lt_min px py).ne' ep.ne']
    linarith
  · have pm := mh
    apply (log_le_log_iff hs (div_pos pm ep)).mp
    rw [log_div pm.ne' ep.ne']
    linarith

def Scaled (f : Model) (xs : Fin 2 → ℕ) (H : Box) (a b : ℕ) :=
  let x := rational (xs 0) - f.threshold
  let y := rational (xs 1) - f.threshold
  let d := half (gapBox x y)
  (∀ i, finite (xs i)) ∧ 0 < x ∧ 0 < y ∧ x ≠ y ∧
  0 < f.lower ∧ 0 < f.upper ∧ Check f.upper f.lower H ∧
  0 < d.lo ∧ finite a ∧ Fits (product H (inverse d)) a ∧
  finite b ∧
    if f.upper = f.lower then SquareFits (x * y) b
    else
      let K := product H (inverse d)
      let e := drift f.upper f.lower K
      0 < K.lo ∧ e < 1 ∧ Fits (shifted x y e) b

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
  obtain ⟨fin, x0, x1, diffx, hb, ha, chk, pd, fa, fp, fb, fs⟩ := h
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
  refine ⟨fin, p, hp, hm, hu, fits_correct fa fp bk, ?_⟩
  split at fs
  case isFalse =>
    obtain ⟨pk, small, fit⟩ := fs
    apply fits_correct fb fit
    apply shifted_has ha hb x0 x1 hp.2 hh pk bk small
    · simpa only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational, one_div] using plus
    · simpa only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational, one_div] using minus
  rename_i eq
  refine square_rounds fb hp.2 ?_ fs
  simp only [eq, ite_true, min_add_max] at hc
  have hlog : log (p.2 ^ 2) = z 0 + z 1 := by
    rw [log_pow, Nat.cast_ofNat, hc]
    ring
  apply log_injOn_pos (pow_pos (show 0 < p.2 from hp.2) 2)
    (Rat.cast_pos.mpr (mul_pos x0 x1))
  rw [hlog, Rat.cast_mul, log_mul (Rat.cast_pos.mpr x0).ne' (Rat.cast_pos.mpr x1).ne']
  simp only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational]

end UnivariateML.AsymmetricLogistic.Pair
