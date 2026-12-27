module

public import Asymptotics.Families.FKMLPivotInfo
public import Asymptotics.Families.FKMLPivotNet
import all Asymptotics.Families.FKMLShiftCore
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact FKML Taylor expansion along fast-shape paths

## Deviations
Issue #114. Location or scale moves with the fractional shape.
The core approximation concerns the log likelihood after removing
its linear term in the ambient coordinates.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def pivotCut (k : Bool) (q : Chart) (d m x p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (pivotStep k q.2.1 m x)) p

private theorem pivot_form (v u : ScoreSpace) (H : Curvature) {J ε : ℝ} (he : 0 < ε)
    (h : |⟪H u, u⟫ + J| < ε) :
    ∃ K > (0 : ℝ), ∀ m x : ℝ,
      |⟪H (m • v + x • u), m • v + x • u⟫ + J * x ^ 2| ≤ K * m ^ 2 + 2 * ε * x ^ 2 := by
  let A := ⟪H v, u⟫ + ⟪H u, v⟫
  let B := ⟪H v, v⟫
  refine ⟨|B| + A ^ 2 / ε + 1, by positivity, fun m x ↦ ?_⟩
  have h₁ := abs_le.mp (mixed_term he A m x)
  have h₂ := mul_le_mul_of_nonneg_right (abs_le.mp h.le).1 (sq_nonneg x)
  have h₃ := mul_le_mul_of_nonneg_right (abs_le.mp h.le).2 (sq_nonneg x)
  have h₄ := mul_le_mul_of_nonneg_right (neg_le_abs B) (sq_nonneg m)
  have h₅ := mul_le_mul_of_nonneg_right (le_abs_self B) (sq_nonneg m)
  simp only [map_add, map_smul, inner_add_left, inner_add_right,
    real_inner_smul_left, real_inner_smul_right, abs_le]
  unfold A B at *
  constructor <;> linarith only [h₁, h₂, h₃, h₄, h₅, sq_nonneg m]

private theorem step_cost (k : Bool) {t K m x ε : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hK : 0 < K) (he : 0 < ε) (hm : |m| ≤ 1 / 4) (hx : |x| ≤ 1 / 4)
    (hx' : |x| ≤ √(ε / (1024 * K))) :
    K * (pivotA k t m + pivotB k t x) ^ 2 ≤ 200 * K * m ^ 2 + ε / 2 * x ^ 2 := by
  have h := pivotStep_sub k ht hm hx
  have hu : ‖pivotUnit k‖ = 1 := by cases k <;> simp [pivotUnit, scaleAxisSS, locAxis]
  rw [pivotStep_decomp, add_sub_cancel_right, norm_smul, hu, mul_one, norm_eq_abs] at h
  have hs := pow_le_pow_left₀ (abs_nonneg _) h 2
  rw [sq_abs] at hs
  have hsq : (pivotA k t m + pivotB k t x) ^ 2 ≤ 200 * m ^ 2 + 512 * x ^ 2 * x ^ 2 := by
    linarith only [hs, sq_nonneg (10 * |m| - 16 * x ^ 2), sq_abs m]
  have h' := pow_le_pow_left₀ (abs_nonneg _) hx' 2
  rw [sq_abs, sq_sqrt (by positivity), le_div_iff₀ (by positivity)] at h'
  linarith only [mul_le_mul_of_nonneg_left hsq hK.le,
    mul_le_mul_of_nonneg_right h' (sq_nonneg x)]

theorem pivot_core (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), r ≤ 1 / 2 ∧ ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m x : ℝ, |m| ≤ r → |x| ≤ r →
        |(∑ i ∈ Finset.range n, pivotCut k q t m x (s.obs i w)) +
          n * pivotInfo k q.2.1 q.2.2 * x ^ 2 / 2| ≤ n * (K * m ^ 2 + ε * x ^ 2) := by
  have he' : 0 < ε / 4 := by positivity
  have he'' : 0 < ε / 800 := by positivity
  obtain ⟨t, hp, htd, hj⟩ := pivot_choose_core k hq.1 ht hr hd he'
  change |⟪_, _⟫ + (∫ p, pivotScore k q.2.1 q.2.2 p ^ 2 ∂unitLaw)| < ε / 4 at hj
  rw [← pivotInfo_eq k ht hr] at hj
  obtain ⟨K, hK, H⟩ := pivot_form (pivotUnit k) _ _ he' hj
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  obtain ⟨r, hpos, hc⟩ := central_uniform s hq.1 isCompact_Icc hsub he''
  refine ⟨t, hp, htd, min (1 / 4) (min (r / 20) (√(ε / (1024 * K)))), by positivity,
    (min_le_left _ _).trans (by norm_num), 200 * K + ε, by positivity, ?_⟩
  filter_upwards [hc] with w hw
  filter_upwards [hw, eventually_gt_atTop (0 : ℕ)] with n hn hn0 m x hm hx
  simp only [le_min_iff] at hm hx
  have hv := pivotStep_norm k ht hm.1 hx.1
  have hc' := hn (pivotStep k q.2.1 m x) (hv.trans (by linarith [hm.2.1, hx.2.1]))
  have hsq := pow_le_pow_left₀ (norm_nonneg _) hv 2
  have hsq' : ‖pivotStep k q.2.1 m x‖ ^ 2 ≤ 200 * (m ^ 2 + x ^ 2) := by
    linarith only [hsq, sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]
  have h₂ := abs_le.mp (hc'.trans (mul_le_mul_of_nonneg_left hsq' he''.le))
  have hcost := step_cost k ht hK he hm.1 hx.1 hx.2.2
  have h₃ := abs_le.mp ((H (pivotA k q.2.1 m + pivotB k q.2.1 x) x).trans
    (add_le_add_left hcost _))
  rw [← pivotStep_decomp] at h₃
  have heq : (∑ i ∈ Finset.range n, pivotCut k q t m x (s.obs i w)) =
      n * (centralError s q (core t) n w (pivotStep k q.2.1 m x) +
        ⟪centerMean q (core t) (pivotStep k q.2.1 m x), pivotStep k q.2.1 m x⟫ / 2) := by
    rw [eq_sub_iff_add_eq'.mpr (split_sum (q := q) s hn0 w (pivotStep k q.2.1 m x) t).symm,
      ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : s.obs i w ∈ core t <;> simp [pivotCut, outside, h]
  rw [heq, abs_le]
  unfold core at h₃ ⊢
  have hn' := Nat.cast_nonneg (α := ℝ) n
  constructor <;> linarith only [mul_le_mul_of_nonneg_left h₂.1 hn',
    mul_le_mul_of_nonneg_left h₂.2 hn', mul_le_mul_of_nonneg_left h₃.1 hn',
    mul_le_mul_of_nonneg_left h₃.2 hn', show 0 ≤ (n:ℝ) * K * m ^ 2 by positivity,
    show 0 ≤ (n:ℝ) * ε * m ^ 2 by positivity, show 0 ≤ (n:ℝ) * ε * x ^ 2 by positivity]

end Asymptotics.FKMLMixed
