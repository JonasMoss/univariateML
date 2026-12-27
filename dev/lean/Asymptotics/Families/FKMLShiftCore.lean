module

public import Asymptotics.Families.FKMLShiftData
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Interior likelihood with one slow FKML shape and a unit direction

## Deviations
Issue #114. The central interval excludes both tails. Only the slow
direction of its integrated Hessian is required to converge.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def cut (q : Chart) (d m x p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (stepLS m x)) p

def axisStep (v : ScoreSpace) (m x : ℝ) := m • v + x • slowAxis

def axisCut (v : ScoreSpace) (q : Chart) (d m x p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (axisStep v m x)) p

private theorem mixed_term {ε : ℝ} (he : 0 < ε) (A m x : ℝ) :
    |A * m * x| ≤ A ^ 2 / ε * m ^ 2 + ε * x ^ 2 := by
  rw [abs_le]
  constructor <;> apply le_of_mul_le_mul_left _ he <;> field_simp <;>
    nlinarith [sq_nonneg (A*m - ε*x), sq_nonneg (A*m + ε*x), sq_nonneg (A*m), sq_nonneg (ε*x)]

private theorem central_form (v : ScoreSpace) (H : Curvature) {J ε : ℝ} (he : 0 < ε)
    (h : |⟪H slowAxis, slowAxis⟫ + J| < ε) :
    ∃ K > (0 : ℝ), ∀ m x : ℝ,
      |⟪H (axisStep v m x), axisStep v m x⟫ + J * x ^ 2| ≤ K * m ^ 2 + 2 * ε * x ^ 2 := by
  let A := ⟪H v, slowAxis⟫ + ⟪H slowAxis, v⟫
  let B := ⟪H v, v⟫
  refine ⟨|B| + A ^ 2 / ε + 1, by positivity, fun m x ↦ ?_⟩
  have h₁ := abs_le.mp (mixed_term he A m x)
  have h₂ := mul_le_mul_of_nonneg_right (abs_le.mp h.le).1 (sq_nonneg x)
  have h₃ := mul_le_mul_of_nonneg_right (abs_le.mp h.le).2 (sq_nonneg x)
  have h₄ := mul_le_mul_of_nonneg_right (neg_le_abs B) (sq_nonneg m)
  have h₅ := mul_le_mul_of_nonneg_right (le_abs_self B) (sq_nonneg m)
  simp only [axisStep, map_add, map_smul, inner_add_left, inner_add_right,
    real_inner_smul_left, real_inner_smul_right, abs_le]
  unfold A B at *
  constructor <;> linarith only [h₁, h₂, h₃, h₄, h₅, sq_nonneg m]

theorem central_axis (v : ScoreSpace) (hv : ‖v‖ = 1) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m x : ℝ, |m| ≤ r → |x| ≤ r →
        |(∑ i ∈ Finset.range n, axisCut v q t m x (s.obs i w)) +
          n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2| ≤ n * (K * m ^ 2 + ε * x ^ 2) := by
  have he' : 0 < ε / 4 := by positivity
  obtain ⟨t, hp, ht, hj⟩ := slow_choose_core hq.1 ht hr hd he'
  rw [slow_variance ‹q.2.1 ∈ Ioo (1 / 2 : ℝ) 1› hr] at hj
  obtain ⟨K, hK, H⟩ := central_form v _ he' hj
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  obtain ⟨r, hpos, hc⟩ := central_uniform s hq.1 isCompact_Icc hsub he'
  refine ⟨t, hp, ht, r / 2, by positivity, K + ε, by positivity, ?_⟩
  filter_upwards [hc] with w hw
  filter_upwards [hw, eventually_gt_atTop (0 : ℕ)] with n hn hn0 m x hm hx
  have hv' : ‖axisStep v m x‖ ≤ |m| + |x| := by
    simpa [axisStep, norm_smul, norm_slowAxis, hv] using norm_add_le (m • v) (x • slowAxis)
  have hc' := hn (axisStep v m x) (hv'.trans (by linarith))
  have hsq := pow_le_pow_left₀ (norm_nonneg _) hv' 2
  have hsq' : ‖axisStep v m x‖ ^ 2 ≤ 2 * (m ^ 2 + x ^ 2) := by
    nlinarith [sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]
  have h₂ := abs_le.mp (hc'.trans (mul_le_mul_of_nonneg_left hsq' he'.le))
  have h₃ := abs_le.mp (H m x)
  have heq : (∑ i ∈ Finset.range n, axisCut v q t m x (s.obs i w)) =
      n * (centralError s q (core t) n w (axisStep v m x) +
        ⟪centerMean q (core t) (axisStep v m x), axisStep v m x⟫ / 2) := by
    rw [eq_sub_iff_add_eq'.mpr (split_sum (q := q) s hn0 w (axisStep v m x) t).symm,
      ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : s.obs i w ∈ core t <;> simp [axisCut, outside, h]
  rw [heq, abs_le]
  unfold core at h₃ ⊢
  have hn' := Nat.cast_nonneg (α := ℝ) n
  constructor <;> linarith only [mul_le_mul_of_nonneg_left h₂.1 hn',
    mul_le_mul_of_nonneg_left h₂.2 hn', mul_le_mul_of_nonneg_left h₃.1 hn',
    mul_le_mul_of_nonneg_left h₃.2 hn', show 0 ≤ (n:ℝ) * K * m ^ 2 by positivity,
    show 0 ≤ (n:ℝ) * ε * m ^ 2 by positivity, show 0 ≤ (n:ℝ) * ε * x ^ 2 by positivity]

theorem central_ls (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m x : ℝ, |m| ≤ r → |x| ≤ r →
        |(∑ i ∈ Finset.range n, cut q t m x (s.obs i w)) +
          n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2| ≤ n * (K * m ^ 2 + ε * x ^ 2) := by
  exact central_axis locAxis (by simp [locAxis]) s hq ht hr hd he

end Asymptotics.FKMLMixed
