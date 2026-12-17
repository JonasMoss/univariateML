module

public import Asymptotics.Families.EdgeLineMomentFamilies
import all Asymptotics.Families.EdgeSDRatio
import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false

/-! # Positive derivative of the standardized mean

The moment ratio J / H² splits into an elementary factor with strictly
negative derivative and an antitone remainder. Gamma recurrence removes
the first two Euler factors for GED and the first for Student. The
remaining factors satisfy the same comparison as the original product.

## Deviations

Both moments must exist and the shape must be finite. For Student this
requires strictly more than two degrees of freedom.
-/

public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {v : ℝ}

private theorem shift_spread {x t : ℝ} (hx : 0 < x) (ht : 0 < t) :
    gammaSpread x t = (1 + t ^ 2 / (x * (x + t + t))) * gammaSpread (x + 1) t := by
  unfold gammaSpread
  rw [show x + 1 + t = x + t + 1 by ring, show x + t + 1 + t = x + t + t + 1 by ring,
    Gamma_add_one (by positivity), Gamma_add_one (by positivity), Gamma_add_one (by positivity)]
  field_simp
  ring

private theorem decreasing_ratio {μ : ℝ → Measure ℝ} {m : ℝ} {p : ℝ → ℝ} {d : ℝ}
    (hv : m < v) (hh : 0 < halfMean μ v) (hg : 0 < halfVar μ v)
    (hh' : ContDiffAt ℝ 2 (halfMean μ) v) (hj' : ContDiffAt ℝ 2 (halfSecond μ) v)
    (hp : 0 < p v) (hd : HasDerivAt p d v) (hd' : d < 0)
    (ha : AntitoneOn (fun u ↦ halfSecond μ u / halfMean μ u ^ 2 / p u) (Ioi m)) :
    0 < deriv (fun u ↦ halfMean μ u / sqrt (halfVar μ u)) v := by
  let R (u : ℝ) := halfMean μ u / sqrt (halfVar μ u)
  let F (u : ℝ) := halfSecond μ u / halfMean μ u ^ 2
  have hvar : ContDiffAt ℝ 2 (halfVar μ) v := hj'.sub (hh'.pow 2)
  have hr : 0 < R v := div_pos hh (sqrt_pos.mpr hg)
  have hf : 0 < F v := by
    unfold halfVar at hg
    exact div_pos (by linarith [sq_nonneg (halfMean μ v)]) (sq_pos_of_pos hh)
  have hR : DifferentiableAt ℝ R v := by
    exact (hh'.div (hvar.sqrt hg.ne') (sqrt_pos.mpr hg).ne').differentiableAt (by norm_num)
  have he : F =ᶠ[𝓝 v] (fun u ↦ 1 + (R u ^ 2)⁻¹) := by
    filter_upwards [hh'.continuousAt.eventually (lt_mem_nhds hh),
      hvar.continuousAt.eventually (lt_mem_nhds hg)] with u hu hu'
    unfold F R
    rw [div_pow, sq_sqrt hu'.le, inv_div, halfVar]
    field_simp
    ring
  have hF := HasDerivAt.congr_of_eventuallyEq
    (((hR.hasDerivAt.fun_pow 2).fun_inv (sq_pos_of_pos hr).ne').const_add 1) he
  have hb := ha.derivWithin_nonpos (x := v)
  change derivWithin (fun u ↦ F u / p u) _ _ ≤ 0 at hb
  rw [derivWithin_of_mem_nhds (Ioi_mem_nhds hv), (hF.fun_div hd hp.ne').deriv,
    div_le_iff₀ (sq_pos_of_pos hp), zero_mul] at hb
  by_contra! hn
  change deriv R v ≤ 0 at hn
  have h₁ : 0 ≤ -((↑(2 : ℕ) : ℝ) * R v ^ (2 - 1 : ℕ) * deriv R v) / (R v ^ 2) ^ 2 :=
    div_nonneg (neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos (by positivity) hn))
      (sq_nonneg _)
  exact (not_le_of_gt (sub_pos.mpr ((mul_neg_of_pos_of_neg hf hd').trans_le
    (mul_nonneg h₁ hp.le)))) hb

private noncomputable def step (x u : ℝ) := 1 + ((u + x) * (u + x + 2))⁻¹

private theorem step_deriv {x : ℝ} (hx : 0 < v + x) :
    0 < step x v ∧ ∃ d < 0, HasDerivAt (step x) d v := by
  have h := (hasDerivAt_id' v).add_const x
  have hp : 0 < (v + x) * (v + x + 2) := by positivity
  refine ⟨by unfold step; positivity, _, ?_,
    (((h.fun_mul (h.add_const 2)).fun_inv hp.ne').const_add 1)⟩
  exact div_neg_of_neg_of_pos (neg_neg_of_pos (by positivity)) (sq_pos_of_pos hp)

private theorem power_rem (hv : 0 < v) :
    halfSecond powerHalf v / halfMean powerHalf v ^ 2 / step 1 v =
      4 / 3 * gammaSpread (1 / v + 1 + 1) (1 / v) := by
  have hp : 0 < 1 / v := by positivity
  have hs := (step_deriv (show 0 < v + 1 by positivity)).1
  have he₀ : 1 + (1 / v) ^ 2 / (1 / v * (1 / v + 1 / v + 1 / v)) = 4 / 3 := by
    field_simp
    ring
  have he₁ : 1 + (1 / v) ^ 2 / ((1 / v + 1) * (1 / v + 1 + 1 / v + 1 / v)) = step 1 v := by
    unfold step
    field_simp
    ring
  change (∫ x, x ^ 2 ∂powerHalf v) / (∫ x, x ∂powerHalf v) ^ 2 / _ = _
  unfold powerHalf
  rw [power_ratio hv, shift_spread hp hp, shift_spread (add_pos hp one_pos) hp, he₀, he₁]
  field_simp

theorem power_both_ratio_deriv (hv : 0 < v) :
    0 < deriv (fun u ↦ halfMean powerHalf u / sqrt (halfVar powerHalf u)) v := by
  obtain ⟨hp, d, hd, he⟩ := step_deriv (show 0 < v + 1 by positivity)
  apply decreasing_ratio (μ := powerHalf) hv (power_mean_pos hv) (power_variance_pos hv)
    (power_halfMean_smooth hv) (power_halfSecond_smooth hv) hp he hd
  intro u hu w hw h
  rcases h.eq_or_lt with rfl | h
  · exact le_rfl
  change 0 < u at hu
  change 0 < w at hw
  dsimp only
  rw [power_rem hu, power_rem hw]
  have ht := one_div_lt_one_div_of_lt hu h
  apply le_of_lt
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply gammaSpread_lt (by positivity) (by positivity) (by positivity) (by positivity)
  · intro k
    linarith only [mul_le_mul_of_nonneg_right ht.le (Nat.cast_nonneg k), ht]
  linarith only [ht]

private theorem student_rem (hv : 2 < v) :
    halfSecond studentHalf v / halfMean studentHalf v ^ 2 / step (-2) v =
      π / 2 * gammaSpread ((v - 2) / 2 + 1) (1 / 2) := by
  have hp := half_pos (sub_pos.mpr hv)
  have hs := (step_deriv (show 0 < v + -2 by linarith)).1
  have he : 1 + (1 / 2 : ℝ) ^ 2 / ((v - 2) / 2 * ((v - 2) / 2 + 1 / 2 + 1 / 2)) =
      step (-2) v := by
    unfold step
    rw [← sub_eq_add_neg, sub_add_cancel]
    have h : 0 < v := by linarith
    have h' := sub_pos.mpr hv
    field_simp
    ring
  change (∫ x, x ^ 2 ∂studentHalf v) / (∫ x, x ∂studentHalf v) ^ 2 / _ = _
  unfold studentHalf
  rw [student_ratio hv, shift_spread hp (half_pos one_pos), he]
  field_simp

theorem student_both_ratio_deriv (hv : 2 < v) :
    0 < deriv (fun u ↦ halfMean studentHalf u / sqrt (halfVar studentHalf u)) v := by
  obtain ⟨hp, d, hd, he⟩ := step_deriv (show 0 < v + -2 by linarith)
  have hv' : 1 < v := by linarith
  apply decreasing_ratio (μ := studentHalf) hv (student_halfMean_pos hv') (student_variance_pos hv)
    (student_halfMean_smooth hv') (student_halfSecond_smooth hv) hp he hd
  intro u hu w hw h
  rcases h.eq_or_lt with rfl | h
  · exact le_rfl
  change 2 < u at hu
  change 2 < w at hw
  dsimp only
  rw [student_rem hu, student_rem hw]
  apply le_of_lt
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply gammaSpread_lt (by linarith) (by norm_num) (by linarith) (by norm_num)
  · intro k
    linarith only [h]
  linarith only [h]

end Asymptotics.ThinEdge
