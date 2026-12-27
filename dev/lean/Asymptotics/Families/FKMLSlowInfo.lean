module

public import Asymptotics.Families.FKMLSlowTails
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Directional information identity for the slower FKML shape

## Deviations
Issue #114. The varying coordinate is the right shape below one half.
The left fractional endpoint stays fixed. Integrability is directional
and concerns the ambient derivative also at the lower shape constraint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p : ℝ} (hs : 0 < q.1.2)
  (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))

private theorem axis_bound (hp : p ∈ Ioo (0 : ℝ) 1) (hs : 0 < q.1.2)
    {B : ℝ} (hr : ∀ᶠ t : ℝ in 𝓝 0, |residual q (t • slowAxis) p| ≤ t ^ 2 * B) :
    |⟪jointHessian q (0, p) slowAxis, slowAxis⟫| ≤ 2 * B := by
  apply le_of_forall_pos_le_add
  intro ε he
  have hc : Tendsto (fun t : ℝ ↦ t • slowAxis) (𝓝[>] 0) (𝓝 0) := by
    simpa using (show Continuous (fun t : ℝ ↦ t • slowAxis) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  obtain ⟨t, ht, h₁, h₂⟩ := ((eventually_mem_nhdsWithin).and
    ((hr.filter_mono nhdsWithin_le_nhds).and
      (hc.eventually (observation_taylor hs hp (half_pos he))))).exists
  have ht' : 0 < t := ht
  rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← sq,
    norm_smul, Real.norm_of_nonneg ht'.le, norm_slowAxis, mul_one] at h₂
  apply le_of_mul_le_mul_left _ (sq_pos_of_pos ht')
  rw [← abs_of_pos (sq_pos_of_pos ht'), ← abs_mul, abs_of_pos (sq_pos_of_pos ht')]
  rw [abs_le] at h₁ h₂ ⊢
  constructor <;> linarith only [h₁, h₂]

include hs ha hb
private theorem slow_flux_limits :
    Tendsto (flux q slowAxis) (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (flux q slowAxis) (𝓝[<] 1) (𝓝 0) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) hb.2)
  obtain ⟨hc0, hcb⟩ := max_lt_iff.mp hc
  obtain ⟨d, hd, ht⟩ := slow_ready_tails ha hb hc0 hcb
  let B (t : ℝ) := 34 * t ^ (1 - (c + c))
  have hl : Tendsto B (𝓝[>] 0) (𝓝 0) := by
    simpa [B] using (power_zero (show 0 < 1 - (c + c) by linarith)).const_mul 34
  have hbound (p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) (h : p ∉ core d) :
      ‖flux q slowAxis p‖ ≤ B (min p (1 - p)) := by
    have hm := lt_min hp.1 (sub_pos.mpr hp.2)
    rw [Real.norm_eq_abs]
    refine (slow_flux_bound hs ha hb hp (rpow_pos_of_pos hm _) (ht p hp h) slowAxis
      (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis])).trans_eq ?_
    unfold B
    rw [norm_slowAxis, rpow_sub hm, rpow_one, rpow_add hm, div_pow]
    ring
  have hi : ∀ᶠ p : ℝ in 𝓝[>] 0, p ∈ Ioo 0 (min d (1 / 2)) :=
    Ioo_mem_nhdsGT (lt_min hd (by norm_num))
  constructor
  · apply squeeze_zero_norm' _ hl
    filter_upwards [hi] with p hp
    obtain ⟨h₁, h₂⟩ := lt_min_iff.mp hp.2
    have hf := hbound p ⟨hp.1, by linarith⟩ (fun h ↦ h₁.not_ge h.1)
    rwa [min_eq_left (by linarith : p ≤ 1 - p)] at hf
  have hf : Tendsto (fun t : ℝ ↦ 1 - t) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun t : ℝ ↦ 1 - t) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with t h using sub_pos.mpr h
  apply squeeze_zero_norm' _ (hl.comp hf)
  filter_upwards [hf.eventually hi] with p hp
  obtain ⟨h₁, h₂⟩ := lt_min_iff.mp hp.2
  have h := hbound p ⟨by linarith, by linarith [hp.1]⟩ (fun h ↦ by linarith [h.2])
  rw [min_eq_right (by linarith : 1 - p ≤ p)] at h
  exact h


/-- The slow-shape entry has a finite first absolute moment even when
the ambient location information is infinite. -/
theorem slow_hessian_integrable :
    Integrable (fun p ↦ ⟪jointHessian q (0, p) slowAxis, slowAxis⟫) unitLaw := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) hb.2)
  obtain ⟨hc0, hcb⟩ := max_lt_iff.mp hc
  obtain ⟨d, hd, ht⟩ := slow_quadratic_tails hs ha hb hc0 hcb
  let H (p : ℝ) := ⟪jointHessian q (0, p) slowAxis, slowAxis⟫
  have hH : ContinuousOn H (Ioo (0 : ℝ) 1) := by
    intro p hp
    have hj := (analytic_hessian (jointLog_analytic hs hp)).continuousAt.comp
      (x := p) (f := fun t : ℝ ↦ ((0 : ScoreSpace), t))
      (continuousAt_const.prodMk continuousAt_id)
    exact ((hj.clm_apply continuousAt_const).inner continuousAt_const).continuousWithinAt
  have hi : core d ⊆ Ioo (0 : ℝ) 1 :=
    fun _ hp ↦ ⟨hd.trans_le hp.1, hp.2.trans_lt (sub_lt_self _ hd)⟩
  obtain ⟨M, hM⟩ := isCompact_Icc.exists_bound_of_continuousOn (hH.mono hi)
  have hw := (powerWeight_L2 hc' hc' 100).integrable_sq
  apply ((hw.const_mul 2).add (integrable_const |M|)).mono'
    (hH.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
    ae_restrict_mem measurableSet_Ioo] with p hp
  change ‖H p‖ ≤ 2 * powerWeight c c 100 p ^ 2 + |M|
  by_cases hm : p ∈ core d
  · exact ((hM p hm).trans (le_abs_self _)).trans (le_add_of_nonneg_left (by positivity))
  refine le_trans ?_ (le_add_of_nonneg_right (abs_nonneg _))
  rw [Real.norm_eq_abs]
  apply axis_bound hp hs
  have hlim : Tendsto (fun t : ℝ ↦ |t| * |powerWeight c c 100 p|) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun t : ℝ ↦ |t| * |powerWeight c c 100 p|) by fun_prop).tendsto 0
  filter_upwards [hlim.eventually_lt_const zero_lt_one] with t ht' using ht p hp hm t ht'

/-- Scalar Bartlett identity for the slow shape. Only the directional
Hessian is integrated. Both endpoint terms vanish. -/
theorem slow_information :
    Integrable (fun p ↦ ⟪jointHessian q (0, p) slowAxis, slowAxis⟫) unitLaw ∧
    (∫ p, ⟪jointHessian q (0, p) slowAxis, slowAxis⟫ ∂unitLaw) =
      -(∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw) := by
  have hH := slow_hessian_integrable hs ha hb
  refine ⟨hH, ?_⟩
  have hv : MemLp (rightScore q.2.1 q.2.2) 2 unitLaw :=
    (leftScore_memLp_of_lt_one hb.2 ha.2).comp_measurePreserving reflection
  have hS := hv.integrable_sq
  have hi : IntervalIntegrable (fun p ↦ ⟪jointHessian q (0, p) slowAxis, slowAxis⟫ +
      rightScore q.2.1 q.2.2 p ^ 2) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact hH.add hS
  obtain ⟨hl, hr⟩ := slow_flux_limits hs ha hb
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun p hp ↦ by simpa only [slow_inner] using flux_deriv hs hp slowAxis) hi hl hr
  rw [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h
  rw [eq_neg_iff_add_eq_zero, ← integral_add hH hS]
  exact h

end Asymptotics.FKMLRegular
