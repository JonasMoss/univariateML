module

public import Asymptotics.Families.NIGIGExpansion
public import Asymptotics.Families.NIGSecondIGWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Almost sure uniform likelihood approximation on IG windows

The reciprocal moments of the positive-rate law control the largest
rescaled step and the average cubic remainder. The same estimate holds
for competitors on the translated IG face and for finite NIG parameters.

## Deviations

This theorem treats the right orientation in centered coordinates, for
strictly positive true rate. It concerns bounded root-n alternatives and
does not assert localization or an exact decision between the faces.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGLaw NIGContinuationSampleWindow NIGSecondIGWindow

theorem weight_integrable {h t : ℝ} (hh : 0 < h) (ht : 0 < t) (k : ℕ) :
    Integrable (fun x ↦ weight x^k) (law h t) := by
  simp only [weight,add_pow,one_pow,one_mul]
  exact integrable_finsetSum _ (fun i _ ↦ (inverse_power_integrable hh ht (k-i)).mul_const _)

private theorem param_window {h t R : ℝ} (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) :
    ∀ᶠ n : ℕ in atTop, ∀ a b d : ℝ, |a| ≤ R → |b| ≤ R → d ∈ Icc 0 R →
      let s := (sqrt (n:ℝ))⁻¹
      0 < h+a*s ∧ 0 < t+b*s ∧ (t+b*s)*(d*s) < 2 := by
  have hs : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hr := hs.const_mul R
  rw [mul_zero] at hr
  have hu := (hr.const_add t).mul hr
  rw [mul_zero] at hu
  filter_upwards [hr.eventually (gt_mem_nhds hh),hr.eventually (gt_mem_nhds ht),
    hu.eventually (gt_mem_nhds (show (0:ℝ) < 2 by norm_num))] with n hn hn' hk
  intro a b d ha hb hd
  have hp : 0 ≤ (sqrt (n:ℝ))⁻¹ := by positivity
  have he : 0 < t+b*(sqrt (n:ℝ))⁻¹ := by
    linarith only [hn',mul_le_mul_of_nonneg_right (abs_le.mp hb).1 hp]
  exact ⟨by linarith only [hn,mul_le_mul_of_nonneg_right (abs_le.mp ha).1 hp],
    he,lt_of_le_of_lt (mul_le_mul (add_le_add_right
      (mul_le_mul_of_nonneg_right (abs_le.mp hb).2 hp) _)
      (mul_le_mul_of_nonneg_right hd.2 hp) (mul_nonneg hd.1 hp) (by positivity)) hk⟩

/-- Simultaneous Taylor estimate on every bounded root-n window, with
one deterministic constant for the sum of absolute errors. -/
theorem sample_cubic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t R : ℝ}
    (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (sample : IIDSample P (law h t)) :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ a b c d : ℝ,
      |a| ≤ R → |b| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      let s := (sqrt (n:ℝ))⁻¹
      (∑ i ∈ Finset.range n,
        |logModel (h+a*s) (t+b*s) (c*s) (d*s) (sample.obs i ω) -
        approxLog h t a b c d s (sample.obs i ω)|) ≤ C*s := by
  obtain ⟨ε,hε,C,hC,hu⟩ := exact_cubic hh ht hR
  let M := 1+|∫ x, weight x^7 ∂law h t|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨C*M,by positivity,?_⟩
  have hm : Measurable weight := by unfold weight; fun_prop
  have hi : Integrable (fun x ↦ (weight x^2)^4) (law h t) := by
    simpa only [←pow_mul] using weight_integrable hh ht (2*4)
  filter_upwards [maximum_rootN_small sample (hm.pow_const 2) hi hε,
    safe_window hh ht hR sample, sample.empiricalMean_tendsto_ae (hm.pow_const 7)
      (weight_integrable hh ht 7)] with ω hmax hsafe hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h t) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h t)])
  filter_upwards [hmax,hsafe,hsum,param_window hh ht hR,eventually_gt_atTop (0:ℕ)]
    with n hmax hsafe hsum hpar hn
  intro a b c d ha hb hc hd
  let s := (sqrt (n:ℝ))⁻¹
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hs : 0 < s := by positivity
  have hsum' : (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  obtain ⟨hH,hT,htr⟩ := hpar a b d ha hb hd
  calc
    _ ≤ ∑ i ∈ Finset.range n, C*weight (sample.obs i ω)^7*s^3 := by
      apply Finset.sum_le_sum
      intro i hi'
      have hi := Finset.mem_range.mp hi'
      have hx : 2*R*s ≤ sample.obs i ω := by
        simpa only [s,div_eq_mul_inv] using hsafe i hi
      refine hu a b c d s _ ha hb hc hd hs.le (lt_of_lt_of_le (by positivity) hx)
        hH hT htr hx ?_
      rw [show s = (sqrt (n:ℝ))⁻¹ from rfl,←div_eq_mul_inv]
      exact (div_le_iff₀ (by positivity)).mpr ((le_abs_self _).trans (hmax i hi))
    _ = C * (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) * s^3 := by
      rw [Finset.mul_sum,Finset.sum_mul]
    _ ≤ C * ((n:ℝ)*M) * s^3 := by gcongr
    _ = C*M*s := by
      unfold s
      field_simp
      rw [sq_sqrt hn'.le]

end Asymptotics.NIGIGExpansion
