module

public import Asymptotics.Families.NIGLevyTilt
public import Asymptotics.Families.NIGLevyWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform sample expansion of the Lévy base likelihood

The reciprocal weight controls the third-order remainder in a fixed
neighborhood from above, and in bounded root-n windows on both sides.
This includes finite trials crossing the threshold.

## Deviations

The base rate is zero. Unsupported trials at zero noise use the
totalized real logarithm. A likelihood comparison at zero noise
requires separate support control.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGContinuationSampleWindow NIGIGExpansion

/-- Simultaneous Taylor estimate on every bounded root-n window, with
one deterministic constant for the sum of absolute errors. -/
theorem sample_cubic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h R : ℝ}
    (hh : 0 < h) (hR : 0 < R) (sample : IIDSample P (law h 0)) :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ a c d : ℝ,
      |a| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      let s := (sqrt (n:ℝ))⁻¹
      (∑ i ∈ Finset.range n,
        |logModel (h+a*s) 0 (c*s) (d*s) (sample.obs i ω) -
        approxLog h 0 a 0 c d s (sample.obs i ω)|) ≤ C*s := by
  obtain ⟨ε,hε,C,hC,hu⟩ := exact_cubic hh hR
  let M := 1+|∫ x, weight x^7 ∂law h 0|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨C*M,by positivity,?_⟩
  have hm : Measurable weight := by unfold weight; fun_prop
  have hi : Integrable (fun x ↦ (weight x^2)^4) (law h 0) := by
    simpa only [←pow_mul] using weight_integrable hh (2*4)
  filter_upwards [maximum_rootN_small sample (hm.pow_const 2) hi hε,
    safe_window hh hR sample, sample.empiricalMean_tendsto_ae (hm.pow_const 7)
      (weight_integrable hh 7)] with ω hmax hsafe hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h 0) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h 0)])
  filter_upwards [hmax,hsafe,hsum,eventually_gt_atTop (0:ℕ)]
    with n hmax hsafe hsum hn
  intro a c d ha hc hd
  let s := (sqrt (n:ℝ))⁻¹
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hs : 0 < s := by positivity
  have hsum' : (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  calc
    _ ≤ ∑ i ∈ Finset.range n, C*weight (sample.obs i ω)^7*s^3 := by
      apply Finset.sum_le_sum
      intro i hi'
      have hi := Finset.mem_range.mp hi'
      have hx : 2*R*s ≤ sample.obs i ω := by
        simpa only [s,div_eq_mul_inv] using hsafe i hi
      refine hu a c d s _ ha hc hd hs.le (lt_of_lt_of_le (by positivity) hx)
        hx ?_
      rw [show s = (sqrt (n:ℝ))⁻¹ from rfl,←div_eq_mul_inv]
      exact (div_le_iff₀ (by positivity)).mpr ((le_abs_self _).trans (hmax i hi))
    _ = C * (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) * s^3 := by
      rw [Finset.mul_sum,Finset.sum_mul]
    _ ≤ C * ((n:ℝ)*M) * s^3 := by gcongr
    _ = C*M*s := by
      unfold s
      field_simp
      rw [sq_sqrt hn'.le]

theorem sample_upper {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h R : ℝ}
    (hh : 0 < h) (hR : 0 < R) (sample : IIDSample P (law h 0)) :
    ∃ ε > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ a c d s : ℝ,
      |a| ≤ R → |c| ≤ R → d ∈ Icc 0 R → s ∈ Icc 0 ε →
      (∑ i ∈ Finset.range n,
        (logModel (h+a*s) 0 (c*s) (d*s) (sample.obs i ω) -
        approxLog h 0 a 0 c d s (sample.obs i ω))) ≤ C*n*s^3 := by
  obtain ⟨ε,hε,C,hC,hu⟩ := uniform_upper hh hR
  let M := 1+|∫ x, weight x^7 ∂law h 0|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨ε,hε,C*M,by positivity,?_⟩
  have hp : ∀ᵐ ω ∂P, ∀ i, 0 < sample.obs i ω := by
    rw [ae_all_iff]
    intro i
    exact ((sample.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (NIGLevyLaw.positive_side h)
  have hm : Measurable weight := by unfold weight; fun_prop
  filter_upwards [hp,sample.empiricalMean_tendsto_ae (hm.pow_const 7)
      (weight_integrable hh 7)] with ω hp hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h 0) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h 0)])
  filter_upwards [hsum,eventually_gt_atTop (0:ℕ)] with n hsum hn
  intro a c d s ha hc hd hs
  have hs' := hs.1
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hsum' : (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  calc
    _ ≤ ∑ i ∈ Finset.range n, C*weight (sample.obs i ω)^7*s^3 :=
      Finset.sum_le_sum fun i _ ↦ hu a c d s _ ha hc hd hs (hp i)
    _ = C * (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) * s^3 := by
      rw [Finset.mul_sum,Finset.sum_mul]
    _ ≤ C * ((n:ℝ)*M) * s^3 := by gcongr
    _ = _ := by ring

end Asymptotics.NIGLevyExpansion
