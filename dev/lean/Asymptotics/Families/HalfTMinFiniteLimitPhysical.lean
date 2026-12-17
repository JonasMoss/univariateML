module

public import Asymptotics.Families.HalfTMinFiniteLimit
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false

/-!
# Finite half-t in ordinary scale and degrees of freedom

The fitted log scale and reciprocal degrees of freedom have a joint
projected limit. Apply the scalar derivatives in those coordinates
along every convergent subsequence of the scaled fit. No derivative
is taken in the faster location direction.

## Deviations

A normal fit has infinite degrees of freedom. The real-valued report
uses zero in that case. Its probability tends to zero at every finite
truth. All estimator results assume the projected-score approximation.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfTMin
open Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ σ ν : ℝ} {hold : Bool}

noncomputable def finitePhysical (μ σ ν : ℝ) (n : ℕ) (p : V) : ℝ × ℝ × ℝ :=
  (n * (p 0 - μ), sqrt n * (exp (p 1) - σ), sqrt n * ((p 2)⁻¹ - ν))

noncomputable def finitePhysicalTarget (hold : Bool) (μ σ ν : ℝ) (p : ℝ × E) : ℝ × ℝ × ℝ :=
  let q := projected hold (decide (ν = 1)) (finiteInfo μ σ ν) p.2
  (p.1, σ * q.1, -(ν ^ 2) * q.2)

/-- A scalar delta step valid along a subsequence with any diverging rate. -/
private theorem scaled_delta {a x : ℕ → ℝ} {b z d : ℝ} {f : ℝ → ℝ}
    (ha : Tendsto a atTop atTop)
    (hx : Tendsto (fun i ↦ a i * (x i - b)) atTop (𝓝 z))
    (hf : HasDerivAt f d b) :
    Tendsto (fun i ↦ a i * (f (x i) - f b)) atTop (𝓝 (d * z)) := by
  have ht : Tendsto x atTop (𝓝 b) := by
    have h := (hx.div_atTop ha).add_const b
    rw [zero_add] at h
    apply h.congr'
    filter_upwards [ha.eventually (eventually_gt_atTop 0)] with i hi
    rw [mul_div_cancel_left₀ _ hi.ne', sub_add_cancel]
  have hs := (continuousAt_dslope_same.mpr hf.differentiableAt).tendsto.comp ht
  rw [dslope_same, hf.deriv] at hs
  refine (hs.mul hx).congr fun i ↦ ?_
  rw [← sub_smul_dslope f b (x i), smul_eq_mul, Function.comp_apply]
  ring

/-- The error in ordinary degrees of freedom is minus ν² times the error
in its reciprocal. At ν = 1 the projected limit is therefore nonnegative. -/
theorem finite_physical_limit (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
    TendstoInDistribution (fun n ω ↦ finitePhysical μ σ ν n (m.estimate n ω)) atTop
      (finitePhysicalTarget hold μ σ ν) (fun _ ↦ P)
      ((expMeasure (htDensity μ σ ν μ)).prod (multivariateGaussian 0 (finiteInfo μ σ ν))) := by
  let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
  let g (p : ℝ × ℝ × ℝ) := (p.1, σ * p.2.1, -(ν ^ 2) * p.2.2)
  have hx (n : ℕ) : Measurable (fun ω ↦ finiteScaled μ σ ν n (m.estimate n ω)) :=
    (show Measurable (finiteScaled μ σ ν n) by unfold finiteScaled; fun_prop).comp
      (m.measurable_estimate n)
  have hy (n : ℕ) : Measurable (fun ω ↦ finitePhysical μ σ ν n (m.estimate n ω)) :=
    (show Measurable (finitePhysical μ σ ν n) by unfold finitePhysical; fun_prop).comp
      (m.measurable_estimate n)
  refine limit_of_pathwise_subsequences (show Continuous g by unfold g; fun_prop)
    (finite_projected_limit hσ hν s m hm) hx hy (ae_of_all _ fun ω u hu z hz ↦ ?_)
  have hr : Tendsto (fun i ↦ sqrt (u i)) atTop atTop :=
    tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hu.tendsto_atTop)
  have hs := scaled_delta (x := fun i ↦ (m.estimate (u i) ω) 1) hr
    hz.snd_nhds.fst_nhds (hasDerivAt_exp (log σ))
  have hv : 0 < ν := by linarith
  have ht := scaled_delta (x := fun i ↦ (m.estimate (u i) ω) 2) hr
    hz.snd_nhds.snd_nhds (hasDerivAt_inv (inv_pos.mpr hv).ne')
  rw [exp_log hσ] at hs
  simp only [inv_pow, inv_inv] at ht
  exact hz.fst_nhds.prodMk_nhds (hs.prodMk_nhds ht)

/-- A fixed incorrect value of the reciprocal shape has vanishing mass. -/
theorem finite_wrong_shape (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) {a : ℝ} (ha : a ≠ ν⁻¹) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = a}) atTop (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
  have ht := (finite_projected_limit hσ hν s m hm).continuous_comp
    (show Continuous (fun p : ℝ × ℝ × ℝ ↦ p.2.2) by fun_prop)
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,_,hR⟩ := boundedInProbability_of_limit ht _ hη
  have hs := (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).atTop_mul_const
    (abs_pos.mpr (sub_ne_zero.mpr ha))
  filter_upwards [hR, hs.eventually (eventually_gt_atTop R)] with n hn he
  apply lt_of_le_of_lt (measure_mono ?_) hn
  intro ω hw
  change (m.estimate n ω) 2 = a at hw
  change R < ‖sqrt n * ((m.estimate n ω) 2 - ν⁻¹)‖
  rwa [hw, Real.norm_eq_abs, abs_mul, abs_of_nonneg (sqrt_nonneg _)]

theorem finite_no_normal (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 0) :=
  finite_wrong_shape hσ hν s m hm (inv_pos.mpr (by linarith : 0 < ν)).ne

theorem finite_no_floor (hσ : 0 < σ) (hν : 1 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 1}) atTop (𝓝 0) :=
  finite_wrong_shape hσ hν.le s m hm (inv_lt_one_of_one_lt₀ hν).ne'

#print axioms finite_physical_limit
#print axioms finite_no_normal
#print axioms finite_no_floor
end Asymptotics.HalfTMin
