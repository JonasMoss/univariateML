module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.ExpFamily.Normal
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-! # Lognormal maximum likelihood by transforming normal observations -/

public section

open Set MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.ExpFamily.Lognormal

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Positive" => Set.Ioi (0 : ℝ)

/-- The exponential map onto the positive half-line, with its Borel inverse. -/
noncomputable def expEquiv : ℝ ≃ᵐ Positive :=
  Real.expOrderIso.toHomeomorph.toMeasurableEquiv

private theorem coe_expEquiv (x : ℝ) : (expEquiv x : ℝ) = Real.exp x := rfl

/-- The observation law on the positive half-line. -/
noncomputable def law (r : V) : Measure Positive :=
  (gaussianReal (r 0) (Real.toNNReal (r 1))).map expEquiv

/-- The log density includes the Jacobian of the logarithm. -/
@[expose] noncomputable def logDensity (y : ℝ) (r : V) : ℝ :=
  Normal.logDensity (Real.log y) r - Real.log y

/-- The pushed law, viewed on the real line, has the usual lognormal density
against Lebesgue measure restricted to the positive half-line. -/
theorem law_map_coe_eq_withDensity {r : V} (hr : r ∈ Normal.domain) :
    (law r).map (fun y : Positive ↦ (y : ℝ)) =
      (volume.restrict Positive).withDensity
        (fun y ↦ ENNReal.ofReal (Real.exp (logDensity y r))) := by
  rw [law, Measure.map_map measurable_subtype_coe expEquiv.measurable]
  change (gaussianReal (r 0) (Real.toNNReal (r 1))).map Real.exp = _
  have hv : 0 < r 1 := hr
  rw [gaussianReal_of_var_ne_zero _ (Real.toNNReal_pos.mpr hv).ne']
  apply Measure.ext
  intro s hs
  let g (y : ℝ) := ENNReal.ofReal (Real.exp (logDensity y r))
  let t := Real.exp ⁻¹' s
  have ht : MeasurableSet t := Real.measurable_exp hs
  rw [Measure.map_apply Real.measurable_exp hs, withDensity_apply _ ht, withDensity_apply _ hs,
    Measure.restrict_restrict hs]
  have he : Real.exp '' t = s ∩ Positive := by
    rw [image_preimage_eq_inter_range, Real.range_exp]
  rw [← he, lintegral_image_eq_lintegral_abs_deriv_mul ht
    (fun x _ ↦ (Real.hasDerivAt_exp x).hasDerivWithinAt) Real.exp_injective.injOn g]
  apply lintegral_congr
  intro x
  rw [gaussianPDF_def]
  change ENNReal.ofReal (gaussianPDFReal (r 0) (Real.toNNReal (r 1)) x) = _
  rw [← Normal.exp_logDensity x hv, abs_of_pos (Real.exp_pos _)]
  dsimp [g, logDensity]
  rw [Real.log_exp, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
  congr 2
  ring

/-- Transforming the data preserves the mean and variance parameters of the
underlying normal law and their asymptotic information. -/
theorem mle_limit_from_normal {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ Normal.domain)
    (sample : IIDSample P (gaussianReal (r 0) (Real.toNNReal (r 1))))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability (sample.mapObservations expEquiv.measurable)
      (fun y : Positive ↦ logDensity y) Normal.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Normal.information (r 1)) := by
  apply Normal.mle_limit hr sample m
  apply (sample.maximizesInProbability_mapObservations_iff expEquiv
    (L := Normal.logDensity) (c := fun y ↦ -Real.log (y : ℝ)) _ m).mp hmax
  intro x θ _
  rw [logDensity, coe_expEquiv, Real.log_exp, sub_eq_add_neg]

/-- Any IID sample with the lognormal law gives the same limit after logging. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ Normal.domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (fun y : Positive ↦ logDensity y) Normal.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Normal.information (r 1)) := by
  have hK (y : Positive) (θ : V) (_ : θ ∈ Normal.domain) :
      Normal.logDensity (expEquiv.symm y) θ =
        logDensity y θ + expEquiv.symm y := by
    have hlog : expEquiv.symm y = Real.log (y : ℝ) := by
      rw [← Real.log_exp (expEquiv.symm y), ← coe_expEquiv, expEquiv.apply_symm_apply]
    rw [hlog, logDensity, sub_add_cancel]
  have hmaxN := (sample.maximizesInProbability_mapObservations_iff expEquiv.symm
    (K := Normal.logDensity) (c := id) hK m).mpr hmax
  have hν : (law r).map expEquiv.symm = gaussianReal (r 0) (Real.toNNReal (r 1)) := by
    rw [law, Measure.map_map expEquiv.symm.measurable expEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = gaussianReal (r 0) (Real.toNNReal (r 1)))
      (s : IIDSample P ν) (hm : MaximizesInProbability s Normal.logDensity Normal.domain m) :
      Consistent P m.estimate r ∧ Efficient P m.estimate r (Normal.information (r 1)) := by
    subst ν
    exact Normal.mle_limit hr s m hm
  exact hlimit hν _ hmaxN

end Asymptotics.ExpFamily.Lognormal

end
