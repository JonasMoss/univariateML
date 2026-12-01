module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.ExpFamily.Normal
import all Asymptotics.ExpFamily.Normal
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Logit-normal maximum likelihood in mean and standard deviation -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped Matrix NNReal

namespace Asymptotics.ExpFamily.Logitnorm

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Unit" => Set.Ioo (0 : ℝ) 1
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def sigmoid (x : ℝ) : ℝ := Real.exp x / (1 + Real.exp x)

private theorem sigmoid_mem (x : ℝ) : sigmoid x ∈ Ioo 0 1 := by
  unfold sigmoid
  exact ⟨by positivity, (div_lt_one (by positivity)).mpr (by linarith)⟩

@[expose] noncomputable def logit (y : ℝ) : ℝ := Real.log (y / (1 - y))

noncomputable def observationEquiv : ℝ ≃ᵐ Unit where
  toFun x := ⟨sigmoid x, sigmoid_mem x⟩
  invFun y := logit y
  left_inv x := by
    change logit (sigmoid x) = x
    unfold logit sigmoid
    have hp : 0 < 1 + Real.exp x := by positivity
    rw [show 1 - Real.exp x / (1 + Real.exp x) = (1 + Real.exp x)⁻¹ by
      field_simp
      ring]
    rw [div_eq_mul_inv, inv_inv, div_mul_cancel₀ _ hp.ne', Real.log_exp]
  right_inv y := by
    apply Subtype.ext
    change sigmoid (logit y) = (y : ℝ)
    have hp : 0 < 1 - (y : ℝ) := sub_pos.mpr y.property.2
    have hy : 0 < (y : ℝ) := y.property.1
    unfold sigmoid logit
    rw [Real.exp_log (div_pos hy hp)]
    have hne : 1 + (y : ℝ) / (1 - (y : ℝ)) ≠ 0 := by positivity
    field_simp
    ring
  measurable_toFun := Measurable.subtype_mk (by unfold sigmoid; fun_prop)
  measurable_invFun := by
    change Measurable (fun y : Unit ↦ logit y)
    unfold logit
    fun_prop

@[expose] def domain : Set V := {r | 0 < r 1}

/-- A signed square allows the variance chart to be inverted on all estimator values. -/
noncomputable def toVariance (r : V) : V := !₂[r 0, r 1 * |r 1|]

private noncomputable def signedSqrt (x : ℝ) : ℝ :=
  if 0 ≤ x then Real.sqrt x else -Real.sqrt (-x)

noncomputable def toScale (v : V) : V := !₂[v 0, signedSqrt (v 1)]

private theorem scale_variance (r : V) : toScale (toVariance r) = r := by
  ext i
  fin_cases i
  · rfl
  · change signedSqrt (r 1 * |r 1|) = r 1
    rcases le_or_gt 0 (r 1) with h | h
    · rw [abs_of_nonneg h, signedSqrt, ite_eq_left (mul_nonneg h h), ← pow_two, Real.sqrt_sq h]
    · have hn := not_le.mpr (mul_neg_of_neg_of_pos h (neg_pos.mpr h))
      rw [abs_of_neg h, signedSqrt, ite_eq_right hn,
        show -(r 1 * -r 1) = (-r 1)^2 by ring, Real.sqrt_sq (neg_nonneg.mpr h.le), neg_neg]

private theorem scale_mem {v : V} (hv : v ∈ Normal.domain) : toScale v ∈ domain := by
  change 0 < signedSqrt (v 1)
  have hv' : 0 < v 1 := hv
  rw [signedSqrt, ite_eq_left hv'.le]
  exact Real.sqrt_pos_of_pos hv'

private theorem variance_mem {r : V} (hr : r ∈ domain) : toVariance r ∈ Normal.domain := by
  have hr' : 0 < r 1 := hr
  exact mul_pos hr' (abs_pos.mpr hr'.ne')

private theorem variance_scale {v : V} (hv : v ∈ Normal.domain) : toVariance (toScale v) = v := by
  ext i
  fin_cases i
  · rfl
  · have hv' : 0 < v 1 := hv
    change signedSqrt (v 1) * |signedSqrt (v 1)| = v 1
    rw [signedSqrt, ite_eq_left hv'.le, abs_of_nonneg (Real.sqrt_nonneg _), ← pow_two,
      Real.sq_sqrt hv'.le]

private theorem measurable_pair {f g : V → ℝ} (hf : Measurable f) (hg : Measurable g) :
    Measurable (fun v ↦ (!₂[f v, g v] : V)) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact hf
  · exact hg

private theorem measurable_toScale : Measurable toScale := by
  apply measurable_pair (EuclideanSpace.proj 0).continuous.measurable
  unfold signedSqrt
  exact Measurable.ite (measurableSet_le measurable_const
    (EuclideanSpace.proj 1).continuous.measurable) (by fun_prop) (by fun_prop)

private theorem measurable_toVariance : Measurable toVariance := by
  apply measurable_pair (EuclideanSpace.proj 0).continuous.measurable
  exact (EuclideanSpace.proj 1).continuous.measurable.mul
    (by fun_prop)

noncomputable def jacobian (v : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![1, 1 / (2 * Real.sqrt (v 1))]

private theorem scale_derivative {v : V} (hv : v ∈ Normal.domain) :
    HasFDerivAt toScale (op (jacobian v)) v := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have hv' : 0 < v 1 := hv
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    convert (pr 0).hasFDerivAt (x := v) using 1
    · rfl
    ext z : 1
    change (op (jacobian v) z) 0 = _
    rw [show (op (jacobian v) z) 0 =
      (jacobian v *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (Real.hasDerivAt_sqrt hv'.ne').comp_hasFDerivAt v (pr 1).hasFDerivAt
    have hh : (fun z : V ↦ signedSqrt (z 1)) =ᶠ[𝓝 v] fun z ↦ Real.sqrt (z 1) := by
      filter_upwards [(pr 1).continuous.continuousAt.eventually (Ioi_mem_nhds hv')] with z hz
      rw [signedSqrt, ite_eq_left (show 0 < z 1 from hz).le]
    change HasFDerivAt (fun z : V ↦ signedSqrt (z 1)) ((pr 1).comp (op (jacobian v))) v
    convert h.congr_of_eventuallyEq hh using 1
    ext z : 1
    change (op (jacobian v) z) 1 = _
    rw [show (op (jacobian v) z) 1 =
      (jacobian v *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two, div_eq_mul_inv]

private theorem jacobian_posDef {v : V} (hv : v ∈ Normal.domain) : (jacobian v).PosDef := by
  have hv' : 0 < v 1 := hv
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> simp [Real.sqrt_pos_of_pos hv']

noncomputable def information (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![((r 1)^2)⁻¹, 2 / (r 1)^2]

/-- Transport the normal covariance identity to standard deviation. -/
theorem information_eq {r : V} (hr : r ∈ domain) :
    Reparam.targetInformation (jacobian (toVariance r)) (Normal.information (toVariance r 1)) =
      information r := by
  have hs : 0 < r 1 := hr
  have hv : toVariance r 1 = (r 1)^2 := by
    change r 1 * |r 1| = _
    rw [abs_of_pos hs, pow_two]
  let B : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![1, 2 * r 1]
  have hB : B = Matrix.diagonal ![1, 2 * r 1] := rfl
  have hinv : (jacobian (toVariance r))⁻¹ = B := by
    apply Matrix.inv_eq_left_inv
    rw [jacobian, hv, Real.sqrt_sq hs.le, hB, Matrix.diagonal_mul_diagonal, ← Matrix.diagonal_one]
    congr 1
    funext i
    fin_cases i
    · norm_num
    · simp
      field_simp
  rw [Reparam.targetInformation, hinv, hB, Normal.information, information, hv,
    Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  fin_cases i
  · simp
  · simp
    field_simp

noncomputable def law (r : V) : Measure Unit :=
  (gaussianReal (r 0) (Real.toNNReal ((r 1)^2))).map observationEquiv

@[expose] noncomputable def logDensity (y : Unit) (r : V) : ℝ :=
  Normal.logDensity (logit y) (toVariance r) - Real.log y - Real.log (1 - y)

/-- Both the logit-scale mean mu and standard deviation sigma are free. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  have hK (y : Unit) (θ : V) (_ : θ ∈ domain) :
      Normal.logDensity (observationEquiv.symm y) (toVariance θ) =
        logDensity y θ + (Real.log (observationEquiv (observationEquiv.symm y) : ℝ) +
          Real.log (1 - (observationEquiv (observationEquiv.symm y) : ℝ))) := by
    rw [observationEquiv.apply_symm_apply, logDensity]
    change Normal.logDensity (logit y) (toVariance θ) = _
    ring
  have hmaxN := (sample.maximizesInProbability_mapObservations_iff observationEquiv.symm
    (K := fun x θ ↦ Normal.logDensity x (toVariance θ))
    (c := fun x ↦ Real.log (observationEquiv x : ℝ) +
      Real.log (1 - (observationEquiv x : ℝ))) hK m).mpr hmax
  let s := sample.mapObservations observationEquiv.symm.measurable
  let mV : EstimatorSequence Ω V :=
    ⟨fun n ↦ toVariance ∘ m.estimate n,
      fun n ↦ measurable_toVariance.comp (m.measurable_estimate n)⟩
  have hm : MaximizesInProbability s Normal.logDensity Normal.domain mV := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmaxN
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hgood
    apply hbad
    refine ⟨variance_mem hgood.1, fun v hv ↦ ?_⟩
    have h := hgood.2 (scale_mem hv)
    change sampleLogLikelihood s Normal.logDensity n ω (toVariance (toScale v)) ≤
      sampleLogLikelihood s Normal.logDensity n ω (toVariance (m.estimate n ω)) at h
    rwa [variance_scale hv] at h
  have hν : (law r).map observationEquiv.symm =
      gaussianReal (toVariance r 0) (Real.toNNReal (toVariance r 1)) := by
    rw [law, Measure.map_map observationEquiv.symm.measurable observationEquiv.measurable]
    have hs : 0 < r 1 := hr
    have hv : toVariance r 1 = (r 1)^2 := by
      change r 1 * |r 1| = _
      rw [abs_of_pos hs, pow_two]
    simp [hv, show toVariance r 0 = r 0 from rfl]
  have hlimit {ν : Measure ℝ}
      (h : ν = gaussianReal (toVariance r 0) (Real.toNNReal (toVariance r 1)))
      (s' : IIDSample P ν) (hm' : MaximizesInProbability s' Normal.logDensity Normal.domain mV) :
      Efficient P mV.estimate (toVariance r) (Normal.information (toVariance r 1)) := by
    subst ν
    exact (Normal.mle_limit (variance_mem hr) s' mV hm').2
  have he := Reparam.efficient_map (m := mV) (scale_derivative (variance_mem hr))
    measurable_toScale (jacobian_posDef (variance_mem hr)).isUnit (hlimit hν s hm)
  rw [information_eq hr, scale_variance r] at he
  have hh : (fun n ↦ toScale ∘ mV.estimate n) = m.estimate := by
    funext n ω
    exact scale_variance _
  rw [hh] at he
  exact ⟨consistent_of_rootN_limit (m := m) he.2, he⟩

end Asymptotics.ExpFamily.Logitnorm

end
