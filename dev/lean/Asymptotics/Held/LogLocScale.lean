module

public import Asymptotics.Held.LocScale
public import Asymptotics.LogLocScale.Model

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ)
local notation "sgn" => LogLocScale.sign
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] def shapeScaleFreeDomain : Set U := {z | 0 < z 0}

@[expose] noncomputable def shapeScaleFreeChart (b : Bool) (r : V) (z : U) : V :=
  if b then !₂[z 0,r 1] else !₂[r 0,z 0]

@[expose] noncomputable def shapeScaleFreeTruth (b : Bool) (r : V) : U :=
  scalar (r (if b then 0 else 1))

@[expose] noncomputable def shapeScaleEncode (reflected b : Bool) (z : U) : U :=
  scalar (if b then (z 0)⁻¹ else sgn reflected * Real.log (z 0))

@[expose] noncomputable def shapeScaleReport (reflected b : Bool) (z : U) : U :=
  scalar (if b then (z 0)⁻¹ else Real.exp (sgn reflected * z 0))

theorem measurable_shapeScaleEncode (reflected b : Bool) :
    Measurable (shapeScaleEncode reflected b) := by
  cases b
  · exact measurable_scalar.comp ((Real.measurable_log.comp (pr 0).measurable).const_mul _)
  · exact measurable_scalar.comp (pr 0).measurable.inv

theorem measurable_shapeScaleReport (reflected b : Bool) :
    Measurable (shapeScaleReport reflected b) := by
  cases b
  · exact measurable_scalar.comp (Real.measurable_exp.comp ((pr 0).measurable.const_mul _))
  · exact measurable_scalar.comp (pr 0).measurable.inv

theorem shapeScaleReport_encode (reflected b : Bool) (z : U)
    (hz : z ∈ shapeScaleFreeDomain) :
    shapeScaleReport reflected b (shapeScaleEncode reflected b z) = z := by
  have h : 0 < z 0 := hz
  cases b
  · change scalar (Real.exp (sgn reflected * (sgn reflected * Real.log (z 0)))) = z
    rw [← mul_assoc, LogLocScale.sign_sq, one_mul, Real.exp_log h, scalar_coord]
  · change scalar ((z 0)⁻¹)⁻¹ = z
    rw [inv_inv, scalar_coord]

theorem shapeScaleReport_mem (reflected b : Bool) (z : U) :
    shapeScaleReport reflected b z ∈ shapeScaleFreeDomain ↔ z ∈ locScaleFreeDomain b := by
  cases b
  · simp [shapeScaleReport, shapeScaleFreeDomain, locScaleFreeDomain, scalar, Real.exp_pos]
  · simp [shapeScaleReport, shapeScaleFreeDomain, locScaleFreeDomain, scalar, inv_pos]

theorem shapeScaleEncode_report (reflected b : Bool) (z : U) :
    shapeScaleEncode reflected b (shapeScaleReport reflected b z) = z := by
  cases b
  · change scalar (sgn reflected * Real.log (Real.exp (sgn reflected * z 0))) = z
    rw [Real.log_exp, ← mul_assoc, LogLocScale.sign_sq, one_mul, scalar_coord]
  · change scalar ((z 0)⁻¹)⁻¹ = z
    rw [inv_inv, scalar_coord]

theorem shapeScale_latent_chart (reflected b : Bool) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain) (z : U) (hz : z ∈ shapeScaleFreeDomain) :
    LogLocScale.toLatent reflected (shapeScaleFreeChart b r z) =
      locScaleFreeChart b (LogLocScale.toLatent reflected r) (shapeScaleEncode reflected b z) := by
  have h : 0 < r 0 ∧ 0 < r 1 := hr
  have h' : 0 < z 0 := hz
  cases b <;> ext i <;> fin_cases i <;>
    simp [LogLocScale.toLatent, shapeScaleFreeChart, locScaleFreeChart,
      shapeScaleEncode, scalar, h.1, h.2, h']

theorem shapeScaleReport_truth (reflected b : Bool) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain) :
    shapeScaleReport reflected b (locScaleFreeTruth b (LogLocScale.toLatent reflected r)) =
      shapeScaleFreeTruth b r := by
  have h : 0 < r 0 ∧ 0 < r 1 := hr
  cases b <;>
    simp [shapeScaleReport, locScaleFreeTruth, shapeScaleFreeTruth, LogLocScale.toLatent,
      scalar, h.1, h.2, ← mul_assoc, LogLocScale.sign_sq, Real.exp_log h.2]

@[expose] noncomputable def shapeScaleFreeJacobian (reflected b : Bool) (p : V) :
    Matrix (Fin 1) (Fin 1) ℝ :=
  fun _ _ ↦ if b then -((p 1)^2)⁻¹ else sgn reflected * Real.exp (sgn reflected * p 0)

theorem shapeScaleReport_derivative (reflected b : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    HasFDerivAt (shapeScaleReport reflected b) (op (shapeScaleFreeJacobian reflected b p))
      (locScaleFreeTruth b p) := by
  have hs : 0 < p 1 := hp
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  cases b
  · change HasFDerivAt (fun z : U ↦ Real.exp (sgn reflected * z 0))
      ((pr 0).comp (op (shapeScaleFreeJacobian reflected false p)))
      (locScaleFreeTruth false p)
    have h := (((pr 0).hasFDerivAt (x := locScaleFreeTruth false p)).const_mul
      (sgn reflected)).exp
    apply h.congr_fderiv
    ext z
    change _ = (op (shapeScaleFreeJacobian reflected false p) z) 0
    rw [show (op (shapeScaleFreeJacobian reflected false p) z) 0 = _ from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [shapeScaleFreeJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_one,
      locScaleFreeTruth, scalar]
    ring
  · change HasFDerivAt (fun z : U ↦ (z 0)⁻¹)
      ((pr 0).comp (op (shapeScaleFreeJacobian reflected true p)))
      (locScaleFreeTruth true p)
    have hn : (locScaleFreeTruth true p) 0 ≠ 0 := hs.ne'
    have h := (hasDerivAt_inv hn).comp_hasFDerivAt (locScaleFreeTruth true p)
      ((pr 0).hasFDerivAt (x := locScaleFreeTruth true p))
    apply h.congr_fderiv
    ext z
    change _ = (op (shapeScaleFreeJacobian reflected true p) z) 0
    rw [show (op (shapeScaleFreeJacobian reflected true p) z) 0 = _ from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [shapeScaleFreeJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_one,
      locScaleFreeTruth, scalar]

theorem shapeScaleFreeJacobian_unit (reflected b : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    IsUnit (shapeScaleFreeJacobian reflected b p) := by
  have hs : 0 < p 1 := hp
  rw [Matrix.isUnit_iff_isUnit_det, Matrix.det_fin_one, isUnit_iff_ne_zero]
  cases b
  · have hsign : sgn reflected ≠ 0 := by cases reflected <;> norm_num [LogLocScale.sign]
    simp [shapeScaleFreeJacobian, hsign, Real.exp_ne_zero]
  · simp [shapeScaleFreeJacobian, hs.ne']

@[expose] noncomputable def shapeScaleFreeInformation (reflected b : Bool) (g : ℝ → ℝ) (r : V) :
    Matrix (Fin 1) (Fin 1) ℝ :=
  Reparam.targetInformation (shapeScaleFreeJacobian reflected b (LogLocScale.toLatent reflected r))
    (locScaleFreeInformation b g (LogLocScale.toLatent reflected r))

private theorem latent_jacobian_inv (reflected : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    (LogLocScale.jacobian reflected p)⁻¹ =
      !![0, (sgn reflected * Real.exp (sgn reflected * p 0))⁻¹;
          -(p 1)^2, 0] := by
  have hs : 0 < p 1 := hp
  have hsign : sgn reflected ≠ 0 := by cases reflected <;> norm_num [LogLocScale.sign]
  apply Matrix.inv_eq_left_inv
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [LogLocScale.jacobian, Matrix.mul_apply, Fin.sum_univ_two, hs.ne', hsign,
      Real.exp_ne_zero] <;> field_simp

theorem shapeScaleFreeInformation_eq (reflected b : Bool) (g : ℝ → ℝ) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain) :
    shapeScaleFreeInformation reflected b g r =
      (LogLocScale.shapeScaleInformation g reflected r).submatrix
        (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1) := by
  let p := LogLocScale.toLatent reflected r
  have hp : p ∈ LocScale.domain := (LogLocScale.toLatent_mem reflected r).mpr hr
  have hs : 0 < p 1 := hp
  have hsign : sgn reflected ≠ 0 := by cases reflected <;> norm_num [LogLocScale.sign]
  have hn : shapeScaleFreeJacobian reflected b p 0 0 ≠ 0 := by
    cases b <;> simp [shapeScaleFreeJacobian, hsign, hs.ne', Real.exp_ne_zero]
  ext i j
  fin_cases i
  fin_cases j
  change Reparam.targetInformation (shapeScaleFreeJacobian reflected b p)
    (locScaleFreeInformation b g p) 0 0 =
    Reparam.targetInformation (LogLocScale.jacobian reflected p) (LocScale.information g p)
      (if b then 0 else 1) (if b then 0 else 1)
  rw [locScaleFreeInformation_eq b g hp]
  unfold Reparam.targetInformation
  rw [inv_scalar_matrix _ hn, latent_jacobian_inv reflected hp,
    Matrix.mul_apply, Fin.sum_univ_one, Matrix.mul_apply, Fin.sum_univ_one]
  cases b <;>
    simp [shapeScaleFreeJacobian, Matrix.mul_apply, Fin.sum_univ_two, Matrix.submatrix,
      hs.ne', hsign, Real.exp_ne_zero] <;> ring

/-- Transfer a held log-location-scale MLE via the inverse observation
map, the held latent likelihood, and the one-dimensional delta method. -/
theorem shapeScale_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} (reflected b : Bool) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain)
    (regular : ∀ s : IIDSample P (LocScale.law g (LogLocScale.toLatent reflected r)),
      RegularConcaveLikelihood s
        (LocScale.sourcePoint (LocScale.toSource (LogLocScale.toLatent reflected r))
          (LocScale.toSource_mapsTo ((LogLocScale.toLatent_mem reflected r).mpr hr)))
        (LocScale.sourceLogDensity g)
        (LocScale.sourceScore g (LocScale.toSource (LogLocScale.toLatent reflected r)))
        (LocScale.sourceInformation g (LogLocScale.toLatent reflected r)))
    (sample : IIDSample P (LogLocScale.shapeScaleLaw g reflected r))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun y z ↦ LogLocScale.shapeScaleLogDensity g reflected y (shapeScaleFreeChart b r z))
      shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b r) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b r) (shapeScaleFreeInformation reflected b g r) := by
  let p := LogLocScale.toLatent reflected r
  have hp : p ∈ LocScale.domain := (LogLocScale.toLatent_mem reflected r).mpr hr
  let e := LogLocScale.dataEquiv reflected
  let L : ℝ → U → ℝ := fun x z ↦ LocScale.logDensity g x
    (LogLocScale.toLatent reflected (shapeScaleFreeChart b r z))
  have hmaxL := (sample.maximizesInProbability_mapObservations_iff e.symm
    (K := L) (c := fun x ↦ Real.log (e x : ℝ)) (by
      intro y z hz
      rw [MeasurableEquiv.apply_symm_apply]
      exact (sub_add_cancel _ _).symm) m).mpr hm
  have hν : (LogLocScale.shapeScaleLaw g reflected r).map e.symm = LocScale.law g p := by
    rw [LogLocScale.shapeScaleLaw, LogLocScale.law, Measure.map_map e.symm.measurable e.measurable]
    simp [e, p]
  let ms : EstimatorSequence Ω U :=
    ⟨fun n ↦ shapeScaleEncode reflected b ∘ m.estimate n,
      fun n ↦ (measurable_shapeScaleEncode reflected b).comp (m.measurable_estimate n)⟩
  have hlimit {ν : Measure ℝ} (h : ν = LocScale.law g p) (s : IIDSample P ν)
      (hmax : MaximizesInProbability s L shapeScaleFreeDomain m) :
      Consistent P ms.estimate (locScaleFreeTruth b p) ∧
      Efficient P ms.estimate (locScaleFreeTruth b p) (locScaleFreeInformation b g p) := by
    subst ν
    have hms : MaximizesInProbability s
        (fun x z ↦ LocScale.logDensity g x (locScaleFreeChart b p z))
        (locScaleFreeDomain b) ms := by
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
        (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
      intro ω hf hg
      have hmem : ms.estimate n ω ∈ locScaleFreeDomain b :=
        (shapeScaleReport_mem reflected b _).mp (by simpa [ms, shapeScaleReport_encode reflected b _ hg.1]
          using hg.1)
      apply hf
      refine ⟨hmem, ?_⟩
      intro z hz
      have hz' := (shapeScaleReport_mem reflected b z).mpr hz
      have hfit := hg.2 hz'
      have he (u : U) (hu : u ∈ shapeScaleFreeDomain) :
          sampleLogLikelihood s L n ω u =
          sampleLogLikelihood s (fun x z ↦ LocScale.logDensity g x (locScaleFreeChart b p z))
            n ω (shapeScaleEncode reflected b u) := by
        apply Finset.sum_congr rfl
        intro i _
        exact congrArg (LocScale.logDensity g (s.obs i ω)) (shapeScale_latent_chart reflected b hr u hu)
      change sampleLogLikelihood s L n ω (shapeScaleReport reflected b z) ≤
        sampleLogLikelihood s L n ω (m.estimate n ω) at hfit
      rw [he _ hz', he _ hg.1, shapeScaleEncode_report] at hfit
      exact hfit
    exact locScale_mle_limit hp s (regular s) b ms hms
  have h := hlimit hν _ hmaxL
  have he := Reparam.efficient_map (m := ms) (shapeScaleReport_derivative reflected b hp)
    (measurable_shapeScaleReport reflected b) (shapeScaleFreeJacobian_unit reflected b hp) h.2
  rw [shapeScaleReport_truth reflected b hr] at he
  have hdist : AsymptoticallyNormal P m.estimate (shapeScaleFreeTruth b r)
      (shapeScaleFreeInformation reflected b g r)⁻¹ := by
    unfold AsymptoticallyNormal
    have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate (shapeScaleFreeTruth b r) n) P := by
      unfold rootNError
      exact ((m.measurable_estimate n).sub_const (shapeScaleFreeTruth b r) |>.const_smul
        (Real.sqrt (n : ℝ))).aemeasurable
    apply limit_of_sub_tendstoInMeasure
      (a := rootNError m.estimate (shapeScaleFreeTruth b r)) he.2 hmeas
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw hg
    have hh := shapeScaleReport_encode reflected b (m.estimate n ω) hg.1
    simp only [Set.mem_setOf_eq, sub_zero] at hw
    change ε ≤ ‖rootNError m.estimate (shapeScaleFreeTruth b r) n ω -
      rootNError (fun n ↦ shapeScaleReport reflected b ∘ ms.estimate n)
        (shapeScaleFreeTruth b r) n ω‖ at hw
    simp only [rootNError, Function.comp_apply, ms, hh, sub_self, norm_zero] at hw
    exact (not_le_of_gt hε) hw
  exact ⟨consistent_of_rootN_limit (m := m) hdist, he.1, hdist⟩

end Asymptotics.Held

end
