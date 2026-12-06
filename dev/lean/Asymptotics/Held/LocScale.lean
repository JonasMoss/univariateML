module

public import Asymptotics.Held.Coordinates
public import Asymptotics.LocScale.Model

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ)

/-- When location is held, inverse scale runs along the straight line
(a, μa). When scale is held, inverse scale is fixed and b varies. -/
@[expose] noncomputable def locScaleDirection (heldLocation : Bool) (p : V) : V :=
  if heldLocation then !₂[1,p 0] else !₂[0,1]

@[expose] noncomputable def locScaleSourceTruth (heldLocation : Bool) (p : V) : U :=
  scalar ((LocScale.toSource p) (if heldLocation then 0 else 1))

theorem locScaleDirection_ne_zero (heldLocation : Bool) (p : V) :
    locScaleDirection heldLocation p ≠ 0 := by
  cases heldLocation
  · intro h
    have h' := congrArg (fun v : V ↦ v 1) h
    norm_num [locScaleDirection] at h'
  · intro h
    have h' := congrArg (fun v : V ↦ v 0) h
    norm_num [locScaleDirection] at h'

/-- Regular limit in the affine source line. This provides the consistency
argument for held location-scale families as well as the Gaussian limit. -/
theorem locScale_source_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law g p))
    (hr : RegularConcaveLikelihood sample
      (LocScale.sourcePoint (LocScale.toSource p) (LocScale.toSource_mapsTo hp))
      (LocScale.sourceLogDensity g) (LocScale.sourceScore g (LocScale.toSource p))
      (LocScale.sourceInformation g p))
    (heldLocation : Bool) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ LocScale.sourceLogDensity g x
        (chart (line (locScaleDirection heldLocation p)) (LocScale.toSource p)
          (locScaleSourceTruth heldLocation p) z))
      (point (line (locScaleDirection heldLocation p))
        (LocScale.sourcePoint (LocScale.toSource p) (LocScale.toSource_mapsTo hp))
        (locScaleSourceTruth heldLocation p)).domain m) :
    Consistent P m.estimate (locScaleSourceTruth heldLocation p) ∧
      Efficient P m.estimate (locScaleSourceTruth heldLocation p)
        (information (line (locScaleDirection heldLocation p)) (LocScale.sourceInformation g p)) :=
  (concave_restrict hr _ (line_injective (locScaleDirection_ne_zero heldLocation p)) _
    |>.mle_limit m hm).2

/-- Source line in direct coordinates, using the free inverse-scale or
scaled-location as the one-dimensional parameter. -/
theorem locScale_chart_eq (b : Bool) (p : V) (z : U) :
    chart (line (locScaleDirection b p)) (LocScale.toSource p)
      (locScaleSourceTruth b p) z =
      if b then !₂[z 0, p 0 * z 0] else !₂[(p 1)⁻¹,z 0] := by
  cases b <;> ext i <;> fin_cases i <;>
    simp [chart, locScaleDirection, locScaleSourceTruth, scalar, line_apply, LocScale.toSource,
      div_eq_mul_inv] <;> ring

@[expose] noncomputable def locScaleReport (b : Bool) (p : V) (z : U) : U :=
  scalar (if b then (z 0)⁻¹ else p 1 * z 0)

@[expose] noncomputable def locScaleEncode (b : Bool) (p : V) (z : U) : U :=
  scalar (if b then (z 0)⁻¹ else z 0 / p 1)

@[expose] def locScaleFreeDomain (b : Bool) : Set U :=
  if b then {z | 0 < z 0} else univ

@[expose] noncomputable def locScaleFreeTruth (b : Bool) (p : V) : U :=
  scalar (p (if b then 1 else 0))

@[expose] noncomputable def locScaleFreeChart (b : Bool) (p : V) (z : U) : V :=
  if b then !₂[p 0,z 0] else !₂[z 0,p 1]

theorem measurable_locScaleReport (b : Bool) (p : V) : Measurable (locScaleReport b p) := by
  cases b
  · exact measurable_scalar.comp ((pr 0).measurable.const_mul _)
  · exact measurable_scalar.comp (pr 0).measurable.inv

theorem measurable_locScaleEncode (b : Bool) (p : V) : Measurable (locScaleEncode b p) := by
  cases b
  · exact measurable_scalar.comp ((pr 0).measurable.div_const _)
  · exact measurable_scalar.comp (pr 0).measurable.inv

theorem locScaleReport_encode (b : Bool) {p : V} (hp : p ∈ LocScale.domain) (z : U) :
    locScaleReport b p (locScaleEncode b p z) = z := by
  have hs : 0 < p 1 := hp
  cases b
  · change scalar (p 1 * (z 0 / p 1)) = z
    rw [mul_comm, div_mul_cancel₀ _ hs.ne', scalar_coord]
  · change scalar ((z 0)⁻¹)⁻¹ = z
    rw [inv_inv, scalar_coord]

theorem locScaleEncode_report (b : Bool) {p : V} (hp : p ∈ LocScale.domain) (z : U) :
    locScaleEncode b p (locScaleReport b p z) = z := by
  have hs : 0 < p 1 := hp
  cases b
  · change scalar (p 1 * z 0 / p 1) = z
    rw [mul_comm, mul_div_cancel_right₀ _ hs.ne', scalar_coord]
  · change scalar ((z 0)⁻¹)⁻¹ = z
    rw [inv_inv, scalar_coord]

theorem locScaleReport_truth (b : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    locScaleReport b p (locScaleSourceTruth b p) = locScaleFreeTruth b p := by
  have hs : 0 < p 1 := hp
  cases b
  · change scalar (p 1 * (p 0 / p 1)) = scalar (p 0)
    congr 1
    field_simp
  · change scalar ((p 1)⁻¹)⁻¹ = scalar (p 1)
    rw [inv_inv]

/-- Derivative of the source-to-physical scalar change of variables. -/
@[expose] noncomputable def locScaleFreeJacobian (b : Bool) (p : V) :
    Matrix (Fin 1) (Fin 1) ℝ :=
  fun _ _ ↦ if b then -(p 1)^2 else p 1

theorem locScaleReport_derivative (b : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    HasFDerivAt (locScaleReport b p)
      (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian b p))
      (locScaleSourceTruth b p) := by
  have hs : 0 < p 1 := hp
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  cases b
  · change HasFDerivAt (fun z : U ↦ p 1 * z 0)
      ((pr 0).comp (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian false p)))
      (locScaleSourceTruth false p)
    have h := ((pr 0).hasFDerivAt (x := locScaleSourceTruth false p)).const_mul (p 1)
    apply h.congr_fderiv
    ext z
    change _ = (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian false p) z) 0
    rw [show (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian false p) z) 0 = _ from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [locScaleFreeJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_one]
  · change HasFDerivAt (fun z : U ↦ (z 0)⁻¹)
      ((pr 0).comp (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian true p)))
      (locScaleSourceTruth true p)
    have hn : (locScaleSourceTruth true p) 0 ≠ 0 := inv_ne_zero hs.ne'
    have h := (hasDerivAt_inv hn).comp_hasFDerivAt (locScaleSourceTruth true p)
      ((pr 0).hasFDerivAt (x := locScaleSourceTruth true p))
    apply h.congr_fderiv
    ext z
    change _ = (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian true p) z) 0
    rw [show (Matrix.toEuclideanCLM (𝕜 := ℝ) (locScaleFreeJacobian true p) z) 0 = _ from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [locScaleFreeJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_one,
      locScaleSourceTruth, scalar, LocScale.toSource, inv_pow]

theorem locScaleFreeJacobian_unit (b : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    IsUnit (locScaleFreeJacobian b p) := by
  rw [Matrix.isUnit_iff_isUnit_det, Matrix.det_fin_one, isUnit_iff_ne_zero]
  have hs : 0 < p 1 := hp
  cases b <;> simp [locScaleFreeJacobian, hs.ne']

/-- The pulled-back source domain is precisely the domain of the free
coordinate after the scalar report map. -/
theorem locScale_report_mem (b : Bool) {p : V} (hp : p ∈ LocScale.domain) (z : U) :
    chart (line (locScaleDirection b p)) (LocScale.toSource p)
        (locScaleSourceTruth b p) z ∈ LocScale.sourceDomain ↔
      locScaleReport b p z ∈ locScaleFreeDomain b := by
  have hs : 0 < p 1 := hp
  rw [locScale_chart_eq]
  cases b
  · simp [LocScale.sourceDomain, locScaleFreeDomain, inv_pos.mpr hs]
  · simp [LocScale.sourceDomain, locScaleFreeDomain, locScaleReport, scalar, inv_pos]

theorem locScale_source_report_eq (b : Bool) {p : V} (hp : p ∈ LocScale.domain)
    (z : U) (hz : chart (line (locScaleDirection b p)) (LocScale.toSource p)
      (locScaleSourceTruth b p) z ∈ LocScale.sourceDomain) :
    LocScale.toLocationScale (chart (line (locScaleDirection b p)) (LocScale.toSource p)
        (locScaleSourceTruth b p) z) =
      locScaleFreeChart b p (locScaleReport b p z) := by
  have hs : 0 < p 1 := hp
  have hz' := hz
  rw [locScale_chart_eq] at hz' ⊢
  cases b
  · ext i
    fin_cases i <;> simp [LocScale.toLocationScale, locScaleFreeChart, locScaleReport,
      scalar, div_inv_eq_mul, mul_comm]
  · have h : 0 < z 0 := hz'
    ext i
    fin_cases i <;> simp [LocScale.toLocationScale, locScaleFreeChart, locScaleReport, scalar]
    field_simp

/-- The scalar target information is the information of the source
slice transported by its scalar Jacobian. -/
@[expose] noncomputable def locScaleFreeInformation (b : Bool) (g : ℝ → ℝ) (p : V) :
    Matrix (Fin 1) (Fin 1) ℝ :=
  Reparam.targetInformation (locScaleFreeJacobian b p)
    (information (line (locScaleDirection b p)) (LocScale.sourceInformation g p))

theorem inv_scalar_matrix (M : Matrix (Fin 1) (Fin 1) ℝ) (h : M 0 0 ≠ 0) :
    M⁻¹ = !![(M 0 0)⁻¹] := by
  apply Matrix.inv_eq_left_inv
  ext i j
  fin_cases i
  fin_cases j
  change (!![(M 0 0)⁻¹] * M) 0 0 = 1
  rw [Matrix.mul_apply, Fin.sum_univ_one]
  simpa using inv_mul_cancel₀ h

theorem scalar_targetInformation_apply (A I : Matrix (Fin 1) (Fin 1) ℝ)
    (hA : A 0 0 ≠ 0) :
    Reparam.targetInformation A I 0 0 = (A 0 0)⁻¹ * I 0 0 * (A 0 0)⁻¹ := by
  unfold Reparam.targetInformation
  rw [inv_scalar_matrix A hA]
  simp [Matrix.mul_apply, Fin.sum_univ_one, Matrix.transpose_apply]

private theorem locScale_jacobian_inv {p : V} (hp : p ∈ LocScale.domain) :
    (LocScale.jacobian (LocScale.toSource p))⁻¹ =
      !![0, -((p 1)^2)⁻¹; (p 1)⁻¹, -(p 0)/(p 1)^2] := by
  have hs : 0 < p 1 := hp
  apply Matrix.inv_eq_left_inv
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [LocScale.jacobian, LocScale.toSource, Matrix.mul_apply, Fin.sum_univ_two,
      inv_pow, hs.ne'] <;> field_simp <;> ring

/-- The transported one-dimensional information is the physical free
coordinate's principal submatrix, not a block of the inverse information. -/
theorem locScaleFreeInformation_eq (b : Bool) (g : ℝ → ℝ) {p : V}
    (hp : p ∈ LocScale.domain) :
    locScaleFreeInformation b g p =
      (LocScale.information g p).submatrix
        (fun _ : Fin 1 ↦ if b then 1 else 0) (fun _ : Fin 1 ↦ if b then 1 else 0) := by
  have hs : 0 < p 1 := hp
  have hne : locScaleFreeJacobian b p 0 0 ≠ 0 := by
    cases b <;> simp [locScaleFreeJacobian, hs.ne']
  ext i j
  fin_cases i
  fin_cases j
  change locScaleFreeInformation b g p 0 0 =
    LocScale.information g p (if b then 1 else 0) (if b then 1 else 0)
  unfold locScaleFreeInformation
  rw [scalar_targetInformation_apply _ _ hne, line_information]
  unfold LocScale.information Reparam.targetInformation
  rw [locScale_jacobian_inv hp]
  cases b <;>
    simp [Matrix.mul_apply, Fin.sum_univ_two, locScaleFreeJacobian, locScaleDirection,
      dotProduct, Matrix.mulVec] <;> field_simp <;> ring

/-- Held physical-coordinate limit for any regular concave location-scale
source. The proof does not use consistency of the all-free MLE. -/
theorem locScale_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law g p))
    (hr : RegularConcaveLikelihood sample
      (LocScale.sourcePoint (LocScale.toSource p) (LocScale.toSource_mapsTo hp))
      (LocScale.sourceLogDensity g) (LocScale.sourceScore g (LocScale.toSource p))
      (LocScale.sourceInformation g p))
    (b : Bool) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ LocScale.logDensity g x (locScaleFreeChart b p z))
      (locScaleFreeDomain b) m) :
    Consistent P m.estimate (locScaleFreeTruth b p) ∧
      Efficient P m.estimate (locScaleFreeTruth b p) (locScaleFreeInformation b g p) := by
  let A := line (locScaleDirection b p)
  let t := locScaleSourceTruth b p
  let f := chart A (LocScale.toSource p) t
  let D := f ⁻¹' LocScale.sourceDomain
  let ms : EstimatorSequence Ω U :=
    ⟨fun n ↦ locScaleEncode b p ∘ m.estimate n,
      fun n ↦ (measurable_locScaleEncode b p).comp (m.measurable_estimate n)⟩
  have hmem (z : U) : z ∈ D ↔ locScaleReport b p z ∈ locScaleFreeDomain b :=
    locScale_report_mem b hp z
  have hmap : MapsTo (locScaleReport b p) D (locScaleFreeDomain b) :=
    fun z hz ↦ (hmem z).mp hz
  have hsurj : SurjOn (locScaleReport b p) D (locScaleFreeDomain b) := by
    intro z hz
    refine ⟨locScaleEncode b p z, (hmem _).mpr ?_, locScaleReport_encode b hp z⟩
    simpa only [locScaleReport_encode b hp] using hz
  have hl (n : ℕ) (ω : Ω) :
      EqOn (sampleLogLikelihood sample (fun x z ↦ LocScale.sourceLogDensity g x (f z)) n ω)
        (sampleLogLikelihood sample (fun x z ↦ LocScale.logDensity g x
          (locScaleFreeChart b p z)) n ω ∘ locScaleReport b p) D := by
    intro z hz
    apply Finset.sum_congr rfl
    intro i _
    change LocScale.sourceLogDensity g (sample.obs i ω) (f z) =
      LocScale.logDensity g (sample.obs i ω) (locScaleFreeChart b p (locScaleReport b p z))
    rw [LocScale.likelihood_eq g _ hz, locScale_source_report_eq b hp z hz]
  have hms : MaximizesInProbability sample
      (fun x z ↦ LocScale.sourceLogDensity g x (f z)) D ms := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hf hg
    have he : locScaleReport b p (ms.estimate n ω) = m.estimate n ω :=
      locScaleReport_encode b hp _
    have hz : ms.estimate n ω ∈ D := (hmem _).mpr (he.symm ▸ hg.1)
    exact hf ⟨hz, (Reparam.isMaxOn_iff_of_eqOn hmap hsurj (hl n ω) hz).mpr (he.symm ▸ hg.2)⟩
  have h := locScale_source_limit hp sample hr b ms hms
  have he := Reparam.efficient_map (m := ms) (locScaleReport_derivative b hp)
    (measurable_locScaleReport b p) (locScaleFreeJacobian_unit b hp) h.2
  have hh : (fun n ↦ locScaleReport b p ∘ ms.estimate n) = m.estimate :=
    funext fun n ↦ funext fun ω ↦ locScaleReport_encode b hp _
  rw [hh, locScaleReport_truth b hp] at he
  exact ⟨consistent_of_rootN_limit (m := m) he.2, he⟩

end Asymptotics.Held

end
