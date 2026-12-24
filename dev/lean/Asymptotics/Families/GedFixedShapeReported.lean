module
public import Asymptotics.Families.GedCuspLocationLimit
import all Asymptotics.Families.GedSubunitMoments
import all Asymptotics.Families.GedCuspL2
import Mathlib.Analysis.Calculus.FDeriv.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.GedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

noncomputable def rateEncode (σ v : ℝ) (u : V) : V :=
  WithLp.toLp 2 ![u 0,if 0<u 1 then (σ/u 1)^v else u 1]
noncomputable def rateDecode (σ v : ℝ) (u : V) : V :=
  WithLp.toLp 2 ![u 0,if 0<u 1 then σ*(u 1)^(-1/v) else u 1]

theorem rateEncode_mem {σ v : ℝ} (hσ : 0<σ) (u : V) :
    rateEncode σ v u∈jointDomain ↔ u∈jointDomain := by
  change (0 < if 0<u 1 then (σ/u 1)^v else u 1) ↔ 0<u 1
  split_ifs with h
  · exact iff_of_true (rpow_pos_of_pos (div_pos hσ h) _) h
  · rfl

theorem rateDecode_mem {σ v : ℝ} (hσ : 0<σ) (u : V) :
    rateDecode σ v u∈jointDomain ↔ u∈jointDomain := by
  change (0 < if 0<u 1 then σ*(u 1)^(-1/v) else u 1) ↔ 0<u 1
  split_ifs with h
  · exact iff_of_true (mul_pos hσ (rpow_pos_of_pos h _)) h
  · rfl

theorem decode_encode {σ v : ℝ} (hσ : 0<σ) (hv : 0<v) (u : V) :
    rateDecode σ v (rateEncode σ v u)=u := by
  ext i
  fin_cases i
  · rfl
  · change (if 0<(if 0<u 1 then (σ/u 1)^v else u 1) then
      σ*(if 0<u 1 then (σ/u 1)^v else u 1)^(-1/v) else
      (if 0<u 1 then (σ/u 1)^v else u 1))=u 1
    by_cases h : 0<u 1
    · rw [ite_eq_left h,ite_eq_left (rpow_pos_of_pos (div_pos hσ h) _),
        ← rpow_mul (div_nonneg hσ.le h.le),show v*(-1/v)= -1 by field_simp [hv.ne'],rpow_neg_one]
      field_simp [h.ne',hσ.ne']
    · rw [ite_eq_right h,ite_eq_right h]

theorem encode_decode {σ v : ℝ} (hσ : 0<σ) (hv : 0<v) (u : V) :
    rateEncode σ v (rateDecode σ v u)=u := by
  ext i
  fin_cases i
  · rfl
  · change (if 0<(if 0<u 1 then σ*(u 1)^(-1/v) else u 1) then
      (σ/(if 0<u 1 then σ*(u 1)^(-1/v) else u 1))^v else
      (if 0<u 1 then σ*(u 1)^(-1/v) else u 1))=u 1
    by_cases h : 0<u 1
    · rw [ite_eq_left h,ite_eq_left (mul_pos hσ (rpow_pos_of_pos h _)),
        show σ/(σ*(u 1)^(-1/v))=((u 1)^(-1/v))⁻¹ by field_simp [hσ.ne',(rpow_pos_of_pos h _).ne'],
        ← rpow_neg h.le,← rpow_mul h.le,show -(-1/v)*v=1 by field_simp [hv.ne'],rpow_one]
    · rw [ite_eq_right h,ite_eq_right h]

theorem rateEncode_measurable (σ v : ℝ) : Measurable (rateEncode σ v) := by
  unfold rateEncode
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 _ 0).measurable
  · exact Measurable.ite (measurableSet_lt measurable_const (PiLp.continuous_apply 2 _ 1).measurable) (by fun_prop) (by fun_prop)

theorem rateDecode_measurable (σ v : ℝ) : Measurable (rateDecode σ v) := by
  unfold rateDecode
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 _ 0).measurable
  · exact Measurable.ite (measurableSet_lt measurable_const (PiLp.continuous_apply 2 _ 1).measurable) (by fun_prop) (by fun_prop)

noncomputable def derivativeMatrix (σ v : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![1,-σ/v]

theorem decode_derivative {p : Parameter} {σ v : ℝ} (hσ : 0<σ) (hv : 0<v) :
    HasFDerivAt (rateDecode σ v) (op (derivativeMatrix σ v)) (jointTruth p) := by
  let x := jointTruth p
  let f : V → Fin 2 → ℝ := fun u ↦ ![u 0,σ*(u 1)^(-1/v)]
  let D : V →L[ℝ] (Fin 2 → ℝ) := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 2 ↦ ℝ)).toContinuousLinearMap.comp (op (derivativeMatrix σ v))
  have hf : HasFDerivAt f D x := by
    apply hasFDerivAt_pi'.mpr
    intro i
    fin_cases i
    · have he : (ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 2 ↦ ℝ) 0).comp D =
          PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0 := by
        ext u
        change (op (derivativeMatrix σ v) u) 0=u 0
        simp [derivativeMatrix,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec_diagonal]
      change HasFDerivAt (fun u : V ↦ u 0) ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 2 ↦ ℝ) 0).comp D) x
      rw [he]
      exact (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0).hasFDerivAt
    · have he : (ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 2 ↦ ℝ) 1).comp D =
          (-σ/v) • PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1 := by
        ext u
        change (op (derivativeMatrix σ v) u) 1=(-σ/v)*u 1
        simp [derivativeMatrix,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec_diagonal]
      change HasFDerivAt (fun u : V ↦ σ*(u 1)^(-1/v)) ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 2 ↦ ℝ) 1).comp D) x
      rw [he]
      have h := ((hasDerivAt_rpow_const (x := (1:ℝ)) (p := (-1/v)) (Or.inl one_ne_zero)).const_mul σ).comp_hasFDerivAt x
        ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).hasFDerivAt (x := x))
      have hh : σ*(-1/v*(1:ℝ)^(-1/v-1)) = -σ/v := by rw [one_rpow];ring
      rw [hh] at h
      exact h
  have h := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 2 ↦ ℝ)).symm.hasFDerivAt.comp x hf
  have h' : HasFDerivAt (fun u ↦ WithLp.toLp 2 (f u)) (op (derivativeMatrix σ v)) x := by
    have hD : (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 2 ↦ ℝ)).symm.toContinuousLinearMap.comp D=op (derivativeMatrix σ v) := by
      ext u
      rfl
    rw [hD] at h
    exact h
  apply h'.congr_of_eventuallyEq
  have he : ∀ᶠ u : V in 𝓝 x, 0<u 1 := ((continuous_const.continuousAt).eventually_lt
    (PiLp.continuous_apply 2 _ 1).continuousAt (show 0<x 1 from by change (0:ℝ)<1;norm_num))
  filter_upwards [he] with u hu
  simp [rateDecode,f,hu]

theorem derivativeMatrix_unit {σ v : ℝ} (hσ : 0<σ) (hv : 0<v) :
    IsUnit (derivativeMatrix σ v) := by
  rw [Matrix.isUnit_iff_isUnit_det,derivativeMatrix,Matrix.det_diagonal,Fin.prod_univ_two]
  simp [hσ.ne',hv.ne']

theorem reported_information {p : Parameter} (hp : p∈domain) {σ : ℝ} (hσ : 0<σ) :
    Reparam.targetInformation (derivativeMatrix σ p.2.2) (jointInfo p)=
      Matrix.diagonal ![locationInformation p,p.2.2/σ^2] := by
  have hi : (derivativeMatrix σ p.2.2)⁻¹=Matrix.diagonal ![1,-p.2.2/σ] := by
    apply Matrix.inv_eq_right_inv
    rw [derivativeMatrix,Matrix.diagonal_mul_diagonal]
    ext i j
    fin_cases i <;> fin_cases j <;> simp
    field_simp [hσ.ne',hp.2.ne']
  unfold Reparam.targetInformation jointInfo
  rw [hi,Matrix.diagonal_transpose,Matrix.diagonal_mul_diagonal,Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  fin_cases i
  · simp
  · simp
    field_simp [hσ.ne',hp.2.ne']

noncomputable def reportedCriterion (v : ℝ) (x : ℝ) (u : V) :=
  logDensity x (heldReportedParam (u 0) (u 1) v)

theorem reported_criterion_eq {μ σ v : ℝ} (hσ : 0<σ) (hv : 0<v) {u : V} (hu : u∈jointDomain) (x : ℝ) :
    jointCriterion (heldReportedParam μ σ v) x (rateEncode σ v u)=reportedCriterion v x u := by
  let p := heldReportedParam μ σ v
  have hp := heldReportedParam_mem (μ := μ) hσ hv
  have hu0 : 0<u 1 := hu
  have henc := (rateEncode_mem (v := v) hσ u).mpr hu
  have hD := decode_encode hσ hv u
  have hDe : σ*(rateEncode σ v u 1)^(-1/v)=u 1 := by
    have hh := congrArg (fun z : V ↦ z 1) hD
    change (if 0<rateEncode σ v u 1 then σ*(rateEncode σ v u 1)^(-1/v) else rateEncode σ v u 1)=u 1 at hh
    rw [ite_eq_left (show 0<rateEncode σ v u 1 from henc)] at hh
    exact hh
  have hF : 0<UnivariateML.Ged.sdFactor v := by
    unfold UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hv))
      (Gamma_pos_of_pos (one_div_pos.mpr hv)))
  have hW : jointWidth p (rateEncode σ v u)=u 1/UnivariateML.Ged.sdFactor v := by
    unfold jointWidth p heldReportedParam
    change σ/UnivariateML.Ged.sdFactor v*(rateEncode σ v u 1)^(-1/v)=_
    rw [show σ/UnivariateML.Ged.sdFactor v*(rateEncode σ v u 1)^(-1/v)=
      (σ*(rateEncode σ v u 1)^(-1/v))/UnivariateML.Ged.sdFactor v by ring,hDe]
  rw [jointCriterion_eq hp henc]
  unfold reportedCriterion
  have hq : (heldReportedParam (u 0) (u 1) v)∈domain := heldReportedParam_mem hu0 hv
  have hchart : jointChart p (rateEncode σ v u)=(v,u 0,u 1/UnivariateML.Ged.sdFactor v,u 1/UnivariateML.Ged.sdFactor v) := by
    unfold jointChart
    rw [hW]
    rfl
  rw [hchart]
  let q := heldReportedParam (u 0) (u 1) v
  have he : SgedKernel.logDensity x (v,u 0,u 1/UnivariateML.Ged.sdFactor v,u 1/UnivariateML.Ged.sdFactor v)=logDensity x q := by
    change SgedKernel.logDensity x (q.2.2,q.1,q.2.1,q.2.1)=logDensity x q
    rw [← jointChart_truth q,← jointCriterion_eq hq (jointTruth_mem q),joint_truth_criterion]
  exact he

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Both reported mean and standard deviation free, shape held in the
entire finite-information cusp stratum. -/
theorem held_shape_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (reportedCriterion v) jointDomain m) :
    let p := heldReportedParam μ σ v
    let truth : V := WithLp.toLp 2 ![μ,σ]
    Consistent P m.estimate truth ∧ Efficient P m.estimate truth
      (Matrix.diagonal ![locationInformation p,v/σ^2]) := by
  let p := heldReportedParam μ σ v
  have hv0 : 0<v := by linarith
  have hp := heldReportedParam_mem (μ := μ) hσ hv0
  let ms : EstimatorSequence Ω V := ⟨fun n ↦ rateEncode σ v ∘ m.estimate n,
    fun n ↦ (rateEncode_measurable σ v).comp (m.measurable_estimate n)⟩
  have hms : MaximizesInProbability sample (jointCriterion p) jointDomain ms := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hfit
    apply hbad
    refine ⟨(rateEncode_mem hσ _).mpr hfit.1,?_⟩
    intro q hq
    have hq' := (rateDecode_mem (v := v) hσ q).mpr hq
    have he (u : V) (hu : u∈jointDomain) :
      sampleLogLikelihood sample (jointCriterion p) n w (rateEncode σ v u)=
      sampleLogLikelihood sample (reportedCriterion v) n w u :=
      Finset.sum_congr rfl fun i _ ↦ reported_criterion_eq hσ hv0 hu _
    change sampleLogLikelihood sample (jointCriterion p) n w q≤
      sampleLogLikelihood sample (jointCriterion p) n w (rateEncode σ v (m.estimate n w))
    rw [← encode_decode hσ hv0 q,he _ hq',he _ hfit.1]
    exact hfit.2 hq'
  have h := (joint_rate_mle_limit hp hv hv1 sample ms hms).2
  have H := Reparam.efficient_map (m := ms) (decode_derivative (p := p) hσ hv0)
    (rateDecode_measurable σ v) (derivativeMatrix_unit hσ hv0) h
  have he : (fun n ↦ rateDecode σ v ∘ ms.estimate n)=m.estimate := by
    funext n w
    exact decode_encode hσ hv0 _
  have ht : rateDecode σ v (jointTruth p)=(WithLp.toLp 2 ![μ,σ] : V) := by
    unfold rateDecode jointTruth p heldReportedParam
    simp
  rw [he,ht] at H
  change Efficient P m.estimate (WithLp.toLp 2 ![μ,σ])
    (Reparam.targetInformation (derivativeMatrix σ p.2.2) (jointInfo p)) at H
  rw [reported_information hp hσ] at H
  exact ⟨consistent_of_rootN_limit H.2,H⟩
end Asymptotics.GedSubunit
end
