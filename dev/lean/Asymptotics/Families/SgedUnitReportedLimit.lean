module
public import Asymptotics.Families.SgedUnitReportedLocal
public import Asymptotics.Families.NonsmoothFaceLimit
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.SgedSubunit
open Asymptotics.Chaining
local notation "V" => SgedRegular.V
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)

theorem unitReported_truth_mem {p : V} (hp : p∈SgedRegular.fullDomain) (e : Fin k ↪ Fin 4) :
    Held.freeTruth e p∈unitReportedSlice p e := by
  change Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) (Held.freeTruth e p)∈SgedRegular.fullDomain
  simpa [Held.chart] using hp

theorem unitReported_tangent {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2) :
    Face.tangent (unitReportedSlice p e) (Held.freeTruth e p)={h : F | 0≤h i} := by
  let t := Held.freeTruth e p
  let D := unitReportedSlice p e
  have ht : t∈D := unitReported_truth_mem hp e
  obtain ⟨r,hr,hball,_,_,_⟩ := unitReported_local_lip hp hv e i hi
  have hclosed : IsClosed {h : F | 0≤h i} := isClosed_le continuous_const (PiLp.continuous_apply 2 _ i)
  apply le_antisymm
  · apply hclosed.closure_subset_iff.mpr
    rintro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have he := unitReportedSlice_half hv e i hi _ hn
    change t i≤(t+(Face.scale n)⁻¹ • h) i at he
    rw [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] at he
    exact (nonneg_of_mul_nonneg_right (by linarith : 0≤(Face.scale n)⁻¹*h i) (inv_pos.mpr (Face.scale_pos n)))
  · intro h hh
    have hh' : 0≤h i := hh
    have hroot : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    obtain ⟨n,hn,hlarge⟩ := ((eventually_gt_atTop (0:ℕ)).and (hroot.eventually (eventually_ge_atTop (‖h‖/r)))).exists
    have hsmall : ‖(Face.scale n)⁻¹ • h‖≤r := by
      rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),← div_eq_inv_mul]
      apply (div_le_iff₀ (Face.scale_pos n)).mpr
      rw [Face.scale_eq hn]
      simpa [mul_comm] using (div_le_iff₀ hr).mp hlarge
    have hq : t+(Face.scale n)⁻¹ • h∈D := hball _
      (by rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left])
      (by rw [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]; exact le_add_of_nonneg_right (mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh'))
    exact Face.local_subset_tangent D t n hq

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem unitReported_sample_measurable (p : V) (e : Fin k ↪ Fin 4)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood sample (unitReportedCriterion p e) n w (m.estimate n w)-
      sampleLogLikelihood sample (unitReportedCriterion p e) n w (Held.freeTruth e p)) P := by
  unfold sampleLogLikelihood
  apply AEMeasurable.sub
  · apply Finset.aemeasurable_fun_sum
    intro j hj
    change AEMeasurable ((Function.uncurry (unitReportedCriterion p e)) ∘
      (fun w ↦ (sample.obs j w,m.estimate n w))) P
    exact (unitReportedCriterion_joint_measurable p e).comp_aemeasurable
      ((sample.law j).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)
  · apply Finset.aemeasurable_fun_sum
    intro j hj
    change AEMeasurable ((fun x ↦ unitReportedCriterion p e x (Held.freeTruth e p)) ∘ sample.obs j) P
    exact (unitReportedCriterion_measurable p e _).comp_aemeasurable (sample.law j).aemeasurable

set_option maxHeartbeats 400000 in
/-- All reported-coordinate held patterns with free shape at the
shape-one face. Information is in the reported free coordinates and
the Gaussian experiment is projected onto the one-sided shape cone. -/
theorem held_unit_shape_reported_mle_limit {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (unitReportedCriterion p e) (unitReportedSlice p e) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    let I := unitReportedInformation p e
    let H := faceInformation (unitReportedScore_moments hp hv e).posDef
    let b := Face.argmax (C := Face.tangent (unitReportedSlice p e) (Held.freeTruth e p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (unitReported_truth_mem hp e)) H
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop (fun z : F ↦ b (op I z))
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) := by
  let t := Held.freeTruth e p
  let D := unitReportedSlice p e
  let ℓ := unitReportedCriterion p e
  let I := unitReportedInformation p e
  let s := unitReportedScore p e
  let moments := unitReportedScore_moments hp hv e
  let := SgedRegular.probability hp
  have ht := unitReported_truth_mem hp e
  have hcons := SgedRegular.held_consistent hp sample e m hm
  refine ⟨hcons,?_⟩
  obtain ⟨r,hr,hball,B,E,hB,hBLp,hEi,hS,hLip,hEnv⟩ := unitReported_envelopes hp hv e i hi
  have hd0 : 0<k := Nat.zero_lt_of_lt i.isLt
  have hd6 : k<6 := by
    have hh := Fintype.card_le_of_injective e e.injective
    simp at hh
    omega
  have hC1 : ∀ᵐ x ∂SgedRegular.law p, ContDiffAt ℝ 1 (ℓ x) t ∧ HasFDerivAt (ℓ x) (innerSL ℝ (s x)) t := by
    have hn : SgedRegular.law p {(SgedRegular.chart p).2.1}=0 := (SgedRegular.law_null_iff _ _).mpr (measure_singleton _)
    have hae : ∀ᵐ x ∂SgedRegular.law p, x≠(SgedRegular.chart p).2.1 := by
      rw [ae_iff]
      simpa using hn
    exact hae.mono fun x hx ↦ unitReportedCriterion_C1 hp hv e hx
  have ht0 : Held.chart (Held.includeCoordinates e) p t t=p := by simp [Held.chart]
  have hNorm (z : F) (hz : z∈D) (_ : ‖z-t‖≤r) : (∫ x,exp (ℓ x z-ℓ x t) ∂SgedRegular.law p)=1 := by
    unfold ℓ unitReportedCriterion
    rw [ht0]
    exact SgedRegular.exp_contrast_integral (show Held.chart (Held.includeCoordinates e) p t z∈SgedRegular.fullDomain from hz)
  have hMeas := unitReported_sample_measurable p e sample m
  have h := nonsmooth_face_mle_limit t D i (unitReportedSlice_convex p e) ht
    (unitReportedSlice_half hv e i hi) ℓ s I moments hr hball (unitReportedCriterion_measurable p e)
    hC1 B E hB hBLp hEi hS hLip hEnv hNorm hd0 hd6 sample m hcons hm hMeas
  exact h

end Asymptotics.SgedSubunit
end
