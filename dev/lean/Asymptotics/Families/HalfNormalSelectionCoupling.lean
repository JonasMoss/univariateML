module
public import Asymptotics.Families.HalfStudentNormalBulk
public import Asymptotics.Families.HalfFaceMixed
public import Asymptotics.Families.HalfFaceJointLaw
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal InnerProductSpace
open RealInnerProductSpace
namespace Asymptotics.HalfNormalSelectionCoupling
open HalfStudentNormalConfine HalfStudentNormalBulk
open UnivariateML.SkewLSGaussian (Φ cdf_pos cdf_lt_one cdf_continuous)
open Twopiece2HalfJoint

noncomputable def scoreProjection (b α β x : ℝ) := α*uScore (x/b)+β*tScore (x/b)

theorem projection_measurable (b α β : ℝ) : Measurable (scoreProjection b α β) := by
  unfold scoreProjection uScore tScore
  fun_prop

theorem projection_continuous (b α β : ℝ) : Continuous (scoreProjection b α β) := by
  unfold scoreProjection uScore tScore
  fun_prop

theorem projection_memLp {b : ℝ} (hb : 0<b) (α β : ℝ) :
    MemLp (scoreProjection b α β) 2 (Q b) := by
  obtain ⟨hU,hT⟩ := score_integrable_sq hb
  have hu : MemLp (fun x ↦ uScore (x/b)) 2 (Q b) :=
    (memLp_two_iff_integrable_sq (by unfold uScore; fun_prop)).mpr hU
  have ht : MemLp (fun x ↦ tScore (x/b)) 2 (Q b) :=
    (memLp_two_iff_integrable_sq (by unfold tScore; fun_prop)).mpr hT
  exact (hu.const_mul α).add (ht.const_mul β)

theorem projection_mean {b : ℝ} (hb : 0<b) (α β : ℝ) :
    (∫ x,scoreProjection b α β x ∂Q b)=0 := by
  obtain ⟨hU,hT⟩ := score_means hb
  obtain ⟨iU,iT⟩ := score_integrable_sq hb
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  have hu : Integrable (fun x ↦ uScore (x/b)) (Q b) :=
    ((memLp_two_iff_integrable_sq (by unfold uScore; fun_prop)).mpr iU).integrable (by norm_num)
  have ht : Integrable (fun x ↦ tScore (x/b)) (Q b) :=
    ((memLp_two_iff_integrable_sq (by unfold tScore; fun_prop)).mpr iT).integrable (by norm_num)
  unfold scoreProjection
  rw [integral_add (hu.const_mul α) (ht.const_mul β),integral_const_mul,integral_const_mul,hU,hT]
  ring

noncomputable def variance (α β : ℝ) := α^2/2-2*α*β+7*β^2/2

theorem projection_second {b : ℝ} (hb : 0<b) (α β : ℝ) :
    (∫ x,(scoreProjection b α β x)^2 ∂Q b)=variance α β := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  obtain ⟨h2,h4,h6,h8⟩ := moments hb
  let A := α/2-β/4
  let B := -α/2-β/2
  let C := β/4
  have he (x : ℝ) : (scoreProjection b α β x)^2=
      A^2+2*A*B*(x/b)^2+(B^2+2*A*C)*(x/b)^4+
        2*B*C*(x/b)^6+C^2*(x/b)^8 := by
    unfold scoreProjection uScore tScore A B C
    ring
  simp_rw [he]
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  have i8 : Integrable (fun x ↦ (x/b)^8) (Q b) := even_integrable hb 4
  have h := integral_add ((((integrable_const (A^2)).add (i2.const_mul (2*A*B))).add
      (i4.const_mul (B^2+2*A*C))).add (i6.const_mul (2*B*C))) (i8.const_mul (C^2))
  change (∫ x,A^2+2*A*B*(x/b)^2+(B^2+2*A*C)*(x/b)^4+2*B*C*(x/b)^6+C^2*(x/b)^8 ∂Q b)=_ at h
  rw [h]
  simp only [Pi.add_apply]
  have h' := integral_add (((integrable_const (A^2)).add (i2.const_mul (2*A*B))).add
      (i4.const_mul (B^2+2*A*C))) (i6.const_mul (2*B*C))
  change (∫ x,A^2+2*A*B*(x/b)^2+(B^2+2*A*C)*(x/b)^4+2*B*C*(x/b)^6 ∂Q b)=_ at h'
  rw [h']
  simp only [Pi.add_apply]
  have h'' := integral_add ((integrable_const (A^2)).add (i2.const_mul (2*A*B))) (i4.const_mul (B^2+2*A*C))
  change (∫ x,A^2+2*A*B*(x/b)^2+(B^2+2*A*C)*(x/b)^4 ∂Q b)=_ at h''
  rw [h'']
  simp only [Pi.add_apply]
  rw [integral_add (integrable_const _) (i2.const_mul _)]
  simp only [integral_const,integral_const_mul,h2,h4,h6,h8,probReal_univ,one_smul,Pi.add_apply]
  unfold A B C variance
  ring

theorem variance_nonneg (α β : ℝ) : 0≤variance α β := by
  unfold variance
  nlinarith [sq_nonneg (α-2*β),sq_nonneg β]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem projection_clt {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (α β : ℝ) :
    TendstoInDistribution (normalizedScore s (scoreProjection b α β)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (variance α β).toNNReal) := by
  let S := scoreProjection b α β
  let X (i : ℕ) (ω : Ω) := S (s.obs i ω)
  have hm := projection_measurable b α β
  have hmem := projection_memLp hb α β
  have hmem' : MemLp (X 0) 2 P := (s.law 0).memLp_comp hmem
  have hmean : (∫ ω,X 0 ω ∂P)=0 := by
    change (∫ ω,(S ∘ s.obs 0) ω ∂P)=0
    rw [(s.law 0).integral_comp hm.aestronglyMeasurable]
    exact projection_mean hb α β
  have hv : Var[X 0;P]=variance α β := by
    rw [variance_of_integral_eq_zero hmem'.aemeasurable hmean]
    change (∫ ω,((fun x ↦ (S x)^2) ∘ s.obs 0) ω ∂P)=_
    rw [(s.law 0).integral_comp (hm.pow_const 2).aestronglyMeasurable]
    exact projection_second hb α β
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 (variance α β).toNNReal) := by
    rw [hv]
    exact ⟨measurable_id.aemeasurable,Measure.map_id⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hG hmem'
    (s.independent.comp (fun _ ↦ S) (fun _ ↦ hm)) (fun i ↦ (s.identDistrib i 0).comp hm)
  rw [hmean] at h
  exact h.congr (fun n ↦ ae_of_all _ fun ω ↦ by simp [normalizedScore,X,S]) (ae_of_all _ fun _ ↦ rfl)

/-- Actual SN scale score (beta=0) and normal-seam ST scale and
inverse-df scores (general alpha,beta), coupled to the normal
selection experiment. The variance is no longer an assumption. -/
theorem selection_score_mixed {b a : ℝ} (hb : 0<b) (ha : 0<a) (d α β : ℝ)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,
        (↑(∏ i : Fin n, Φ (((n:ℝ)*s.obs i w-d)/a)):ℂ) *
        Complex.exp ((↑(normalizedScore s (scoreProjection b α β) n w):ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity 0 b 0*(∫ x in Ioi (0:ℝ),1-Φ ((x-d)/a))))):ℂ)*
        charFun (gaussianReal 0 (variance α β).toNNReal) 1)) := by
  have h : halfStudentLaw 0 b=Q b := HalfFaceGedBulk.normal_law_eq hb
  let s' : IIDSample P (Q b) := {obs:=s.obs,independent:=s.independent,law:=fun i ↦ h ▸ s.law i}
  have hCLT := projection_clt hb s' α β
  have hchar := hCLT.tendsto_charFun 1
  rw [Measure.map_id] at hchar
  have hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s (scoreProjection b α β) n w,(1:ℝ)⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 (charFun (gaussianReal 0 (variance α β).toNNReal) 1)) := by
    apply hchar.congr
    intro n
    rw [charFun_apply_real,integral_map (hCLT.forall_aemeasurable n) (by fun_prop)]
    apply integral_congr_ae
    exact ae_of_all _ fun w ↦ by simp [s',normalizedScore,Real.inner_apply]
  have hh := HalfFaceMixed.normal_selection_mixed hb ha d s (projection_measurable b α β)
    (projection_continuous b α β).continuousAt (1:ℝ) hscore
  simpa [Real.inner_apply] using hh

end Sample
#print axioms projection_clt
#print axioms selection_score_mixed
end Asymptotics.HalfNormalSelectionCoupling
end
