module
public import Asymptotics.Families.HalfTMovingEndpoint
public import Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.JumpReduction
public import Asymptotics.Face.StudentT

set_option linter.style.header false

public section
open Real MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal
namespace Asymptotics.HalfTNormalInformation
open Asymptotics.Threshold

noncomputable def Q := jumpLaw 0 (hnormDensity 0 1)

noncomputable def scaleScore (x : ℝ) := x^2-1
noncomputable def shapeScore (x : ℝ) := (x^4-2*x^2-1)/4

theorem moment_recurrence (k : ℕ) :
    (∫ x, x^(2*(k+1)) ∂Q) = (2*(k:ℝ)+1)*(∫ x, x^(2*k) ∂Q) := by
  have h1 := hnorm_even_moment (μ:=0) (σ:=1) (by norm_num) k
  have h2 := hnorm_even_moment (μ:=0) (σ:=1) (by norm_num) (k+1)
  simp only [sub_zero,one_pow,mul_one,div_one,Nat.cast_mul,Nat.cast_ofNat,Nat.cast_add,Nat.cast_one] at h1 h2
  change (∫ x, x^(2*(k+1)) ∂jumpLaw 0 (hnormDensity 0 1)) = _
  unfold Q
  rw [h1,h2]
  rw [show -(2*((k:ℝ)+1)+1)/2 = -(2*(k:ℝ)+1)/2 + -1 by ring,
    rpow_add (by norm_num : 0<(1/(2:ℝ))),rpow_neg_one,
    show (2*((k:ℝ)+1)+1)/2 = (2*(k:ℝ)+1)/2+1 by ring,
    Gamma_add_one (by positivity)]
  norm_num
  ring

/-- Exact even moments up to order eight supply the two-dimensional
normal-face information. -/
theorem normal_even_moments [IsProbabilityMeasure Q] :
    (∫ x, x^2 ∂Q)=1 ∧ (∫ x, x^4 ∂Q)=3 ∧
    (∫ x, x^6 ∂Q)=15 ∧ (∫ x, x^8 ∂Q)=105 := by
  have h0 := moment_recurrence 0
  have h1 := moment_recurrence 1
  have h2 := moment_recurrence 2
  have h3 := moment_recurrence 3
  norm_num [integral_const] at h0 h1 h2 h3
  exact ⟨by linarith,by linarith,by linarith,by linarith⟩

/-- Normal-face scale and inverse-df score moments in standardized
physical half-normal observations. The off-diagonal term is nonzero:
the inverse-df score is not the efficient quartic residual until the
scale projection is removed. -/
theorem score_products [IsProbabilityMeasure Q] :
    (∫ x, scaleScore x ∂Q)=0 ∧ (∫ x, shapeScore x ∂Q)=0 ∧
    (∫ x, (scaleScore x)^2 ∂Q)=2 ∧
    (∫ x, scaleScore x*shapeScore x ∂Q)=2 ∧
    (∫ x, (shapeScore x)^2 ∂Q)=7/2 := by
  obtain ⟨h2,h4,h6,h8⟩ := normal_even_moments
  have i2 : Integrable (fun x : ℝ ↦ x^2) Q := Integrable.of_integral_ne_zero (by rw [h2]; norm_num)
  have i4 : Integrable (fun x : ℝ ↦ x^4) Q := Integrable.of_integral_ne_zero (by rw [h4]; norm_num)
  have i6 : Integrable (fun x : ℝ ↦ x^6) Q := Integrable.of_integral_ne_zero (by rw [h6]; norm_num)
  have i8 : Integrable (fun x : ℝ ↦ x^8) Q := Integrable.of_integral_ne_zero (by rw [h8]; norm_num)
  have ic : Integrable (fun _ : ℝ ↦ (1:ℝ)) Q := integrable_const _
  have subI {f g : ℝ→ℝ} (hf : Integrable f Q) (hg : Integrable g Q) :
      (∫ x, f x-g x ∂Q)=(∫ x,f x ∂Q)-(∫ x,g x ∂Q) := integral_sub hf hg
  have addI {f g : ℝ→ℝ} (hf : Integrable f Q) (hg : Integrable g Q) :
      (∫ x, f x+g x ∂Q)=(∫ x,f x ∂Q)+(∫ x,g x ∂Q) := integral_add hf hg
  have i2c (c : ℝ) : Integrable (fun x : ℝ ↦ c*x^2) Q := i2.const_mul c
  have i4c (c : ℝ) : Integrable (fun x : ℝ ↦ c*x^4) Q := i4.const_mul c
  have i6c (c : ℝ) : Integrable (fun x : ℝ ↦ c*x^6) Q := i6.const_mul c
  have i42 : Integrable (fun x : ℝ ↦ x^4-2*x^2) Q := i4.sub (i2c 2)
  have i64 : Integrable (fun x : ℝ ↦ x^6-3*x^4) Q := i6.sub (i4c 3)
  have i642 : Integrable (fun x : ℝ ↦ x^6-3*x^4+x^2) Q := i64.add i2
  have i86 : Integrable (fun x : ℝ ↦ x^8-4*x^6) Q := i8.sub (i6c 4)
  have i864 : Integrable (fun x : ℝ ↦ x^8-4*x^6+2*x^4) Q := i86.add (i4c 2)
  have i8642 : Integrable (fun x : ℝ ↦ x^8-4*x^6+2*x^4+4*x^2) Q := i864.add (i2c 4)
  refine ⟨?_,?_,?_,?_,?_⟩
  · unfold scaleScore
    rw [integral_sub i2 ic,h2,integral_const]
    simp
  · unfold shapeScore
    simp only [div_eq_mul_inv]
    rw [integral_mul_const,subI i42 ic,
      subI i4 (i2c 2),integral_const_mul,h4,h2,integral_const]
    norm_num
  · have he : (fun x ↦ (scaleScore x)^2) = fun x ↦ x^4-2*x^2+1 := by
      funext x; unfold scaleScore; ring
    rw [he,addI i42 ic,
      subI i4 (i2c 2),integral_const_mul,h4,h2,integral_const]
    norm_num
  · have he : (fun x ↦ scaleScore x*shapeScore x) =
        fun x ↦ (x^6-3*x^4+x^2+1)/4 := by
      funext x; unfold scaleScore shapeScore; ring
    rw [he]
    simp only [div_eq_mul_inv]
    rw [integral_mul_const,addI i642 ic,
      addI i64 i2,
      subI i6 (i4c 3),integral_const_mul,h6,h4,h2,integral_const]
    norm_num
  · have he : (fun x ↦ (shapeScore x)^2) =
        fun x ↦ (x^8-4*x^6+2*x^4+4*x^2+1)/16 := by
      funext x; unfold shapeScore; ring
    rw [he]
    simp only [div_eq_mul_inv]
    rw [integral_mul_const,addI i8642 ic,
      addI i864 (i2c 4),
      addI i86 (i4c 2),
      subI i8 (i6c 4)]
    simp only [integral_const_mul,h8,h6,h4,h2,integral_const]
    norm_num

/-- Marginal inverse-df truth score and endpoint are asymptotically
independent under the standard half-normal member. This is a score
experiment, not yet a transfer to a finite or face fit. -/
theorem normal_shape_score_joint {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0<sqrt (2/Real.pi) by positivity)
    TendstoInDistribution (fun (n:ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      normalizedScore s shapeScore n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (sqrt (2/Real.pi))).prod (gaussianReal 0 ((7/2:ℝ).toNNReal))) := by
  let : IsProbabilityMeasure Q := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : IsProbabilityMeasure (jumpLaw 0 (hnormDensity 0 1)) := inferInstanceAs (IsProbabilityMeasure Q)
  obtain ⟨_,hm,_,_,hprod⟩ := score_products
  have hmeas : Measurable shapeScore := by unfold shapeScore; fun_prop
  have h2 : MemLp shapeScore 2 Q := (memLp_two_iff_integrable_sq hmeas.aestronglyMeasurable).2
    (Integrable.of_integral_ne_zero (by rw [hprod]; norm_num))
  have hv : Var[shapeScore;Q]=7/2 := by
    rw [variance_eq_sub h2,hm]
    simp only [Pi.pow_apply,zero_pow (by decide : (2:ℕ)≠0),sub_zero]
    exact hprod
  let X : ℕ→Ω→ℝ := fun i ω ↦ shapeScore (s.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[X 0;P]=7/2 := by
    change Var[shapeScore ∘ s.obs 0;P]=_
    rw [←variance_map hmeas.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((7/2:ℝ).toNNReal)) := ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ shapeScore) (fun _ ↦ hmeas))
    (fun i ↦ (s.identDistrib i 0).comp hmeas)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (sqrt n)⁻¹*(∑ i∈Finset.range n,X i ω-
    (n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  have hCLT : TendstoInDistribution (normalizedScore s shapeScore) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((7/2:ℝ).toNNReal)) := by
    refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [normalizedScore,X,smul_eq_mul]
  have hsl : Tendsto (fun t : ℝ ↦ cdf Q (0+t)/t) (𝓝[>] 0) (𝓝 (sqrt (2/Real.pi))) := by
    have h := jump_density_slope (θ:=0) (d:=hnormDensity 0 1)
      (by unfold hnormDensity; fun_prop) (by intro x; unfold hnormDensity; positivity)
    simpa [Q,hnormDensity] using h
  simpa only [sub_zero] using jump_score_joint s (show 0<sqrt (2/Real.pi) by positivity)
    hsl shapeScore hmeas h2 hm hCLT

#print axioms moment_recurrence
#print axioms normal_even_moments
#print axioms score_products
#print axioms normal_shape_score_joint

end Asymptotics.HalfTNormalInformation
end
