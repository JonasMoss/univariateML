module
public import Asymptotics.Families.SgedHalfFaceExperiment
public import Asymptotics.Families.Twopiece2HalfJoint
public import Asymptotics.Basic.Limit
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfFaceGedBulk
open SgedHalfFaceExperiment

/-- Fixed-shape ordinary width score of the surviving half GED. -/
noncomputable def score (v b x : ℝ) := (v*(x/b)^v-1)/b

theorem score_measurable (v b : ℝ) : Measurable (score v b) := by
  unfold score
  fun_prop

theorem score_cont {v b : ℝ} (hv : 0<v) : Continuous (score v b) := by
  unfold score
  exact ((((continuous_rpow_const hv.le).comp (continuous_id.div_const b)).const_mul v).sub continuous_const).div_const b

theorem power_moment {v b k : ℝ} (hv : 0<v) (hb : 0<b) (hk : -1<k) :
    (∫ x,(x/b)^k ∂halfLaw v b)=Gamma ((k+1)/v)/Gamma (1/v) := by
  rw [integral_half hv hb]
  simp_rw [halfDensity,show ∀ x : ℝ, peak v b*exp (-(x/b)^v)*(x/b)^k =
    peak v b*((x/b)^k*exp (-(x/b)^v)) from fun x ↦ by ring]
  rw [integral_const_mul,SgedSubunit.right_standardized_moment hv hb hk]
  unfold peak
  rw [add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [hv.ne',hb.ne',(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']

theorem power_integrable {v b k : ℝ} (hv : 0<v) (hb : 0<b) (hk : -1<k) :
    Integrable (fun x : ℝ ↦ (x/b)^k) (halfLaw v b) := by
  apply Integrable.of_integral_ne_zero
  rw [power_moment hv hb hk]
  exact (div_pos (Gamma_pos_of_pos (div_pos (by linarith) hv))
    (Gamma_pos_of_pos (one_div_pos.mpr hv))).ne'

theorem ae_pos {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∀ᵐ x ∂halfLaw v b,0<x := by
  rw [halfLaw,ae_withDensity_iff (halfDensity_measurable v b).ennreal_ofReal]
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact fun _ ↦ hx

theorem power_square {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∀ᵐ x ∂halfLaw v b, ((x/b)^v)^2=(x/b)^(2*v) := by
  filter_upwards [ae_pos hv hb] with x hx
  rw [← Real.rpow_natCast,← Real.rpow_mul (div_nonneg hx.le hb.le)]
  norm_num
  congr 1
  ring

theorem power_memLp {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    MemLp (fun x : ℝ ↦ (x/b)^v) 2 (halfLaw v b) := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  apply (power_integrable hv hb (k:=2*v) (by linarith)).congr
  filter_upwards [power_square hv hb] with x hx
  exact hx.symm

theorem score_memLp {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    MemLp (score v b) 2 (halfLaw v b) := by
  let _ := half_probability hv hb
  have h := (((power_memLp hv hb).const_mul v).sub (memLp_const 1)).const_mul b⁻¹
  convert h using 1
  funext x
  simp [score,div_eq_mul_inv,mul_comm]

theorem first_power {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,(x/b)^v ∂halfLaw v b)=1/v := by
  rw [power_moment hv hb (by linarith)]
  rw [show (v+1)/v=1/v+1 by field_simp [hv.ne']; ring,
    Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']

theorem second_power {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,((x/b)^v)^2 ∂halfLaw v b)=(1/v)*(1/v+1) := by
  rw [integral_congr_ae (power_square hv hb),power_moment hv hb (by linarith)]
  rw [show (2*v+1)/v=(1/v+1)+1 by field_simp [hv.ne']; ring,
    Gamma_add_one (by positivity : 1/v+1≠0),Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']

theorem score_mean {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,score v b x ∂halfLaw v b)=0 := by
  let _ := half_probability hv hb
  unfold score
  simp only [show ∀ x : ℝ, (v*(x/b)^v-1)/b=(v*(x/b)^v-1)*b⁻¹ from fun x ↦ by ring]
  rw [integral_mul_const,integral_sub ((power_integrable hv hb (by linarith)).const_mul v)
    (integrable_const 1),integral_const_mul,integral_const]
  rw [first_power hv hb]
  simp [hv.ne']

theorem score_information {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,score v b x^2 ∂halfLaw v b)=v/b^2 := by
  let _ := half_probability hv hb
  have he (x : ℝ) : score v b x^2=
      b⁻¹^2*(v^2*((x/b)^v)^2-2*v*(x/b)^v+1) := by
    unfold score
    ring
  simp_rw [he]
  rw [integral_const_mul,
    integral_add (f:=fun x ↦ v^2*((x/b)^v)^2-2*v*(x/b)^v)
      (((power_memLp hv hb).integrable_sq.const_mul _).sub ((power_integrable hv hb (by linarith)).const_mul _))
      (integrable_const 1),
    integral_sub ((power_memLp hv hb).integrable_sq.const_mul _)
      ((power_integrable hv hb (by linarith)).const_mul _),
    integral_const_mul,integral_const_mul,integral_const,
    first_power hv hb,second_power hv hb]
  simp
  field_simp [hv.ne',hb.ne']
  ring

theorem score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {v b : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b)) :
    TendstoInDistribution (normalizedScore s (score v b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (v/b^2).toNNReal) := by
  let _ := half_probability hv hb
  let S := score v b
  let X (i : ℕ) (w : Ω) := S (s.obs i w)
  let Q := gaussianReal 0 (v/b^2).toNNReal
  have hmem : MemLp (X 0) 2 P := (s.law 0).memLp_comp (score_memLp hv hb)
  have hm : (∫ w,X 0 w ∂P)=0 := by
    change (∫ w,(score v b ∘ s.obs 0) w ∂P)=0
    rw [(s.law 0).integral_comp (score_measurable v b).aestronglyMeasurable]
    exact score_mean hv hb
  have hvar : Var[X 0;P]=v/b^2 := by
    rw [variance_of_integral_eq_zero hmem.aemeasurable hm]
    change (∫ w,((fun x ↦ score v b x^2) ∘ s.obs 0) w ∂P)=_
    rw [(s.law 0).integral_comp ((score_measurable v b).pow_const 2).aestronglyMeasurable]
    exact score_information hv hb
  have hl : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal) Q := by
    rw [hvar]
    exact ⟨measurable_id.aemeasurable,Measure.map_id⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hl hmem
    (s.independent.comp (fun _ ↦ S) (fun _ ↦ score_measurable v b))
    (fun i ↦ (s.identDistrib i 0).comp (score_measurable v b))
  rw [hm] at H
  exact H.congr (fun n ↦ ae_of_all _ fun w ↦ by simp [normalizedScore,X,S])
    (ae_of_all _ fun _ ↦ rfl)

open Twopiece2HalfJoint in
theorem normal_law_eq {b : ℝ} (hb : 0<b) :
    halfStudentLaw 0 b=halfLaw 2 (sqrt 2*b) := by
  unfold halfStudentLaw halfLaw
  congr 1
  funext x
  congr 1
  rw [halfStudentDensity_eq (by norm_num : (0:ℝ)∈Icc 0 1),SkewStudentNormalCDF.kernel_zero,
    UnivariateML.SkewLSGaussian.phi_formula]
  unfold halfDensity peak
  norm_num only [show (1:ℝ)+1/2=1/2+1 by ring, Gamma_add_one (by norm_num : (1:ℝ)/2≠0),
    Gamma_one_half_eq,Real.rpow_two]
  rw [sqrt_mul (by norm_num : 0≤(2:ℝ))]
  have h2 : 0<sqrt (2:ℝ) := by positivity
  have hp : 0<sqrt π := by positivity
  have he : (x/(sqrt 2*b))^2=(x/b)^2/2 := by
    field_simp [h2.ne',hb.ne']
    rw [sq_sqrt (by norm_num : (0:ℝ)≤2)] <;> ring
  rw [he]
  field_simp [h2.ne',hp.ne',hb.ne']
  rw [show (3:ℝ)/2=1/2+1 by norm_num,Gamma_add_one (by norm_num),Gamma_one_half_eq]
  ring

noncomputable def normalScore (b x : ℝ) := ((x/b)^2-1)/b

theorem normalScore_eq {b : ℝ} (hb : 0<b) (x : ℝ) :
    normalScore b x=sqrt 2*score 2 (sqrt 2*b) x := by
  unfold normalScore score
  rw [Real.rpow_two]
  have h2 : 0<sqrt (2:ℝ) := by positivity
  have he : (x/(sqrt 2*b))^2=(x/b)^2/2 := by
    field_simp [h2.ne',hb.ne']
    rw [sq_sqrt (by norm_num : (0:ℝ)≤2)] <;> ring
  rw [he]
  field_simp [h2.ne',hb.ne']

open Twopiece2HalfJoint in
theorem normalScore_information {b : ℝ} (hb : 0<b) :
    (∫ x,normalScore b x^2 ∂halfStudentLaw 0 b)=2/b^2 := by
  rw [normal_law_eq hb]
  simp_rw [normalScore_eq hb,mul_pow,sq_sqrt (by norm_num : (0:ℝ)≤2),integral_const_mul]
  rw [score_information (by norm_num) (mul_pos (sqrt_pos.mpr (by norm_num)) hb)]
  rw [mul_pow,sq_sqrt (by norm_num : (0:ℝ)≤2)]
  ring

open Twopiece2HalfJoint in
theorem normalScore_memLp {b : ℝ} (hb : 0<b) :
    MemLp (normalScore b) 2 (halfStudentLaw 0 b) := by
  rw [normal_law_eq hb]
  have h := (score_memLp (v:=2) (b:=sqrt 2*b) (by norm_num) (mul_pos (sqrt_pos.mpr (by norm_num)) hb)).const_mul (sqrt 2)
  convert h using 1
  funext x
  exact normalScore_eq hb x

open Twopiece2HalfJoint in
theorem normalScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {b : ℝ} (hb : 0<b) (s : IIDSample P (halfStudentLaw 0 b)) :
    TendstoInDistribution (normalizedScore s (normalScore b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/b^2).toNNReal) := by
  have he := normal_law_eq hb
  let s' : IIDSample P (halfLaw 2 (sqrt 2*b)) :=
    ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩
  have H := (score_clt (by norm_num : (0:ℝ)<2) (mul_pos (sqrt_pos.mpr (by norm_num)) hb) s').continuous_comp
    (continuous_const.mul continuous_id : Continuous (fun x : ℝ ↦ sqrt 2*x))
  have Hmap : (gaussianReal 0 (2/(sqrt 2*b)^2).toNNReal).map (fun x : ℝ ↦ sqrt 2*x) =
      gaussianReal 0 (2/b^2).toNNReal := by
    rw [gaussianReal_map_const_mul]
    congr 2
    · simp
    · apply NNReal.coe_injective
      simp [Real.coe_toNNReal _ (by positivity : (0:ℝ)≤2/(sqrt 2*b)^2),Real.coe_toNNReal _ (by positivity : (0:ℝ)≤2/b^2),
        mul_pow,sq_sqrt (by norm_num : (0:ℝ)≤2)]
      rw [max_eq_left (by positivity)] <;> ring
  have hp : ∀ n w, sqrt 2*normalizedScore s' (score 2 (sqrt 2*b)) n w=
      normalizedScore s (normalScore b) n w := by
    intro n w
    unfold normalizedScore
    simp_rw [normalScore_eq hb,← Finset.mul_sum]
    dsimp [s',smul_eq_mul]
    ring
  refine ⟨fun n ↦ (H.forall_aemeasurable n).congr (ae_of_all _ fun w ↦ hp n w),
    measurable_id.aemeasurable,?_⟩
  have heq : (⟨(gaussianReal 0 (2/b^2).toNNReal).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(gaussianReal 0 (2/(sqrt 2*b)^2).toNNReal).map ((fun x : ℝ ↦ sqrt 2*x) ∘ id),inferInstance⟩ := by
    apply Subtype.ext
    change (gaussianReal 0 (2/b^2).toNNReal).map id = _
    rw [Measure.map_id]
    exact Hmap.symm
  rw [heq]
  apply H.tendsto.congr
  intro n
  apply Subtype.ext
  exact Measure.map_congr (ae_of_all _ fun w ↦ hp n w)

#print axioms normalScore_clt
#print axioms normalScore_information
#print axioms score_information
#print axioms score_clt
end Asymptotics.HalfFaceGedBulk
end
