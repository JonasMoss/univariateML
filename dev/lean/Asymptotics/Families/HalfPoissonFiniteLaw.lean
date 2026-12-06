module
public import Asymptotics.Families.HalfFacePathLaw
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
import Mathlib.MeasureTheory.Integral.Pi
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Analysis.Normed.Algebra.Exponential

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.HalfPoissonFiniteLaw
open HalfFacePathLaw Threshold

variable {T : Type*} [MetricSpace T] [CompactSpace T]

noncomputable def sumMarks {k : ℕ} (f : ℝ→C(T,ℝ)) (u : Fin k→ℝ) := ∑ i,f (u i)

theorem sumMarks_measurable {k : ℕ} {f : ℝ→C(T,ℝ)} (hf : Measurable f) :
    Measurable (sumMarks (k:=k) f) :=
  Finset.measurable_fun_sum _ fun i _ ↦ hf.comp (measurable_pi_apply i)

noncomputable def marksLaw (R : ℝ) (k : ℕ) : Measure (Fin k→ℝ) :=
  Measure.pi (fun _ : Fin k ↦ uniformLaw 0 R)

theorem marks_probability {R : ℝ} (hR : 0<R) (k : ℕ) : IsProbabilityMeasure (marksLaw R k) := by
  let _ := uniformLaw_probability hR
  unfold marksLaw
  infer_instance

theorem marks_ac {R : ℝ} (hR : 0<R) (k : ℕ) :
    marksLaw R k ≪ (volume : Measure (Fin k→ℝ)) := by
  let _ := uniformLaw_probability hR
  let a := (ENNReal.ofReal R)⁻¹
  have he : marksLaw R k=(a^k) • (volume : Measure (Fin k→ℝ)).restrict
      (univ.pi (fun _ : Fin k ↦ Ioo (0:ℝ) R)) := by
    unfold marksLaw
    apply Measure.pi_eq
    intro s hs
    rw [Measure.smul_apply,show (volume : Measure (Fin k→ℝ))=Measure.pi (fun _ : Fin k ↦ (volume : Measure ℝ)) from rfl,
      Measure.restrict_pi_pi,Measure.pi_pi _ _]
    simp only [uniformLaw,sub_zero,Measure.smul_apply,smul_eq_mul]
    rw [Finset.prod_mul_distrib,Finset.prod_const,Finset.card_univ,Fintype.card_fin]
  rw [he]
  exact Measure.smul_absolutelyContinuous.trans Measure.restrict_le_self.absolutelyContinuous

noncomputable def compound (c R : ℝ) (f : ℝ→C(T,ℝ)) : Measure C(T,ℝ) :=
  Measure.sum (fun k : ℕ ↦ (poissonMeasure (c*R).toNNReal {k}) •
    ((marksLaw R k).map (sumMarks f)))

theorem compound_probability {c R : ℝ} (hR : 0<R) {f : ℝ→C(T,ℝ)} (hf : Measurable f) :
    IsProbabilityMeasure (compound c R f) := by
  constructor
  unfold compound
  rw [Measure.sum_apply _ MeasurableSet.univ]
  have he (k : ℕ) : ((poissonMeasure (c*R).toNNReal {k}) • ((marksLaw R k).map (sumMarks f))) univ=
      poissonMeasure (c*R).toNNReal {k} := by
    let _ := marks_probability hR k
    rw [Measure.smul_apply,Measure.map_apply (sumMarks_measurable hf) MeasurableSet.univ,preimage_univ,measure_univ,smul_eq_mul,mul_one]
  simp_rw [he]
  have h := measure_univ (μ:=poissonMeasure (c*R).toNNReal)
  rw [poissonMeasure,Measure.sum_apply _ MeasurableSet.univ] at h
  simpa [poissonMeasure_singleton,Measure.smul_apply,smul_eq_mul] using h

theorem compound_ae {c R : ℝ} (hR : 0<R) {f : ℝ→C(T,ℝ)} (hf : Measurable f)
    {B : Set C(T,ℝ)} (hB : MeasurableSet B)
    (h : ∀ k,∀ᵐ u : Fin k→ℝ ∂volume,sumMarks f u∈B) :
    ∀ᵐ g ∂compound c R f,g∈B := by
  apply mem_ae_iff.mpr
  rw [show {x : C(T,ℝ) | x∈B}=B by ext x; rfl]
  unfold compound
  rw [Measure.sum_apply _ hB.compl]
  apply tsum_eq_zero_iff.mpr
  intro k
  rw [Measure.smul_apply,Measure.map_apply (sumMarks_measurable hf) hB.compl]
  have hz : marksLaw R k ((sumMarks f) ⁻¹' Bᶜ)=0 := by
    apply marks_ac hR k
    have h' := ae_iff.mp (h k)
    rw [show (sumMarks f) ⁻¹' Bᶜ={u : Fin k→ℝ | ¬sumMarks f u∈B} by ext u; rfl]
    exact h'
  rw [hz,smul_zero]

theorem projection_sum {k : ℕ} (f : ℝ→C(T,ℝ)) (u : Fin k→ℝ)
    (I : Finset T) (a : I→ℝ) :
    projection I a (sumMarks f u)=∑ i,projection I a (f (u i)) := by
  unfold projection sumMarks
  simp_rw [ContinuousMap.sum_apply,Finset.mul_sum]
  exact Finset.sum_comm

theorem finite_transform {k : ℕ} {R : ℝ} (hR : 0<R) (f : ℝ→C(T,ℝ))
    (I : Finset T) (a : I→ℝ) :
    (∫ u,Complex.exp ((projection I a (sumMarks (k:=k) f u):ℂ)*Complex.I) ∂marksLaw R k)=
      (∫ x,Complex.exp ((projection I a (f x):ℂ)*Complex.I) ∂uniformLaw 0 R)^k := by
  let _ := uniformLaw_probability hR
  simp_rw [projection_sum,Complex.ofReal_sum,Finset.sum_mul,Complex.exp_sum]
  unfold marksLaw
  simpa only [Fintype.card_fin] using (integral_fintype_prod_eq_pow (ι:=Fin k)
    (fun x : ℝ ↦ Complex.exp ((projection I a (f x):ℂ)*Complex.I)) (μ:=uniformLaw 0 R))

theorem compound_char {c R : ℝ} (hc : 0<c) (hR : 0<R) {f : ℝ→C(T,ℝ)} (hf : Measurable f)
    (I : Finset T) (a : I→ℝ) :
    charFun ((compound c R f).map (projection I a)) 1=
      Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) R,
        Complex.exp ((projection I a (f x):ℂ)*Complex.I)-1)) := by
  classical
  let _ := compound_probability (c:=c) hR hf
  let F (g : C(T,ℝ)) := Complex.exp ((projection I a g:ℂ)*Complex.I)
  have hF : Measurable F := Complex.continuous_exp.measurable.comp
    ((Complex.continuous_ofReal.measurable.comp (projection_continuous I a).measurable).mul_const Complex.I)
  have hI : Integrable F (compound c R f) := Integrable.of_bound hF.aestronglyMeasurable 1 (ae_of_all _ fun g ↦ by
    unfold F
    rw [Complex.norm_exp]
    simp)
  rw [charFun_apply_real,integral_map (projection_continuous I a).measurable.aemeasurable (by fun_prop)]
  simp only [Complex.ofReal_one,one_mul]
  change (∫ g,F g ∂compound c R f)=_
  unfold compound at hI ⊢
  rw [integral_sum_measure hI]
  let z := ∫ x,Complex.exp ((projection I a (f x):ℂ)*Complex.I) ∂uniformLaw 0 R
  have he (k : ℕ) : (∫ g,F g ∂((poissonMeasure (c*R).toNNReal {k}) •
      ((marksLaw R k).map (sumMarks f))))=
      Complex.exp (-(c:ℂ)*(R:ℂ))*(((c:ℂ)*(R:ℂ))*z)^k/(k.factorial:ℂ) := by
    rw [integral_smul_measure,integral_map (sumMarks_measurable hf).aemeasurable hF.aestronglyMeasurable]
    unfold F
    rw [finite_transform hR,poissonMeasure_singleton,ENNReal.toReal_ofReal (by positivity),
      Real.coe_toNNReal _ (mul_nonneg hc.le hR.le)]
    change ((exp (-(c*R))*(c*R)^k/(k.factorial:ℝ):ℝ):ℂ)*z^k=_
    push_cast
    simp only [neg_mul,mul_pow]
    ring
  simp_rw [he,mul_div_assoc]
  rw [tsum_mul_left]
  have hsum : (∑' k : ℕ,(((c:ℂ)*(R:ℂ))*z)^k/(k.factorial:ℂ))=Complex.exp (((c:ℂ)*(R:ℂ))*z) := by
    rw [Complex.exp_eq_exp_ℂ,NormedSpace.exp_eq_tsum_div]
  rw [hsum,← Complex.exp_add]
  congr 1
  have h1 : z=(R:ℂ)⁻¹*(∫ x in Ioc (0:ℝ) R,Complex.exp ((projection I a (f x):ℂ)*Complex.I)) := by
    unfold z uniformLaw
    rw [sub_zero,integral_smul_measure,ENNReal.toReal_inv,ENNReal.toReal_ofReal hR.le,
      ← integral_Ioc_eq_integral_Ioo]
    simp [Complex.real_smul]
  let G (x : ℝ) := Complex.exp ((projection I a (f x):ℂ)*Complex.I)
  have hG : Measurable G := Complex.continuous_exp.measurable.comp
    ((Complex.continuous_ofReal.measurable.comp ((projection_continuous I a).measurable.comp hf)).mul_const Complex.I)
  have hGi : IntegrableOn G (Ioc (0:ℝ) R) := Integrable.of_bound hG.aestronglyMeasurable 1
    (ae_of_all _ fun x ↦ by unfold G; rw [Complex.norm_exp]; simp)
  rw [h1,integral_sub hGi (integrable_const _),integral_const]
  simp [Real.volume_Ioc,sub_zero,ENNReal.toReal_ofReal hR.le,max_eq_left hR.le,G]
  try field_simp [show (R:ℂ)≠0 by exact_mod_cast hR.ne']
  try ring
  simp_rw [mul_comm Complex.I]

/-- A probability law on a compact path space is determined by its
scalar finite-evaluation characteristic functionals. -/
theorem ext_projection (μ ν : Measure C(T,ℝ)) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ I a,charFun (μ.map (projection I a)) 1=charFun (ν.map (projection I a)) 1) :
    μ=ν := by
  classical
  apply RateupFunctionalLimit.measure_ext_evaluations
  intro I
  let e (f : C(T,ℝ)) : EuclideanSpace ℝ I := WithLp.toLp 2 (fun i ↦ f i)
  have he : Measurable e := (PiLp.continuous_toLp 2 _).measurable.comp
      (Measurable.of_eval fun i : I ↦ ContinuousMap.measurable_eval (i:T))
  have heq : μ.map e=ν.map e := by
    apply Measure.ext_of_charFun
    funext v
    let a : I→ℝ := fun i ↦ v i
    have hproj := h I a
    rw [charFun_apply,charFun_apply,integral_map he.aemeasurable (by fun_prop),
      integral_map he.aemeasurable (by fun_prop)]
    have hInner (f : C(T,ℝ)) : ⟪e f,v⟫=projection I a f := by
      simp [e,a,projection,PiLp.inner_apply,Real.inner_apply,mul_comm]
    simp_rw [hInner]
    rw [charFun_apply_real,charFun_apply_real,
      integral_map (projection_continuous I a).measurable.aemeasurable (by fun_prop),
      integral_map (projection_continuous I a).measurable.aemeasurable (by fun_prop)] at hproj
    simpa using hproj
  let d : EuclideanSpace ℝ I → (I→ℝ) := fun v i ↦ v i
  have hd : Measurable d := Measurable.of_eval fun i ↦ (PiLp.continuous_apply 2 _ i).measurable
  have H := congrArg (fun m : Measure (EuclideanSpace ℝ I) ↦ m.map d) heq
  rw [Measure.map_map hd he,Measure.map_map hd he] at H
  exact H

#print axioms compound_char
#print axioms compound_ae
#print axioms ext_projection
end Asymptotics.HalfPoissonFiniteLaw
end
