module

public import Asymptotics.Families.RateupSubcriticalJointPath
public import Asymptotics.Families.RateupMarkedArgmax
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.GedCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.CuspCriticalReportedLimit

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupSubcriticalJoint
open Cusp RateupSubcriticalArgmax RateupSubcriticalJointPath
local notation "K" => Metric.closedBall (0:ℝ) 1
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A vanishing error in the ordinary coordinate preserves the joint
mixed-rate law. -/
theorem replace_second {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    (a b c : ℕ→Ω→ℝ) (Z : Ω'→ℝ×ℝ)
    (h : TendstoInDistribution (fun n w ↦ (a n w,b n w)) atTop Z (fun _ ↦ P) Q)
    (hc : ∀ n,AEMeasurable (c n) P)
    (he : TendstoInMeasure P (fun n w ↦ c n w-b n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (a n w,c n w)) atTop Z (fun _ ↦ P) Q := by
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    exact (measurable_fst.comp_aemeasurable (h.forall_aemeasurable n)).prodMk (hc n)
  · rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    apply (he ε hε).congr
    intro n
    congr 1
    ext w
    simp [Prod.norm_def,Real.norm_eq_abs]

/-- Delta remainder of the regular width chart, keeping the fast
coordinate unchanged. The output is a product law with reported
scale variance. -/
theorem power_to_reported (a c : ℕ→Ω→ℝ) (m : EstimatorSequence Ω ℝ)
    (L : ProbabilityMeasure ℝ) {v σ : ℝ} (hv : 0<v)
    (h : TendstoInDistribution (fun n w ↦ (a n w,rootNError m.estimate 1 n w)) atTop id
      (fun _ ↦ P) ((L : Measure ℝ).prod (gaussianReal 0 v.toNNReal)))
    (hP : TendstoInDistribution (rootNError m.estimate 1) atTop id (fun _ ↦ P) (gaussianReal 0 v.toNNReal))
    (hc : ∀ n,AEMeasurable (c n) P)
    (he : TendstoInMeasure P (fun n w ↦ c n w-
      rootNError (fun n w ↦ σ*(m.estimate n w)^v⁻¹) σ n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (a n w,c n w)) atTop id (fun _ ↦ P)
      ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/v).toNNReal)) := by
  let φ (x : ℝ) := σ*x^v⁻¹
  have hd : HasDerivAt φ (σ/v) 1 := by
    have hh := (hasDerivAt_rpow_const (Or.inl (one_ne_zero : (1:ℝ)≠0)) (p:=v⁻¹)).const_mul σ
    simpa [φ,div_eq_mul_inv] using hh
  have e := Reparam.delta_remainder hd.hasFDerivAt hP
  have e' : TendstoInMeasure P (fun n w ↦ rootNError (fun n w ↦ φ (m.estimate n w)) σ n w-
      (σ/v)*rootNError m.estimate 1 n w) atTop (fun _ ↦ 0) := by
    have hφ : φ 1=σ := by simp [φ]
    rw [hφ] at e
    simpa [ContinuousLinearMap.smulRight_apply,mul_comm] using e
  let g (z : ℝ×ℝ) := (z.1,(σ/v)*z.2)
  have hg : Continuous g := continuous_fst.prodMk (continuous_const.mul continuous_snd)
  have H := h.continuous_comp hg
  have H' : TendstoInDistribution (fun n w ↦ (a n w,(σ/v)*rootNError m.estimate 1 n w)) atTop id (fun _ ↦ P)
      ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/v).toNNReal)) := by
    let D : NNReal := ⟨(σ/v)^2,sq_nonneg _⟩
    have hvar : D*v.toNNReal = (σ^2/v).toNNReal := by
      apply NNReal.eq
      rw [NNReal.coe_mul,Real.coe_toNNReal _ hv.le,Real.coe_toNNReal _ (by positivity : 0≤σ^2/v)]
      change (σ/v)^2*v=σ^2/v
      field_simp
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have hq : (⟨((L : Measure ℝ).prod (gaussianReal 0 (σ^2/v).toNNReal)).map id,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
        ⟨((L : Measure ℝ).prod (gaussianReal 0 v.toNNReal)).map (g ∘ id),by let := H.aemeasurable_limit; infer_instance⟩ := by
      apply Subtype.ext
      change ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/v).toNNReal)).map id =
        ((L : Measure ℝ).prod (gaussianReal 0 v.toNNReal)).map (Prod.map id (fun x ↦ (σ/v)*x))
      rw [← Measure.map_prod_map _ _ measurable_id (by fun_prop),Measure.map_id,Measure.map_id,gaussianReal_map_const_mul,mul_zero,show NNReal.mk ((σ/v)^2) (sq_nonneg _) = D from rfl,hvar]
    rw [hq]
    exact H.tendsto
  have hφm : Measurable φ := by unfold φ; fun_prop
  have hreg (n : ℕ) : AEMeasurable (rootNError (fun n w ↦ φ (m.estimate n w)) σ n) P :=
    (((hφm.comp (m.measurable_estimate n)).sub_const _).const_mul _).aemeasurable
  have H'' := replace_second _ _ _ id H' hreg e'
  exact replace_second _ _ _ id H'' hc he


section GED
open GedSubunit
theorem ged_marked_location_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.2.2+1)⁻¹)*(m.estimate n w-p.1),normalizedScore sample (logWidthScore p) n w))
        atTop id (fun _ ↦ P) ((L : Measure ℝ).prod (gaussianReal 0 p.2.2.toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  let := law_isProbabilityMeasure hp
  apply scalar_marked_argmax sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2))
    p.1 p.2.2 (gedAmplitude p) hp.2 (gedAmplitude_pos hp hv) m hm
    (location_subcritical_rate hp hv sample m hm).2
    (normalizedScore sample (logWidthScore p)) ⟨gaussianReal 0 p.2.2.toNNReal,inferInstance⟩
  · intro R hR
    exact ged_joint_window hp hv hR sample
  · exact fun R _ I ↦ ged_kernel_psd hp hv R I

/-- Full joint subcritical limit in the kernel power coordinate. -/
theorem ged_joint_power_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 p.2.2.toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  obtain ⟨Q,a,L,ha,hA,hQ,hL,hW⟩ := ged_marked_location_limit hp hv sample
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
    (joint_location_maximizes hp sample m hm)
  refine ⟨Q,a,L,ha,hA,hQ,?_,hW⟩
  apply replace_second _ _ _ id hL
  · intro n
    have hpow : Measurable (fun x : ℝ ↦ x^p.2.2) := by fun_prop
    exact ((((hpow.comp (m.measurable_estimate n).snd).div_const _).sub_const _).const_mul _).aemeasurable
  · exact RateupGedLinearization.joint_width_power_linearization hp hv.le sample m hm


/-- Subcritical GED in reported mean and standard deviation. -/
theorem ged_subcritical_joint_reported {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/p.2.2).toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  intro σ
  let v := p.2.2
  let b := p.2.1
  let f := UnivariateML.Ged.sdFactor v
  let mp : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).2^v/b^v,fun n ↦ by
      have hpow : Measurable (fun x : ℝ ↦ x^v) := by fun_prop
      exact (hpow.comp (m.measurable_estimate n).snd).div_const _⟩
  have hP : TendstoInDistribution (rootNError mp.estimate 1) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := joint_width_power_clt hp hv.le sample m hm
  let c (n : ℕ) (w : Ω) := sqrt (n:ℝ)*((m.estimate n w).2*f-σ)
  let φ (x : ℝ) := σ*x^v⁻¹
  have herr : TendstoInMeasure P (fun n w ↦ c n w-rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    have hw' : 0<(m.estimate n w).2 := hfit.1
    have he : φ (mp.estimate n w)=(m.estimate n w).2*f := by
      dsimp [φ,mp]
      rw [← div_rpow hw'.le hp.1.le,rpow_rpow_inv (div_nonneg hw'.le hp.1.le) hp.2.ne']
      change b*f*((m.estimate n w).2/b)=_
      field_simp [show b≠0 from hp.1.ne']
    change ε≤dist (c n w-rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) 0 at hw
    simp only [c,rootNError,Function.comp_apply,he,smul_eq_mul,sub_self,dist_self] at hw
    exact hε.not_ge hw
  obtain ⟨Q,a,L,ha,hA,hQ,hL,hW⟩ := ged_joint_power_limit hp hv sample m hm
  refine ⟨Q,a,L,ha,hA,hQ,?_,hW⟩
  exact power_to_reported _ c mp L hp.2 hL hP
    (fun n ↦ ((((m.measurable_estimate n).snd.mul_const f).sub_const σ).const_mul _).aemeasurable) herr


end GED
section SGED
open SgedSubunit
open SgedKernel (Parameter law density logDensity)
theorem sged_marked_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1),normalizedScore sample (logMultiplierScore p) n w))
        atTop id (fun _ ↦ P) ((L : Measure ℝ).prod (gaussianReal 0 p.1.toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  let := probability hp
  apply scalar_marked_argmax sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2))
    p.2.1 p.1 (sgedAmplitude p) hp.1 (sgedAmplitude_pos hp hv) m hm
    (join_subcritical_rate hp hv sample m hm).2
    (normalizedScore sample (logMultiplierScore p)) ⟨gaussianReal 0 p.1.toNNReal,inferInstance⟩
  · intro R hR
    exact sged_joint_window hp hv hR sample
  · exact fun R _ I ↦ sged_kernel_psd hp hv R I

/-- Full joint subcritical limit in the kernel power coordinate. -/
theorem sged_joint_power_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ)*((m.estimate n w).2^p.1-1))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 p.1.toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  obtain ⟨Q,a,L,ha,hA,hQ,hL,hW⟩ := sged_marked_join_limit hp hv sample
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
    (joint_join_maximizes hp sample m hm)
  refine ⟨Q,a,L,ha,hA,hQ,?_,hW⟩
  apply replace_second _ _ _ id hL
  · intro n
    have hpow : Measurable (fun x : ℝ ↦ x^p.1) := by fun_prop
    exact (((hpow.comp (m.measurable_estimate n).snd).sub_const _).const_mul _).aemeasurable
  · exact RateupSgedLinearization.joint_multiplier_power_linearization hp hv.le sample m hm


theorem sged_joint_scaled_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (σ : ℝ) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ)*(σ*(m.estimate n w).2-σ))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/p.1).toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  let v := p.1
  let mp : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).2^v,fun n ↦ by
      have hpow : Measurable (fun x : ℝ ↦ x^v) := by fun_prop
      exact hpow.comp (m.measurable_estimate n).snd⟩
  have hP : TendstoInDistribution (rootNError mp.estimate 1) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := joint_multiplier_power_clt hp hv.le sample m hm
  let φ (x : ℝ) := σ*x^v⁻¹
  let c (n : ℕ) (w : Ω) := sqrt (n:ℝ)*(σ*(m.estimate n w).2-σ)
  have herr : TendstoInMeasure P (fun n w ↦ c n w-rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    have hw' : 0<(m.estimate n w).2 := hfit.1
    have he : φ (mp.estimate n w)=σ*(m.estimate n w).2 := by
      dsimp [φ,mp]
      rw [rpow_rpow_inv hw'.le hp.1.ne']
    change ε≤dist (c n w-rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) 0 at hw
    simp only [c,rootNError,Function.comp_apply,he,smul_eq_mul,sub_self,dist_self] at hw
    exact hε.not_ge hw
  obtain ⟨Q,a,L,ha,hA,hQ,hL,hW⟩ := sged_joint_power_limit hp hv sample m hm
  refine ⟨Q,a,L,ha,hA,hQ,?_,hW⟩
  exact power_to_reported _ c mp L hp.1 hL hP
    (fun n ↦ ((((m.measurable_estimate n).snd.const_mul σ).sub_const σ).const_mul _).aemeasurable) herr


end SGED
section Reported
open SgedRegular

/-- Subcritical SGED in reported coordinates: the fast contrast is
mean minus the fixed join offset times standard deviation. -/
theorem sged_subcritical_joint_reported {p : V} (hσ : 0<p 1) (hv0 : 0<p 2) (hv : p 2<1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p 2+1) (sgedAmplitude (chart p)) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)),
        sqrt (n:ℝ)*((m.estimate n w).2-p 1))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 ((p 1)^2/(p 2)).toNNReal)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p 2+1) (sgedAmplitude (chart p)) R (by linarith) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  let q := chart p
  let k := fixedSkewKernelEstimate p m
  have hq := chart_mem_positive hσ hv0 hξ
  have hk := fixed_skew_kernel_maximizes hσ sample m hm
  obtain ⟨Q,a,L,ha,hA,hQ,hL,hW⟩ := sged_joint_scaled_limit hq (show q.1<1/2 from hv) (p 1) sample k hk
  refine ⟨Q,a,L,ha,hA,hQ,?_,hW⟩
  refine hL.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ rfl)
  apply Prod.ext
  · simp [k,fixedSkewKernelEstimate,chart_join_eq]
    rw [show (chart p).1=p 2 from rfl]
    ring
  · simp [k,fixedSkewKernelEstimate]
    field_simp [hσ.ne'] <;> simp

end Reported

end Asymptotics.RateupSubcriticalJoint
end
