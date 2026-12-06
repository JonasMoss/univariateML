module

public import Asymptotics.Families.RateupMixedCLT
public import Asymptotics.Families.RateupSgedJoinLimits
public import Asymptotics.Families.RateupApproxArgmax
import all Asymptotics.Families.RateupSgedJoinLimits
import all Asymptotics.Families.RateupSgedMixedContrast
public import Asymptotics.Families.RateupSubcriticalJointPath
import all Asymptotics.Families.RateupSubcriticalJointPath
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupCompactCusp
public import Asymptotics.Families.RateupSgedLinearization
public import Asymptotics.Families.CuspFamilyOrthogonality
import all Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspFamilyOrthogonality

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.RateupSgedMark
open SgedSubunit Cusp
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable logDensity_measurable law_null_iff)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem critical_joint_mark {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (S : ℝ→ℝ) (hs : Measurable S)
    (hS : MemLp S 2 (law p)) (hS0 : (∫ x,S x ∂law p)=0)
    {I : ℝ} (hI : 0≤I) (hSv : (∫ x,(S x)^2 ∂law p)=I) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![∑ i ∈ Finset.range n,
        ((logDensity (sample.obs i w) (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)-
          ∫ x,(logDensity x (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity x p) ∂law p),
        normalizedScore sample S n w])
      atTop id (fun _ ↦ P)
      (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![joinCriticalI p 1,I])) := by
  let := probability hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity x p
  let B (n : ℕ) := (|criticalStep n|/p.2.2.1)^p.1+(|criticalStep n|/p.2.2.2)^p.1
  have hm (n : ℕ) : Measurable (D n) := (logDensity_measurable _).sub (logDensity_measurable _)
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_bound hp (by linarith) (p.2.1+criticalStep n) x
    simpa [D,B,shift,shiftBound,show p.2.1+criticalStep n-p.2.1=criticalStep n by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound (hm n).aestronglyMeasurable (B n)
      (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  have hstep := criticalStep_tendsto.mono_right nhdsWithin_le_nhds
  have hB : Tendsto B atTop (𝓝 0) := by
    have H := ((hstep.abs.div_const p.2.2.1).rpow_const (p:=p.1) (Or.inr hp.1.le)).add
      ((hstep.abs.div_const p.2.2.2).rpow_const (p:=p.1) (Or.inr hp.1.le))
    simpa [B,zero_rpow hp.1.ne'] using H
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have hd : 0<density p p.2.1 := exp_pos _
    have ha := rpow_pos_of_pos hp.2.1 (-p.1)
    have hb := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  have hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x^2 ∂law p) atTop (𝓝 J) := by
    have H := ((join_critical_difference hp hv 1 0).comp criticalStep_tendsto).mul criticalStep_normalization
    have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(1-0)^2)*(1/2)=J := by
      unfold J joinCriticalI
      ring
    rw [he] at H
    apply H.congr'
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 1)] with n hn
    have hs : 0<criticalStep n := inv_pos.mpr (by linarith)
    have hlog : 0<log (1/criticalStep n) := by rw [criticalStep,one_div,inv_inv]; exact log_pos hn
    simp only [Function.comp_apply,mul_one,mul_zero,add_zero]
    unfold D
    field_simp [hs.ne',hlog.ne']
    <;> ring
  have hnorm (n : ℕ) : (∫ x,exp (D n x) ∂law p)=1 := by
    exact Cusp.exp_contrast_normalized (logDensity_measurable p)
      (integral_density (show (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)∈domain from hp))
  have hmean := Cusp.normalized_row_mean hJ.le D h2 hvar B hB
    (Eventually.of_forall hb) (Eventually.of_forall hnorm)
  have H := RateupMixedCLT.mixed_raw_clt sample D S hm hs h2 hS hS0 hJ.le
    hI hvar hmean hSv
    (join_critical_orthogonal hp hv _ hS) (fun ε hε ↦
      (hB.eventually (Iio_mem_nhds hε)).mono fun n hn x ↦ (hb n x).trans hn.le)
  refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  ext i
  fin_cases i <;> simp [D,normalizedScore,Uniform.scale,smul_eq_mul]


open RateupSubcriticalArgmax RateupSubcriticalJointPath
open Metric
local notation "K" => Metric.closedBall (0:ℝ) 1

theorem subcritical_joint_mark_window {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p))
    (S : ℝ→ℝ) (hs : Measurable S) (hS : MemLp S 2 (law p))
    (hS0 : (∫ x,S x ∂law p)=0) {I : ℝ} (hI : 0≤I) (hSv : (∫ x,(S x)^2 ∂law p)=I) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution (fun n w ↦ (G n w,normalizedScore sample S n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) Q : Measure C(K,ℝ)).prod
          (gaussianReal 0 I.toNNReal)) ∧
      (∀ A : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ A.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) A) := by
  classical
  let := probability hp
  let ℓ (x t : ℝ) := logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
  let B (n : ℕ) := (|subcriticalStep p.1 n| *R/p.2.2.1)^p.1+(|subcriticalStep p.1 n| *R/p.2.2.2)^p.1
  have hB : Tendsto B atTop (𝓝 0) := by
    have h := ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds).abs.mul_const R
    have h₁ := (h.div_const p.2.2.1).rpow_const (Or.inr hp.1.le)
    have h₂ := (h.div_const p.2.2.2).rpow_const (Or.inr hp.1.le)
    simpa [B,zero_mul,zero_div,zero_rpow hp.1.ne'] using h₁.add h₂
  have hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1|≤B n := by
    apply Eventually.of_forall
    intro n t x
    have h := contrast_bound hp (by linarith : p.1≤1) (p.2.1+subcriticalStep p.1 n*(R*t)) x
    refine h.trans ?_
    unfold shiftBound B
    rw [show p.2.1+subcriticalStep p.1 n*(R*t)-p.2.1=subcriticalStep p.1 n*(R*t) by ring,
      abs_mul,abs_mul,abs_of_pos hR,← mul_assoc]
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    have hle := mul_le_of_le_one_right (mul_nonneg (abs_nonneg (subcriticalStep p.1 n)) hR.le) ht
    apply add_le_add <;> apply rpow_le_rpow <;> try exact hp.1.le
    · exact div_nonneg (by positivity) hp.2.1.le
    · exact div_le_div_of_nonneg_right hle hp.2.1.le
    · exact div_nonneg (by positivity) hp.2.2.le
    · exact div_le_div_of_nonneg_right hle hp.2.2.le
  obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
  let W := windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) Q
  have hQ' : TendstoInDistribution G atTop (fun f : C(K,ℝ) ↦ f+drift (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]))
      (fun _ ↦ P) (Q : Measure C(K,ℝ)) := by
    apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    apply ae_of_all
    intro f
    ext t
    change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.1+1) (sgedAmplitude p) R t t/2)
    rw [sged_kernel_eq]
  have hW : TendstoInDistribution G atTop id (fun _ ↦ P) (W : Measure C(K,ℝ)) := by
    refine ⟨hQ'.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(W : Measure C(K,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ))=W := by apply Subtype.ext; simp
    rw [he]
    exact hQ'.tendsto
  let D (n : ℕ) (t : K) (x : ℝ) := ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1
  have hD2 (n : ℕ) (t : K) : MemLp (D n t) 2 (law p) := (hinc _ _).1
  have hcross (t : K) : Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n t x*S x| ∂law p) atTop (𝓝 0) := by
    let Z (n : ℕ) (x : ℝ) := sqrt (n:ℝ)*D n t x
    have hZ (n : ℕ) : MemLp (Z n) 2 (law p) := (hD2 n t).const_mul _
    have hpt : ∀ᵐ x ∂law p, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
      have hAE : ∀ᵐ x ∂law p,x≠p.2.1 := by
        rw [ae_iff]
        rw [show {x : ℝ | ¬x≠p.2.1}={p.2.1} by ext x; simp]
        exact (law_null_iff p _).mpr (measure_singleton _)
      filter_upwards [hAE] with x hx
      simpa [Z,D,ℓ,shift,shift_self] using rootN_shift_pointwise (join_score_derivative hp x p.2.1 hx) hp.1 hv (R*t)
    have hlim : Tendsto (fun n ↦ ∫ x,(Z n x)^2 ∂law p) atTop (𝓝 (joinSubcriticalCov p (R*t) (R*t))) := by
      simp only [Z,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul]
      simpa [D,ℓ,pow_two] using join_subcritical_row_covariance hp hv (R*t) (R*t)
    have hnon : 0≤joinSubcriticalCov p (R*t) (R*t) := ge_of_tendsto hlim (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    exact weak_L2_abs_zero Z _ hZ hS hpt (C:=joinSubcriticalCov p (R*t) (R*t)+1) (by linarith)
      ((hlim.eventually (Iio_mem_nhds (by linarith))).mono fun _ h ↦ h.le)
  refine ⟨G,Q,hG,?_,?_⟩
  · apply RateupJointContrast.joint_contrast_limit sample D
      (fun n t ↦ (logDensity_measurable _).sub (logDensity_measurable _)) hD2
      (fun s t ↦ joinSubcriticalCov p (R*s) (R*t)) (fun s t ↦ join_subcritical_row_covariance hp hv (R*s) (R*t))
      B hB hb
      (fun n t ↦ exp_contrast_normalized (logDensity_measurable p) (integral_density (show (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)∈domain from hp)))
      S hs hS hS0 hI hSv hcross G W hW hG
  · intro I
    rw [hF I]
    congr 1
    ext s t
    exact sged_kernel_eq p R s t

open RateupSgedJoinLimits RateupSgedMixedContrast RateupGlobalWindows

theorem critical_approx_join_mark {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (criticalStep n*X n w)+ε<joinContrast sample n w (criticalStep n*t)}) atTop (𝓝 0))
    (S : ℝ→ℝ) (hs : Measurable S) (hS : MemLp S 2 (law p)) (hS0 : (∫ x,S x ∂law p)=0)
    {I : ℝ} (hI : 0≤I) (hSv : (∫ x,(S x)^2 ∂law p)=I) :
    TendstoInDistribution (fun n w ↦ (X n w,normalizedScore sample S n w)) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/joinCriticalI p 1,z 1)) (fun _ ↦ P)
      (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![joinCriticalI p 1,I])) := by
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have h : 0<density p p.2.1 := exp_pos _
    have hL := rpow_pos_of_pos hp.2.1 (-p.1)
    have hR := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  obtain ⟨hU,hZ⟩ := critical_join_uniform_and_score hp hv sample
  have hlin := quadratic_approx_linearization (fun n w t ↦ joinContrast sample n w (criticalStep n*t))
    X (criticalScore sample) hJ ht (boundedInProbability_of_limit hZ) hmax hU
  have H := critical_joint_mark hp hv sample S hs hS hS0 hI hSv
  have H' := H.continuous_comp (g:=fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/J,z 1))
    (((PiLp.continuous_apply 2 _ 0).div_const _).prodMk (PiLp.continuous_apply 2 _ 1))
  have H'' : TendstoInDistribution (fun n w ↦ (criticalScore sample n w/J,normalizedScore sample S n w)) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/J,z 1)) (fun _ ↦ P)
      (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])) :=
    H'.congr (fun n ↦ ae_of_all _ fun _ ↦ by simp [criticalScore,centeredUnitContrast]) (ae_of_all _ fun _ ↦ rfl)
  apply limit_of_sub_tendstoInMeasure H'' (fun n ↦ (hm n).prodMk (measurable_snd.comp_aemeasurable (H''.forall_aemeasurable n)))
  rw [tendstoInMeasure_iff_norm] at hlin ⊢
  intro ε hε
  apply (hlin ε hε).congr
  intro n
  congr 1
  ext w
  simp [Prod.norm_def,Real.norm_eq_abs]

local notation "F" => C(K,ℝ)

theorem subcritical_approx_join_mark {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (subcriticalStep p.1 n*X n w)+ε<
        joinContrast sample n w (subcriticalStep p.1 n*t)}) atTop (𝓝 0))
    (S : ℝ→ℝ) (hs : Measurable S) (hS : MemLp S 2 (law p)) (hS0 : (∫ x,S x ∂law p)=0)
    {I : ℝ} (hI : 0≤I) (hSv : (∫ x,(S x)^2 ∂law p)=I) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (sgedAmplitude p) L ∧
      TendstoInDistribution (fun n w ↦ (X n w,normalizedScore sample S n w)) atTop id (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 I.toNNReal)) := by
  classical
  let := probability hp
  let q := 2*p.1+1
  let J := sgedAmplitude p
  have hq : 0<q := by dsimp [q]; linarith [hp.1]
  have hJ : 0<J := sgedAmplitude_pos hp hv
  let N : ProbabilityMeasure ℝ := ⟨gaussianReal 0 I.toNNReal,inferInstance⟩
  have H (R : ℝ) : ∃ (G : ℕ→Ω→F) (Q : ProbabilityMeasure F),0<R →
      (∀ n w t,G n w t=joinContrast sample n w (subcriticalStep p.1 n*(R*t))) ∧
      TendstoInDistribution (fun n w ↦ (G n w,normalizedScore sample S n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw q J R hq Q : Measure F).prod (N:Measure ℝ)) ∧
      (∀ I : Finset K,(Q : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel q J R) I) := by
    by_cases hR : 0<R
    · obtain ⟨G,Q,hG,hQ,hF⟩ := subcritical_joint_mark_window hp hv hR sample S hs hS hS0 hI hSv
      exact ⟨G,Q,fun _ ↦ ⟨hG,hQ,hF⟩⟩
    · exact ⟨fun _ _ ↦ 0,⟨Measure.dirac 0,inferInstance⟩,fun h ↦ False.elim (hR h)⟩
  choose G Q hG using H
  let W (R : ℝ) := windowCriterionLaw q J R hq (Q R)
  have hlim (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (G R n w,normalizedScore sample S n w)) atTop id
      (fun _ ↦ P) ((W R : Measure F).prod (N:Measure ℝ)) := (hG R hR).2.1
  have hSm (n : ℕ) : AEMeasurable (normalizedScore sample S n) P :=
    measurable_snd.comp_aemeasurable ((hlim 1 one_pos).forall_aemeasurable n)
  have hPSD (R : ℝ) (hR : 0<R) (I : Finset K) :
      (Matrix.of (fun s t : I ↦ kernel q J R s t)).PosSemidef := by
    obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
    let D (n : ℕ) (t : K) (x : ℝ) :=
      logDensity x (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity x p
    exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
      (kernel q J R) (fun s t ↦ by rw [← sged_kernel_eq]; exact join_subcritical_row_covariance hp hv (R*s) (R*t)) I
  have huniq (R : ℝ) (hR : 0<R) : ∀ᵐ (f : F) ∂(W R : Measure F),
      ∀ s t : K,IsMaxOn (f:K→ℝ) univ s→IsMaxOn (f:K→ℝ) univ t→s=t :=
    window_unique hq hJ hR (Q R) (hPSD R hR) (hG R hR).2.2
  have hmax' (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ∃ t s : K,R*(t:ℝ)=X n w ∧ G R n w t+ε<G R n w s}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨t,s,ht,hbad⟩
    have hbound (t : K) : |R*(t:ℝ)|≤R := by
      have H : dist (t:ℝ) 0≤1 := t.property
      rw [Real.dist_eq,sub_zero] at H
      rw [abs_mul,abs_of_pos hR]
      exact mul_le_of_le_one_right hR.le H
    refine ⟨ht ▸ hbound t,R*s,hbound s,?_⟩
    rwa [(hG R hR).1,(hG R hR).1,ht] at hbad
  obtain ⟨a,L,ha,hA,hL,hW⟩ := RateupApproxArgmax.marked_window_approx_argmax_limit X hm ht (normalizedScore sample S) hSm N G W hlim huniq hmax'
  exact ⟨L,RateupGlobalMLE.sged_fractional_argmax_law hp hv sample Q a L ha hA (fun R hR ↦ (hG R hR).2.2) hW,hL⟩

end Asymptotics.RateupSgedMark
end
