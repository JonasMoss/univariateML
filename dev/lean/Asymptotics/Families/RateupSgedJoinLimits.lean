module

public import Asymptotics.Families.RateupGlobalMLE
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupGlobalWindows
import all Asymptotics.Families.RateupCompactCusp
public import Asymptotics.Families.RateupApproxArgmax
public import Asymptotics.Families.RateupSgedMixedContrast
public import Asymptotics.Families.CuspCriticalMle
import all Asymptotics.Families.RateupSgedMixedContrast
import all Asymptotics.Families.RateupSgedLinearization
import all Asymptotics.Families.CuspCriticalMle
import all Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspCriticalRateTools
public import Asymptotics.Families.CuspRateTransfer

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.RateupSgedJoinLimits
open Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

section SGED
open SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable logDensity_measurable)
open RateupSgedMixedContrast RateupSubcriticalArgmax RateupGlobalWindows

noncomputable def criticalScore {p : Parameter} (sample : IIDSample P (law p)) :=
  centeredUnitContrast sample (fun n t x ↦ logDensity x (p.1,p.2.1+criticalStep n*t,p.2.2.1,p.2.2.2)-logDensity x p)

theorem critical_join_uniform_and_score {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) :
    (∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : ℝ, |t|≤R ∧ ε ≤
      |joinContrast sample n w (criticalStep n*t)-(t*criticalScore sample n w-joinCriticalI p 1*t^2/2)|}) atTop (𝓝 0)) ∧
    TendstoInDistribution (criticalScore sample) atTop id (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let := probability hp
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let A := |a|+|b|
  have ha : 0<a := rpow_pos_of_pos hp.2.1 _
  have hb : 0<b := rpow_pos_of_pos hp.2.2 _
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨K,hK,hinc⟩ := critical_join_increment hp hv
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (width p)-log (Gamma (1+1/p.1)) -
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1))
    exact continuous_const.sub
      ((((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)))
  have habs (s t x : ℝ) : |ℓ x s-ℓ x t|≤A*sqrt |s-t| := by
    have he : ℓ x s-ℓ x t =
        -(Cusp.criticalKernel a b (x-s)-Cusp.criticalKernel a b (x-t)) := by
      dsimp [ℓ,a,b]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,
        Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
      ring
    rw [he,abs_neg]
    have h := Cusp.criticalKernel_abs_increment a b (x-s) (x-t)
    rw [show x-s-(x-t)=t-s by ring,abs_sub_comm t s] at h
    exact h
  have hnorm (t : ℝ) : (∫ x, exp (ℓ x t-ℓ x p.2.1) ∂law p)=1 :=
    Cusp.exp_contrast_normalized (logDensity_measurable p)
      (integral_density (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp))
  have hI (s t : ℝ) (hd : |s-t|≤1) :
      (∫ x,(ℓ x s-ℓ x t)^2 ∂law p)≤K*Cusp.criticalGauge |s-t| := by
    rcases lt_trichotomy s t with h|rfl|h
    · rw [abs_of_neg (sub_neg.mpr h),neg_sub] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc s t h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
    · simp [Cusp.criticalGauge_zero]
    · have he (x : ℝ) : (ℓ x s-ℓ x t)^2=(ℓ x t-ℓ x s)^2 := by ring
      simp_rw [he]
      rw [abs_of_pos (sub_pos.mpr h)] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc t s h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have h : 0<density p p.2.1 := exp_pos _
    have hL := rpow_pos_of_pos hp.2.1 (-p.1)
    have hR := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  apply critical_uniform_and_score hA hK hJ sample ℓ (fun t ↦ logDensity_measurable _) hobs habs hnorm hI
  intro s t
  have H := join_critical_difference hp hv s t
  have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/8)*2*(s-t)^2=2*J*(s-t)^2 := by unfold J joinCriticalI; ring
  have ht : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J joinCriticalI
    ring
  rw [ht] at H
  exact H




theorem critical_approx_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (criticalStep n*X n w)+ε<joinContrast sample n w (criticalStep n*t)}) atTop (𝓝 0)) :
    TendstoInDistribution X atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P)
      (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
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
  have H := hZ.continuous_comp (g:=fun z : ℝ ↦ z/J) (continuous_id.div_const J)
  exact limit_of_sub_tendstoInMeasure H hm hlin

local notation "K" => Metric.closedBall (0:ℝ) 1
local notation "F" => C(K,ℝ)

theorem subcritical_approx_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (subcriticalStep p.1 n*X n w)+ε<
        joinContrast sample n w (subcriticalStep p.1 n*t)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (sgedAmplitude p) L ∧
      TendstoInDistribution X atTop id (fun _ ↦ P) (L:Measure ℝ) := by
  classical
  let := probability hp
  let q := 2*p.1+1
  let J := sgedAmplitude p
  have hq : 0<q := by dsimp [q]; linarith [hp.1]
  have hJ : 0<J := sgedAmplitude_pos hp hv
  have H (R : ℝ) : ∃ (G : ℕ→Ω→F) (Q : ProbabilityMeasure F),0<R →
      (∀ n w t,G n w t=joinContrast sample n w (subcriticalStep p.1 n*(R*t))) ∧
      TendstoInDistribution G atTop (fun f : F ↦ f+drift q J R hq)
        (fun _ ↦ P) (Q : Measure F) ∧
      (∀ I : Finset K,(Q : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel q J R) I) := by
    by_cases hR : 0<R
    · obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
      refine ⟨G,Q,fun _ ↦ ⟨hG,?_,?_⟩⟩
      · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
        apply ae_of_all
        intro f
        ext t
        change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel q J R t t/2)
        rw [sged_kernel_eq]
      · intro I
        rw [hF I]
        congr 1
        ext s t
        exact sged_kernel_eq p R s t
    · exact ⟨fun _ _ ↦ 0,⟨Measure.dirac 0,inferInstance⟩,fun h ↦ False.elim (hR h)⟩
  choose G Q hG using H
  let W (R : ℝ) := windowCriterionLaw q J R hq (Q R)
  have hlim (R : ℝ) (hR : 0<R) : TendstoInDistribution (G R) atTop id (fun _ ↦ P) (W R : Measure F) := by
    have h := (hG R hR).2.1
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(W R : Measure F).map id,inferInstance⟩ : ProbabilityMeasure F)=W R := by apply Subtype.ext; simp
    rw [he]
    exact h.tendsto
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
  obtain ⟨a,L,ha,hA,hL,hW⟩ := RateupApproxArgmax.window_approx_argmax_limit X hm ht G W hlim huniq hmax'
  exact ⟨L,RateupGlobalMLE.sged_fractional_argmax_law hp hv sample Q a L ha hA (fun R hR ↦ (hG R hR).2.2) hW,hL⟩

end SGED

end Asymptotics.RateupSgedJoinLimits
end
