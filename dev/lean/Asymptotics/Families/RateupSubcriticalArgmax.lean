module

public import Asymptotics.Families.RateupWindowArgmax
public import Asymptotics.Families.RateupCompactCusp
public import Asymptotics.Families.RateupArgmaxUnique
public import Asymptotics.Families.CuspRateTransfer
public import Asymptotics.Families.GedSubcriticalRate
public import Asymptotics.Families.SgedSubcriticalRate
public import Asymptotics.Families.SgedFixedSkewCuspProfile
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupSubcriticalArgmax
open Cusp
local notation "K" => Metric.closedBall (0:ℝ) 1

/-- The exact fractional-Brownian kernel with amplitude J, on scaled
unit windows. -/
noncomputable def kernel (q J R : ℝ) (s t : K) :=
  J*(|R*(s:ℝ)|^q+|R*(t:ℝ)|^q-|R*(s:ℝ)-R*(t:ℝ)|^q)/2

noncomputable def drift (q J R : ℝ) (hq : 0<q) : C(K,ℝ) :=
  ⟨fun t ↦ -kernel q J R t t/2,by
    unfold kernel
    have _h : Continuous (fun t : K ↦ |R*(t:ℝ)|^q) :=
      (continuous_rpow_const hq.le).comp (continuous_subtype_val.const_mul R).abs
    simp only [sub_self,abs_zero,zero_rpow hq.ne',sub_zero]
    fun_prop⟩

/-- Law of the compact Gaussian criterion with deterministic negative
half-variance drift. -/
noncomputable def windowCriterionLaw (q J R : ℝ) (hq : 0<q) (Q : ProbabilityMeasure C(K,ℝ)) :
    ProbabilityMeasure C(K,ℝ) := Q.map (fun f ↦ f+drift q J R hq)

theorem window_unique {q J R : ℝ} (hq : 0<q) (hJ : 0<J) (hR : 0<R)
    (Q : ProbabilityMeasure C(K,ℝ))
    (hPSD : ∀ I : Finset K,(Matrix.of (fun s t : I ↦ kernel q J R s t)).PosSemidef)
    (hF : ∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (kernel q J R) I) :
    ∀ᵐ (f : C(K,ℝ)) ∂(windowCriterionLaw q J R hq Q : Measure C(K,ℝ)),
      ∀ s t : K, IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t := by
  classical
  obtain ⟨hG,hcov⟩ := RateupArgmaxUnique.gaussian_marginals_process (Q:Measure C(K,ℝ))
    (kernel q J R) hPSD hF
  have hC (s t : K) : cov[fun f : C(K,ℝ) ↦ f s,fun f ↦ f t;(Q : Measure C(K,ℝ))]=
      (J*R^q)*(|(s:ℝ)|^q+|(t:ℝ)|^q-|(s:ℝ)-(t:ℝ)|^q)/2 := by
    rw [hcov s t]
    unfold kernel
    rw [show R*(s:ℝ)-R*(t:ℝ)=R*((s:ℝ)-(t:ℝ)) by ring]
    simp only [abs_mul,abs_of_pos hR,mul_rpow hR.le (abs_nonneg _)]
    ring
  have hu := RateupArgmaxUnique.fractional_argmax_unique (Q:Measure C(K,ℝ))
    hq (mul_pos hJ (rpow_pos_of_pos hR _)) hG hC (drift q J R hq)
  let bad : Set C(K,ℝ) := {f | ∃ s t : K,s≠t ∧ IsMaxOn (f:K→ℝ) univ s ∧ IsMaxOn (f:K→ℝ) univ t}
  have hbad : MeasurableSet bad := RateupArgmaxUnique.measurable_nonunique_max
  have H : ∀ᵐ f ∂(Q:Measure C(K,ℝ)), f+drift q J R hq∉bad := by
    filter_upwards [hu] with f hf
    rintro ⟨s,t,hst,hs,ht⟩
    exact hst (hf s t hs ht)
  have hm : Measurable (fun f : C(K,ℝ) ↦ f+drift q J R hq) := (continuous_id.add continuous_const).measurable
  have H' : ∀ᵐ f ∂(windowCriterionLaw q J R hq Q : Measure C(K,ℝ)), f∉bad :=
    (ae_map_iff hm.aemeasurable hbad.compl).mpr H
  filter_upwards [H'] with f hf s t hs ht
  by_contra hh
  exact hf ⟨s,t,hh,hs,ht⟩

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The scaled estimator, jointly with a mark, converges to the limit of
the unique Gaussian-window maximizer laws as the window grows. -/
theorem scalar_marked_argmax (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ)
    (θ v J : ℝ) (hv : 0<v) (hJ : 0<J)
    (m : EstimatorSequence Ω ℝ) (hm : MaximizesInProbability sample ℓ univ m)
    (hRate : ∀ η : ℝ≥0∞,0<η→∃ M>0,∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|m.estimate n w-θ|^(2*v+1)}<η)
    (S : ℕ→Ω→ℝ) (N : ProbabilityMeasure ℝ)
    (hwindow : ∀ R>0, ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t,G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw (2*v+1) J R (by linarith) Q : Measure C(K,ℝ)).prod (N : Measure ℝ)) ∧
      (∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*v+1) J R) I))
    (hPSD : ∀ R>0,∀ I : Finset K,(Matrix.of (fun s t : I ↦ kernel (2*v+1) J R s t)).PosSemidef) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*v+1) J R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*v+1)⁻¹)*(m.estimate n w-θ),S n w))
        atTop id (fun _ ↦ P) ((L : Measure ℝ).prod (N : Measure ℝ)) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*v+1) J R (by linarith) (Q R)).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  let q := 2*v+1
  have hq : 0<q := by dsimp [q]; linarith
  let U (n : ℕ) (w : Ω) := (n:ℝ)^q⁻¹*(m.estimate n w-θ)
  have hU (n : ℕ) : AEMeasurable (U n) P := ((m.measurable_estimate n).sub_const _).const_mul _ |>.aemeasurable
  have ht := power_rate_boundedInProbability hq hRate
  have H (R : ℝ) : ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),0<R →
      (∀ n w t,G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw q J R hq Q : Measure C(K,ℝ)).prod (N : Measure ℝ)) ∧
      (∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel q J R) I) := by
    by_cases hR : 0<R
    · obtain ⟨G,Q,hG,hQ,hF⟩ := hwindow R hR
      exact ⟨G,Q,fun _ ↦ ⟨hG,hQ,hF⟩⟩
    · exact ⟨fun _ _ ↦ 0,⟨Measure.dirac 0,inferInstance⟩,fun h ↦ False.elim (hR h)⟩
  choose G Q hG using H
  let W (R : ℝ) := windowCriterionLaw q J R hq (Q R)
  have hlim (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (G R n w,S n w)) atTop id
      (fun _ ↦ P) ((W R : Measure C(K,ℝ)).prod (N : Measure ℝ)) := (hG R hR).2.1
  have hs (n : ℕ) : AEMeasurable (S n) P := measurable_snd.comp_aemeasurable ((hlim 1 one_pos).forall_aemeasurable n)
  have huniq (R : ℝ) (hR : 0<R) :
      ∀ᵐ (f : C(K,ℝ)) ∂(W R : Measure C(K,ℝ)),
      ∀ s t : K, IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t :=
    window_unique hq hJ hR (Q R) (hPSD R hR) (hG R hR).2.2
  have hmax (R : ℝ) (hR : 0<R) : Tendsto (fun n ↦ P {w | ∃ t : K, R*(t:ℝ)=U n w ∧
      ¬IsMaxOn (G R n w : K→ℝ) univ t}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hf
    obtain ⟨t,ht,hbad⟩ := hw
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have he : θ+subcriticalStep v n*(R*t)=m.estimate n w := by
      rw [ht]
      dsimp [U,subcriticalStep,q]
      rw [← mul_assoc,← rpow_add hn',neg_add_cancel,rpow_zero,one_mul]
      ring
    apply hbad
    intro s _
    change G R n w s≤G R n w t
    rw [(hG R hR).1 n w s,(hG R hR).1 n w t,he]
    have h := hf.2 (mem_univ (θ+subcriticalStep v n*(R*s)))
    change sampleLogLikelihood sample ℓ n w (θ+subcriticalStep v n*(R*s))≤sampleLogLikelihood sample ℓ n w (m.estimate n w) at h
    simp only [sampleLogLikelihood,Finset.sum_sub_distrib] at h ⊢
    exact sub_le_sub_right h _
  obtain ⟨a,L,ha,hA,hL,hW⟩ := Argmax.marked_window_argmax U hU ht S hs N G W hlim huniq
    (fun R hR ↦ Argmax.window_near_of_exact (hmax R hR))
  exact ⟨Q,a,L,ha,hA,fun R hR ↦ (hG R hR).2.2,hL,hW⟩

/-- For a scalar location experiment, the scaled maximum likelihood
estimator converges to the limit of the unique Gaussian-window
maximizer laws as the compact window tends to the whole line. -/
theorem scalar_subcritical_argmax (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ)
    (θ v J : ℝ) (hv : 0<v) (hJ : 0<J)
    (m : EstimatorSequence Ω ℝ) (hm : MaximizesInProbability sample ℓ univ m)
    (hRate : ∀ η : ℝ≥0∞,0<η→∃ M>0,∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|m.estimate n w-θ|^(2*v+1)}<η)
    (hwindow : ∀ R>0, ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t,G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution G atTop (fun f : C(K,ℝ) ↦ f+drift (2*v+1) J R (by linarith))
        (fun _ ↦ P) (Q : Measure C(K,ℝ)) ∧
      (∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*v+1) J R) I))
    (hPSD : ∀ R>0,∀ I : Finset K,(Matrix.of (fun s t : I ↦ kernel (2*v+1) J R s t)).PosSemidef) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*v+1) J R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*v+1)⁻¹)*(m.estimate n w-θ))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*v+1) J R (by linarith) (Q R)).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  let N : ProbabilityMeasure ℝ := ⟨Measure.dirac 0,inferInstance⟩
  obtain ⟨Q,a,L,ha,hA,hF,hL,hW⟩ := scalar_marked_argmax sample ℓ θ v J hv hJ m hm hRate
    (fun _ _ ↦ 0) N (fun R hR ↦ by
      obtain ⟨G,Q,hG,hQ,hF⟩ := hwindow R hR
      refine ⟨G,Q,hG,Argmax.law_congr (hQ.continuous_comp (g:=fun f : C(K,ℝ) ↦ (f,(0:ℝ)))
        (continuous_id.prodMk continuous_const)) aemeasurable_id ?_,hF⟩
      rw [Measure.map_id,ProbabilityMeasure.coe_mk,Measure.prod_dirac,windowCriterionLaw,
        ProbabilityMeasure.toMeasure_map,Measure.map_map (by fun_prop) (by fun_prop)]) hPSD
  exact ⟨Q,a,L,ha,hA,hF,Argmax.law_congr (hL.continuous_comp continuous_fst) aemeasurable_id
    (by simp [N,Measure.map_fst_prod]),hW⟩

section GED
open GedSubunit

noncomputable def gedAmplitude (p : Parameter) := density p p.1*
  (∫ x,(twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x+1)-
    twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) x)^2)

theorem gedAmplitude_pos {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) : 0<gedAmplitude p :=
  mul_pos (exp_pos _) (subcritical_constant_pos hp.2 hv (rpow_pos_of_pos hp.1 _))

theorem ged_kernel_eq (p : Parameter) (R : ℝ) (s t : K) :
    locationSubcriticalCov p (R*s) (R*t)=kernel (2*p.2.2+1) (gedAmplitude p) R s t := by
  unfold locationSubcriticalCov kernel gedAmplitude
  ring

theorem ged_kernel_psd {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) (R : ℝ) (I : Finset K) :
    (Matrix.of (fun s t : I ↦ kernel (2*p.2.2+1) (gedAmplitude p) R s t)).PosSemidef := by
  let := law_isProbabilityMeasure hp
  obtain ⟨L,hL,hinc⟩ := log_location_increment hp hv
  let D (n : ℕ) (t : K) (x : ℝ) :=
    logDensity x (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)-logDensity x p
  exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
    (kernel (2*p.2.2+1) (gedAmplitude p) R)
    (fun s t ↦ by rw [← ged_kernel_eq]; exact location_subcritical_row_covariance hp hv (R*s) (R*t)) I

/-- Subcritical GED fixed-width location MLE limit, specified by the
weak limit of unique fractional-Brownian window maximizers. -/
theorem ged_location_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*(m.estimate n w-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  let := law_isProbabilityMeasure hp
  apply scalar_subcritical_argmax sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2))
    p.1 p.2.2 (gedAmplitude p) hp.2 (gedAmplitude_pos hp hv) m hm
    (location_subcritical_rate hp hv sample m hm).2
  · intro R hR
    obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.ged_compact_location_limit hp hv hR sample
    refine ⟨G,Q,hG,?_,?_⟩
    · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
      apply ae_of_all
      intro f
      ext t
      change f t+(-locationSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.2.2+1) (gedAmplitude p) R t t/2)
      rw [ged_kernel_eq]
    · intro I
      rw [hF I]
      congr 1
      ext s t
      exact ged_kernel_eq p R s t
  · exact fun R _ I ↦ ged_kernel_psd hp hv R I

/-- The profiled joint fit has the same location argmax law. -/
theorem ged_joint_location_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) :=
  ged_location_argmax_limit hp hv sample ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
    (joint_location_maximizes hp sample m hm)

end GED

section SGED
open SgedSubunit
open SgedKernel (Parameter law density logDensity)

noncomputable def sgedAmplitude (p : Parameter) := density p p.2.1*
  (∫ x,(twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x+1)-
    twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) x)^2)

theorem sgedAmplitude_pos {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) : 0<sgedAmplitude p :=
  mul_pos (SgedKernel.density_pos p _) (subcritical_constant_pos hp.1 hv (rpow_pos_of_pos hp.2.2 _))

theorem sged_kernel_eq (p : Parameter) (R : ℝ) (s t : K) :
    joinSubcriticalCov p (R*s) (R*t)=kernel (2*p.1+1) (sgedAmplitude p) R s t := by
  unfold joinSubcriticalCov kernel sgedAmplitude
  ring

theorem sged_kernel_psd {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) (R : ℝ) (I : Finset K) :
    (Matrix.of (fun s t : I ↦ kernel (2*p.1+1) (sgedAmplitude p) R s t)).PosSemidef := by
  let := probability hp
  obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
  let D (n : ℕ) (t : K) (x : ℝ) :=
    logDensity x (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity x p
  exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
    (kernel (2*p.1+1) (sgedAmplitude p) R)
    (fun s t ↦ by rw [← sged_kernel_eq]; exact join_subcritical_row_covariance hp hv (R*s) (R*t)) I

/-- Subcritical SGED fixed-width join MLE limit. -/
theorem sged_join_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  let := probability hp
  apply scalar_subcritical_argmax sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2))
    p.2.1 p.1 (sgedAmplitude p) hp.1 (sgedAmplitude_pos hp hv) m hm
    (join_subcritical_rate hp hv sample m hm).2
  · intro R hR
    obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
    refine ⟨G,Q,hG,?_,?_⟩
    · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
      apply ae_of_all
      intro f
      ext t
      change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.1+1) (sgedAmplitude p) R t t/2)
      rw [sged_kernel_eq]
    · intro I
      rw [hF I]
      congr 1
      ext s t
      exact sged_kernel_eq p R s t
  · exact fun R _ I ↦ sged_kernel_psd hp hv R I

theorem sged_joint_join_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) :=
  sged_join_argmax_limit hp hv sample ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
    (joint_join_maximizes hp sample m hm)

end SGED

section Reported
open SgedRegular
theorem sged_held_mean_subcritical_limit {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p 2+1) (sgedAmplitude (chart p)) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 0))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p 2+1) (sgedAmplitude (chart p)) R (by linarith) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  let q := chart p
  have hw := fraction_mem hξ
  have hB : 0<p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hσ (sdFactor_pos hv hw)
  have hq : q ∈ SgedSubunit.domain :=
    ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩
  let k := joinOffset (p 2) (p 3)*p 1
  have hqj : q.2.1 = p 0-k := chart_join_eq p
  have he (t : ℝ) : chart (WithLp.toLp 2 ![t,p 1,p 2,p 3]) =
      (q.1,t-k,q.2.2.1,q.2.2.2) := by
    apply Prod.ext
    · rfl
    apply Prod.ext
    · rw [chart_join_eq]
      rfl
    · rfl
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ m.estimate n ω-k,fun n ↦ (m.measurable_estimate n).sub_const k⟩
  have ha : MaximizesInProbability sample
      (fun x t ↦ SgedKernel.logDensity x (q.1,t,q.2.2.1,q.2.2.2)) univ a := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have hh := hfit.2 (mem_univ (t+k))
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3]))
      n ω (t+k) ≤ _ at hh
    unfold sampleLogLikelihood logDensity at hh
    simp_rw [he,add_sub_cancel_right] at hh
    exact hh
  obtain ⟨Q,b,L,hb,hmax,hF,hL,hW⟩ := sged_join_argmax_limit hq (show q.1<1/2 from hv2) sample a ha
  have hdiff (n : ℕ) (ω : Ω) : a.estimate n ω-q.2.1 = m.estimate n ω-p 0 := by
    rw [hqj]; dsimp [a]; ring
  refine ⟨Q,b,L,hb,hmax,hF,?_,hW⟩
  exact hL.congr (fun n ↦ ae_of_all _ fun w ↦ by rw [hdiff]; rfl) (ae_of_all _ fun _ ↦ rfl)
end Reported

end Asymptotics.RateupSubcriticalArgmax
end
