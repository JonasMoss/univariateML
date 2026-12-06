module

public import Asymptotics.Families.LeftEWCone
public import Asymptotics.Families.SupportCompactSelector
import all Asymptotics.Special.Binet

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped Matrix
namespace Asymptotics.LeftEWSelect
open ExpWeibullInverseFace LeftEWCoreEnvelope LeftEWMeanHessian LeftEWCone
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def K (k m : ℝ) : Set V := domain∩Metric.closedBall (truth k m) (radius k)
noncomputable def clamp (k : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![max (k/2) (q 0),q 1,max 0 (q 2)]

theorem clamp_mem {k : ℝ} (hk : 0<k) (q : V) : clamp k q∈domain :=
  ⟨(half_pos hk).trans_le (le_max_left _ _),le_max_left _ _⟩

theorem clamp_eq {k m : ℝ} {q : V} (hq : q∈K k m) : clamp k q=q := by
  have H := (PiLp.norm_apply_le (q-truth k m) 0).trans
    ((by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hq.2 : ‖q-truth k m‖≤radius k).trans (min_le_left _ _))
  have h0 : |q 0-k|≤k/2 := by simpa only [Real.norm_eq_abs,PiLp.sub_apply,show truth k m 0=k from rfl] using H
  have hx : k/2≤q 0 := by linarith [(abs_le.mp h0).1]
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact max_eq_right hx
  · rfl
  · exact max_eq_right hq.1.2

theorem clamp_continuous (k : ℝ) : Continuous (clamp k) := by unfold clamp; fun_prop

theorem objective_continuous {k : ℝ} (hk : 0<k) :
    Continuous (fun z : ℝ×V ↦ extLog z.1 (clamp k z.2)) := by
  apply continuous_iff_continuousAt.mpr
  intro q
  have hc : ContinuousAt (fun z : ℝ×V ↦ clamp k z.2) q :=
    (clamp_continuous k).continuousAt.comp continuous_snd.continuousAt
  have hb : (clamp k q.2) 0≠0 := (clamp_mem hk q.2).1.ne'
  have hz : ContinuousAt (fun z : ℝ×V ↦ phase z.1 (clamp k z.2)) q := by unfold phase; fun_prop
  have hW : ContinuousAt (fun z : ℝ×V ↦ w z.1 (clamp k z.2)) q := by
    have H := expQ_cont
    unfold w
    fun_prop
  have hρ : ContinuousAt (fun z : ℝ×V ↦ rho ((clamp k z.2) 2)) q := by
    have H : Continuous rho := (expNegInvGlue.contDiff (n:=2)).continuous
    fun_prop
  have hu : ContinuousAt (fun z : ℝ×V ↦ u z.1 (clamp k z.2)) q := by
    unfold u
    fun_prop
  have hQ : ContinuousAt (fun z : ℝ×V ↦ Binet.logQuot (-u z.1 (clamp k z.2))) q :=
    (Binet.logQuot_analytic (by linarith [u_lt_one q.1 (clamp k q.2)] : -1 < -u q.1 (clamp k q.2))).continuousAt.comp
      (f:=fun z : ℝ×V ↦ -u z.1 (clamp k z.2)) hu.neg
  have hlog : ContinuousAt (fun z : ℝ×V ↦ log ((clamp k z.2) 0)) q :=
    (show ContinuousAt (fun z : ℝ×V ↦ (clamp k z.2) 0) q by fun_prop).log hb
  unfold extLog
  fun_prop

set_option maxHeartbeats 800000 in
theorem exists_closed_fit {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) :
    ∃ est : EstimatorSequence Ω V, MaximizesInProbability s extLog domain est := by
  classical
  have htruth : truth k m∈K k m := ⟨truth_mem hk m,Metric.mem_closedBall_self (radius_pos hk).le⟩
  have H (n : ℕ) : ∃ f : (Fin n→ℝ)→V,Measurable f ∧
      ∀ d, f d∈K k m ∧ IsMaxOn (fun q ↦ ∑ i, extLog (d i) q) (K k m) (f d) := by
    obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax
      (L:=fun (d : Fin n→ℝ) q ↦ ∑ i, extLog (d i) (clamp k q)) (ball_compact hk m) ⟨truth k m,htruth⟩
      (continuous_finsetSum _ fun i _ ↦ (objective_continuous hk).comp
        (f:=fun z : (Fin n→ℝ)×V ↦ (z.1 i,z.2))
        (((continuous_apply i).comp continuous_fst).prodMk continuous_snd))
    refine ⟨f,hf,fun d ↦ ⟨(hm d).1,?_⟩⟩
    intro q hq
    have hh := (hm d).2 hq
    change (∑ i,extLog (d i) (clamp k q))≤∑ i,extLog (d i) (clamp k (f d)) at hh
    change (∑ i,extLog (d i) q)≤∑ i,extLog (d i) (f d)
    simpa only [clamp_eq hq,clamp_eq (hm d).1] using hh
  let D (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w
  have hD (n : ℕ) : AEMeasurable (D n) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let est : EstimatorSequence Ω V :=
    ⟨fun n w ↦ (H n).choose ((hD n).mk (D n) w),
      fun n ↦ (H n).choose_spec.1.comp (hD n).measurable_mk⟩
  refine ⟨est,?_⟩
  obtain ⟨a,ha,G,hG,hG'⟩ := LeftEWRetention.closed_full_excludes hk s (radius_pos hk)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have hDae := (hD n).ae_eq_mk
  have hnull : P {w | D n w≠(hD n).mk (D n) w}=0 := by
    rw [EventuallyEq,ae_iff] at hDae
    exact hDae
  have hU := measure_union_le (μ:=P) (G n)ᶜ {w | D n w≠(hD n).mk (D n) w}
  rw [hnull,add_zero] at hU
  apply le_trans _ hU
  apply measure_mono
  intro w hw
  by_contra hh
  have hg : w∈G n := not_not.mp (fun h ↦ hh (Or.inl h))
  have hd : D n w=(hD n).mk (D n) w := not_not.mp (fun h ↦ hh (Or.inr h))
  have he : est.estimate n w=(H n).choose (D n w) := by simp only [est,← hd]
  have hf := (H n).choose_spec.2 (D n w)
  change ¬(est.estimate n w∈domain ∧ IsMaxOn (sampleLogLikelihood s extLog n w) domain (est.estimate n w)) at hw
  rw [he] at hw
  apply hw
  refine ⟨hf.1.1,?_⟩
  intro q hq
  by_cases hqK : q∈K k m
  · have hh := hf.2 hqK
    change (∑ i : Fin n,extLog (D n w i) q)≤∑ i : Fin n,extLog (D n w i) ((H n).choose (D n w)) at hh
    change sampleLogLikelihood s extLog n w q≤sampleLogLikelihood s extLog n w ((H n).choose (D n w))
    simpa only [D,sampleLogLikelihood,← Fin.sum_univ_eq_sum_range] using hh
  have hsep : radius k≤dist q (truth k m) := by
    by_contra! h
    exact hqK ⟨hq,h.le⟩
  have hgap := hG' n w hg q ⟨hq,hsep⟩
  change a < (n:ℝ)⁻¹*(∑ i∈Finset.range n,extLog (s.obs i w) (truth k m))-
    (n:ℝ)⁻¹*(∑ i∈Finset.range n,extLog (s.obs i w) q) at hgap
  have hlog : ∑ i∈Finset.range n, extLog (s.obs i w) q≤
      ∑ i∈Finset.range n,extLog (s.obs i w) (truth k m) := by
    by_contra! h
    have H := mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)) (sub_nonneg.mpr h.le)
    linarith
  have hmax := hf.2 htruth
  change (∑ i : Fin n,extLog (D n w i) (truth k m))≤∑ i : Fin n,extLog (D n w i) ((H n).choose (D n w)) at hmax
  change sampleLogLikelihood s extLog n w q≤sampleLogLikelihood s extLog n w ((H n).choose (D n w))
  unfold sampleLogLikelihood
  exact hlog.trans (by simpa only [D,← Fin.sum_univ_eq_sum_range] using hmax)

/-- The additional small-exponent part of the original finite family
is excluded by the same positive-margin collar, so the closed estimate
is the actual supremum over all original free parameters. -/
theorem global_supremum {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain est) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,ω∈G n →
      IsLUB ((sampleLogLikelihood s ExpWeibull.logChartDensity n ω) '' WeibullClan.chartDomain)
        (sampleLogLikelihood s extLog n ω (est.estimate n ω)) := by
  have hp : (k,m)∈ExpWeibull.inverseDomain := hk
  let s' : IIDSample P (LeftEWConfine.reference (k,m)) :=
    ⟨s.obs,s.independent,fun i ↦ LeftEWRetention.law_eq (k,m) hp ▸ s.law i⟩
  obtain ⟨R,hR,a,ha,G,hG,hb⟩ := LeftEWRetention.finite_collar hp s'
  let F (n : ℕ) : Set Ω := {w | est.estimate n w∈domain ∧
    IsMaxOn (sampleLogLikelihood s extLog n w) domain (est.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  refine ⟨fun n ↦ G n∩F n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hG.add hF) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro n ω hω
  have hf : est.estimate n ω∈domain ∧ IsMaxOn (sampleLogLikelihood s extLog n ω) domain (est.estimate n ω) := hω.2
  refine ⟨?_,?_⟩
  · rintro v ⟨q,hq,rfl⟩
    by_cases hc : 1<q.2.2
    · obtain ⟨p,hp,ht,rfl⟩ := physical_covers hq hc
      have H := hf.2 hp
      change sampleLogLikelihood s extLog n ω p≤_ at H
      simpa only [sampleLogLikelihood,extLog_interior hp ht] using H
    · have H := hb n ω hω.1 q ⟨hq,Or.inl (le_of_not_gt hc)⟩
      unfold meanGap empiricalMean at H
      have hL : sampleLogLikelihood s ExpWeibull.logChartDensity n ω q≤sampleLogLikelihood s extLog n ω (truth k m) := by
        have h1 (y : ℝ) : LeftEWConfine.comparison (k,m) y (0,0,0)=extLog y (truth k m) := by
          rw [LeftEWRetention.face_eq hk]; simp [LeftEWConfine.comparison]
        simp_rw [h1,LeftEWConfine.comparison_candidate _ _ hq] at H
        change a<(n:ℝ)⁻¹*(∑ i∈Finset.range n,extLog (s.obs i ω) (truth k m))-
          (n:ℝ)⁻¹*(∑ i∈Finset.range n,ExpWeibull.logChartDensity (s.obs i ω) q) at H
        unfold sampleLogLikelihood
        by_contra! h
        have H' := mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)) (sub_nonneg.mpr h.le)
        linarith
      exact hL.trans (hf.2 (truth_mem hk m))
  · intro v hv
    let p := est.estimate n ω
    have hp : p∈domain := hf.1
    let f (t : ℝ) : V := WithLp.toLp 2 ![p 0,p 1,p 2+t]
    have h0 : f 0=p := by
      apply WithLp.ofLp_injective
      funext i
      fin_cases i <;> simp [f]
    have hc : Continuous f := by unfold f; fun_prop
    have hlim : Tendsto f (𝓝[>] (0:ℝ)) (𝓝 p) := by
      rw [← h0]
      exact hc.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
    have hLc : ContinuousAt (sampleLogLikelihood s extLog n ω) p := by
      unfold sampleLogLikelihood
      change Tendsto _ _ _
      exact tendsto_finsetSum _ fun i _ ↦ (extLog_smooth hp.1 _).continuousAt.tendsto
    apply le_of_tendsto (hLc.tendsto.comp hlim)
    filter_upwards [self_mem_nhdsWithin] with t (ht : 0<t)
    have hf' : f t∈domain := ⟨hp.1,by change 0≤p 2+t; linarith [hp.2]⟩
    have hf2 : 0<f t 2 := by change 0<p 2+t; linarith [hp.2]
    have H := hv ⟨toChart (f t),toChart_mem hf' hf2,rfl⟩
    change sampleLogLikelihood s ExpWeibull.logChartDensity n ω (toChart (f t))≤v at H
    change sampleLogLikelihood s extLog n ω (f t)≤v
    simpa only [sampleLogLikelihood,extLog_interior hf' hf2] using H

theorem closed_fit_limit {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) :
    ∃ est : EstimatorSequence Ω V, MaximizesInProbability s extLog domain est ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω,ω∈G n →
        IsLUB ((sampleLogLikelihood s ExpWeibull.logChartDensity n ω) '' WeibullClan.chartDomain)
          (sampleLogLikelihood s extLog n ω (est.estimate n ω))) ∧
      (let I := Face.matrixInformation (information_posDef hk m)
       let b := Face.argmax (C:=Face.tangent domain (truth k m)) isClosed_closure
          (Face.zero_mem_tangent domain (truth k m) (truth_mem hk m)) I
       TendstoInDistribution (rootNError est.estimate (truth k m)) atTop
          (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (information k m) : V→V))
          (fun _ ↦ P) (multivariateGaussian 0 (information k m)⁻¹)) := by
  obtain ⟨est,hm⟩ := exists_closed_fit hk m s
  exact ⟨est,hm,global_supremum hk m s est hm,cone_limit hk m s est hm⟩

#print axioms closed_fit_limit
#print axioms global_supremum
#print axioms exists_closed_fit
end Asymptotics.LeftEWSelect
