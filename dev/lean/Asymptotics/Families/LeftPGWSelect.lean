module

public import Asymptotics.Families.LeftPGWCone
public import Asymptotics.Families.SupportCompactSelector

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped Matrix
namespace Asymptotics.LeftPGWSelect
open LeftPGWHessian LeftPGWCone LeftPGWInformation Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => PGWGompertzFaceConfine.law (1,1,0)
noncomputable def K : Set V := domain ∩ Metric.closedBall truth (1/2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def clamp (q : V) : V :=
  WithLp.toLp 2 ![max (1/2) (q 0),q 1,max 0 (q 2)]

theorem clamp_mem (q : V) : clamp q∈domain :=
  ⟨(by norm_num : (0:ℝ)<1/2).trans_le (le_max_left _ _),le_max_left _ _⟩

theorem clamp_eq {q : V} (hq : q∈K) : clamp q=q := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact max_eq_right (ball_bounds hq.2).1
  · rfl
  · exact max_eq_right hq.1.2

theorem clamp_continuous : Continuous clamp := by unfold clamp; fun_prop

theorem objective_continuous : Continuous (fun z : ℝ×V ↦ L z.1 (clamp z.2)) := by
  apply continuous_iff_continuousAt.mpr
  intro q
  have hc : ContinuousAt (fun z : ℝ×V ↦ clamp z.2) q :=
    clamp_continuous.continuousAt.comp continuous_snd.continuousAt
  have hb : (clamp q.2) 0 ≠ 0 := (clamp_mem q.2).1.ne'
  have harg : ContinuousAt (fun z : ℝ×V ↦ x z.1 (clamp z.2)) q := by
    unfold x t z
    fun_prop
  have hquot : ContinuousAt (fun z : ℝ×V ↦ Binet.logQuot (x z.1 (clamp z.2))) q := by
    have hx := x_nonneg (clamp_mem q.2) q.1
    rcases hx.eq_or_lt with hx|hx
    · have h : ContinuousAt Binet.logQuot (x q.1 (clamp q.2)) := hx ▸ Binet.logQuot_first.continuousAt
      exact h.comp (f:=fun z : ℝ×V ↦ x z.1 (clamp z.2)) harg
    · exact (quotient_deriv hx).continuousAt.comp (f:=fun z : ℝ×V ↦ x z.1 (clamp z.2)) harg
  have hH : ContinuousAt (fun z : ℝ×V ↦ H z.1 (clamp z.2)) q := by
    have ht : ContinuousAt (fun z : ℝ×V ↦ t z.1 (clamp z.2)) q := by unfold t z; fun_prop
    exact ht.mul hquot
  have hz : ContinuousAt (fun u : ℝ×V ↦ z u.1 (clamp u.2)) q := by unfold z; fun_prop
  have h0 : ContinuousAt (fun z : ℝ×V ↦ log ((clamp z.2) 0)) q := by
    exact (show ContinuousAt (fun z : ℝ×V ↦ (clamp z.2) 0) q by fun_prop).log hb
  have h2 : ContinuousAt (fun z : ℝ×V ↦ (clamp z.2) 2) q := by fun_prop
  exact (((h0.add hz).add ((continuousAt_const.sub h2).mul hH)).add_const 1).sub (Real.continuous_exp.continuousAt.comp (f:=fun z : ℝ×V ↦ H z.1 (clamp z.2)) hH)

set_option maxHeartbeats 800000 in
theorem exists_closed_fit (s : IIDSample P ν) : ∃ m : EstimatorSequence Ω V,
    MaximizesInProbability s L domain m := by
  classical
  have htruth : truth∈K := ⟨truth_mem,Metric.mem_closedBall_self (by norm_num)⟩
  have H (n : ℕ) : ∃ f : (Fin n→ℝ)→V,Measurable f ∧
      ∀ d, f d∈K ∧ IsMaxOn (fun q ↦ ∑ i, L (d i) q) K (f d) := by
    obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax
      (L:=fun (d : Fin n→ℝ) q ↦ ∑ i, L (d i) (clamp q)) ball_compact ⟨truth,htruth⟩
      (continuous_finsetSum _ fun i _ ↦ objective_continuous.comp
        (f:=fun z : (Fin n→ℝ)×V ↦ (z.1 i,z.2))
        (((continuous_apply i).comp continuous_fst).prodMk continuous_snd))
    refine ⟨f,hf,fun d ↦ ⟨(hm d).1,?_⟩⟩
    intro q hq
    have hh := (hm d).2 hq
    change (∑ i, L (d i) (clamp q))≤∑ i,L (d i) (clamp (f d)) at hh
    change (∑ i, L (d i) q)≤∑ i,L (d i) (f d)
    simpa only [clamp_eq hq,clamp_eq (hm d).1] using hh
  let D (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w
  have hD (n : ℕ) : AEMeasurable (D n) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let m : EstimatorSequence Ω V :=
    ⟨fun n w ↦ (H n).choose ((hD n).mk (D n) w),
      fun n ↦ (H n).choose_spec.1.comp (hD n).measurable_mk⟩
  refine ⟨m,?_⟩
  obtain ⟨δ,hδ,hB⟩ := Metric.continuousAt_iff.mp vector_continuousAt (1/2) (by norm_num)
  obtain ⟨a,ha,G,hG,hG'⟩ := PGWGompertzFaceConfine.full_domain_excludes standard_mem s hδ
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
  by_contra! hh
  have hg : w∈G n := not_not.mp (fun h ↦ hh (Or.inl h))
  have hd : D n w=(hD n).mk (D n) w := not_not.mp (fun h ↦ hh (Or.inr h))
  have he : m.estimate n w=(H n).choose (D n w) := by simp only [m,← hd]
  have hf := (H n).choose_spec.2 (D n w)
  change ¬ (m.estimate n w∈domain ∧ IsMaxOn (sampleLogLikelihood s L n w) domain (m.estimate n w)) at hw
  rw [he] at hw
  apply hw
  refine ⟨hf.1.1,?_⟩
  intro q hq
  by_cases hqK : q∈K
  · have hh := hf.2 hqK
    change (∑ i : Fin n,L (D n w i) q)≤∑ i : Fin n,L (D n w i) ((H n).choose (D n w)) at hh
    change sampleLogLikelihood s L n w q≤sampleLogLikelihood s L n w ((H n).choose (D n w))
    simpa only [D,sampleLogLikelihood, ← Fin.sum_univ_eq_sum_range] using hh
  have hsep : δ≤dist (physical q) (1,1,0) := by
    by_contra! h
    have h' := hB h
    rw [vector_physical,show vector (1,1,0)=truth by simp [vector,truth]] at h'
    exact hqK ⟨hq,h'.le⟩
  have hgap := hG' n w hg (physical q) ⟨physical_mem hq,hsep⟩
  unfold meanGap empiricalMean at hgap
  have hlog : ∑ i∈Finset.range n, L (s.obs i w) q ≤
      ∑ i∈Finset.range n, L (s.obs i w) truth := by
    change a < (n:ℝ)⁻¹ * (∑ i∈Finset.range n, PGW.closedLog (s.obs i w) (1,1,0)) -
      (n:ℝ)⁻¹ * (∑ i∈Finset.range n, PGW.closedLog (s.obs i w) (q 0, exp (q 1), q 2)) at hgap
    have ht (y : ℝ) : PGW.closedLog y (1,1,0)=L y truth := by
      have H := (closed_eq truth_mem y).symm
      change PGW.closedLog y (1,exp 0,0)=L y truth at H
      simpa only [exp_zero] using H
    simp_rw [← closed_eq hq,ht] at hgap
    by_contra! h
    have H := mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)) (sub_nonneg.mpr h.le)
    linarith
  have hmax := hf.2 htruth
  change (∑ i : Fin n,L (D n w i) truth)≤∑ i : Fin n,L (D n w i) ((H n).choose (D n w)) at hmax
  change sampleLogLikelihood s L n w q≤sampleLogLikelihood s L n w ((H n).choose (D n w))
  unfold sampleLogLikelihood
  exact hlog.trans (by simpa only [D,← Fin.sum_univ_eq_sum_range] using hmax)

theorem exists_normalized_fit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0))) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s L domain m := by
  obtain ⟨m,hm⟩ := exists_closed_fit (normalizedSample hb hr s)
  let M : EstimatorSequence Ω V :=
    ⟨fun n w ↦ denormalize b r (m.estimate n w),fun n ↦
      (show Measurable (denormalize b r) from by unfold denormalize; fun_prop).comp (m.measurable_estimate n)⟩
  refine ⟨M,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
    apply hw
    refine ⟨denormalize_mem hb hgood.1,?_⟩
    intro q hq
    have H := hgood.2 (normalize_mem (r:=r) hb hq)
    change (∑ i∈Finset.range n,L (standardize b r (s.obs i w)) (normalize b r q)) ≤
      ∑ i∈Finset.range n,L (standardize b r (s.obs i w)) (m.estimate n w) at H
    change sampleLogLikelihood s L n w q≤sampleLogLikelihood s L n w (denormalize b r (m.estimate n w))
    unfold sampleLogLikelihood
    simp_rw [normalize_logDensity (r:=r) hb _ hq,normalize_logDensity (r:=r) hb _ (denormalize_mem (r:=r) hb hgood.1),
      normalize_back (r:=r) hb,Finset.sum_add_distrib]
    linarith)

theorem global_supremum {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0)))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s L domain m) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,ω∈G n →
      IsLUB ((sampleLogLikelihood s PGW.logChartDensity n ω) '' WeibullClan.chartDomain)
        (sampleLogLikelihood s L n ω (m.estimate n ω)) := by
  let G (n : ℕ) : Set Ω := {w | m.estimate n w∈domain ∧
    IsMaxOn (sampleLogLikelihood s L n w) domain (m.estimate n w)}
  refine ⟨G,hm,?_⟩
  intro n ω hω
  have hf : m.estimate n ω∈domain ∧ IsMaxOn (sampleLogLikelihood s L n ω) domain (m.estimate n ω) := hω
  refine ⟨?_,?_⟩
  · rintro v ⟨q,hq,rfl⟩
    let p := vector (PGW.closedChart q)
    have hp := vector_mem (PGW.closedChart_mem hq)
    have he (y : ℝ) : L y p=PGW.logChartDensity y q := by
      rw [closed_eq hp]
      change PGW.closedLog y (physical p)=_
      rw [physical_vector (PGW.closedChart_mem hq),PGW.closedLog_chart hq]
    have H := hf.2 hp
    change sampleLogLikelihood s L n ω p≤_ at H
    simpa only [sampleLogLikelihood,he] using H
  · intro v hv
    let p := physical (m.estimate n ω)
    have hp := physical_mem hf.1
    have hlim : Tendsto (fun u ↦ sampleLogLikelihood s PGW.closedLog n ω
        (PGWGompertzFaceConfine.liftH p u)) (𝓝[>] (0:ℝ)) (𝓝 (sampleLogLikelihood s PGW.closedLog n ω p)) := by
      unfold sampleLogLikelihood
      exact tendsto_finsetSum _ fun i _ ↦ PGWGompertzFaceConfine.closedLog_lift_limit hp _
    have he : sampleLogLikelihood s L n ω (m.estimate n ω)=sampleLogLikelihood s PGW.closedLog n ω p := by
      unfold sampleLogLikelihood
      simp_rw [closed_eq hf.1]
      rfl
    rw [he]
    apply le_of_tendsto hlim
    filter_upwards [self_mem_nhdsWithin] with u (hu : 0<u)
    let q := PGWGompertzFaceConfine.liftH p u
    have hq := PGWGompertzFaceConfine.liftH_mem hp hu
    have hh : 0<q.2.2 := add_pos_of_nonneg_of_pos hp.2.2 hu
    have H := hv ⟨PGW.closedBack q,PGW.closedBack_mem hq hh,rfl⟩
    change sampleLogLikelihood s PGW.logChartDensity n ω (PGW.closedBack q)≤v at H
    change sampleLogLikelihood s PGW.closedLog n ω q≤v
    unfold sampleLogLikelihood at H ⊢
    have hs : (∑ i∈Finset.range n,PGW.closedLog (s.obs i ω) q)=
      ∑ i∈Finset.range n,PGW.logChartDensity (s.obs i ω) (PGW.closedBack q) :=
      Finset.sum_congr rfl fun i _ ↦ PGW.closedLog_back hq hh _
    exact hs.trans_le H

theorem closed_fit_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0))) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s L domain m ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω,ω∈G n →
        IsLUB ((sampleLogLikelihood s PGW.logChartDensity n ω) '' WeibullClan.chartDomain)
          (sampleLogLikelihood s L n ω (m.estimate n ω))) ∧
      (let I := matrixInformation information_posDef
       let a := argmax (C:=tangent domain truth) isClosed_closure (zero_mem_tangent domain truth truth_mem) I
       TendstoInDistribution (rootNError (fun n w ↦ normalize b r (m.estimate n w)) truth) atTop
          (a ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) information : V→V))
          (fun _ ↦ P) (multivariateGaussian 0 information⁻¹)) := by
  obtain ⟨m,hm⟩ := exists_normalized_fit hb hr s
  exact ⟨m,hm,global_supremum hb hr s m hm,normalized_cone_limit hb hr s m hm⟩

#print axioms closed_fit_limit
#print axioms global_supremum
#print axioms exists_closed_fit
#print axioms exists_normalized_fit
end Asymptotics.LeftPGWSelect
