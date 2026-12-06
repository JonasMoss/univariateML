module

public import Asymptotics.Families.ExpWeibullRegularDensity
public import Asymptotics.Families.WeibullClanLogTransfer
public import Asymptotics.Families.WeibullClanHeldNear

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ExpWeibull
open Asymptotics.Held
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

@[expose] noncomputable def logParam (p : Param) : Param := (p.1,log p.2.1,p.2.2)
theorem law_pos_ae (p : Param) : ∀ᵐ x ∂law p,0<x := by
  apply (withDensity_absolutelyContinuous (volume.restrict (Ioi (0:ℝ))) _).ae_le
  exact ae_restrict_mem measurableSet_Ioi
theorem logChartDensity_log {p : Param} (hp : p∈domain) {x : ℝ} (hx : 0<x) :
    logChartDensity (log x) (logParam p)=logDensity x p+log x := by
  have H := logChartDensity_physical hp (log x)
  rwa [exp_log hx] at H
@[expose] noncomputable def reportV (q : Param) : V := !₂[q.1,exp q.2.1,q.2.2]

theorem reportV_continuous : Continuous reportV := by unfold reportV; fun_prop

theorem reportV_back {p : V} (hp : p∈vectorDomain) : reportV (logParam (physicalV p))=p := by
  ext i
  fin_cases i <;> simp [reportV,logParam,physicalV,exp_log hp.2.1]

theorem vector_full_domain_excludes {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (LocalDensity.law L p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s L p) (vectorDomain∩{q | ε≤dist q p}) δ := by
  let t := logParam (physicalV p)
  let s' : IIDSample P (logChartLaw t) := s
  obtain ⟨r,hr,H⟩ := Metric.continuousAt_iff.mp (reportV_continuous.continuousAt (x:=t)) ε hε
  obtain ⟨δ,hδ,G,hG,hE⟩ := full_domain_excludes (p:=t) (show t∈WeibullClan.chartDomain from ⟨hp.1,hp.2.2⟩) s' hr
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  have hdist : r≤dist (logParam (physicalV q)) t := by
    by_contra! h
    have h' := H h
    rw [reportV_back hq.1,show reportV t=p from reportV_back hp] at h'
    exact (not_lt_of_ge hq.2) h'
  exact hE n w hw (logParam (physicalV q)) ⟨⟨hq.1.1,hq.1.2.2⟩,hdist⟩

/-- All coordinate slices in the physical reported coefficients, on log
data. The local information is formed in the physical coordinates. -/
theorem held_mle_limit_near_logData {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (LocalDensity.law L p)) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hm : NearLocal.NearMaximizes s
      (fun y q ↦ L y (chart (includeCoordinates e) p (freeTruth e p) q))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧ Efficient P m.estimate (freeTruth e p)
      ((information p).submatrix e e) :=
  WeibullClan.regular_held_near regularDensity hp s (fun ε hε ↦ vector_full_domain_excludes hp s hε) e m hm

@[expose] noncomputable def physicalLog (x : ℝ) (p : V) := logDensity x (physicalV p)

/-- Full physical-domain near-maximizers on every held slice, including
all free as the identity embedding. Data-only logarithmic Jacobian terms
cancel in the total likelihood comparison. -/
theorem held_mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hm : NearLocal.NearMaximizes s
      (fun x q ↦ physicalLog x (chart (includeCoordinates e) p (freeTruth e p) q))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧ Efficient P m.estimate (freeTruth e p)
      ((information p).submatrix e e) := by
  let s₀ := s.mapObservations measurable_log
  have hν : (law (physicalV p)).map log=LocalDensity.law L p :=
    log_law_map (show physicalV p∈domain from hp)
  let s' : IIDSample P (LocalDensity.law L p) :=
    ⟨s₀.obs,s₀.independent,fun i ↦ by rw [← hν]; exact s₀.law i⟩
  let T : Set Ω := {w | ∀ i : ℕ,0<s.obs i w}
  have hT : P Tᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have H := law_pos_ae (physicalV p)
    rw [← (s.law i).map_eq] at H
    exact ae_of_ae_map (s.law i).aemeasurable H
  let f := chart (includeCoordinates e) p (freeTruth e p)
  have hfit : NearLocal.NearMaximizes s' (fun y q ↦ L y (f q)) (f ⁻¹' vectorDomain) m := by
    intro ε hε
    have h := hm ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ (measure_mono (t:={
      w | ¬(m.estimate n w∈f ⁻¹' vectorDomain ∧ ∀ q∈f ⁻¹' vectorDomain,
        sampleLogLikelihood s (fun x q ↦ physicalLog x (f q)) n w q≤
          sampleLogLikelihood s (fun x q ↦ physicalLog x (f q)) n w (m.estimate n w)+ε)}∪Tᶜ) ?_).trans ?_
    · intro w hw
      by_contra hbad
      apply hw
      have hT' : w∈T := by
        by_contra! hh
        exact hbad (Or.inr hh)
      have hgood : m.estimate n w∈f ⁻¹' vectorDomain ∧ ∀ q∈f ⁻¹' vectorDomain,
          sampleLogLikelihood s (fun x q ↦ physicalLog x (f q)) n w q≤
          sampleLogLikelihood s (fun x q ↦ physicalLog x (f q)) n w (m.estimate n w)+ε :=
        not_not.mp (fun h ↦ hbad (Or.inl h))
      refine ⟨hgood.1,?_⟩
      intro q hq
      have H := hgood.2 q hq
      have he (z : F) (hz : z∈f ⁻¹' vectorDomain) :
          sampleLogLikelihood s' (fun y z ↦ L y (f z)) n w z =
          sampleLogLikelihood s (fun x z ↦ physicalLog x (f z)) n w z+
            ∑ i∈Finset.range n,log (s.obs i w) := by
        unfold sampleLogLikelihood
        rw [← Finset.sum_add_distrib]
        apply Finset.sum_congr rfl
        intro i _
        exact logChartDensity_log (show physicalV (f z)∈domain from hz) (hT' i)
      rw [he q hq,he _ hgood.1]
      linarith
    · exact (measure_union_le _ _).trans_eq (by rw [hT,add_zero])
  exact held_mle_limit_near_logData hp s' e m hfit

theorem mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes s physicalLog vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : freeTruth e p=p := rfl
  have hc : chart (includeCoordinates e) p (freeTruth e p)=id := by
    funext q
    ext i
    exact chart_free e p q i
  have H := held_mle_limit_near hp s e m (by simpa only [hc,id_eq,preimage_id] using hm)
  simpa only [ht,show (information p).submatrix e e=information p from rfl] using H

end Asymptotics.ExpWeibull
end
