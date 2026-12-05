module

public import Asymptotics.Families.NIGRegular
public import Asymptotics.Families.NearLocalAnyDim
public import Asymptotics.Families.C1Held
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.NIGDistinctEscape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem near_consistent {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes sample logDensity regularDomain m) :
    Consistent P m.estimate p := by
  apply Held.near_consistent_of_excludes (f:=id) (L:=logDensity) (domain:=regularDomain)
    sample isometry_id hp ?_ m (by simpa [NearLocal.NearMaximizes,FiniteNear.NearMaximizes] using hm)
  intro ε he
  obtain ⟨δ,hδ,hE⟩ := excludes_away hp sample ε he
  exact ⟨δ,hδ,hE.mono (fun q hq ↦ ⟨hq.1,le_of_not_gt fun h ↦ hq.2 (Metric.mem_ball.mpr h)⟩) le_rfl⟩

/-- A total log-likelihood loss o_P(1) is enough; exact attainment is not
required for the same all-free NIG conclusion. -/
theorem near_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := near_consistent hp sample m hm
  have hs := scoreMoments hp
  exact ⟨hc,(NearLocal.efficient_near (localLikelihood hp) m hs.posDef
    (mean_hessian hp) hs.measurable_score hs.square_integrable hs.centered hs.variance hc hm).2⟩

/-- Near-global maximizers over any held-coordinate slice obey the
corresponding free-coordinate limit. -/
theorem held_near_mle_limit {k : ℕ} {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : NearLocal.NearMaximizes sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have ha := Held.includeCoordinates_isometry e
  have hf := Held.chart_isometry A ha p t
  have ht : f t=p := by simp [f,Held.chart]
  have hc := Held.near_consistent_of_excludes (f:=f) (L:=logDensity) sample hf
    (by rw [ht]; exact hp) (by
      rw [ht]
      intro ε he
      obtain ⟨δ,hδ,hE⟩ := excludes_away hp sample ε he
      exact ⟨δ,hδ,hE.mono (fun q hq ↦ ⟨hq.1,le_of_not_gt fun h ↦ hq.2 (Metric.mem_ball.mpr h)⟩) le_rfl⟩)
    m (by simpa [NearLocal.NearMaximizes,FiniteNear.NearMaximizes,Held.point,LocalDensity.interior,f,A,t] using hm)
  have h := localLikelihood hp
  let h' := Held.local_restrict h A ha t
  have hs := Held.scoreMoments_restrict (scoreMoments hp) A ha.injective
  have he := NearLocal.efficient_near h' m hs.posDef
    (by simpa [Held.point,Held.chart,LocalDensity.interior] using Held.mean_hessian_restrict h A (mean_hessian hp))
    (by simpa [Held.point,Held.chart,LocalDensity.interior] using hs.measurable_score)
    (by simpa [Held.point,Held.chart,LocalDensity.interior] using hs.square_integrable)
    (by simpa [Held.point,Held.chart,LocalDensity.interior] using hs.centered)
    (by simpa [Held.point,Held.chart,LocalDensity.interior] using hs.variance)
    hc hm
  have hh := he.2
  rw [Held.includeCoordinates_information e (information p)] at hh
  exact ⟨hc,hh⟩

theorem beta_mu_held_near_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : NearLocal.NearMaximizes sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaDelta) p
        (Held.freeTruth alphaDelta p) z))
      (Held.point (Held.includeCoordinates alphaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaDelta p)
        ((information p).submatrix alphaDelta alphaDelta) :=
  held_near_mle_limit hp sample alphaDelta m hm

theorem mu_held_near_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hm : NearLocal.NearMaximizes sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaBetaDelta) p
        (Held.freeTruth alphaBetaDelta p) z))
      (Held.point (Held.includeCoordinates alphaBetaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaBetaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaBetaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaBetaDelta p)
        ((information p).submatrix alphaBetaDelta alphaBetaDelta) :=
  held_near_mle_limit hp sample alphaBetaDelta m hm

end Asymptotics.NIGDistinctEscape
