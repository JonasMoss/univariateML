module

public import Asymptotics.Families.SlashMoments
public import Asymptotics.Local.Near
import all Asymptotics.Local.Near
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

/-! # Slash all-free and held regular likelihood limits -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SlashRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_near {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := domain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩
    · simp
    · simp
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

theorem near_mle_consistent {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p :=
  consistent_near hp sample m NearLocal.inv_natCast_slack
    (hfit.meanGap_le_inv hp subset_rfl)

/-- Full all-free regular slash limit in ordinary location and scale.
The near-maximizer loss is o_P(1) in the total log likelihood. -/
theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_mle_consistent hp sample m hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact ⟨hcons,(NearLocal.efficient_near hl m (information_posDef hp)
    (mean_hessian hp) (gradient_measurable p) (score_projection_memLp hp)
    (score_projection_mean hp) (score_variance hp) hcons hfit).2⟩

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  near_mle_limit hp sample m hfit.near

noncomputable def slice {k : ℕ} (e : Fin k ↪ Fin 2) (p : V) :
    EuclideanSpace ℝ (Fin k) → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem held_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨hl⟩ := localLikelihood hp
  apply Held.coordinate_mle_limit_confined hl (mean_hessian hp) (scoreMoments hp)
    (K := domain) _ _ e m hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩
    · simp
    · simp [parameter]
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

def oneFree (i : Fin 2) : Fin 1 ↪ Fin 2 := ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

/-- Hold the location, estimate ordinary scale. -/
theorem hold_mu {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((information p).submatrix (oneFree 1) (oneFree 1)) :=
  held_mle_limit hp sample (oneFree 1) m hfit

/-- Hold the scale, estimate location. -/
theorem hold_sigma {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((information p).submatrix (oneFree 0) (oneFree 0)) :=
  held_mle_limit hp sample (oneFree 0) m hfit

end Asymptotics.SlashRegular
