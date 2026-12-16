module

public import Asymptotics.Families.TukeyWindowFits

set_option linter.style.header false

/-! # Ambient and reported Tukey maximizers

A maximizer in free coordinates gives an ambient maximizer on the
corresponding slice, using the same extended likelihood at support contacts.

## Deviations

Maximization may fail on events of vanishing probability.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V} {k : ℕ}

theorem slice_maximizes (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    (a : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (ha : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) a) :
    Tendsto (fun n ↦ P {ω | ¬ Maximizer (trialDomain e ∩ range (slice e p))
      (fun i : Fin n ↦ s.obs i ω) (slice e p (a.estimate n ω))}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ha
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards with n
  apply measure_mono
  rintro ω h ⟨hm,hmax⟩
  apply h
  refine ⟨⟨hm,mem_range_self _⟩,?_⟩
  intro q hq
  obtain ⟨hd,y,rfl⟩ := hq
  change (∑ i : Fin n, logE (s.obs i ω) (slice e p y)) ≤
    (∑ i : Fin n, logE (s.obs i ω) (slice e p (a.estimate n ω)))
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i ω) (slice e p y)),
    Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i ω) (slice e p (a.estimate n ω)))]
  exact hmax (show y ∈ slice e p ⁻¹' trialDomain e from hd)

end Asymptotics.TukeyLambdaRegular.Seam
