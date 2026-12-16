module

public import Asymptotics.Families.TukeyStrongFits
public import Asymptotics.Families.TukeyWindowRate

set_option linter.style.header false

/-! # Unique global maximum and root sample size rate for regular Tukey fits

The event of a unique global maximizer has probability tending to one.
The scaled deviations of all maximizers are bounded in probability, with
the same bound for any choice in case of a tie.

## Deviations

The results are pointwise at a compatible truth with shape below one half.
They concern exact maximizers. The rate does not specify their limit law.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {D : Set V} {k : ℕ}

structure UniqueRate (s : IIDSample P (law p)) (D : Set V) : Prop where
  unique : Tendsto (fun n ↦ P {ω | ¬ ∃! q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q})
    atTop (𝓝 0)
  rate : ∀ η : ℝ≥0∞, 0 < η → ∃ R : ℝ, 0 ≤ R ∧ ∀ᶠ n in atTop,
    P {ω | ∃ q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q ∧
      R < Real.sqrt (n : ℝ) * ‖q - p‖} < η

private theorem unique_rate (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    (hp : p ∈ D) (hc : Convex ℝ D) {K c : ℝ} (hc' : 0 < c)
    (hw : Tendsto (fun n ↦ P {ω | ¬ (StrongWindow p D (K * logWindow n) c
      (fun i : Fin n ↦ s.obs i ω) ∧ ∃! q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q)})
      atTop (𝓝 0)) : UniqueRate s D := by
  constructor
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hw
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    exact Eventually.of_forall fun _ ↦ measure_mono fun _ h he ↦ h he.2
  · apply strong_window_rate hs hl s hp hc (K := K) hc'
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hw
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    exact Eventually.of_forall fun _ ↦ measure_mono fun _ h he ↦ h he.1

theorem full_unique_rate (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    UniqueRate s fitDomain := by
  obtain ⟨_,_,_,hc,hw⟩ := full_strong_fits hp hl s
  exact unique_rate hp.1 hl s hp fitDomain_convex hc hw

theorem slice_unique_rate (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    UniqueRate s (trialDomain e ∩ range (slice e p)) := by
  obtain ⟨_,_,_,hc,hw⟩ := slice_strong_fits e hp hl s
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp,Held.freeTruth e p,by simp [slice,Held.chart]⟩
  exact unique_rate (trialDomain_wide e hp).1 hl s hp' (trialSlice_convex e p) hc hw

end Asymptotics.TukeyLambdaRegular.Seam
