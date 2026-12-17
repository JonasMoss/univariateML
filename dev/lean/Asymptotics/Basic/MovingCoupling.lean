module

public import Mathlib.MeasureTheory.Function.ConvergenceInMeasure

set_option linter.style.header false

/-! # Moving trials on a coupling

When the nuisance variable converges in measure and the required trial
conditions hold with probability tending to one, every subsequence has
a further subsequence on which both conditions hold pathwise. A
deterministic stability result along such paths therefore gives
convergence of the reports in measure.

## Deviations

The report must be almost everywhere strongly measurable at each sample
size. No measurability is assumed for the trial conditions, whose failure
probabilities are interpreted as outer measures.
-/

public section

open MeasureTheory Filter Topology

namespace Asymptotics.MovingCoupling

variable {Ω V E : Type*} [MeasurableSpace Ω] [PseudoEMetricSpace V] [PseudoEMetricSpace E]
    {P : Measure Ω} {D : ℕ → Ω → Prop}

/-- Extract eventual validity along a deterministic subsequence. -/
theorem eventual_subsequence (hD : Tendsto (fun n ↦ P {ω | ¬ D n ω}) atTop (𝓝 0)) :
    ∃ N : ℕ → ℕ, StrictMono N ∧ ∀ᵐ ω ∂P, ∀ᶠ j in atTop, D (N j) ω := by
  classical
  let bad (n : ℕ) (ω : Ω) : ℝ := if D n ω then 0 else 1
  have hbad : TendstoInMeasure P bad atTop (fun _ ↦ 0) := by
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hD
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω hω hd
    exact hε.not_ge (by simpa only [Set.mem_ofPred_eq, bad, ite_eq_left hd, edist_self] using hω)
  obtain ⟨N, hN, hn⟩ := hbad.exists_seq_tendsto_ae
  refine ⟨N, hN, hn.mono ?_⟩
  intro ω hw
  filter_upwards [hw.eventually (gt_mem_nhds zero_lt_one)] with j hj
  by_contra h
  exact lt_irrefl (1 : ℝ) (by simpa only [bad, ite_eq_right h] using hj)

/-- Apply a pathwise stability theorem to a nuisance variable converging in measure. -/
theorem in_measure [IsFiniteMeasure P] {W : ℕ → Ω → V} {θ : V}
    {Y : ℕ → Ω → E} {Z : Ω → E}
    (hW : TendstoInMeasure P W atTop (fun _ ↦ θ))
    (hD : Tendsto (fun n ↦ P {ω | ¬ D n ω}) atTop (𝓝 0))
    (hY : ∀ n, AEStronglyMeasurable (Y n) P)
    (hp : ∀ᵐ ω ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      Tendsto (fun j ↦ W (N j) ω) atTop (𝓝 θ) → (∀ᶠ j in atTop, D (N j) ω) →
      Tendsto (fun j ↦ Y (N j) ω) atTop (𝓝 (Z ω))) :
    TendstoInMeasure P Y atTop Z := by
  apply (exists_seq_tendstoInMeasure_atTop_iff hY).mpr
  intro N hN
  obtain ⟨M, hM, hm⟩ := (hW.comp hN.tendsto_atTop).exists_seq_tendsto_ae
  obtain ⟨L, hL, hl⟩ := eventual_subsequence (P := P) (D := fun j ↦ D (N (M j)))
    (hD.comp (hN.comp hM).tendsto_atTop)
  refine ⟨M ∘ L, hM.comp hL, ?_⟩
  filter_upwards [hp, hm, hl] with ω hw hw' hd
  exact hw (N ∘ M ∘ L) (hN.comp (hM.comp hL)).tendsto_atTop (hw'.comp hL.tendsto_atTop) hd

end Asymptotics.MovingCoupling
