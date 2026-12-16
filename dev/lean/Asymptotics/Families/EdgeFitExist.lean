module

public import Asymptotics.Families.EdgeFitAttain

set_option linter.style.header false

/-! # A measurable global held-shape fit

Joint upper semicontinuity gives a data-only rule selecting a global
maximizer whenever the extended criterion attains its supremum. With
probability tending to one, physical consistency guarantees attainment
and the selected triple is a feasible global likelihood maximizer.

## Deviations

No uniqueness is needed. The rule remains defined when the sample has
no maximizer, with no optimality assertion on such samples.
-/

public section

open Set MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

theorem Family.fit_rule (h : Family L c v) (hφ : Continuous φ) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → ℝ × ℝ × ℝ, Measurable f ∧ ∀ x,
      (∃ z, IsMaxOn (exactGain (L v) φ c x) univ z) →
      Exact (L v) φ c x (f x).1 (f x).2.1 (f x).2.2 := by
  obtain ⟨f, hf, hsel⟩ := exists_measurable_argmax_when_attained
    (F := exactGain (L v) φ c (n := n)) isSigmaCompact_univ univ_nonempty
    (fun K _ _ _ ↦ (h.exactGain_usc hφ n).upperSemicontinuousOn (univ ×ˢ K))
  refine ⟨f, hf, ?_⟩
  rintro x ⟨z, hz⟩
  exact exact_of_max ((hsel x).2 ⟨z, mem_univ _, hz⟩)

theorem Family.fit_exists {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (s : IIDSample P (halfLaw (L v) c)) :
    ∃ D A r, HeldFit s (L v) φ c D A r := by
  choose f hm hsel using h.fit_rule hd.cont
  let z := fun n ω ↦ f n (fun i : Fin n ↦ s.obs i ω)
  refine ⟨fun n ω ↦ (z n ω).1, fun n ω ↦ (z n ω).2.1, fun n ω ↦ (z n ω).2.2, ?_, ?_⟩
  · intro n
    exact (hm n).comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (h.exactGain_attain hd s) (fun _ ↦ bot_le)
    (fun n ↦ measure_mono fun ω hw hex ↦ hw (hsel n _ hex))

end Asymptotics.ThinEdge
