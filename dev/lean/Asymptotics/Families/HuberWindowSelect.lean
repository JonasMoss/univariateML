module

public import Asymptotics.Families.HuberWindowBarrier
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Measurable selection on the closed Huber window

For a continuous criterion choose a maximizing cutoff index and nuisance
pair jointly. The data selector is measurable and remains a maximizer
for every sample outcome after composition with the observations.

## Deviations

The search is restricted to the fixed rectangle and the closed cutoff
window. The sample selector is a.e. measurable because the observations
need only be a.e. measurable. The maximizing point may be nonunique.
-/

public section
open Set MeasureTheory
namespace Asymptotics.HuberWindow
open GB2Cubic (Window)

theorem select (L : (ℕ → ℝ) → Window → ℝ × ℝ → ℝ)
    (hc : Continuous (fun z : (ℕ → ℝ) × Window × fixed.region ↦ L z.1 z.2.1 z.2.2)) :
    ∃ a : (ℕ → ℝ) → Window × (ℝ × ℝ), Measurable a ∧
      ∀ x, (a x).2 ∈ fixed.region ∧
        ∀ t, ∀ p ∈ fixed.region, L x t p ≤ L x (a x).1 (a x).2 := by
  obtain ⟨a,ha,hm⟩ := exists_measurable_extended_argmax
    (F := fun x (q : Window × fixed.region) ↦ (L x q.1 q.2 : EReal))
    isCompact_univ univ_nonempty
    ((continuous_coe_real_ereal.comp hc).upperSemicontinuous.upperSemicontinuousOn _)
  refine ⟨fun x ↦ ((a x).1,(a x).2.val),
    ha.fst.prodMk (measurable_subtype_coe.comp ha.snd),fun x ↦ ⟨(a x).2.prop,?_⟩⟩
  intro t p hp
  exact EReal.coe_le_coe_iff.mp ((hm x).2 (mem_univ ((t,⟨p,hp⟩) : Window × fixed.region)))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

theorem select_sample (s : IIDSample P ν) (L : ℕ → (ℕ → ℝ) → Window → ℝ × ℝ → ℝ)
    (hc : ∀ n, Continuous (fun z : (ℕ → ℝ) × Window × fixed.region ↦ L n z.1 z.2.1 z.2.2)) :
    ∃ a : ℕ → Ω → Window × (ℝ × ℝ), (∀ n, AEMeasurable (a n) P) ∧
      ∀ n ω, (a n ω).2 ∈ fixed.region ∧
        ∀ t, ∀ p ∈ fixed.region, L n (fun i ↦ s.obs i ω) t p ≤
          L n (fun i ↦ s.obs i ω) (a n ω).1 (a n ω).2 := by
  choose a ha hm using fun n ↦ select (L n) (hc n)
  exact ⟨fun n ω ↦ a n (fun i ↦ s.obs i ω),
    fun n ↦ (ha n).comp_aemeasurable (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable),
    fun n ω ↦ hm n (fun i ↦ s.obs i ω)⟩

end Asymptotics.HuberWindow
end
