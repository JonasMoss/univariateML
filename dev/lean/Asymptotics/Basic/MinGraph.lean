module

public import Asymptotics.Basic.Model
public import Mathlib.Topology.Semicontinuity.Basic

set_option linter.style.header false

/-!
# Measurable minimum comparisons on compact sets

A rational level separates any strict improvement from the current value.
Compactness and lower semicontinuity make the condition that every trial
lies above a fixed level open in the data.

## Deviations

The comparison point need not belong to the trial set. The result asserts
measurability of the comparison, without choosing a minimizer.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Envelope

theorem measurable_min_graph_of_compact {X Y : Type*} [TopologicalSpace X] [TopologicalSpace Y]
    [MeasurableSpace X] [MeasurableSpace Y] [OpensMeasurableSpace (X × Y)]
    {f : X × Y → ℝ} (hf : LowerSemicontinuous f) {K : Set Y} (hK : IsCompact K) :
    MeasurableSet {z : X × Y | IsMinOn (fun y ↦ f (z.1, y)) K z.2} := by
  let A (q : ℚ) := {x : X | ∀ y ∈ K, (q : ℝ) < f (x, y)}
  have hA (q : ℚ) : IsOpen (A q) := by
    refine isOpen_iff_mem_nhds.mpr fun x hx ↦ ?_
    exact hK.eventually_forall_of_forall_eventually
      (P := fun x y ↦ (q : ℝ) < f (x, y)) (fun y hy ↦ hf (x, y) q (hx y hy))
  have he : {z : X × Y | IsMinOn (fun y ↦ f (z.1, y)) K z.2} =
      ⋂ q : ℚ, (f ⁻¹' Iic (q : ℝ)) ∪ (Prod.fst ⁻¹' A q) := by
    ext z
    simp only [mem_ofPred_eq, isMinOn_iff, mem_iInter, mem_union, mem_preimage, mem_Iic, A]
    constructor
    · intro h q
      exact or_iff_not_imp_left.mpr fun hq y hy ↦ (lt_of_not_ge hq).trans_le (h y hy)
    · intro h y hy
      by_contra! hlt
      obtain ⟨q, hyq, hqz⟩ := exists_rat_btwn hlt
      exact hyq.not_ge ((h q).resolve_left hqz.not_ge y hy).le
  rw [he]
  exact MeasurableSet.iInter fun q ↦ (hf.isClosed_preimage q).measurableSet.union
    ((hA q).preimage continuous_fst).measurableSet

theorem measurable_min_graph {X : Type*} [TopologicalSpace X] [MeasurableSpace X]
    [BorelSpace X] [SecondCountableTopology X] {f : X × ℝ → ℝ}
    (hf : LowerSemicontinuous f) (a b r : ℝ) :
    MeasurableSet {z : X × ℝ | IsMinOn (fun y ↦ f (z.1, y) - r * y) (Icc a b) z.2} := by
  have hg : LowerSemicontinuous (fun z : X × ℝ ↦ f z - r * z.2) := by
    simp only [sub_eq_add_neg]
    exact hf.add (continuous_const.mul continuous_snd).neg.lowerSemicontinuous
  exact measurable_min_graph_of_compact hg isCompact_Icc

end Asymptotics.Envelope
end
