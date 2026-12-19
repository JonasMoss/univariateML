module

public import Asymptotics.Face.BoundProbability
public import Asymptotics.Basic.Limit
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Adjoining an exact decision to a joint limit

A score sign that recovers the decision with high probability gives
the joint law of the decision and all reported statistics.

## Deviations

The limiting score must avoid zero. The fitted parameter itself can
have an atom on the boundary.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.Face

variable {Ω Ξ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ξ} [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]

theorem joint_of_sign {Y : ℕ → Ω → E} {Z : Ξ → E}
    (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) Q)
    {f : E → ℝ} (hf : Continuous f) (hz : ∀ᵐ z ∂Q, f (Z z) ≠ 0)
    {A : ℕ → Ω → Prop} [∀ n, DecidablePred (A n)] (ha : ∀ n, MeasurableSet {ω | A n ω})
    (he : ∀ᶠ i in highProbability P, A i.1 i.2 ↔ f (Y i.1 i.2) ≤ 0) :
    TendstoInDistribution (fun n ω ↦ (Y n ω, if A n ω then (1 : ℝ) else 0)) atTop
      (fun z ↦ (Z z, if f (Z z) ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P) Q := by
  let g (x : E) := (x, if f x ≤ 0 then (1 : ℝ) else 0)
  have hg : Measurable g := measurable_id.prodMk (Measurable.ite
    (measurableSet_le hf.measurable measurable_const) measurable_const measurable_const)
  have hc : ∀ᵐ z ∂Q, ContinuousAt g (Z z) := by
    filter_upwards [hz] with z hne
    apply (continuous_id.prodMk
      (continuous_const (y := if f (Z z) ≤ 0 then (1 : ℝ) else 0))).continuousAt.congr
    rcases lt_or_gt_of_ne hne with hneg | hpos
    · filter_upwards [hf.continuousAt.eventually (gt_mem_nhds hneg)] with y hy
      simp [g, hneg.le, show f y ≤ 0 from le_of_lt hy]
    filter_upwards [hf.continuousAt.eventually (lt_mem_nhds hpos)] with y hy
    simp [g, not_le.mpr hpos, not_le.mpr (show 0 < f y from hy)]
  refine limit_of_sub_tendstoInMeasure (h.comp_of_ae_continuousAt_eval hg hc) ?_ ?_
  · exact fun n ↦ (h.forall_aemeasurable n).prodMk
      (Measurable.ite (ha n) measurable_const measurable_const).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (highProbability_iff.mp he)
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hw
  have heq : (Y n ω, if A n ω then (1 : ℝ) else 0) = g (Y n ω) :=
    Prod.ext rfl (if_congr hw rfl rfl)
  change ε ≤ ‖(Y n ω, if A n ω then (1 : ℝ) else 0) - g (Y n ω) - 0‖ at hω
  simp only [heq, sub_self, norm_zero, not_le.mpr hε] at hω

end Asymptotics.Face
end
