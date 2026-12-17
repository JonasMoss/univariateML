module

public import Asymptotics.Basic.Limit
import Mathlib.MeasureTheory.Integral.Indicator

set_option linter.style.header false

/-! # From pathwise subsequences to a weak limit

The comparison variable need only converge in distribution. On each
good path test every subsequence on which its values happen to converge.
A compact truncation then gives the required approximation in probability.

## Deviations

The comparison space has compact closed balls. Both sequences live on
the same probability space. No almost sure convergence of the comparison
sequence is assumed.
-/

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics

variable {Ω Ω' E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]
  [NormedAddCommGroup F] [MeasurableSpace F] [BorelSpace F] [SecondCountableTopology F]

theorem limit_of_pathwise_subsequences {X : ℕ → Ω → E} {Z : Ω' → E} {Y : ℕ → Ω → F}
    {g : E → F} (hg : Continuous g)
    (hx : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (hm : ∀ n, Measurable (X n)) (hy : ∀ n, Measurable (Y n))
    (hp : ∀ᵐ ω ∂P, ∀ u : ℕ → ℕ, StrictMono u → ∀ z,
      Tendsto (fun j ↦ X (u j) ω) atTop (𝓝 z) →
      Tendsto (fun j ↦ Y (u j) ω) atTop (𝓝 (g z))) :
    TendstoInDistribution Y atTop (g ∘ Z) (fun _ ↦ P) Q := by
  refine limit_of_sub_tendstoInMeasure (hx.continuous_comp hg)
    (fun n ↦ (hy n).aemeasurable) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero, Function.comp_apply]
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  obtain ⟨R, _, hr⟩ := boundedInProbability_of_limit hx _ hd
  let B (n : ℕ) := {ω | ‖X n ω‖ ≤ R ∧ ε ≤ ‖Y n ω - g (X n ω)‖}
  have hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) := by
    rw [← measure_empty (μ := P)]
    apply tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop MeasurableSet.empty
    · intro n
      exact (measurableSet_le (hm n).norm measurable_const).inter
        (measurableSet_le measurable_const ((hy n).sub (hg.measurable.comp (hm n))).norm)
    filter_upwards [hp] with ω hω
    suffices hh : ∀ᶠ n in atTop, ω ∉ B n from
      hh.mono fun _ hn ↦ iff_of_false hn (notMem_empty _)
    by_contra h
    obtain ⟨u, hu, hbad⟩ := extraction_of_frequently_atTop
      (show ∃ᶠ n in atTop, ω ∈ B n by simpa using not_eventually.mp h)
    obtain ⟨z, _, v, hv, ht⟩ := (isCompact_closedBall (0 : E) R).tendsto_subseq
      (x := fun j ↦ X (u j) ω) (fun j ↦ by
        rw [Metric.mem_closedBall, dist_zero_right]
        exact (hbad j).1)
    have he := ((hω _ (hu.comp hv) _ ht).sub ((hg.tendsto z).comp ht)).norm
    rw [sub_self, norm_zero] at he
    obtain ⟨j, hj⟩ := (he.eventually (gt_mem_nhds hε)).exists
    exact (hbad (v j)).2.not_gt hj
  filter_upwards [hr, hb.eventually (gt_mem_nhds hd)] with n hn hbn
  have hle := ENNReal.add_lt_add hn hbn
  rw [ENNReal.add_halves] at hle
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ (B n))) hle
  intro ω hw
  exact (lt_or_ge R ‖X n ω‖).imp_right fun h ↦ ⟨h, hw⟩

end Asymptotics
