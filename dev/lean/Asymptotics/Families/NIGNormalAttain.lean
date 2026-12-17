module

public import Asymptotics.Families.NIGNormalDominate
public import Asymptotics.Families.NIGIGApproxExist
import Mathlib.Tactic

set_option linter.style.header false

/-! # Attainment at the Gaussian corner

Compact maximization in a scaled moment chart produces either an
ordinary maximizer or an approachable and supported boundary maximizer.
The chart size may depend on the mask and the given localization radius.

## Deviations

The conclusion is conditional on the scaled coordinates of all
near maximizers lying in the stated ball. Ties are allowed.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem attain (m : Mask) (s : IIDSample P (gaussianReal 0 1)) {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ p, Close m s n ω p → ‖√(n : ℝ) • coords p‖ ≤ R) →
      ∃ u, Win m (data s n ω) u := by
  let _ : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  obtain ⟨B,hB,hr⟩ := rescale_trials m hR
  filter_upwards [window m s hB, Threshold.ae_injective_obs s] with ω hw hi
  filter_upwards [hw,hr,eventually_ge_atTop 4] with n hw hr hn hc
  obtain ⟨v,hv,hv3,hmax⟩ := compact_max m s hn
    (fun _ _ he ↦ Fin.ext (hi he)) hB hw.1 (by
      intro p hp
      obtain ⟨w,hw,hm,he⟩ := hr p hp.1 (hc p hp)
      exact ⟨w,hw,hm.2,he⟩)
  obtain ⟨hu,hu1,hs,ha⟩ := hw.2 v hv hv3
  refine ⟨chart m ((√(n:ℝ))⁻¹ • v), ?_⟩
  rcases hv3.eq_or_lt with he | he
  · have hz : chart m ((√(n:ℝ))⁻¹ • v) 3 = 0 := by
      rw [chart_shape]
      exact (show (√(n:ℝ))⁻¹ * v 3 = 0 by rw [← he,mul_zero])
    right
    refine ⟨hu,hz,hu1,fun i ↦ hs i i.isLt,?_⟩
    simpa only [closedLog,ite_eq_left hz] using hmax
  · obtain ⟨p,hp,hp'⟩ := ha he
    left
    refine ⟨p,hp,hp',?_⟩
    rw [← hp'] at hmax
    simpa only [closedLog_coords hp.1, finLogLikelihood] using hmax

end Asymptotics.NIGNormalFit
