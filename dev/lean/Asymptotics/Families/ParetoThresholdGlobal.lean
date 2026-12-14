module

public import Asymptotics.Families.ParetoThresholdExterior
public import Asymptotics.Families.ParetoThresholdCompact

set_option linter.style.header false

/-!
# Global consistency of the free Pareto threshold

The exterior comparison restricts the likelihood to a deterministic
compact interval. Compact identification works all the way down to
lower exponent strictly above one, even at infinite information.

## Deviations

Only the threshold is free. The observation criterion uses the physical
density and value minus infinity at and below the candidate threshold.
The slack for a near fit is total log likelihood loss tending to zero
in probability. The distributional results treat the three rates separately.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- One-observation physical log likelihood for a trial lower endpoint. -/
@[expose] noncomputable def criterion (p : GB2.Parameter) (x u : ℝ) : EReal :=
  LocalRootExtended.densityLog (D x (u, p))

theorem restrict_global (hp : p ∈ GB2.domain) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω ℝ)
    (slack : ℕ → Ω → ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) univ m slack) :
    ∃ R : ℝ, 0 < R ∧ NearMaximum P (extendedTotal s (criterion p))
      (Icc (t - R) (t + R)) m slack := by
  obtain ⟨R, hR, h⟩ := exterior hp t s
  exact ⟨R, hR, h.restrict one_pos (subset_univ _) hs hm⟩

theorem global_near_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω ℝ)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) univ m slack) :
    Consistent P m.estimate t := by
  obtain ⟨R, hR, h⟩ := restrict_global hp t s m slack hs hm
  exact compact_consistent hp ha isCompact_Icc (show t ∈ Icc (t - R) (t + R) from
    ⟨sub_le_self _ hR.le, le_add_of_nonneg_right hR.le⟩)
    (truth_log_integrable hp t) s m slack hs0 hs h

theorem global_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω ℝ)
    (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m) :
    Consistent P m.estimate t :=
  global_near_consistent hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge])
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) univ m from hm))

end Asymptotics.ParetoThresholdGlobal
end
