module

public import Asymptotics.Families.ParetoScaleCompact
public import Asymptotics.Families.ParetoScaleExterior
public import Asymptotics.Families.ParetoScaleRegular
public import Asymptotics.Families.ParetoScaleRule

set_option linter.style.header false

/-!
# Global joint Pareto fits with fixed shapes

The exterior gap gives attainment with high probability and confines
every competitive fit to a deterministic compact rectangle. Identification
then gives consistency. In the regular regime this suffices to pass the
compact inverse-information law to the full parameter space.

## Deviations

Only the threshold and scale are free. The exponent exceeds one for
consistency and two for the joint Gaussian law. Maximization is required
on events of probability tending to one. Near fits may lose a total log
likelihood tending to zero in probability.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

theorem exists_global_fit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion p)) region m := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := exterior hp ha t s
  exact exists_global_fit_of_gap s (joint_continuous hp ha) hg hK hKD ⟨_, ht⟩

theorem global_near_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack) :
    Consistent P m.estimate (t, p 3) := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := exterior hp ha t s
  exact compact_consistent hp ha t hK hKD ht s m slack hs0 hs (hg.restrict one_pos hKD hs hm)

omit [IsProbabilityMeasure P] in
private theorem zero_slack :
    TendstoInMeasure P (fun _ : ℕ ↦ fun _ ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp [hε.not_ge]

theorem global_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    Consistent P m.estimate (t, p 3) :=
  global_near_consistent hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) region m from hm))

theorem regular_near_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 3))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  regular_near_of_consistent hp ha t s m slack hs0 hs hm
    (global_near_consistent hp (one_lt_two.trans ha) t s m slack hs0 hs hm)

theorem regular_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 3))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  regular_near_limit hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) region m from hm))

end Asymptotics.ParetoScaleGlobal
end
