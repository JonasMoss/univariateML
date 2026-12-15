module

public import Asymptotics.Families.ParetoShapeCompact
public import Asymptotics.Families.ParetoShapeBounds
public import Asymptotics.Families.ParetoScaleExterior
public import Asymptotics.Families.ParetoShapeRegular
public import Asymptotics.Families.ParetoScaleRule

set_option linter.style.header false

/-!
# Global joint Pareto fits with free upper shape

The exterior gap gives attainment with high probability and confines
every competitive fit to a deterministic compact rectangle. Identification
then gives consistency. In the regular regime this suffices to pass the
compact inverse-information law to the full parameter space.

## Deviations

Only the threshold and upper shape are free. The exponent exceeds one for
consistency and two for the joint Gaussian law. Maximization is required
on events of probability tending to one. Near fits may lose a total log
likelihood tending to zero in probability.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.ParetoShapeGlobal

open ParetoClanMoving
open ParetoScaleGlobal (jointVector)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- At least half the data stay a fixed distance above every feasible
threshold. The log penalty for those observations is linear in shape. -/
theorem exterior (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, p 2) ∈ K ∧
      ExteriorGap P (extendedTotal s (criterion p)) region K 1 :=
  ParetoScaleGlobal.exterior_of_box hp t s (half_pos one_pos) (fun _ ↦ rfl)
    (exterior_box hp ha t)

/-- The data rule uses no true threshold or true upper shape. -/
theorem global_rule (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ∃ a : (n : ℕ) → (Fin n → ℝ) → ℝ × ℝ, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ region ∧
        ((∃ q ∈ region, IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region q) →
          IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region (a n x)) :=
  ParetoJointTransfer.exists_global_rule params (joint_continuous hp ha)

theorem criterion_params (p : GB2.Parameter) (b : ℝ) :
    criterion (params p b) = criterion p := rfl

theorem exists_global_fit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion p)) region m := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := exterior hp ha t s
  obtain ⟨a, h⟩ := global_rule hp ha
  obtain ⟨m, hm, _⟩ := ParetoJointTransfer.global_fit_of_rule params s
    (joint_continuous hp ha) hg hK hKD ⟨_, ht⟩ h
  exact ⟨m, hm⟩

theorem global_near_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack) :
    Consistent P m.estimate (t, p 2) := by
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
    Consistent P m.estimate (t, p 2) :=
  global_near_consistent hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) region m from hm))

theorem regular_near_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 2))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  regular_near_of_consistent hp ha t s m slack hs0 hs hm
    (global_near_consistent hp (one_lt_two.trans ha) t s m slack hs0 hs hm)

theorem regular_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 2))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  regular_near_limit hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) region m from hm))

end Asymptotics.ParetoShapeGlobal
end
