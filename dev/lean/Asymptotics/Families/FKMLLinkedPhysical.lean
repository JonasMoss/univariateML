module

public import Asymptotics.Families.FKMLLinkedCoverage
public import Asymptotics.Families.FKMLUnits
public import Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Linked confidence sets in the original FKML units

Both comparisons pick up the same finite log Jacobian. The equivalence
holds even for competing parameters giving zero likelihood. Swapping
the shapes and reflecting the location gives the opposite orientation.

## Deviations
Pointwise coverage for iid quantile samples at any fixed positive scale
and two strictly fractional shapes. No data-dependent choice between
the equal and unequal rate experiments is asserted.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLJoint
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLUnits
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m σ t r : ℝ} (s : IIDSample P unitLaw)

def physicalTarget (loc : Bool) (q : Chart) : ℝ × (ℝ × ℝ) :=
  ((if loc then q.1.2 else q.1.1), q.2)

private theorem fixed_iff (loc : Bool) (p q : Chart) {k : ℝ} (hk : 0 < k) :
    units p k q ∈ atValue loc (physicalTarget loc (units p k p)) ↔
      q ∈ atValue loc (physicalTarget loc p) := by
  cases loc <;> simp [physicalTarget, atValue, units, change, hk.ne', sub_eq_zero]

omit [IsProbabilityMeasure P] in
theorem coverage_iff (hp : ((m, σ), t, r) ∈ domain) (ht : t ∈ Frac)
    (loc : Bool) (a : ℝ) :
    ∀ᵐ w ∂P, ∀ n, physicalTarget loc ((m, σ), t, r) ∈
      confidenceSet (FKMLRegular.observed s hp) loc a n w ↔
      target loc t r ∈ confidenceSet (leftGaps s t r) loc a n w := by
  let p : Chart := ((m, σ), t, r)
  let k := t / σ
  have ht0 : 0 < t := by linarith [ht.1]
  have hk : 0 < k := div_pos ht0 hp.1
  have he : units p k p = trueParam t r := standard_self t hp
  have htarget : physicalTarget loc (units p k p) = target loc t r := by
    rw [he]
    rfl
  have hi (q : Chart) : units p k q ∈ atValue loc (target loc t r) ↔
      q ∈ atValue loc (physicalTarget loc p) := by
    rw [← htarget]
    exact fixed_iff loc p q hk
  filter_upwards [FKMLRegular.sample_interior s] with w hw n
  let X := FKMLRegular.observed s hp
  let Y := leftGaps s t r
  let c := criticalValue loc t r a / 2
  have hx (j : ℕ) : Y.obs j w = change p k (X.obs j w) := by
    change gap t r (inside (s.obs j w)) = change p k (physical p (s.obs j w))
    rw [show inside (s.obs j w) = s.obs j w from ite_eq_left (hw j),
      ← true_gap ht0, ← he, units_physical]
  have shift (q : Chart) (hq : q ∈ domain) :
      extendedTotal Y logE n w (units p k q) =
        extendedTotal X logE n w q + ((n • Real.log k⁻¹ : ℝ) : EReal) := by
    unfold extendedTotal
    simp only [hx]
    exact units_total p hk hq (fun j ↦ X.obs j w) n
  have cmp (q y : Chart) (hq : q ∈ domain) (hy : y ∈ domain) :
      extendedTotal Y logE n w (units p k y) ≤ extendedTotal Y logE n w (units p k q) + ↑c ↔
      extendedTotal X logE n w y ≤ extendedTotal X logE n w q + ↑c := by
    rw [shift q hq, shift y hy, add_right_comm (extendedTotal X logE n w q)]
    exact (EReal.addLECancellable_coe _).add_le_add_iff_right
  constructor
  · rintro ⟨hf, q, hq, hfix, hall⟩
    refine ⟨hf, units p k q, (units_domain p hk q).mpr hq, (hi q).mpr hfix, ?_⟩
    intro y hy
    have hy' := (units_domain p hk (restore p k y)).mp (by rwa [units_restore p hk])
    have h := (cmp q _ hq hy').mpr (hall _ hy')
    rwa [units_restore p hk] at h
  · rintro ⟨hf, q, hq, hfix, hall⟩
    have hq' := (units_domain p hk (restore p k q)).mp (by rwa [units_restore p hk])
    refine ⟨hf, restore p k q, hq', (hi _).mp (by rwa [units_restore p hk]), ?_⟩
    intro y hy
    apply (cmp _ y hq' hy).mp
    rw [units_restore p hk]
    exact hall _ ((units_domain p hk _).mpr hy)

theorem physical_coverage (hp : ((m, σ), t, r) ∈ domain) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (loc : Bool) {a : ℝ} (ha : 0 < a) (ha1 : a < 1) :
    Tendsto (fun n ↦ P.real {w | physicalTarget loc ((m, σ), t, r) ∈
      confidenceSet (FKMLRegular.observed s hp) loc a n w}) atTop (𝓝 a) := by
  apply (coverage s ht hr loc ha ha1).congr
  intro n
  apply measureReal_congr
  filter_upwards [coverage_iff s hp ht loc a] with w hw using (hw n).symm

theorem physical_event (hp : ((m, σ), t, r) ∈ domain) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (loc : Bool) (a : ℝ) {n : ℕ} (hn : 3 ≤ n) :
    NullMeasurableSet {w | physicalTarget loc ((m, σ), t, r) ∈
      confidenceSet (FKMLRegular.observed s hp) loc a n w} P := by
  apply (coverage_event s ht hr loc a hn).congr
  filter_upwards [coverage_iff s hp ht loc a] with w hw using (hw n).symm

/-- Reflecting observations reverses the shapes and negates only the location. -/
theorem mirror (hp : ((m, σ), t, r) ∈ domain) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (loc : Bool) {a : ℝ} (ha : 0 < a) (ha1 : a < 1) :
    let h' : ((-m, σ), r, t) ∈ domain := ⟨hp.1, hp.2.2, hp.2.1⟩
    let Y := FKMLRegular.observed (orientedRight s) h'
    (∀ᵐ w ∂P, ∀ j, Y.obs j w = -(FKMLRegular.observed s hp).obs j w) ∧
      Tendsto (fun n ↦ P.real {w | physicalTarget loc ((-m, σ), r, t) ∈
        confidenceSet Y loc a n w}) atTop (𝓝 a) := by
  refine ⟨?_, physical_coverage (orientedRight s) _ hr ht loc ha ha1⟩
  filter_upwards [FKMLRegular.sample_interior s] with w hw j
  change physical ((-m, σ), r, t) (1 - inside (s.obs j w)) = -physical ((m, σ), t, r) (s.obs j w)
  rw [show inside (s.obs j w) = s.obs j w from ite_eq_left (hw j)]
  simp only [physical, sub_sub_cancel]
  ring

end Asymptotics.FKMLLinked
