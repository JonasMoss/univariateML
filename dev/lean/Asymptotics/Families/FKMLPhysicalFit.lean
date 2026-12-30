module

public import Asymptotics.Families.FKMLUnits
public import Asymptotics.Families.FKMLEventual
public import Asymptotics.Families.FKMLMultiTrial
public import Asymptotics.Families.FKMLRegularGlobal
public import Asymptotics.Families.FKMLMixedStationary
public import Asymptotics.Families.FKMLStrongSelection
import Asymptotics.Families.FKMLRegularWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical FKML maximizers in canonical coordinates

Issue #142. Use the same physical holds and eventual maximization predicate
as the mixed and regular–critical laws. First complete the selection on its
own sample. Then change units with a bijection on the entire feasible set.

## Deviations
As in the existing laws, the iid sample is represented by the FKML quantile
applied to iid uniforms. Maximization may begin at a random sample size.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
namespace Asymptotics.FKMLUnits

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Chart} {c : ℝ}
    {Q : ℕ → Ω → Chart} {d : Bool} {f : Free} (s : IIDSample P unitLaw)

def standardized (c : ℝ) (p : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  standard c p (Q n w)

theorem measurable_standardized (c : ℝ) (p : Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (n : ℕ) : AEMeasurable (standardized c p Q n) P :=
  (continuous_units p _).measurable.comp_aemeasurable (hm n)

theorem units_region (p : Chart) {k : ℝ} (hk : 0 < k) (d : Bool) (f : Free) (q : Chart) :
    units p k q ∈ domain ∩ multiRegion d f (units p k p) ↔
      q ∈ domain ∩ multiRegion d f p := by
  have he : change p k q.1.1 = change p k p.1.1 ↔ q.1.1 = p.1.1 := by
    simp only [change,add_right_inj,mul_right_inj' hk.ne',sub_left_inj]
  simp only [mem_inter_iff,units_domain p hk,multiRegion,mem_preimage,multiHolds_iff]
  cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte, units, neg_inj, he,
    mul_right_inj' hk.ne']

theorem units_max (p : Chart) {k : ℝ} (hk : 0 < k) (x : ℕ → ℝ) (n : ℕ) {q : Chart}
    (hq : q ∈ domain ∩ multiRegion d f p)
    (hm : IsMaxOn (fun z ↦ ∑ j ∈ Finset.range n, logE (x j) z)
      (domain ∩ multiRegion d f p) q) :
    IsMaxOn (fun z ↦ ∑ j ∈ Finset.range n, logE (change p k (x j)) z)
      (domain ∩ multiRegion d f (units p k p)) (units p k q) := by
  intro z hz
  have hy := (units_region p hk d f (restore p k z)).mp (by rwa [units_restore p hk])
  change (∑ j ∈ Finset.range n, logE (change p k (x j)) z) ≤
    ∑ j ∈ Finset.range n, logE (change p k (x j)) (units p k q)
  have hl := units_total p hk hy.1 x n
  rw [units_restore p hk] at hl
  rw [hl, units_total p hk hq.1]
  exact add_le_add_left (hm hy) _

variable [IsProbabilityMeasure P]

/-- One measurable strongly consistent selection for any physical mask. -/
theorem exists_fit (hp : p ∈ domain) (d : Bool) (f : Free) :
    ∃ m : EstimatorSequence Ω Chart, MultiFit s hp d f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 p) := by
  obtain ⟨m,h⟩ := Strong.selection hp (FKMLRegular.observed s hp)
    (multiRegion_closed d f p) (multiRegion_self d f p)
  refine ⟨m,?_,h.mono fun _ hw ↦ hw.2⟩
  filter_upwards [h] with w hw
  exact (eventually_ge_atTop 3).mono hw.1

/-- The maximization predicate used by the fixed-unit laws. -/
def Canonical (x : ℝ → ℝ) (S : Set Chart) (M : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, M n w ∈ S ∧
    IsMaxOn (fun z ↦ ∑ j ∈ Finset.range n, logE (x (inside (s.obs j w))) z) S (M n w)

theorem complete_standard (hp : p ∈ domain) (hc : 0 < c)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp d f Q)
    {x : ℝ → ℝ} {S : Set Chart}
    (hx : ∀ u, x u = physical ((1, c), p.2) u)
    (hs : S = domain ∩ multiRegion d f ((1, c), p.2)) :
    Completion P (Canonical s x S) (standardized c p Q) := by
  let X := FKMLRegular.observed s hp
  obtain ⟨m,hm₀⟩ := Strong.selection hp X (multiRegion_closed d f p) (multiRegion_self d f p)
  obtain ⟨M,hM,hfit,he⟩ := complete X
    (measurable_domain.inter (multiRegion_closed d f p).measurableSet) inter_subset_left
    m (hm₀.mono fun _ hw ↦ hw.1) hm h
  have hk := div_pos hc hp.1
  refine ⟨standardized c p M,measurable_standardized c p hM,?_,?_⟩
  · have hx' (u : ℝ) : x u = change p (c / p.1.2) (physical p u) := by
      rw [hx,← standard_self c hp,standard,units_physical]
    rw [hs,← standard_self c hp]
    filter_upwards [hfit,FKMLRegular.sample_interior s] with w hw hi n hn
    obtain ⟨hz,hmax⟩ := hw n hn
    refine ⟨(units_region p hk d f _).mpr hz,?_⟩
    have hi' (j : ℕ) : inside (s.obs j w) = s.obs j w := ite_eq_left (hi j)
    simp only [hi',hx']
    exact units_max p hk (fun j ↦ physical p (s.obs j w)) n hz hmax
  filter_upwards [he] with w hw
  exact hw.mono fun n hn ↦ congrArg (standard c p) hn

end Asymptotics.FKMLUnits
