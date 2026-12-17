module

public import Asymptotics.Families.BhattAttainment
public import Asymptotics.Families.BhattCoupling
public import Asymptotics.Families.BhattExclusion
public import Asymptotics.Families.BhattSpread
import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Entry into the Bhattacharjee uniform chart

Almost surely, all sufficiently large samples force every global fit
above the width cutoff. The true uniform likelihood gives the required
superlevel, sample spread confines it to one deterministic compact set,
and the affinity comparison excludes the narrow part of that set.

## Deviations

The cutoff gives entry into the local chart. No rate of convergence
of the width follows from this argument alone.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.BhattEntry
open Bhatt (Param)
open BhattClosed (density win win_measurable chart D compact_superlevel)
open BhattCoupling (data aemeasurable_data)
open Threshold (uniformLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {m a : ℝ}

theorem eventual_width (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ held q,
      win held m (data s n ω) q → a * (1 - 1 / 4096) < q.1 := by
  obtain ⟨d,M,hd,hs⟩ := BhattSpread.spread ha s
  obtain ⟨K,hK,hD,hcompact⟩ := compact_superlevel (by positivity : 0 < 1 / (2 * a)) hd M
  filter_upwards [hs, Bhatt.uniform_sample_strict_cover s,
    BhattExclusion.exclusion ha s hK hD] with ω hw hcov he
  filter_upwards [hw, he, eventually_gt_atTop 0] with n h hn hn0
  intro held q hq
  have ht : (a,m,0) ∈ chart held m := by simp [chart, D, ha, ha.le]
  have hl : (1 / (2 * a)) ^ n ≤ ∏ i, density (data s n ω i) q := by
    apply le_trans _ (hq.2 _ ht)
    have hdens (i : Fin n) : density (data s n ω i) (a,m,0) = 1 / (2 * a) := by
      rw [BhattClosed.density_hard rfl]
      exact ite_eq_left (hcov i.val).le
    simp [hdens]
  have hk := hcompact (data s n ω) hn0 h.1 h.2 q hq.1.1 hl
  exact lt_of_not_ge fun hlo ↦ (hn q hk hlo).not_ge hl

theorem entry (ha : 0 < a) (held : Bool) (s : IIDSample P (uniformLaw (m - a) (m + a)))
    (e : EstimatorSequence Ω Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (win held m (data s n ω) (e.estimate n ω) ∧
      a * (1 - 1 / 4096) < (e.estimate n ω).1)}) atTop (𝓝 0) := by
  let Y (n : ℕ) := (aemeasurable_data s n).mk (data s n)
  have hY : ∀ᵐ ω ∂P, ∀ n, data s n ω = Y n ω :=
    ae_all_iff.mpr fun n ↦ (aemeasurable_data s n).ae_eq_mk
  let G (n : ℕ) := {ω | ¬ win held m (Y n ω) (e.estimate n ω)} ∪
    {ω | a * (1 - 1 / 4096) < (e.estimate n ω).1}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    ((win_measurable held m n).preimage
      ((aemeasurable_data s n).measurable_mk.prodMk (e.measurable_estimate n))).compl.union
        (measurableSet_lt measurable_const (e.measurable_estimate n).fst)
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hY, eventual_width ha s] with ω hω h
    filter_upwards [h] with n hn
    refine or_iff_not_imp_left.mpr fun hw ↦ hn held _ ?_
    rw [hω n]
    exact not_not.mp hw
  have ht := hf.add (tendsto_measure_compl_of_ae_eventually hm he)
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [hY] with ω hω
  intro hbad
  by_cases hw : win held m (data s n ω) (e.estimate n ω)
  · right
    rintro (h | h)
    · exact h (hω n ▸ hw)
    · exact hbad ⟨hw,h⟩
  exact Or.inl hw

end Asymptotics.BhattEntry
end
