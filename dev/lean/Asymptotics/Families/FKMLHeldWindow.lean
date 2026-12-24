module

public import Asymptotics.Families.FKMLHeldSelection
public import Asymptotics.Families.FKMLProfileWilks
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Preliminary localization under arbitrary restrictions

## Deviations
The restriction must contain the truth. The logarithmic window is a
preliminary rate for the entire chart.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.AffinityWindow Asymptotics.Endpoint Asymptotics.Edge Asymptotics.FKMLFractional

open Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {w : Ω} {q : Chart}


variable [IsProbabilityMeasure P] {S : Set Chart} {Q : ℕ → Ω → Chart}

theorem window (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
      ‖toChart t r (Q i.1 i.2) - truth t r‖ ≤ K * logWindow i.1 := by
  obtain ⟨B,hS,_,hmax⟩ := local_max s ht hr hc h
  have ht' : 0 < t := by linarith [ht.1]
  have hr' : 0 < r := by linarith [hr.1]
  obtain ⟨R, hR, hb⟩ := hS.bounded
  obtain ⟨c, hpos, ha⟩ := hS.affinity
  obtain ⟨γ, hγ, g, hg, hgm, hgi, hh⟩ := hS.holder
  obtain ⟨K, hK, hloc⟩ := cover_localize s hR hb hpos hγ
    (ae_of_all _ (truth_pos ht' hr')) (fun z _ x ↦ density_nonneg t r x z)
    hS.measurable hS.integrable ha hg hgm hgi (fun x _ ↦ hh x)
  have hout : ∀ᶠ i in highProbability P,
      i.2 ∉ Outside s (densityAt t r) (truth t r) B (K * logWindow i.1) i.1 := by
    simpa only [highProbability_iff, not_not, ofPred_mem_eq] using hloc
  refine ⟨K,hK,?_⟩
  filter_upwards [hout,hmax,competitive s ht hr hc h] with i ho hm hi
  exact le_of_not_gt fun h' ↦ ho ⟨_, hm.1.1, h'.le,
    hi.trans (le_add_of_nonneg_right zero_le_one)⟩

theorem restricted_gain_eq (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    ∀ᶠ i in highProbability P,
      extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) =
        extendedTotal (leftGaps s t r) logE i.1 i.2 (trueParam t r) +
        (gain s t r Q i.1 i.2 : EReal) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [competitive s ht hr hc h,
    (chart_limit s ht hr hc h).eventually (localSet_mem ht hr)] with i hi hq
  rw [chart_sum s ht0 hr0 hq hi, chart_sum s ht0 hr0 (htq.symm ▸ hmem)
    (by rw [htq]), htq, ← EReal.coe_add]
  unfold gain totalGain
  rw [add_sub_cancel]

end Asymptotics.FKMLHeld
