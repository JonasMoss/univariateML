module

public import Asymptotics.Families.FKMLContactGainLimit
public import Asymptotics.Families.FKMLContactBothLimit
public import Asymptotics.Families.FKMLCriticalPeak
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The critical component of the FKML contact gain

The compensated log-gap sum is exactly the critical contrast, even
though their definitions use different scaling conventions. Its uniform
expansion therefore applies at the fitted shift.

## Deviations
Canonical units, left contact and right shape one half. The fitted shift
and score are assumed to converge on the given filter.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

local notation "c" => (1 / 2 : ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

omit [IsProbabilityMeasure P] in
theorem pole_critical_eq {n : ℕ} {w : Ω} (hn : 0 < n) (hR : 0 < criticalRate n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0 : ℝ) 1) (H : ℝ) :
    poleGain s c n w H = FKMLCritical.gain (rightGaps s 1 c) n w (criticalRate n * H) := by
  rw [poleGain_eq s (by norm_num) hn hp]
  simp only [FKMLCritical.gain, FKMLCritical.contrast, FKMLCritical.reference, Edge.score,
    Edge.Gaussian.logRemainder, rightGaps, inside, hp, ite_true, add_zero,
    mul_div_mul_left _ _ hR.ne', show 1/c-1=1 by norm_num, show (2:ℝ)-1=1 by norm_num,
    one_mul, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  simp only [div_eq_mul_inv,mul_inv_rev,← Finset.sum_mul,← Finset.mul_sum]
  field_simp
  ring

theorem critical_pole_limit (hl : L ≤ highProbability P) {z g : ℝ}
    (hz : Tendsto (fun i ↦ scaledEnd c Q i.1 i.2) L (𝓝 z))
    (hg : Tendsto (fun i ↦ FKMLCritical.reference (rightGaps s 1 c) i.1 i.2) L (𝓝 g)) :
    Tendsto (fun i ↦ fittedPole s c Q i.1 i.2) L (𝓝 (z*g-z^2/2)) := by
  have h := (hz.mul hg).sub ((hz.pow 2).div_const 2)
  obtain ⟨B,hB,hbound⟩ := eventually_bounded hz
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0 : ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [hp.filter_mono hl, hbound, (size_top hl).eventually (profileRate_pos c),
    (size_top hl).eventually (eventually_gt_atTop 0),
    (FKMLCritical.window (rightGaps s 1 c) (by constructor <;> norm_num)
      hB (half_pos hε)).filter_mono hl, Metric.tendsto_nhds.mp h _ (half_pos hε)]
    with i hp hb hR hn hw he
  rw [Real.dist_eq] at he ⊢
  rw [Real.norm_eq_abs] at hb
  have hd := (hw _ hb).2
  simp only [scaledEnd,profileRate,ite_true] at hd he hR
  rw [fittedPole, pole_critical_eq s hn hR hp]
  exact (abs_sub_le _ _ _).trans_lt ((add_lt_add hd he).trans_eq (add_halves ε))

end Asymptotics.FKMLContact
