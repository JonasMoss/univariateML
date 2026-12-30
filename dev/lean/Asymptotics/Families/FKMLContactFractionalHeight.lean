module

public import Asymptotics.Families.FKMLContactRootAway
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fitted FKML fractional contact heights

A mask evaluates either the empirical peak or the undisplaced
objective. Controlling the score on a shrinking neighborhood of the
selected point transfers the endpoint error to a log-gain error.

## Deviations
Canonical units, left contact and opposite shape in (1/2,1).
The limiting clipped height uses the same root as the endpoint fit.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

attribute [local instance] poissonLaw_probability

theorem end_error (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2 - gainEnd f (empiricalRoot s t i.1 i.2))
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply localize (boundedInProbability_of_limit (empirical_joint s ht))
  intro F hl x hx
  have hu := hx.snd_nhds
  have hh := (fractional_end_limit s ht hm h hl hx.fst_nhds hu).sub
    (((continuous_gainEnd f).tendsto x.2).comp hu)
  rw [sub_self] at hh
  exact Metric.tendsto_nhds.mp hh _ hε

open PeakControl

omit [IsProbabilityMeasure P] in
private theorem picked_eq (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (f : Free) (n : ℕ) (w : Ω) :
    picked f (fractionalPeak s ht n w) =
      FKMLJoint.objective t 1 (rightGaps s 1 t) n w (gainEnd f (fractionalFit s ht n w)) := by
  unfold picked fractionalPeak
  simp only
  split
  · rename_i hh
    rw [hh]
    simp [FKMLJoint.objective,Edge.Window.sampleLog,Edge.Window.logMark]
  rename_i hh
  rw [(gainEnd_cases f (fractionalFit s ht n w)).resolve_left hh]

omit [IsProbabilityMeasure P] in
private theorem heights (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {n : ℕ} {w : Ω}
    (hn : 0 < n) (f : Free) {a b B M : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hM : 0 < M)
    (hx : ∀ j < n, b ≤ (n : ℝ) ^ t * (rightGaps s 1 t).obs j w)
    (hlo : a ≤ |fractionalFit s ht n w|) (hhi : |fractionalFit s ht n w| ≤ B)
    (hs : |FKMLMixed.residualAt (rightGaps s 1 t) n w 0| ≤ M) {v : ℝ}
    (hd : |v - gainEnd f (fractionalFit s ht n w)| ≤
      min b ((b⁻¹ + M / (1 / t - 1))⁻¹) / 2)
    (hv : |v - gainEnd f (fractionalFit s ht n w)| ≤ 1) :
    |FKMLJoint.objective t 1 (rightGaps s 1 t) n w v - picked f (fractionalPeak s ht n w)| ≤
      |v - gainEnd f (fractionalFit s ht n w)| *
        cap (min b ((b⁻¹+M/(1/t-1))⁻¹) / 2) (B+1) a M := by
  let g := rightGaps s 1 t
  let x := fun j ↦ (n:ℝ)^t*g.obs j w
  let A := 1/t-1
  let C := A*(n:ℝ)/(n:ℝ)^t*(∫ u, u⁻¹ ∂gapLaw t 1)
  let d := min b ((b⁻¹+M/A)⁻¹) / 2
  have hA : 0 < A := sub_pos.mpr (exponent ht).1
  have hd' : 0 < d := by unfold d; positivity
  obtain ⟨hf,hz⟩ := poleFit_spec ⟨by linarith [ht.1],ht.2⟩
    (by constructor <;> norm_num) g hn w
  unfold FKMLMixed.residualAt at hs
  rw [rate] at hs hf hz
  change |slope n x A C 0| ≤ M at hs
  change slope n x A C (fractionalFit s ht n w) = 0 at hz
  have hx' (j) (hj : j < n) : 2*d ≤ x j := by
    rw [show 2*d = min b ((b⁻¹+M/A)⁻¹) by unfold d; ring]
    exact (min_le_left _ _).trans (hx j hj)
  have hz' (j) (hj : j < n) : 2*d ≤ x j + fractionalFit s ht n w := by
    have hs' := hs
    simp only [PeakControl.slope,add_zero] at hs'
    rw [show 2*d = min b ((b⁻¹+M/A)⁻¹) by unfold d; ring]
    exact (min_le_right _ _).trans
      (root_bound hb hA hM hx hf hz hs' j hj)
  rw [picked_eq]
  simp only [FKMLJoint.objective,Edge.Window.sampleLog,Edge.Window.sampleDistance,rate]
  exact PeakControl.close hA hd' ha hM hx' hz' hz hs hlo hhi (gainEnd_cases f _) hd hv

theorem fractional_height (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    Tendsto (fun i ↦ fittedPole s t Q i.1 i.2 - picked f (fractionalPeak s ht i.1 i.2))
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (FKMLMixed.truth_tight ht
    (by constructor <;> norm_num) (rightGaps s 1 t))
  intro M hM
  apply highProbability_of_bounded
    (boundedInProbability_of_limit ((empirical_joint s ht).continuous_comp continuous_snd))
  intro B hB
  apply root_away s ht
  intro a ha
  apply away s
  intro p hp
  let b := p^t
  let d := min b ((b⁻¹+M/(1/t-1))⁻¹) / 2
  let K := cap d (B+1) a M
  have hb : 0 < b := rpow_pos_of_pos hp _
  have hA := sub_pos.mpr (exponent ht).1
  have hd : 0 < d := by unfold d; positivity
  have hK : 0 < K := by unfold K cap factor; positivity
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    Metric.tendsto_nhds.mp (end_error s ht hm h) (min d (min 1 (ε/K))) (by positivity)]
    with i hu hn he hx hlo hhi hs
  have ht₀ : 0 < t := by linarith [ht.1]
  have hx' (j) (hj : j < i.1) : b ≤ (i.1:ℝ)^t*(rightGaps s 1 t).obs j i.2 := by
    have hpos := sub_pos.mpr (hu j).2
    have hv := rpow_le_rpow hp.le (hx j hj) ht₀.le
    rw [mul_rpow (Nat.cast_nonneg _) hpos.le] at hv
    simp only [rightGaps,inside,ite_eq_left (hu j)]
    exact hv.trans (mul_le_mul_of_nonneg_left
      (power_le_gap ht₀ ⟨by norm_num,le_rfl⟩ ⟨hpos.le,sub_lt_self _ (hu j).1⟩) (by positivity))
  simp only [Real.dist_eq,sub_zero,scaledEnd,profileRate,ite_eq_right ht.1.ne',
    empiricalRoot_eq s ht,Function.comp_apply,norm_eq_abs,lt_min_iff] at he hlo hhi hs ⊢
  exact (heights s ht hn f ha hb hM hx' hlo hhi hs he.1.le he.2.1.le).trans_lt
    ((lt_div_iff₀ hK).mp he.2.2)

end Asymptotics.FKMLContact
