module

public import Asymptotics.Families.FKMLLinkedLaw
public import Asymptotics.Families.FKMLLinkedSlowGain
public import Asymptotics.Families.FKMLCrossLR
import all Asymptotics.Families.FKMLHeldTransfer
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood ratios for unequal linked fractional endpoints

A single free location or scale moves both endpoints on the faster scale.
Only the faster side contributes a power maximum to the restricted gain.
The likelihood ratio retains the other power maximum and both Gaussian
shape coordinates.

## Deviations
The two held shapes are distinct and strictly fractional.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint Asymptotics.FKMLHeld
open Asymptotics.FKMLFractional.Gain Asymptotics.FKMLCross
namespace Asymptotics.FKMLLinked

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q T : ℕ → Ω → Chart} {loc : Bool}

private theorem fast_error (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Frac) (hr : r ∈ Frac) (hlt : r < t)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1) (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {H K : ℕ → Ω → ℝ} (hb : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ t * H n w))
    (hk : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ t * K n w))
    (hi : ∀ᶠ i in highProbability P, ∀ j < i.1, 0 < gap r t (1 - s.obs j i.2) + K i.1 i.2)
    (hf : LooseFits t r s (fun (n : ℕ) w ↦ (n : ℝ) ^ t * H n w)) :
    Tendsto (fun i ↦ sideError s t r i.1 i.2 (H i.1 i.2) (K i.1 i.2))
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro e he
  apply highProbability_of_bounded hb
  intro U hU
  apply highProbability_of_bounded hk
  intro V _
  filter_upwards [hi, highProbability_atTop P (eventually_gt_atTop 0),
    FKMLHeld.residual ht hr s y hy hf one_pos,
    side_small s y ht hr hp hy (hU.trans_le (le_max_left U V)) he] with i hz hn ha hsmall
  intro hv hu
  rw [Real.norm_eq_abs] at hv hu
  have hh : |(i.1:ℝ)^r * K i.1 i.2| ≤ V := by
    rw [abs_mul, abs_of_nonneg (rpow_nonneg (Nat.cast_nonneg _) _)] at hv ⊢
    exact (mul_le_mul_of_nonneg_right
      (rpow_le_rpow_of_exponent_le (by exact_mod_cast hn) hlt.le) (abs_nonneg _)).trans hv
  rw [Real.dist_eq, sub_zero]
  exact hsmall _ _ (hu.trans (le_max_left _ _)) (hh.trans (le_max_right _ _)) hz ha

private theorem both_support (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (h : Held s t r (restricted loc t r) Q) :
    ∀ᶠ i in highProbability P,
      (∀ j < i.1, 0 < gap t r (inside (s.obs j i.2)) + (toChart t r (Q i.1 i.2)).1.1) ∧
      ∀ j < i.1, 0 < gap r t (1 - inside (s.obs j i.2)) + (toChart t r (Q i.1 i.2)).1.2 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  filter_upwards [FKMLHeld.competitive s ht hr (mem loc t r) h] with i hi
  have hs := supported ht0 hr0 s hi
  refine ⟨fun j hj ↦ (hs j hj).1, ?_⟩
  intro j hj
  let p := inside (s.obs j i.2)
  have hh := gap_reflect (p := p) (d := gap t r p) ht0 hr0
    (show 0 < 1 + t/r by positivity) (by field_simp)
  have he := mul_pos (div_pos hr0 ht0) (sub_pos.mpr (hs j hj).2)
  apply he.trans_eq
  change _ = gap r t (1-p) + _
  rw [hh]
  unfold distance spanUnits p
  field_simp
  ring

private theorem total_eq (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (h : Held s t r (restricted loc t r) Q) :
    ∀ᶠ i in highProbability P,
      let q := toChart t r (Q i.1 i.2)
      gain s t r Q i.1 i.2 =
        sideError (orientedLeft s) t r i.1 i.2 q.1.1 0 +
        sideError (orientedRight s) r t i.1 i.2 q.1.2 q.1.1 +
        (Window.sampleLog 1 (1/t) (leftGaps s t r) ((i.1:ℝ)^t * q.1.1) i.1 i.2 +
          Window.sampleLog 1 (1/r) (rightGaps s t r) ((i.1:ℝ)^r * q.1.2) i.1 i.2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  filter_upwards [h, both_support s ht hr h, highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hs hn
  let q := toChart t r (Q i.1 i.2)
  have hq : q.2 = (t,r) := hi.1.2.1
  have hz : shapePath t r q 0 = q := by simp [shapePath, ← hq]
  have he := gainError_eq s ht0 hr0 hn hs.1 hs.2
  unfold gainError at he
  unfold gain
  rw [total_split s t r (fun n w ↦ toChart t r (Q n w))]
  unfold q at hz
  simp only [shapeGain, hz, sub_self, zero_add, fittedGain]
  exact sub_eq_iff_eq_add.mp he

theorem restricted_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hne : t ≠ r) (hm : ∀ n, AEMeasurable (Q n) P) (h : Held s t r (restricted loc t r) Q) :
    Tendsto (fun i ↦ gain s t r Q i.1 i.2 -
      selectedGain s ht hr (decide (r < t)) (decide (t < r)) i.1 i.2)
      (highProbability P) (𝓝 0) := by
  let H := fun n w ↦ (toChart t r (Q n w)).1.1
  let K := fun n w ↦ (toChart t r (Q n w)).1.2
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0 : ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0 : ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2, sub_lt_self _ (hp j w).1⟩
  have hz : ∀ᶠ i in highProbability P,
      ∀ j < i.1, 0 < gap r t (1 - (orientedLeft s).obs j i.2) + 0 :=
    Eventually.of_forall fun i j _ ↦ by rw [add_zero]; exact Path.gap_pos' hr ht (hp' j i.2)
  have hz' : ∀ᶠ i in highProbability P,
      ∀ j < i.1, 0 < gap t r (1 - (orientedRight s).obs j i.2) + H i.1 i.2 := by
    filter_upwards [both_support s ht hr h] with i hi
    simpa only [orientedRight, H, sub_sub_cancel] using hi.1
  have hzero (p : ℝ) : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ) ^ p * 0) := by
    intro ε hε
    exact ⟨0, le_rfl, Eventually.of_forall fun n ↦ by simp [hε]⟩
  have hb := boundedInProbability_of_limit (endpoints s ht hr hne hm h)
  unfold common at hb
  obtain ⟨hu,hv⟩ := split_bound (roots_bound s ht hr)
  rcases lt_or_gt_of_ne hne with hl | hl
  · rw [max_eq_right hl.le] at hb
    obtain ⟨hH,hK⟩ := split_bound hb
    have hf := fast_right s ht hr hl h
    have h₁ := slow_gain (orientedLeft s) (leftGaps s t r) ht hr hl hp (fun _ _ ↦ rfl)
      (H := H) (K := fun _ _ ↦ 0) hH (hzero r) hz
    have h₂ := fast_error (orientedRight s) (rightGaps s t r) hr ht hl hp' (fun _ _ ↦ rfl)
      (H := K) (K := H) hK hH hz' hf
    have h₃ := FKMLHeld.canonical_loss hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl)
      hp' hf hK hv (fun _ hn w ↦ poleFit_spec ⟨by linarith [hr.1],hr.2⟩
        ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) hn w)
    have hh := (h₁.add h₂).add h₃
    rw [zero_add, zero_add] at hh
    refine hh.congr' ?_
    filter_upwards [total_eq s ht hr h] with i hi
    rw [hi]
    simp only [selectedGain, keep, decide_eq_true hl, decide_eq_false hl.not_gt,
      Bool.false_eq_true, ↓reduceIte, H, K, report, scaledReport]
    ring
  · rw [max_eq_left hl.le] at hb
    obtain ⟨hH,hK⟩ := split_bound hb
    have hf := fast_left s ht hr hl h
    have h₁ := fast_error (orientedLeft s) (leftGaps s t r) ht hr hl hp (fun _ _ ↦ rfl)
      (H := H) (K := fun _ _ ↦ 0) hH (hzero t) hz hf
    have h₂ := slow_gain (orientedRight s) (rightGaps s t r) hr ht hl hp' (fun _ _ ↦ rfl)
      (H := K) (K := H) hK hH hz'
    have h₃ := FKMLHeld.canonical_loss ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl)
      hp hf hH hu (fun _ hn w ↦ poleFit_spec ⟨by linarith [ht.1],ht.2⟩
        ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) hn w)
    have hh := (h₁.add h₂).add h₃
    rw [zero_add, zero_add] at hh
    refine hh.congr' ?_
    filter_upwards [total_eq s ht hr h] with i hi
    rw [hi]
    simp only [selectedGain, keep, decide_eq_true hl, decide_eq_false hl.not_gt,
      Bool.false_eq_true, ↓reduceIte, H, K, report, scaledReport]
    ring

theorem profile (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) (hne : t ≠ r)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (restricted loc t r) T) :
    TendstoInDistribution (FKMLProfile.statistic s t r Q T) atTop
      (lrLimit t r (decide (r < t)) (decide (t < r))) (fun _ ↦ P) (experimentLaw t r) :=
  lr_limit s ht hr hm h hn (restricted_gain s ht hr hne hn hf)

end Asymptotics.FKMLLinked
