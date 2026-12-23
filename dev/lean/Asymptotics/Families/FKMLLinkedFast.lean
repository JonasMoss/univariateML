module

public import Asymptotics.Families.FKMLLinkedCompare
public import Asymptotics.Families.FKMLLinkedSmall
public import Asymptotics.Families.FKMLLinkedPaths
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The faster FKML endpoint determines the linked estimate

At the faster sample pole root the slower score is negligible. On either
side, monotonicity and score cancellation bound the faster residual.

## Deviations
The fractional shapes must be unequal and both are fixed.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional
open Asymptotics.FKMLJoint Asymptotics.FKMLGlobal Asymptotics.FKMLHeld
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r c : ℝ}

theorem tight_mul {U : ℕ → Ω → ℝ} (c : ℝ) (h : BoundedInProbability P U) :
    BoundedInProbability P (fun n w ↦ c * U n w) := by
  intro e he
  obtain ⟨R,hR,hb⟩ := h e he
  refine ⟨‖c‖ * R, by positivity, ?_⟩
  filter_upwards [hb] with n hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  intro w hw
  have hh : ‖c‖ * R < ‖c * U n w‖ := hw
  rw [norm_mul] at hh
  exact lt_of_mul_lt_mul_left hh (norm_nonneg _)

variable [IsProbabilityMeasure P]

theorem fast (s u : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Frac) (hr : r ∈ Frac) (hlt : r < t)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hu : ∀ j w, u.obs j w ∈ Ioo (0 : ℝ) 1)
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hb : BoundedInProbability P
      (poleFit ⟨by linarith [ht.1], ht.2⟩ ⟨by linarith [hr.1], hr.2.le⟩ y))
    {H K X Y : ℕ → Ω → ℝ} (hf : SignedPaths t r s H X) (hg : SignedPaths r t u K Y)
    (he : ∀ᶠ i in highProbability P,
      X i.1 i.2 + c * Y i.1 i.2 = 0 ∧ K i.1 i.2 = c * H i.1 i.2) :
    LooseFits t r s (fun (n : ℕ) w ↦ (n:ℝ)^t * H n w) := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1:ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  let U := poleFit ht' hr' y
  obtain ⟨M,C,η,hM,hC,hη,G,hm,hi,hG,hd⟩ := hf
  refine ⟨M,C,η,hM,hC,hη,G,hm,hi,hG,?_⟩
  intro ε hε
  let e := ε / (1 + 3 * |c|)
  have he' : 0 < e := by unfold e; positivity
  have h₁ := FKMLLinked.compare ht hr (s := s) (H := H) (X := X)
    ⟨M,C,η,hM,hC,hη,G,hm,hi,hG,hd⟩ he'
  have h₂ := FKMLLinked.compare hr ht hg he'
  have h₃ := small_shift u hr ht hlt hu (tight_mul c hb) he'
  filter_upwards [h₁,h₂,h₃,he,hd,highProbability_atTop P (eventually_gt_atTop 0)]
    with i h1 h2 h3 h4 h5 hn
  have hn' : 1 ≤ (i.1:ℝ) := by exact_mod_cast Nat.succ_le_of_lt hn
  have hn0 : 0 < (i.1:ℝ) := by linarith
  have ht0 := Real.rpow_pos_of_pos hn0 t
  rw [mul_div_cancel_left₀ _ ht0.ne']
  obtain ⟨hi',E,hE,hf'⟩ := h5
  refine ⟨hi',E,?_,hf'⟩
  rw [hE]
  obtain ⟨ha,hz⟩ := poleFit_spec ht' hr' y hn i.2
  rw [score_identity y hn i.2 _ (fun j ↦ hy j i.2)] at hz
  have hz' := (div_eq_zero_iff.mp hz).resolve_right ht0.ne'
  have hroot : Interior t r (fun j ↦ s.obs j i.2) i.1 (U i.1 i.2 / (i.1:ℝ)^t) := by
    intro j hj
    refine ⟨(gap_inside ht'.1 (show 0 < r by linarith [hr.1]) (hp j i.2)).1,?_⟩
    have h := ha j hj
    simp only [FKMLFractional.rate,hy] at h
    rw [← mul_pos_iff_of_pos_left ht0,mul_add,mul_div_cancel₀ _ ht0.ne']
    exact h
  simp only [h4.2] at h2
  simp only [mul_div_assoc] at h3
  have hsmall := h2.2.trans (add_le_add le_rfl
    (mul_le_mul_of_nonneg_left (Real.rpow_le_rpow_of_exponent_le hn' hlt.le) he'.le))
  refine (linked_bound ht hr (by positivity) h4.1 h1.1 h2.1 hroot h3.1 hz' h3.2
    h1.2 hsmall).trans_eq ?_
  unfold e
  field_simp

variable {loc : Bool} {Q : ℕ → Ω → Chart}

theorem fast_left (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) (hlt : r < t)
    (h : Held s t r (restricted loc t r) Q) :
    LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1) := by
  obtain ⟨X,Y,hX,hY,he⟩ := linked s ht hr h
  refine fast (orientedLeft s) (orientedRight s) (leftGaps s t r) ht hr hlt
    (fun _ _ ↦ inside_mem _) ?_ (fun _ _ ↦ rfl) (split_bound (roots_bound s ht hr)).1 hX hY he
  intro j w
  have hp := inside_mem (s.obs j w)
  exact ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩

theorem ratio_ne (ht : t ∈ Frac) (hr : r ∈ Frac) (loc : Bool) : ratio loc t r ≠ 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  cases loc <;> simp [ratio,ht0.ne',hr0.ne']

theorem fast_right (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) (hlt : t < r)
    (h : Held s t r (restricted loc t r) Q) :
    LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2) := by
  obtain ⟨X,Y,hX,hY,he⟩ := linked s ht hr h
  refine fast (orientedRight s) (orientedLeft s) (rightGaps s t r) hr ht hlt
    ?_ (fun _ _ ↦ inside_mem _) (fun _ _ ↦ rfl) (split_bound (roots_bound s ht hr)).2
    hY hX (c := (ratio loc t r)⁻¹) ?_
  · intro j w
    have hp := inside_mem (s.obs j w)
    exact ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  filter_upwards [he] with i hi
  have hd := ratio_ne ht hr loc
  constructor
  · field_simp
    linarith [hi.1]
  · rw [hi.2,inv_mul_cancel_left₀ hd]

end Asymptotics.FKMLLinked
