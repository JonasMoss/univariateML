module

public import Asymptotics.Families.FKMLContactLinkedFaceBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Root signs and exact equality in the linked FKML pairs

Away from zero the root determines the event that the contact
shape binds. An inward root precludes a pinned shift. An outward
root forces a strict pole inequality at zero, excluding slackness.

## Deviations
The quantitative drift can depend on a probability tolerance in
the fractional case. It is only required on the observed sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {L : Bool} {δ : ℝ} {Z : ℕ → Ω → ℝ}

def Drift (t δ c : ℝ) (Z : ℕ → Ω → ℝ) (i : ℕ × Ω) :=
  let r := profileRate t i.1
  let z := Z i.1 i.2
  openAt s t i.1 i.2 (z/r) ∧
    ∀ H : ℝ, openAt s t i.1 i.2 H → δ ≤ |r*H-z| →
      c * |r*H-z| ≤ (z-r*H)*(rawPole s t i.1 i.2 H/r)

private theorem adverse {z x c : ℝ} (hc : 0 < c) (hz : sign L*z < 0)
    (hd : c*|z| ≤ z*x) : sign L*x < -(c/2) := by
  cases L
  · simp only [sign,Bool.false_eq_true,↓reduceIte,neg_one_mul] at hz ⊢
    have hz' : 0 < z := by linarith
    rw [abs_of_pos hz',mul_comm c] at hd
    linarith [le_of_mul_le_mul_left hd hz']
  simp only [sign,↓reduceIte,one_mul] at hz ⊢
  rw [abs_of_neg hz] at hd
  apply lt_of_mul_lt_mul_left _ (neg_nonneg.mpr hz.le)
  linarith [mul_neg_of_neg_of_pos hz hc]

private theorem inward {r H z t e : ℝ} (_hd : 0 < δ) (hz : δ < |sign L*z|)
    (hs : 0 < sign L*z) (hh : |r*H-projectShift L t e r z| < δ/2) :
    δ/2 < |r*H| := by
  cases L
  · simp [sign] at hs
    simp only [sign,Bool.false_eq_true,↓reduceIte,neg_one_mul,abs_neg,abs_of_neg hs] at hz
    have hb := (abs_lt.mp hh).2
    simp only [projectShift,Bool.false_eq_true,↓reduceIte] at hb
    linarith [min_le_right (r*(-e)) z,neg_le_abs (r*H)]
  simp [sign] at hs
  simp only [sign,↓reduceIte,one_mul,abs_of_pos hs] at hz
  have hb := (abs_lt.mp hh).1
  simp only [projectShift,↓reduceIte] at hb
  linarith [le_max_right (r*(t*e)) z,le_abs_self (r*H)]

private theorem pinned (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = 1 →
      |profileRate t i.1*shift t (Q i.1 i.2)| ≤ δ/2 := by
  apply edge_window s ht hm h
  intro R hR
  have hr := (profileRate_sublinear ht).mul_const R
  rw [zero_mul] at hr
  have hq : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t (pairMask L) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn using h.mono fun w hw ↦ (hw n hn).1
  filter_upwards [hq,highProbability_atTop P (hr.eventually (ge_mem_nhds (half_pos hd))),
    highProbability_atTop P (profileRate_pos t)] with i hq hh hp _ he ha
  have hx : |shift t (Q i.1 i.2)| ≤ |edge (Q i.1 i.2)| := by
    cases L
    · have hμ := hq.2.1 rfl
      simp [shift,edge,ha,hμ,abs_sub_comm]
    have hs := hq.2.2.1 rfl
    simp only [shift,edge,ha,hs,div_one,sub_self,add_zero,abs_mul]
    exact mul_le_of_le_one_left (abs_nonneg _) (abs_le.mpr ⟨by linarith [ht.1],ht.2.le⟩)
  rw [abs_mul,abs_of_pos hp]
  refine (mul_le_mul_of_nonneg_left (hx.trans he) hp.le).trans ?_
  exact (show profileRate t i.1*(R/i.1) = profileRate t i.1/i.1*R by ring).trans_le hh

theorem away_zero (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) (hd : 0 < δ)
    (hZ : BoundedInProbability P Z) {c : ℝ} (hc : 0 < c) :
    ∀ᶠ i in highProbability P, Drift s t (δ/4) c Z i → δ < |sign L*Z i.1 i.2| →
      ((Q i.1 i.2).2.1 = 1 ↔ sign L*Z i.1 i.2 ≤ 0) := by
  have ho : ∀ᶠ i in highProbability P, openAt s t i.1 i.2 0 := by
    apply highProbability_of_ae
    filter_upwards with n
    filter_upwards [sample_interior s] with w hw j _
    rw [add_zero]
    exact Fast.gap_pos (by linarith [ht.1]) (sub_pos.mpr (hw j).2)
  filter_upwards [pinned s ht hm h hd,slack s ht hm h (half_pos hc),ho,
    profile_close s ht hm h hZ (by positivity : 0 < δ/4) hc] with i hp hs ho hclose hr hz
  have hd' : δ/4 ≤ |profileRate t i.1*0-Z i.1 i.2| := by
    have hh : |sign L| = 1 := by cases L <;> simp [sign]
    rw [abs_mul,hh,one_mul] at hz
    rw [mul_zero,zero_sub,abs_neg]
    linarith
  constructor
  · intro ha
    by_contra! hpos
    have hh := hclose hr.1 hr.2
    rw [show 2*(δ/4)=δ/2 by ring] at hh
    exact (hp ha).not_gt (inward hd hz hpos hh)
  intro hle
  by_contra hne
  have hneg : sign L*Z i.1 i.2 < 0 := lt_of_le_of_ne hle (by
    intro h₁
    rw [h₁,abs_zero] at hz
    linarith)
  have hx := hr.2 0 ho hd'
  rw [mul_zero,sub_zero,zero_sub,abs_neg] at hx
  exact (hs hne).not_gt (adverse hc hneg hx)

end LinkedFace
end Asymptotics.FKMLContact
