module

public import Asymptotics.Families.FKMLTransitionScalar
import all Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform likelihood comparison along a single free direction, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1)

namespace Single
variable (k : Single)

omit [IsProbabilityMeasure P] in
theorem trial_line {n : ℕ} {p : Coordinates}
    (hr : Regular t (assemble ht k.two (rates t n) p))
    (hp : trial ht k.two n p ∈ holds t k.pair)
    (he : (toChart c t (trial ht k.two n p)).1 = (fixedChart t n p).1) :
    trial ht k.two n p ∈ holds t k.mask ↔ k.linked t (fixedChart t n p).1 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hs := hr.1
  have ha := hs.trans hr.bounds.1
  have hb := lt_trans (by positivity) hr.bounds.2
  rw [k.on_line ht hp (div_pos hs ha) (div_pos (by positivity) hb),he]

def Matches (s : IIDSample P unitLaw) (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) (x ε : ℝ) :=
  ∃ L : ℝ, logTotal s t n w q = ↑(baseline s t n w + L) ∧
    |L-k.scoreAt s t n w x| < ε

theorem trial_gain {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      ∀ x : ℝ, |x| ≤ R → k.admissible s t i.1 i.2 x →
      let p := k.point t i.1 x
      let q := trial ht k.two i.1 p
      q ∈ holds t k.mask ∧
      (endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R ∨ |k.scoreAt s t i.1 i.2 x| ≤ R →
        k.Matches s t i.1 i.2 q x ε) := by
  let B := 2*(R*R)+R+ε
  have hRB : R ≤ B := by unfold B; nlinarith
  have hB := hR.trans_le hRB
  have hε : 0 < ε/3 := by positivity
  filter_upwards [k.line_window s ht hR hε,
    fixed_on_budget s ht (shapes t k.pair) hB hε,shape_on_budget s ht k.two hB hε,
    highProbability_atTop P (trial_window ht k.two R one_pos),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hl hf' hs hw hn hd x hx ha
  let p := k.point t i.1 x
  obtain ⟨hp,hb,hu⟩ := hl hd x hx ha
  obtain ⟨hr,hm,hy,_⟩ := hw p hp.2 hb
  refine ⟨(k.trial_line ht hr hm hy).mpr (k.linked_point hn x),?_⟩
  intro h
  have hc : endCost s t i.1 i.2 p.1.1 p.1.2 ≤ B := by
    rcases h with h|h
    · exact h.trans hRB
    have aux {a b : ℝ} (ha : |a| ≤ R) (hb : |b| ≤ R) : a*b ≤ R*R :=
      (le_abs_self _).trans ((abs_mul _ _).le.trans (mul_le_mul ha hb (abs_nonneg _) hR.le))
    have hx' : |p.1.1| ≤ R := (norm_fst_le _).trans ((norm_fst_le p).trans hb)
    have hy' : |p.1.2| ≤ R := (norm_snd_le _).trans ((norm_fst_le p).trans hb)
    unfold endCost B
    change |fixedValue s t i.1 i.2 p.1.1 p.1.2 - k.scoreAt s t i.1 i.2 x| < ε/3 at hu
    linarith only [aux hx' hd.2.1,aux hy' hd.2.2.1,abs_lt.mp hu,abs_le.mp h,he]
  have hZ : ‖(scores s t i.1 i.2).2‖ ≤ B :=
    (norm_snd_le (both s ht i.1 i.2).2).trans ((norm_snd_le _).trans (hd.1.trans hRB))
  have h1 := hf' p hp (hb.trans hRB) hc
  have h2 := hs p hp (hb.trans hRB) hZ hc
  rw [k.zero_shape ht hp.2] at h2
  simp only [criterion,map_zero,inner_zero_right,zero_div,sub_zero,add_zero] at h2
  have h3 := (trial_likelihood s ht k.two hn hp hr).2
  rw [actualFixed_eq,add_assoc] at h3
  refine ⟨actualFixed s t i.1 i.2 p.1.1 p.1.2 + shapeGain s c t i.1 i.2
    (fitted ht k.two i.1 p),h3,?_⟩
  change |fixedValue s t i.1 i.2 p.1.1 p.1.2 - k.scoreAt s t i.1 i.2 x| < ε/3 at hu
  rw [abs_lt]
  constructor <;> linarith only [abs_lt.mp h1,abs_lt.mp h2,abs_lt.mp hu]

end Single
end Asymptotics.FKMLTransition
