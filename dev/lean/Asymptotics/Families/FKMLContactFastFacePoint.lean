module

public import Asymptotics.Families.FKMLContactLeadingClearance
public import Asymptotics.Families.FKMLJointMovement
import all Asymptotics.Families.FKMLJointMovement
import all Asymptotics.Families.FKMLFractionalMean
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Directional FKML shape scores near a moving contact

With the other endpoint fixed, moving the contact only changes the
left term of the log odds. At a minimum arbitrarily near contact,
the score for increasing the shape stays bounded from below.

## Deviations
These bounds concern positive shapes strictly below contact. They
are used only at slack maximizers.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {a b p x y z L M A : ℝ}

private theorem lower (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) (hp' : p ≤ 1/2) : -33 ≤ component a b p := by
  have ha₀ : 0 < a := by linarith [ha.1]
  have h₀ := hp.1
  have h₁ := sub_pos.mpr hp.2
  have hz := rpow_le_one h₀.le hp.2.le ha₀.le
  have hn := FKMLJoint.numerator_wide ha hb hp
  have hn' : numerator a b p ≤ 5 := by
    have hx := Real.log_le_sub_one_of_pos (inv_pos.mpr (rpow_pos_of_pos h₀ a))
    rw [log_inv,log_rpow h₀] at hx
    have h := mul_le_mul_of_nonneg_right hx (rpow_pos_of_pos h₀ a).le
    rw [sub_mul,inv_mul_cancel₀ (rpow_pos_of_pos h₀ a).ne'] at h
    have he := hn.2.1
    rw [abs_of_neg (log_neg h₀ hp.2)] at he
    have hpos := mul_nonneg (neg_nonneg.mpr (log_neg h₀ hp.2).le) (rpow_pos_of_pos h₀ a).le
    nlinarith [mul_le_mul_of_nonneg_right ha.1.le hpos,rpow_pos_of_pos h₀ a]
  have hr : (1-p)^(-b) ≤ 2 := by
    refine le_trans (rpow_le_rpow_of_exponent_ge h₁ (sub_le_self _ h₀.le)
      (show -1 ≤ -b by linarith [hb.2])) ?_
    rw [rpow_neg_one,inv_le_comm₀ h₁ (by norm_num)]
    linarith
  let D := p^(a-1)+(1-p)^(b-1)
  have hd : 0 < D := by unfold D; positivity
  have hy := term_bound (D:=D) ⟨by linarith [hb.1],hb.2⟩ h₁
    (le_add_of_nonneg_left (by positivity))
  have hs : -6 ≤ FKMLFractionalDensity.score a b p := by
    unfold FKMLFractionalDensity.score
    rw [le_div_iff₀ (by positivity : 0 < a * D^2)]
    have h := hy.trans (mul_le_mul_of_nonneg_left hr (sq_nonneg D))
    have hw := mul_nonneg (sub_nonneg.mpr ha.2.le) (rpow_pos_of_pos h₀ (a-2)).le
    linarith [mul_le_mul_of_nonneg_right ha.1.le (sq_nonneg D)]
  have hf : -3 ≤ -b/(a*(a+b)) := by
    have hb₀ : 0 < b := by linarith [hb.1]
    rw [le_div_iff₀ (by positivity)]
    nlinarith [ha.1,hb.1]
  have hw := mul_nonpos_of_nonneg_of_nonpos (by positivity : 0 ≤ p^(a-1)/D)
    (log_neg h₀ hp.2).le
  unfold component
  linarith [mul_le_mul_of_nonneg_left hs hn.1]

def directional (k : ℝ) (u : Pair) := u.1 + k*u.2

private theorem at_min (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) (hp' : p ≤ 1/2) {k : ℝ} (hk : |k| ≤ 4) :
    -200 ≤ directional k (FKMLJoint.score a b p) := by
  have h₁ := sub_pos.mpr hp.2
  have h₂ := sub_lt_self 1 hp.1
  have h := FKMLJoint.component_bound_wide hb ha ⟨h₁,h₂⟩
  have hx := Real.log_le_sub_one_of_pos (inv_pos.mpr h₁)
  rw [log_inv] at hx
  have hl : |log (1-p)| ≤ 1 := by
    rw [abs_of_neg (log_neg h₁ h₂)]
    have hu : (1-p)⁻¹ ≤ 2 := by rw [inv_le_comm₀ h₁ (by norm_num)]; linarith
    linarith
  have hh := mul_le_mul hk h (abs_nonneg _) (by norm_num)
  rw [← abs_mul] at hh
  simp only [directional,FKMLJoint.score]
  linarith [(abs_le.mp hh).1,lower ha hb hp hp']

private theorem odds_motion (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) {u : ℝ} (hu : u ∈ Ioo (0:ℝ) 1)
    {k : ℝ} (hk : |k| ≤ 4) :
    |directional k (FKMLJoint.score a b u)-directional k (FKMLJoint.score a b p)| ≤
      60000*(1+FKMLJoint.logs p+FKMLJoint.logs u)*|FKMLJoint.odds a b u-FKMLJoint.odds a b p| := by
  have hc {a b : ℝ} (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) : FKMLJoint.control a b :=
    fun p hp ↦ ⟨FKMLJoint.component_quantile_diff ha hb hp,FKMLJoint.component_quantile_bound ha hb hp⟩
  have h₁ := FKMLJoint.compare_both ha hb (hc ha hb) hp hu
  have h₂ := FKMLJoint.compare_both hb ha (hc hb ha)
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩ ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have hh := mul_le_mul hk h₂ (abs_nonneg _) (by norm_num)
  rw [← abs_mul] at hh
  simp only [FKMLJoint.logs,FKMLJoint.odds,sub_sub_cancel] at h₁ hh ⊢
  rw [show log (gap b a (1-u)) - log (gap a b u) -
    (log (gap b a (1-p)) - log (gap a b p)) =
    -(log (gap a b u) - log (gap b a (1-u)) - (log (gap a b p) - log (gap b a (1-p)))) by ring,
    abs_neg] at hh
  simp only [directional,FKMLJoint.score,abs_le] at h₁ hh ⊢
  constructor <;> linarith

private theorem half_shape : (1/2:ℝ) ∈ ShapeRange := by constructor <;> norm_num

private theorem add_half (x y : ℝ) : x+y = x+(1/2:ℝ)/(1/2)*y := by norm_num

def slopeTerm (a b k x y : ℝ) :=
  directional k (FKMLJoint.score a b (trialProb (x+y) x a b))

private theorem logs_bound (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hA : 1 ≤ A) (hx : 0 < x) (hy : 0 < y) (hl : x+y ≤ 6)
    (hx' : -2*A ≤ log x) (hy' : -2*A ≤ log y) :
    FKMLJoint.logs (trialProb (x+y) x a b) ≤ 72*A := by
  exact (FKMLJoint.trial_log_bound half_shape half_shape ha hb hx hy
    (add_half x y) hl).trans (by linarith)

theorem min_change (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    {k : ℝ} (hk : |k| ≤ 4) (hA : 1 ≤ A) (hx : 0 < x) (hy : 0 < y) (hl : x+y ≤ 6)
    (hx' : -2*A ≤ log x) (hy' : -2*A ≤ log y) (hz : z ∈ Ioc (0:ℝ) (1/16))
    (hL : 1/2 ≤ z+y) : slopeTerm a b k x y - slopeTerm a b k z y ≤ 5000*A := by
  let p := trialProb (z+y) z a b
  obtain ⟨hp,he,_⟩ := FKMLJoint.trial_gaps half_shape half_shape ha hb hz.1 hy (add_half z y)
  have hp' : p ≤ 1/2 := by
    have ha₀ : 0 < a := by linarith [ha.1]
    have hb₀ : 0 < b := by linarith [hb.1]
    have hh := power_le_gap ha₀ (show b ∈ Icc (-1:ℝ) 1 from ⟨by linarith,hb.2.le⟩)
      ⟨hp.1.le,hp.2⟩
    have hh' := rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ha.2.le
    rw [rpow_one] at hh'
    apply (hh'.trans hh).trans
    rw [he,div_le_iff₀ (by linarith)]
    have h := (div_le_iff₀ hb₀).mpr (show a ≤ 3*b by linarith [ha.2,hb.1])
    nlinarith [hz.1,hz.2]
  let u := trialProb (x+y) x a b
  have hu := (FKMLJoint.trial_gaps half_shape half_shape ha hb hx hy (add_half x y)).1
  have hh := logs_bound ha hb hA hx hy hl hx' hy'
  have h₁ := FKMLJoint.component_bound_wide ha hb hu
  have h₂ := FKMLJoint.component_bound_wide hb ha ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have h₃ := mul_le_mul hk h₂ (abs_nonneg _) (by norm_num)
  rw [← abs_mul] at h₃
  have h₄ := at_min ha hb hp hp' hk
  change directional k (FKMLJoint.score a b u) - directional k (FKMLJoint.score a b p) ≤ _
  change FKMLJoint.logs u ≤ 72*A at hh
  unfold FKMLJoint.logs at hh
  have hg : directional k (FKMLJoint.score a b u) ≤ 4800*A := by
    simp only [directional,FKMLJoint.score]
    change |component a b u| ≤ 21+10*|log u| at h₁
    change |k * component b a (1-u)| ≤ _ at h₃
    linarith [(abs_le.mp h₁).2,(abs_le.mp h₃).2,abs_nonneg (log u)]
  linarith

theorem nonmin_change (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    {k : ℝ} (hk : |k| ≤ 4) (hA : 1 ≤ A) (hx : 0 < x) (hy : 0 < y) (hz : 0 < z)
    (hl : x+y ≤ 6) (hm : z+y ≤ 6) (hx' : -2*A ≤ log x) (hy' : -2*A ≤ log y)
    (hz' : -2*A ≤ log z) {g d : ℝ} (hg : 0 < g) (hg₁ : g ≤ x) (hg₂ : g ≤ z)
    (hd : |x-z| ≤ d) :
    slopeTerm a b k x y - slopeTerm a b k z y ≤ (18000000*A*d)*g⁻¹ := by
  have hx₀ := FKMLJoint.trial_gaps half_shape half_shape ha hb hx hy (add_half x y)
  have hz₀ := FKMLJoint.trial_gaps half_shape half_shape ha hb hz hy (add_half z y)
  have hh := odds_motion ha hb hz₀.1 hx₀.1 hk
  rw [FKMLJoint.odds_eq half_shape half_shape ha hb hx hy (add_half x y),
    FKMLJoint.odds_eq half_shape half_shape ha hb hz hy (add_half z y),
    sub_sub_sub_cancel_right,add_sub_add_left_eq_sub] at hh
  have h₁ := logs_bound ha hb hA hx hy hl hx' hy'
  have h₂ := logs_bound ha hb hA hz hy hm hz' hy'
  have h₃ : |log x-log z| ≤ d*(2*g⁻¹) := by
    refine (FKMLJoint.log_change hx hz).trans ?_
    apply mul_le_mul hd _ (by positivity) ((abs_nonneg _).trans hd)
    linarith [inv_anti₀ hg hg₁,inv_anti₀ hg hg₂]
  refine (le_abs_self _).trans (hh.trans ?_)
  exact (mul_le_mul (by linarith : 60000*(1+FKMLJoint.logs (trialProb (z+y) z a b)+
    FKMLJoint.logs (trialProb (x+y) x a b)) ≤ 9000000*A) h₃ (abs_nonneg _)
      (by linarith)).trans_eq (by ring)

end FastFace
end Asymptotics.FKMLContact
