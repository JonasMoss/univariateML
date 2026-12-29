module

public import Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Logarithmic distance along the contact profile

Issue #142. Normalize distance by the length of the fitted support.
In log probability the derivative is bounded below by the moving shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

def G (b x : ℝ) := b*x + log (1+b*exp ((1-b)*x)) - log (1+b)
def Gx (b x : ℝ) := b + (1-b)*(b*exp ((1-b)*x))/(1+b*exp ((1-b)*x))
def Gb (b x : ℝ) := (x+exp ((1-b)*x))/(1+b*exp ((1-b)*x)) - 1/(1+b)

variable {b t x p : ℝ}

theorem gap_one (b p : ℝ) : gap b 1 p = p^b + b*p := by
  simp [gap,FKMLWindows.opposite]

theorem gap_pos (hb : 0 < b) (hp : 0 < p) : 0 < gap b 1 p := by
  rw [gap_one]; positivity

theorem G_eq (hb : 0 < b) (hp : 0 < p) :
    G b (log p) = log (gap b 1 p) - log (1+b) := by
  have he : gap b 1 p = exp (b*log p)*(1+b*exp ((1-b)*log p)) := by
    rw [gap_one,mul_add,mul_one,← mul_assoc,mul_right_comm,← exp_add,
      show b*log p+(1-b)*log p = log p by ring,exp_log hp,
      rpow_def_of_pos hp,mul_comm b (log p),mul_comm b p]
  rw [G,he,log_mul (by positivity) (by positivity),log_exp]

theorem has_Gx (hb : 0 < b) (x : ℝ) : HasDerivAt (G b) (Gx b x) x := by
  have h := ((((hasDerivAt_id' x).const_mul (1-b)).exp.const_mul b).const_add 1).log
    (by simp; positivity)
  convert (((hasDerivAt_id' x).const_mul b).add h).sub_const (log (1+b)) using 1
  · rfl
  simp [Gx]
  ring

theorem has_Gb (hb : 0 < b) (x : ℝ) : HasDerivAt (fun a ↦ G a x) (Gb b x) b := by
  have h := (((hasDerivAt_id' b).mul (((hasDerivAt_id' b).const_sub 1).mul_const x).exp).const_add 1).log
    (by simp; positivity)
  have h' := ((hasDerivAt_id' b).const_add 1).log (by simp; positivity)
  convert (((hasDerivAt_id' b).mul_const x).add h).sub h' using 1
  · rfl
  simp [Gb]
  field_simp
  ring

theorem Gx_continuous {q : ℝ × ℝ} (hq : 0 < q.1) :
    ContinuousAt (fun y : ℝ × ℝ ↦ Gx y.1 y.2) q := by
  unfold Gx; fun_prop (disch := positivity)

theorem Gb_continuous {q : ℝ × ℝ} (hq : 0 < q.1) :
    ContinuousAt (fun y : ℝ × ℝ ↦ Gb y.1 y.2) q := by
  unfold Gb; fun_prop (disch := positivity)

theorem Gx_lower (hb : b ∈ Icc (1/3:ℝ) 1) (x : ℝ) : 1/3 ≤ Gx b x := by
  have h := sub_nonneg.mpr hb.2
  have h' : 0 < b := by linarith [hb.1]
  exact hb.1.trans (le_add_of_nonneg_right (by positivity))

theorem Gb_bound (hb : b ∈ Icc (1/3:ℝ) 1) (hx : x ≤ 0) : |Gb b x| ≤ |x|+2 := by
  have h := sub_nonneg.mpr hb.2
  have h' : 0 < b := by linarith [hb.1]
  have he := exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos h hx)
  unfold Gb
  apply (abs_sub _ _).trans
  rw [abs_div,abs_div,abs_of_pos (show 0 < 1+b*exp ((1-b)*x) by positivity),
    abs_of_pos (show 0 < 1+b by positivity),abs_one]
  have ha := abs_add_le x (exp ((1-b)*x))
  rw [abs_of_pos (exp_pos _)] at ha
  exact (add_le_add (div_le_self (abs_nonneg _) (by simp; positivity))
    (div_le_self zero_le_one (by linarith))).trans (by linarith)

theorem segment {f g : ℝ → ℝ} {a b : ℝ} (h : ∀ y ∈ uIcc a b, HasDerivAt f (g y) y) :
    ∃ y ∈ uIcc a b, f b - f a = g y * (b-a) := by
  have aux (a b : ℝ) (hab : a < b) (hd : ∀ y ∈ Icc a b, HasDerivAt f (g y) y) :
      ∃ y ∈ Icc a b, f b - f a = g y * (b-a) := by
    obtain ⟨y,hy,he⟩ := exists_hasDerivAt_eq_slope f g hab
      (fun y hy ↦ (hd y hy).continuousAt.continuousWithinAt)
      (fun y hy ↦ hd y (Ioo_subset_Icc_self hy))
    exact ⟨y,Ioo_subset_Icc_self hy,(eq_div_iff (sub_pos.mpr hab).ne').mp he |>.symm⟩
  rcases lt_trichotomy a b with hab|hab|hab
  · rw [uIcc_of_le hab.le] at *
    exact aux _ _ hab h
  · subst b; exact ⟨a,left_mem_uIcc,by simp⟩
  rw [uIcc_comm,uIcc_of_le hab.le] at *
  obtain ⟨y,hy,he⟩ := aux _ _ hab h
  exact ⟨y,hy,by linarith⟩

end Asymptotics.FKMLContact.Fast
