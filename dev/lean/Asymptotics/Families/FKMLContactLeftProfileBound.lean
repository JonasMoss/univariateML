module

public import Asymptotics.Families.FKMLContactLeftProfileParts
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability in the left shape of both FKML profile scores, issue #142 -/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {a t p : ℝ} (ha : a ∈ Icc (1/2:ℝ) 1) (ht : t ∈ Ico (1/2:ℝ) 1)
  (hp : p ∈ Ioo (0:ℝ) 1)

include ha hp in
private theorem main_change (t : ℝ) {b : ℝ} (hb : |b-1| ≤ 2*(1-a)) :
    |log p * (b*(p^(a-1)*displacement a t p) - displacement 1 t p)| ≤
      |log p| * (2*(1-a)+(1-a)*|log p|) := by
  obtain ⟨h₁,h₂⟩ := Profile.displacement_bound ha hp t
  rw [abs_mul]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  rw [show b*(p^(a-1)*displacement a t p) - displacement 1 t p =
    (b-1)*(p^(a-1)*displacement a t p) + (p^(a-1)*displacement a t p - displacement 1 t p) by ring]
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  exact add_le_add ((mul_le_of_le_one_right (abs_nonneg _) h₁).trans hb) h₂

include ha ht hp in
private theorem scale_change :
    |tail t (1-p)*(locationScore a t p - locationScore 1 t p)| ≤ 18*(1-a) := by
  have hy := sub_pos.mpr hp.2
  have ht0 : 0 < t := by linarith [ht.1]
  have ha' := self_le_rpow_of_le_one hp.1.le hp.2.le ha.2
  have h₁ := self_le_rpow_of_le_one hy.le (sub_le_self _ hp.1.le) ht.2.le
  have h₂ := rpow_le_one hy.le (sub_le_self _ hp.1.le) ht0.le
  have h : |tail t (1-p)| ≤ 2*p^a := by
    rw [tail,ite_eq_right ht0.ne',abs_of_nonneg (div_nonneg (sub_nonneg.mpr h₂) ht0.le),
      div_le_iff₀ ht0]
    linarith only [h₁,ha',mul_le_mul_of_nonneg_left ht.1 (rpow_pos_of_pos hp.1 a).le]
  rw [abs_mul]
  apply (mul_le_mul_of_nonneg_right h (abs_nonneg _)).trans
  linarith only [(Profile.location_change ha ht hp).1]

include ha ht hp in
theorem left_profile_bound_log (L : Bool) :
    |profiled L t a p - profiled L t 1 p| ≤ 100*(1-a)*(1+|log p|^2) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have ht0 : 0 < t := by linarith [ht.1]
  have hh := sub_nonneg.mpr ha.2
  have hlog := abs_nonneg (log p)
  have hw := mul_le_mul_of_nonneg_left (show |log p| ≤ 1+|log p|^2 by
    nlinarith [sq_nonneg (1-|log p|)]) hh
  have hsq := mul_nonneg hh (sq_nonneg |log p|)
  obtain ⟨_,hX,hY⟩ := Profile.location_change ha ht hp
  let X := p^a * locationScore a t p
  let Y := p * locationScore 1 t p
  let U := p^(a-1)*displacement a t p
  let V := displacement 1 t p
  cases L
  · have hb := main_change ha hp t (b:=a) (by rw [abs_le]; constructor <;> linarith [ha.2])
    rw [show profiled false t a p - profiled false t 1 p =
      tail t (1-p)*(locationScore a t p - locationScore 1 t p) +
      log p * (X-Y) + log p * (a*U-V) by
        rw [profiled_false ha0 hp,profiled_false one_pos hp]
        simp only [X,Y,U,V,rpow_one,sub_self,rpow_zero]
        ring]
    apply (abs_add_le _ _).trans
    apply (add_le_add ((abs_add_le _ _).trans (add_le_add (scale_change ha ht hp) le_rfl)) hb).trans
    rw [abs_mul]
    unfold X Y
    linarith only [hh,hw,hsq,mul_le_mul_of_nonneg_left hX hlog]
  have hb := main_change ha hp t (b:=a^2) (by
    rw [abs_le]; constructor <;> nlinarith [ha.2])
  have hA : |a*log p * (X-Y)| ≤ |log p| * (13*(1-a)) := by
    rw [abs_mul,abs_mul,abs_of_pos ha0]
    exact mul_le_mul (mul_le_of_le_one_left hlog ha.2) hX (abs_nonneg _) hlog
  have hB : |(1-a)*log p * Y| ≤ (1-a)*4 := by
    unfold Y
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg hh,abs_of_pos hp.1]
    linarith only [mul_le_mul_of_nonneg_left hY hh]
  rw [show profiled true t a p - profiled true t 1 p =
    ((X-Y) - a*log p*(X-Y) + (1-a)*log p*Y - log p*(a^2*U-V))/t by
      rw [profiled_true ha0 hp,profiled_true one_pos hp]
      simp only [X,Y,U,V,rpow_one,sub_self,rpow_zero]
      ring]
  rw [abs_div,abs_of_pos ht0,div_le_iff₀ ht0]
  apply (abs_sub _ _).trans
  apply (add_le_add ((abs_add_le _ _).trans
    (add_le_add ((abs_sub _ _).trans (add_le_add hX hA)) hB)) hb).trans
  linarith only [hh,hw,hsq,mul_le_mul_of_nonneg_left ht.1
    (show 0 ≤ 100*(1-a)*(1+|log p|^2) by positivity)]

theorem left_profile_bound (L : Bool) {a t p : ℝ}
    (ha : a ∈ Icc (1/2:ℝ) 1) (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    |profiled L t a p - profiled L t 1 p| ≤ 100*(1-a)*(1+|log p|^2+(1-p)^(-t)) := by
  apply (left_profile_bound_log ha ht hp L).trans
  have hh := sub_nonneg.mpr ha.2
  have hy := sub_pos.mpr hp.2
  exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (by positivity)

end Asymptotics.FKMLContact
