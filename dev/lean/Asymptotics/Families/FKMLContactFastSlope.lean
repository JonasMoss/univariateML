module

public import Asymptotics.Families.FKMLContactFastScoreBounds
public import Asymptotics.Families.FKMLContactFastDistance
import Mathlib.Tactic

set_option linter.style.header false

/-! # Shape score expansion on a support of changing length

Issue #142. Take secants first in log probability, then in shape. The
coefficient of the distance error is bounded even at the open endpoint.
Only the coefficient of the shape increment needs averaging.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

abbrev Band := Icc (1/3:ℝ) 1

def slope (t x : ℝ) := Jb t x + Jx t x * (-Gb t x/Gx t x)

def coeff (x a c b u v : ℝ) := Jb a x + Jx b u * (-Gb c x/Gx b v)

variable {b t x y : ℝ}

theorem band_pos (hb : b ∈ Band) : 0 < b := by linarith [hb.1]

private theorem between (ht : t ∈ Band) (hb : b ∈ Band) : uIcc t b ⊆ Band :=
  fun _ h ↦ ⟨le_trans (le_min ht.1 hb.1) h.1,le_trans h.2 (max_le ht.2 hb.2)⟩

theorem secants (ht : t ∈ Band) (hb : b ∈ Band) :
    ∃ a ∈ uIcc t b, ∃ c ∈ uIcc t b, ∃ u ∈ uIcc x y, ∃ v ∈ uIcc x y,
      J b y - J t x = coeff x a c b u v * (b-t) + (Jx b u/Gx b v)*(G b y-G t x) := by
  have h := between ht hb
  obtain ⟨a,ha,h₁⟩ := segment (a:=t) (b:=b) (f:=fun w ↦ J w x) (g:=fun w ↦ Jb w x)
    (fun _ hw ↦ has_Jb (band_pos (h hw)) x)
  obtain ⟨c,hc,h₂⟩ := segment (a:=t) (b:=b) (f:=fun w ↦ G w x) (g:=fun w ↦ Gb w x)
    (fun _ hw ↦ has_Gb (band_pos (h hw)) x)
  obtain ⟨u,hu,h₃⟩ := segment (a:=x) (b:=y) (fun w _ ↦ has_Jx (band_pos hb) w)
  obtain ⟨v,hv,h₄⟩ := segment (a:=x) (b:=y) (fun w _ ↦ has_Gx (band_pos hb) w)
  refine ⟨a,ha,c,hc,u,hu,v,hv,?_⟩
  have h₀ : 0 < Gx b v := by linarith [Gx_lower hb v]
  rw [show G b y-G t x = Gx b v*(y-x) + Gb c x*(b-t) by linarith,coeff]
  field_simp
  linear_combination Gx b v * h₁ + Gx b v * h₃

theorem log_prob_change (ht : t ∈ Band) (hb : b ∈ Band) (hx : x ≤ 0) (y : ℝ) :
    |y-x| ≤ 3*(|G b y-G t x| + (|x|+2)*|b-t|) := by
  obtain ⟨c,hc,h₂⟩ := segment (a:=t) (b:=b) (f:=fun w ↦ G w x) (g:=fun w ↦ Gb w x)
    (fun _ hw ↦ has_Gb (band_pos (between ht hb hw)) x)
  obtain ⟨v,hv,h₄⟩ := segment (a:=x) (b:=y) (fun w _ ↦ has_Gx (band_pos hb) w)
  have h := abs_sub_le (G b y) (G t x) (G b x)
  rw [abs_sub_comm (G t x),h₂,h₄,abs_mul,abs_mul] at h
  linarith only [h,mul_le_mul_of_nonneg_right ((Gx_lower hb v).trans (le_abs_self _)) (abs_nonneg (y-x)),
    mul_le_mul_of_nonneg_right (Gb_bound (between ht hb hc) hx) (abs_nonneg (b-t))]

theorem coeff_bound :
    ∃ C > (0:ℝ), ∀ b ∈ Band, ∀ a ∈ Band, ∀ c ∈ Band, ∀ x ≤ (0:ℝ), ∀ u ≤ (0:ℝ), ∀ v : ℝ,
      |coeff x a c b u v| ≤ C*(1+x^2) ∧ |Jx b u / Gx b v| ≤ C := by
  obtain ⟨C,hC,h⟩ := J_bounds
  refine ⟨12*C,by positivity,?_⟩
  intro b hb a ha c hc x hx u hu v
  have h₀ : 0 < Gx b v := by linarith [Gx_lower hb v]
  have h₁ : |Jx b u / Gx b v| ≤ 3*C := by
    rw [abs_div,abs_of_pos h₀,div_le_iff₀ h₀]
    nlinarith [(h b hb u hu).1,Gx_lower hb v]
  refine ⟨?_,by linarith⟩
  rw [coeff,mul_div_left_comm]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_neg]
  apply (add_le_add (h a ha x hx).2 (mul_le_mul (Gb_bound hc hx) h₁
    (abs_nonneg _) (by positivity))).trans
  have h₂ : |x| ≤ 1+x^2 := by nlinarith [sq_nonneg (|x|-1),sq_abs x]
  nlinarith [mul_le_mul_of_nonneg_left h₂ hC.le,mul_nonneg hC.le (sq_nonneg x)]

end Asymptotics.FKMLContact.Fast
