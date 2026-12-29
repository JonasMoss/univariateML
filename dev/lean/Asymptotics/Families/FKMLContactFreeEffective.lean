module

public import Asymptotics.Families.FKMLFractionalTail
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Effective scale at a free FKML contact, issue #142

Replacing the contact shape by one and matching the opposite gap
increases scale but cannot increase the total support length.
-/

@[expose] public section
noncomputable section
open Real Set Asymptotics.FKMLFractional Asymptotics.FKMLWindows
namespace Asymptotics.FKMLContact

def effective (a b σ u : ℝ) := σ*gap b a u/gap b 1 u

theorem effective_bounds {a b σ u : ℝ} (hb : b ∈ Ico (1/3:ℝ) 1)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hσ : σ ∈ Icc (1/2:ℝ) 2) (hu : u ∈ Ioo (0:ℝ) 1) :
    let S := effective a b σ u
    σ ≤ S ∧ S*(1+1/b) ≤ σ*(1/a+1/b) ∧ |S-σ| ≤ 4*(1-a) ∧ S*gap b 1 u = σ*gap b a u := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hs0 : 0 < σ := by linarith [hσ.1]
  have h₁ := (opposite_bounds (by linarith : -1 ≤ a) ha.2 hu.1.le hu.2).1
  have h₂ : opposite a u ≤ u/a := by
    rw [opposite,ite_eq_right ha0.ne']
    have h := self_le_rpow_of_le_one (sub_pos.mpr hu.2).le (sub_le_self 1 hu.1.le) ha.2
    exact div_le_div_of_nonneg_right (by linarith) ha0.le
  have h₃ := self_le_rpow_of_le_one hu.1.le hu.2.le hb.2.le
  have h₄ : gap b 1 u = u^b+b*u := by simp [gap,opposite]
  have hg : 0 < gap b 1 u := by rw [h₄]; have := hu.1; positivity
  let S := effective a b σ u
  have hs : σ ≤ S := by
    apply (le_div_iff₀ hg).mpr
    apply mul_le_mul_of_nonneg_left _ hs0.le
    rw [h₄,gap]
    exact add_le_add_right (mul_le_mul_of_nonneg_left h₁ hb0.le) _
  have hl : S*(1+1/b) ≤ σ*(1/a+1/b) := by
    unfold S effective
    rw [div_mul_eq_mul_div,div_le_iff₀ hg,mul_assoc,mul_assoc]
    apply mul_le_mul_of_nonneg_left _ hs0.le
    rw [h₄,gap]
    have hu' := mul_le_mul_of_nonneg_right
      (add_le_add_right (mul_le_mul_of_nonneg_left h₂ hb0.le) (u^b))
      (by positivity : 0 ≤ 1+1/b)
    apply hu'.trans
    field_simp
    nlinarith only [mul_nonneg (mul_nonneg hb0.le (sub_nonneg.mpr ha.2)) (sub_nonneg.mpr h₃)]
  refine ⟨hs,hl,?_,div_mul_cancel₀ _ hg.ne'⟩
  change |S-σ| ≤ _
  rw [abs_of_nonneg (sub_nonneg.mpr hs)]
  have hsa : S-σ ≤ σ/a-σ := by
    rw [mul_add,mul_add,mul_one,← mul_div_assoc σ 1 a, mul_one] at hl
    linarith [mul_le_mul_of_nonneg_right hs (by positivity : 0 ≤ 1/b)]
  apply hsa.trans
  field_simp
  nlinarith [mul_nonneg (show 0 ≤ 4*a-σ by linarith [ha.1,hσ.2]) (sub_nonneg.mpr ha.2)]

end Asymptotics.FKMLContact
