module

public import Asymptotics.Families.FKMLContactFreeJMove
public import Asymptotics.Families.FKMLContactGapMove
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-endpoint FKML score changes under opposite gap control, issue #142 -/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {t p v η : ℝ}

theorem J_gap_move (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) (hη : 0 ≤ η)
    (hsmall : |gap t 1 (1-v)-gap t 1 (1-p)| ≤ 1/8)
    (hrel : |gap t 1 (1-v)-gap t 1 (1-p)| ≤ η*gap t 1 (1-p)) :
    |J t v-J t p| ≤ 48000*(1+|log p|+|log (1-p)|+|log v|)*(|log v-log p|+η) := by
  let M := 1+|log p|+|log (1-p)|+|log v|
  have hM : 1 ≤ M := by
    unfold M
    linarith [abs_nonneg (log p),abs_nonneg (log (1-p)),abs_nonneg (log v)]
  have aux (h₁ : |log (1-v)-log (1-p)| ≤ 4) (h₂ : |log (1-v)-log (1-p)| ≤ 8*η) :
      |J t v-J t p| ≤ 48000*M*(|log v-log p|+η) := by
    have ha : |log (1-p)| ≤ M := by
      unfold M
      linarith [abs_nonneg (log p),abs_nonneg (log v)]
    have hb : |log (1-v)| ≤ 5*M := by
      linarith [abs_sub_abs_le_abs_sub (log (1-v)) (log (1-p))]
    apply (J_move ht hp hv).trans
    apply (mul_le_mul (show 1000*(M+|log (1-v)|) ≤ 6000*M by linarith)
      (show |log v-log p|+|log (1-v)-log (1-p)| ≤ 8*(|log v-log p|+η) by
        linarith [abs_nonneg (log v-log p)]) (by positivity) (by linarith)).trans_eq
    ring
  rcases le_or_gt η (1/2) with h|h
  · have hh := gap_log_move ht hp hv hη h hrel
    exact aux (by linarith) hh
  by_cases hr : 1/2 ≤ p ∧ 1/2 ≤ v
  · have hl : |log (1/2)| ≤ 1 := by
      rw [one_div,log_inv,abs_neg,abs_of_nonneg (log_nonneg (by norm_num))]
      exact (log_le_sub_one_of_pos (by norm_num : (0:ℝ)<2)).trans (by norm_num)
    have h₁ := J_right_bound ht (show p ∈ Ico (1/2:ℝ) 1 from ⟨hr.1,hp.2⟩)
    have h₂ := J_right_bound ht (show v ∈ Ico (1/2:ℝ) 1 from ⟨hr.2,hv.2⟩)
    apply (abs_sub _ _).trans
    change _ ≤ 48000*M*(|log v-log p|+η)
    have hh : 1/2 ≤ |log v-log p|+η := by linarith [abs_nonneg (log v-log p)]
    nlinarith [mul_le_mul hM hh (by norm_num) (by linarith)]
  have hd : |v-p| ≤ 1/4 := (gap_move ht hp hv).trans (by linarith)
  have hr' : 1/4 ≤ 1-v ∧ 1/4 ≤ 1-p := by
    push Not at hr
    rcases le_or_gt (1/2) p with h'|h'
    · constructor <;> linarith [hr h',(abs_le.mp hd).1]
    constructor <;> linarith [(abs_le.mp hd).2]
  have hh : |log (1-v)-log (1-p)| ≤ 2 := by
    apply (Fast.log_change (sub_pos.mpr hp.2) (sub_pos.mpr hv.2)).trans
    have hi : (1-p)⁻¹+(1-v)⁻¹ ≤ 8 := by
      exact (add_le_add (inv_anti₀ (by norm_num) hr'.2)
        (inv_anti₀ (by norm_num) hr'.1)).trans (by norm_num)
    rw [show 1-v-(1-p) = -(v-p) by ring,abs_neg]
    have := sub_pos.mpr hp.2
    have := sub_pos.mpr hv.2
    exact (mul_le_mul hd hi (by positivity) (by norm_num)).trans (by norm_num)
  exact aux (by linarith) (by linarith)

end Asymptotics.FKMLContact
