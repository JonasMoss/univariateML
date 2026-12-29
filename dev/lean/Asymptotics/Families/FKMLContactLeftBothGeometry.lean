module

public import Asymptotics.Families.FKMLContactGapBothPath
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local geometry of the FKML endpoint chart with both shapes free, issue #142 -/

public section
open Set
namespace Asymptotics.FKMLContact

theorem both_geometry {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ δ > (0:ℝ), ∀ a σ e H : ℝ,
      let d := |H|+|e|+|σ-1|+|a-1|
      let b := farShape t e H a σ
      d ≤ δ → b ∈ Ioo (1/3:ℝ) 1 ∧ t*σ/b ∈ Icc (1/2:ℝ) 2 ∧ |b-t| ≤ 32*d ∧
        H = t*e+t*σ*(1/a+1/b)-(1+t) ∧ 1/2 ≤ a ∧ σ ∈ Icc (1/2:ℝ) 2 := by
  refine ⟨(1-t)/256,by linarith [ht.2],?_⟩
  intro a σ e H d b hd
  have ht₀ : 0 < t := by linarith [ht.1]
  have hd₀ : 0 ≤ d := by unfold d; positivity
  have hd' : d ≤ 1/256 := by linarith
  have ha : 1/2 ≤ a := by
    unfold d at hd'
    linarith [neg_le_abs (a-1),abs_nonneg H,abs_nonneg e,abs_nonneg (σ-1)]
  have hσ : σ ∈ Icc (1/2:ℝ) 2 := by
    unfold d at hd'
    constructor <;> linarith [neg_le_abs (σ-1),le_abs_self (σ-1),
      abs_nonneg H,abs_nonneg e,abs_nonneg (a-1)]
  have ha₀ : 0 < a := by linarith
  have hσ₀ : 0 < σ := by linarith [hσ.1]
  have hx : |σ/a-1| ≤ 2*(|σ-1|+|a-1|) := by
    rw [div_sub_one ha₀.ne',abs_div,abs_of_pos ha₀,div_le_iff₀ ha₀]
    apply (abs_sub_le σ 1 a).trans
    rw [abs_sub_comm 1 a]
    linarith only [mul_le_mul_of_nonneg_left ha (by positivity : 0 ≤ |σ-1|+|a-1|)]
  let D := 1+H-t*(e+σ/a-1)
  have hD : |D-1| ≤ 2*d := by
    rw [show D-1 = H-t*(e+(σ/a-1)) by unfold D; ring]
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos ht₀]
    apply (add_le_add le_rfl ((mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans
      (abs_add_le _ _))).trans
    unfold d
    linarith [abs_nonneg H,abs_nonneg e]
  have hi : D ∈ Icc (1/2:ℝ) 2 := by
    constructor <;> linarith [(abs_le.mp hD).1,(abs_le.mp hD).2]
  have hD₀ : 0 < D := by linarith [hi.1]
  have heq : t*σ/b = D := by
    change t*σ/(t*σ/D) = D
    field_simp
  have hb : |b-t| ≤ 32*d := by
    rw [show b-t = t*(σ-D)/D by change t*σ/D-t = _; field_simp,
      abs_div,abs_of_pos hD₀,div_le_iff₀ hD₀,abs_mul,abs_of_pos ht₀]
    apply (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans
    apply (abs_sub_le σ 1 D).trans
    rw [abs_sub_comm 1 D]
    have hs : |σ-1| ≤ d := by
      unfold d
      linarith [abs_nonneg H,abs_nonneg e,abs_nonneg (a-1)]
    linarith only [hs,hD,hd₀,mul_le_mul_of_nonneg_left hi.1 hd₀]
  refine ⟨⟨by linarith [ht.1,(abs_le.mp hb).1],by linarith [ht.2,(abs_le.mp hb).2]⟩,
    heq.symm ▸ hi,hb,?_,ha,hσ⟩
  rw [mul_add (t*σ),← mul_div_assoc,← mul_div_assoc,mul_one,heq]
  unfold D
  ring

end Asymptotics.FKMLContact
