module

public import Asymptotics.Families.FKMLContactRegularVectorInfo
public import Asymptotics.Families.FKMLContactGapVector
import all Asymptotics.Face.Comparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability of the regular FKML contact cost, issue #142 -/

public section
noncomputable section
open Set
namespace Asymptotics.FKMLContact.Vector

theorem cost_change {t R ε : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ Z x y : V, ‖Z‖ ≤ R → ‖x-y‖ ≤ δ →
      |cost t Z x - cost t Z y| ≤ ε*(1+‖x‖^2) := by
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) (info t)
  have hJ : 0 < ‖J‖+R := by positivity
  refine ⟨min 1 (ε/(‖J‖+R)),by positivity,?_⟩
  intro Z x y hZ hxy
  obtain ⟨h₁,h₂⟩ := le_min_iff.mp hxy
  have hy : ‖y‖ ≤ 1+‖x‖ := by
    apply (norm_le_norm_sub_add y x).trans
    rw [norm_sub_rev]
    exact add_le_add_left h₁ _
  have hnorm : ‖J‖*(‖x‖+‖y‖)/2+‖Z‖ ≤ (‖J‖+R)*(1+‖x‖^2) := by
    have hx : (‖x‖+‖y‖)/2 ≤ 1+‖x‖^2 := by nlinarith [sq_nonneg (‖x‖-1/2)]
    linarith only [mul_le_mul_of_nonneg_left hx (norm_nonneg J),hZ,
      mul_nonneg hR.le (sq_nonneg ‖x‖)]
  rw [cost_eq (moments ht),cost_eq (moments ht)]
  apply (Face.criterion_difference_le J Z x y).trans
  apply (mul_le_mul hnorm h₂ (norm_nonneg _) (by positivity)).trans_eq
  field_simp

end Asymptotics.FKMLContact.Vector
