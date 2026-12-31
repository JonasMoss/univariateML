module

public import Asymptotics.Families.FKMLContactLeftBothArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # From radial FKML score derivatives to the shape gradient, issue #142 -/

public section
noncomputable section
open Real Set Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact.Both

variable {t η : ℝ} {x Z : Pair}

theorem shape_gradient {G : Pair → Pair} (h₀ : ‖G 0 - Z‖ ≤ η)
    (hD : ∀ a ∈ Icc (0:ℝ) 1, ∃ D : Pair, HasDerivAt (fun b : ℝ ↦ G (b • x)) D a ∧
      ‖D + fisher t x‖ ≤ η*‖x‖) :
    ‖G x - (Z - fisher t x)‖ ≤ η*(1+‖x‖) := by
  choose! D hd hb using hD
  let f : ℝ → Pair := fun b ↦ G (b • x) + b • fisher t x
  have hf (a : ℝ) (ha : a ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt f (D a + fisher t x) (Icc (0:ℝ) 1) a := by
    simpa only [f,one_smul] using!
      ((hd a ha).add ((hasDerivAt_id' a).smul_const (fisher t x))).hasDerivWithinAt
  have h := norm_image_sub_le_of_norm_deriv_le_segment_01' hf
    (fun a ha ↦ hb a (Ico_subset_Icc_self ha))
  simp only [f,one_smul,zero_smul,add_zero] at h
  rw [sub_sub_eq_add_sub,mul_add,mul_one,add_comm η]
  exact (norm_sub_le_norm_sub_add_norm_sub _ (G 0) _).trans (add_le_add h h₀)

theorem hessian_pair {v w : Pair}
    (hv : ‖v + fisher t (1,0)‖ ≤ η/2) (hw : ‖w + fisher t (0,1)‖ ≤ η/2) (x : Pair) :
    ‖x.1 • v + x.2 • w + fisher t x‖ ≤ η*‖x‖ := by
  have he : x.1 • v + x.2 • w + fisher t x =
      x.1 • (v + fisher t (1,0)) + x.2 • (w + fisher t (0,1)) := by
    ext <;> simp [fisher] <;> ring
  rw [he]
  apply (norm_add_le _ _).trans
  rw [norm_smul,norm_smul,Prod.norm_def x]
  apply (add_le_add (mul_le_mul (le_max_left _ ‖x.2‖) hv (norm_nonneg _)
      ((norm_nonneg _).trans (le_max_left _ _)))
    (mul_le_mul (le_max_right ‖x.1‖ _) hw (norm_nonneg _)
      ((norm_nonneg _).trans (le_max_right _ _)))).trans_eq
  ring

end Asymptotics.FKMLContact.Both
