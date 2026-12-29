module

public import Asymptotics.Families.FKMLContactVectorWindow
public import Asymptotics.Families.FKMLContactLeftVectorBound
public import Asymptotics.Families.FKMLContactVectorRight
import all Asymptotics.Families.FKMLJointScore
public import Asymptotics.Families.FKMLContactRegularShiftExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two tail bounds for a shifted contact sample, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

theorem shift_tail {t R : ℝ} (hR : 0 < R) (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧ ∃ δ > (0:ℝ), δ ≤ 1/4 ∧
      ∀ n : ℕ, 0 < n → ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, u ≤ p → (n:ℝ)^(-2:ℝ) ≤ u →
      p-u ≤ R/n → u ∉ core δ →
      ∀ z : V, ‖z‖ ≤ δ → ‖z‖*(1+2*log (n:ℝ)) ≤ δ → shifted t z ∈ domain →
        (‖step z‖ * |w p| < 1 → |residual (trueParam 1 t) (step z) u| ≤ ‖z‖ ^ 2 * B p) ∧
        (0 < density (physical (trueParam 1 t) u) (move (trueParam 1 t) (step z)) →
          residual (trueParam 1 t) (step z) u ≤ ‖z‖ ^ 2 * B p) := by
  obtain ⟨w,B,hw,hw',hb,hi,hn,a,ha,H⟩ := shifted_right ht
  obtain ⟨C,hC,b,hb',L⟩ := left_bound t
  let S := fun p ↦ 1+2*|log p|+2*|log (1+R)|
  have hiS : MemLp S 2 unitLaw := ((memLp_const (1:ℝ)).add
    (FKMLJoint.log_memLp.abs.const_mul 2)).add (memLp_const _)
  let d := min (min a b) (1/4)
  refine ⟨w,fun p ↦ C*S p^2+16*B p,hw,hw',by unfold S; fun_prop,
    (hiS.integrable_sq.const_mul C).add (hi.const_mul 16),
    fun p ↦ by have := hn p; positivity,d,by unfold d; positivity,min_le_right _ _,?_⟩
  intro n hn₀ p hp u hu hup hmin hm hnot z hz hzlog hq
  have hz' := hz.trans (show d ≤ 1/4 from min_le_right _ _)
  have hn' := hn p
  obtain ⟨hu₀,hl₁,hl₂⟩ := shifted_log hR hn₀ hp hu hmin hm
  by_cases hl : u < d
  · have hz'': ‖z‖*(1+|log u|) ≤ b :=
      (mul_le_mul_of_nonneg_left (add_le_add le_rfl hl₁) (norm_nonneg z)).trans
        (hzlog.trans ((min_le_left _ _).trans (min_le_right a b)))
    have h₁ := L u ⟨hu₀,hl.trans_le ((min_le_left _ _).trans (min_le_right a b))⟩ z hz''
    have h₂ : 1+|log u| ≤ S p := by unfold S; linarith
    have h₃ := h₁.trans (mul_le_mul_of_nonneg_left
      ((mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) h₂ 2) hC.le).trans
        (le_add_of_nonneg_right (show 0 ≤ 16*B p by positivity))) (sq_nonneg ‖z‖))
    exact ⟨fun _ ↦ h₃,fun _ ↦ (le_abs_self _).trans h₃⟩
  have hr : 1-u < a := by
    by_contra! hle
    exact hnot ⟨le_of_not_gt hl,by have : d ≤ a := (min_le_left _ _).trans (min_le_left _ _);linarith⟩
  have h₁ := H p hp u ⟨hu₀,hu.2⟩ hup hr (step z)
  have hs := (step_bounds hz').2.2
  have h₂ : ‖step z‖^2*B p ≤ ‖z‖^2*(C*S p^2+16*B p) := by
    have h₃ := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (norm_nonneg _) hs 2) hn'
    linarith only [h₃,mul_nonneg (sq_nonneg ‖z‖) (mul_nonneg hC.le (sq_nonneg (S p)))]
  exact ⟨fun he ↦ (h₁.1 he).trans h₂,fun hf ↦
    (h₁.2 (by linarith) (by rw [move_step t (show 0 < 1+z 0 from hq.1)];exact hq) hf).trans h₂⟩

end Asymptotics.FKMLContact.Vector
