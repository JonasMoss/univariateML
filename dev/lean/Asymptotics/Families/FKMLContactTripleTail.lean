module

public import Asymptotics.Families.FKMLContactTripleStep
public import Asymptotics.Families.FKMLContactTripleLeftBound
public import Asymptotics.Families.FKMLContactTripleRight
public import Asymptotics.Families.FKMLContactRegularShiftExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two tail bounds for a shifted contact sample, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

theorem shift_tail {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧ ∃ δ > (0:ℝ), δ ≤ 1/4 ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, u ≤ p → u ∉ core δ →
      ∀ z : V, ‖z‖ ≤ δ → shifted t z ∈ domain →
        (‖step z‖ * |w p| < 1 → |residual (trueParam 1 t) (step z) u| ≤ ‖z‖ ^ 2 * B p) ∧
        (0 < density (physical (trueParam 1 t) u) (move (trueParam 1 t) (step z)) →
          residual (trueParam 1 t) (step z) u ≤ ‖z‖ ^ 2 * B p) := by
  obtain ⟨w,B,hw,hw',hb,hi,hn,a,ha,H⟩ := shifted_right ht
  obtain ⟨C,hC,b,hb',L⟩ := left_bound ht
  obtain ⟨S,hS,hI,h⟩ := score_envelope ht
  let d := min (min a b) (1/4)
  refine ⟨w,fun p ↦ C+|S p|+9*B p,hw,hw',by fun_prop,
    ((integrable_const _).add (hI.integrable (by norm_num)).abs).add (hi.const_mul 9),
    fun p ↦ by have := hn p; positivity,d,by unfold d; positivity,min_le_right _ _,?_⟩
  intro p hp u hu hup hnot z hz hq
  obtain ⟨⟨hza,hzb⟩,hz'⟩ := show (‖z‖ ≤ a ∧ ‖z‖ ≤ b) ∧ ‖z‖ ≤ 1/4 by
    simpa only [d,le_min_iff] using hz
  have hn' := hn p
  by_cases hl : u < d
  · have h₁ := L u ⟨hu.1,hl.trans_le ((min_le_left _ _).trans (min_le_right a b))⟩ z hzb hq
    have h₂ := mul_le_mul (correction_bound hz').2
      ((h p hp u hu hup).2.trans (le_abs_self _)) (abs_nonneg _) (sq_nonneg _)
    have h₃ : |residual (trueParam 1 t) (step z) u| ≤ ‖z‖ ^ 2 * (C+|S p|+9*B p) := by
      unfold FKMLRegular.residual
      change |_ - ⟪scoreVector 1 t u,step z⟫| ≤ _
      rw [step_inner,← sub_sub]
      apply (abs_sub _ _).trans
      rw [abs_mul]
      linarith only [h₁,h₂,mul_nonneg (sq_nonneg ‖z‖) hn']
    exact ⟨fun _ ↦ h₃,fun _ ↦ (le_abs_self _).trans h₃⟩
  have hr : 1-u < a := by
    by_contra! hle
    exact hnot ⟨le_of_not_gt hl,by have : d ≤ a := (min_le_left _ _).trans (min_le_left _ _);linarith⟩
  have h₁ := H p hp u ⟨(lt_min (lt_min ha hb') (by norm_num : (0:ℝ)<1/4)).trans_le
    (le_of_not_gt hl),hu.2⟩ hup hr (step z) (by simp [step])
  have hs := (step_bounds hz').2.2
  have h₂ : ‖step z‖^2*B p ≤ ‖z‖^2*(C+|S p|+9*B p) := by
    have h₃ := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (norm_nonneg _) hs 2) hn'
    linarith only [h₃,mul_nonneg (sq_nonneg ‖z‖) (add_nonneg hC.le (abs_nonneg (S p)))]
  exact ⟨fun he ↦ (h₁.1 he).trans h₂,fun hf ↦
    (h₁.2 (by linarith) (by rw [move_step t (show 0 < 1+z 0 from hq.1)];exact hq) hf).trans h₂⟩

end Asymptotics.FKMLContact.Triple
