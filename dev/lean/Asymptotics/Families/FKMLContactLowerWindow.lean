module

public import Asymptotics.Families.FKMLContactLowerTail
public import Asymptotics.Families.FKMLContactRegularShiftExpansion
public import Asymptotics.Families.FKMLContactGapShiftCost
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact lower binding after shifting a contact sample

For a negative normalized score bounded away from zero, every
sufficiently small positive step loses to zero. The linear error
is bounded by a constant times the unscaled step, so it is dominated
by the score uniformly down to arbitrarily small steps.

## Deviations
Canonical left contact with opposite shape minus one. The shift and
the score changes must obey the displayed bounds on a bounded window
for the scaled minimum. No assertion is made at exactly zero score.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Regular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {R η : ℝ}

theorem negative_on_window (D : (ℕ → ℝ) → (ℕ → ℝ) → ℝ → ℕ → Prop)
    {W : ℝ → ℝ} (hW : Measurable W) (hI : Integrable W unitLaw)
    (hb : ∀ p u m n, D p u m n → ∀ j < n,
      |rightScore 1 (-1) (u j) - rightScore 1 (-1) (p j)| ≤ m * W (p j))
    (hd : ∀ p u m n, 0 ≤ m → D p u m n → ∀ j < n,
      p j ∈ Ioo (0 : ℝ) 1 ∧ u j ∈ Ico (0 : ℝ) 1 ∧ u j ≤ (1 + p j) / 2 ∧
      |p j - u j| ≤ 2 * m)
    (hR : 0 < R) (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      D (fun j ↦ s.obs j w) u m n → ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 (-1)) (x • slowAxis) ∈ domain →
      (∀ j < n, 0 < density (physical (trueParam 1 (-1)) (u j))
        (move (trueParam 1 (-1)) (x • slowAxis))) →
      shiftedSum (-1) n u 0 ≤ shiftedSum (-1) n u x →
      normalizedScore s (rightScore 1 (-1)) n w ≤ -η → x = 0 := by
  have ht : (-1 : ℝ) ∈ Ico (-1 : ℝ) (1/2) := by constructor <;> norm_num
  have hi : 0 < info (-1) := rightScore_contact_pos ht.2
  have hz : ∃ C > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ u ∈ Ico (0 : ℝ) δ, ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 (-1)) (x • slowAxis) ∈ domain →
      residual (trueParam 1 (-1)) (x • slowAxis) u ≤ C*u*|x| := by
    obtain ⟨C,hC,b,hb,h⟩ := lower_step
    exact ⟨C,hC,b,hb,fun u hu x _ ↦ h u hu x⟩
  obtain ⟨δ,hδ,hA⟩ := shifted_expansion_weighted s ht hR (half_pos hi)
    (by norm_num : (0 : ℝ) < 2) abs_nonneg hz
  obtain ⟨C,hC,hB⟩ := shifted_cost_linear s D hW hI hb R hR
  refine ⟨δ,hδ,?_⟩
  have hlim : Tendsto (fun n : ℕ ↦ √(n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hA,hB] with w ha hb
  filter_upwards [ha,hb,hlim.eventually (eventually_gt_atTop ((C+info (-1)/2)/η))]
    with n hA' hB' hn m hm u hu x hx hq hf hmax hscore
  have hU := (hA' m hm u (hd _ _ _ _ hm.1 hu) x hx hq).1 hf
  have hD := (abs_le.mp (hB' m hm u hu x)).1
  have hnon : 0 ≤ x := by
    rw [slow_move] at hq
    have h : -1 ≤ -1+x := hq.2.2.1
    linarith
  rcases hnon.eq_or_lt with he|hp
  · exact he.symm
  have hl := mul_lt_mul_of_pos_right ((div_lt_iff₀ hη).mp hn) hp
  have hs := mul_le_mul_of_nonneg_right hscore (mul_nonneg (sqrt_nonneg (n:ℝ)) hp.le)
  rw [cost, mul_pow, sq_sqrt (Nat.cast_nonneg n), abs_of_pos hp] at hD
  rw [abs_of_pos hp] at hU
  linarith only [hD,hU,hs,hl,hmax]

end Asymptotics.FKMLContact.Regular
