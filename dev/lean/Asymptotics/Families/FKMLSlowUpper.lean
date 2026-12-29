module

public import Asymptotics.Families.FKMLSlowTails
import all Asymptotics.Families.FKMLRegularUpper
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Upper bounds for slow FKML shape changes

## Deviations
Issues #114 and #142. Location, scale and the left shape in (½, 1] are fixed.
The upper bound applies to any nearby competitor of positive density.
The two-sided bound uses a probability-dependent radius.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioc (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb

/-- Pointwise version retaining the power weights for changes of the quantile. -/
theorem slow_bounds_explicit :
    ∃ c ∈ Ioo (0:ℝ) (1/2), ∃ d ∈ Ioo (0:ℝ) (1/2), ∃ δ > (0:ℝ),
      ∀ p ∈ Ioo (0:ℝ) 1, p ∉ core δ → ∀ x : ℝ,
        let B := powerWeight c c 100 p ^ 2 +
          (12 * powerWeight d d 100 p ^ 2 + ‖rightScore q.2.1 q.2.2 p‖ ^ 2)
        (|x| * |powerWeight c c 100 p| < 1 → |residual q (x • slowAxis) p| ≤ x ^ 2 * B) ∧
        (|x| ≤ 1 → move q (x • slowAxis) ∈ domain →
          0 < density (physical q p) (move q (x • slowAxis)) →
          residual q (x • slowAxis) p ≤ x ^ 2 * B) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) hb.2)
  obtain ⟨hc0, hcb⟩ := max_lt_iff.mp hc
  obtain ⟨d, hd, hd'⟩ := exists_between hc'
  obtain ⟨t, ht, htail⟩ := slow_quadratic_tails hs ha hb hc0 hcb
  obtain ⟨z, hz, hlog⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    ((power_log (show 0 < 2 * (d - c) by linarith)).eventually_lt_const zero_lt_one)
  let S := rightScore q.2.1 q.2.2
  refine ⟨c,⟨hc0,hc'⟩,d,⟨hc0.trans hd,hd'⟩,min t z,lt_min ht hz,?_⟩
  intro p hp hn x
  dsimp only
  have hm' : min p (1 - p) < min t z := by
    by_contra! hle
    exact hn ⟨(le_min_iff.mp hle).1, by linarith [(le_min_iff.mp hle).2]⟩
  have hnot : p ∉ core t := fun h ↦ (not_le.mpr (hm'.trans_le (min_le_left _ _)))
    (le_min h.1 (by linarith [h.2]))
  have hx := hlog (show min p (1 - p) ∈ Ioo 0 z from
    ⟨lt_min hp.1 (sub_pos.mpr hp.2), hm'.trans_le (min_le_right _ _)⟩)
  constructor
  · intro hy
    exact (htail p hp hnot x hy).trans
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (sq_nonneg _))
  intro hh hq hf
  have hdom : q ∈ domain := ⟨hs, ⟨by linarith [ha.1], ha.2⟩, ⟨hb.1, by linarith [hb.2]⟩⟩
  have hnorm : ‖x • slowAxis‖ ≤ 1 := by simpa [norm_smul, norm_slowAxis] using hh
  apply le_trans _ (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (sq_nonneg _)) (sq_nonneg _))
  rw [← sq_abs x]
  refine combine (abs_nonneg x) (le_add_of_nonneg_right (abs_nonneg _)) (norm_nonneg (S p))
    (absorb_log hp hc0 (hc0.trans hd) hx.le)
    (fun he ↦ (le_abs_self _).trans (by rw [sq_abs]; exact htail p hp hnot x he)) ?_
  have hw' := neg_le_abs (x * S p)
  rw [abs_mul] at hw'
  rw [residual, real_inner_smul_right, slow_inner, norm_eq_abs]
  unfold S at *
  linarith only [hw', crude hdom hp hnorm hq hf]

theorem slow_bounds :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core δ → ∀ x : ℝ,
        (|x| * |w p| < 1 → |residual q (x • slowAxis) p| ≤ x ^ 2 * B p) ∧
        (|x| ≤ 1 → move q (x • slowAxis) ∈ domain →
          0 < density (physical q p) (move q (x • slowAxis)) →
          residual q (x • slowAxis) p ≤ x ^ 2 * B p) := by
  obtain ⟨c,⟨_,hc'⟩,d,⟨_,hd'⟩,h⟩ := slow_bounds_explicit hs ha hb
  let V := powerWeight d d 100
  let W := powerWeight c c 100
  let S := rightScore q.2.1 q.2.2
  have hm : Measurable V := by unfold V powerWeight; fun_prop
  have hi := (powerWeight_L2 hd' hd' 100).integrable_sq
  have hw : Measurable W := by unfold W powerWeight; fun_prop
  have hS : Measurable S := (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have h₂ : MemLp S 2 unitLaw := rightScore_memLp_closed ha.2 hb.2
  refine ⟨W, fun p ↦ W p ^ 2 + (12 * V p ^ 2 + ‖S p‖ ^ 2), hw, powerWeight_L2 hc' hc' 100,
    (hw.pow_const 2).add ((measurable_const.mul (hm.pow_const 2)).add (hS.norm.pow_const 2)),
    (powerWeight_L2 hc' hc' 100).integrable_sq.add ((hi.const_mul 12).add h₂.norm.integrable_sq),
    fun p ↦ by positivity, h⟩

end Asymptotics.FKMLRegular
