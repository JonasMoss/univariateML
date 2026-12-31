module

public import Asymptotics.Families.FKMLShiftBasic
import all Asymptotics.Families.FKMLRegularExpansion
import all Asymptotics.Families.FKMLRegularUpper
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Opposite tail bounds with one fast shape

## Deviations
Issue #114. The truth has a fractional left shape. Only the right tail is used.
The upper bound applies to any nearby competitor of positive density.
The two-sided bound uses a probability-dependent radius.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.FKMLMixed
namespace Asymptotics.FKMLRegular

section
variable {q : Chart} (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb


omit ha hb in
theorem right_local (ha : q.2.1 ∈ Icc (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {c : ℝ} (hc : 0 < c) (hbc : q.2.2 < c) :
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 - p < d → ∀ h : ScoreSpace,
      ‖h‖ * |powerWeight c c 100 p| < 1 →
      |residual q h p| ≤ ‖h‖ ^ 2 * powerWeight c c 100 p ^ 2 := by
  have H := (ready_left q.2.1 hc hbc).and
    (inverse_right (q := q) (by linarith [hb.2]) hc hbc zero_lt_one)
  obtain ⟨d, hd, hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp H
  refine ⟨d, hd, ?_⟩
  intro p hp hpd h hh
  have hp0 := hp.1
  have hp1 := sub_pos.mpr hp.2
  have hu := hsub (show 1 - p ∈ Ioo 0 d from ⟨hp1, hpd⟩)
  have hr := hu.1.reflect
  have hi := hu.2
  rw [sub_sub_cancel] at hr hi
  let s := (1 - p) ^ c
  have hpos : 0 < s := by unfold s; positivity
  have hw : 100 / s ≤ |powerWeight c c 100 p| := by
    rw [powerWeight, rpow_neg hp0.le, rpow_neg hp1.le, mul_add, div_eq_mul_inv]
    exact (le_add_of_nonneg_left (by positivity)).trans (le_abs_self _)
  have hsmall : 100 * (‖h‖ / s) ≤ ‖h‖ * |powerWeight c c 100 p| := by
    rw [show 100 * (‖h‖ / s) = ‖h‖ * (100 / s) by ring]
    exact mul_le_mul_of_nonneg_left hw (norm_nonneg _)
  have he : ‖h‖ / s ≤ 1 / 100 := by linarith
  have hv := hi h ((div_le_one hpos).mp (by linarith))
  rw [one_mul] at hv
  have aux (t : ℝ) (ht : s * t ≤ 1) : ‖h‖ * t ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left ht (norm_nonneg h)]
  have hd : ‖h‖ * drift q.2.1 q.2.2 p ≤ ‖h‖ / s * min p (1 - p) * slopeQ q.2.1 q.2.2 p := by
    rw [div_mul_eq_mul_div, div_mul_eq_mul_div, le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hr.2.2 (norm_nonneg h)]
  have hab {t : ℝ} (ht : t ∈ Icc (-1 : ℝ) 1) : |t - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [ht.1, ht.2]
  refine (residual_bound hs hp (hab ⟨by linarith [ha.1], ha.2⟩)
    (hab ⟨hb.1, by linarith [hb.2]⟩) hv (aux _ hr.1) (aux _ hr.2.1) he hd).trans ?_
  have hsq := pow_le_pow_left₀ (by positivity) hsmall 2
  rw [mul_pow, mul_pow, sq_abs] at hsq
  linarith only [hsq, sq_nonneg (‖h‖ / s)]

/-- At the slow end all four coordinates may vary simultaneously. -/
theorem right_bounds_all_closed :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 - p < δ → ∀ h : ScoreSpace,
        (‖h‖ * |w p| < 1 → |residual q h p| ≤ ‖h‖ ^ 2 * B p) ∧
        (‖h‖ ≤ 1 → move q h ∈ domain → 0 < density (physical q p) (move q h) →
          residual q h p ≤ ‖h‖ ^ 2 * B p) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) hb.2)
  obtain ⟨hc0, hcb⟩ := max_lt_iff.mp hc
  obtain ⟨d, hd, hd'⟩ := exists_between hc'
  obtain ⟨t, ht, htail⟩ := right_local hs ⟨ha.1,ha.2.le⟩ hb hc0 hcb
  obtain ⟨z, hz, hlog⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    ((power_log (show 0 < 2 * (d - c) by linarith)).eventually_lt_const zero_lt_one)
  let V := powerWeight d d 100
  let W := powerWeight c c 100
  let S := rightScore q.2.1 q.2.2
  have hm : Measurable V := by unfold V powerWeight; fun_prop
  have hi := (powerWeight_L2 hd' hd' 100).integrable_sq
  have hw : Measurable W := by unfold W powerWeight; fun_prop
  have hS : Measurable S := (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have h₂ : MemLp S 2 unitLaw := FKMLMixed.components_closed ha hb 2
  let U := fun p : ℝ ↦ contribution q.2.2 q.2.1 (1 - p)
  let T := fun p : ℝ ↦ FKMLMixed.score q.2.1 q.2.2 p 0
  have hT : Measurable T :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.comp
      (FKMLMixed.measurable_score _ _)
  have hT₂ : MemLp T 2 unitLaw := FKMLMixed.components_closed ha hb 0
  let F := fun p : ℝ ↦ FKMLMixed.score q.2.1 q.2.2 p 1
  have hF : Measurable F :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp
      (FKMLMixed.measurable_score _ _)
  have hF₂ : MemLp F 2 unitLaw := FKMLMixed.components_closed ha hb 1
  let A := fun p ↦ |U p| + 2 + (|T p| + 2 * (|U p| + 2)) +
    (|F p| + 4 * (|U p| + 2)) + |S p|
  have hu : Measurable U := by unfold U contribution; fun_prop
  have hu₂ : MemLp U 2 unitLaw :=
    (contribution_memLp (b := q.2.1) hb.2).comp_measurePreserving reflection
  have hA : Measurable A := by unfold A; fun_prop
  have hA₂ : MemLp A 2 unitLaw := by
    have hloc := hu₂.abs.add (memLp_const (2 : ℝ))
    have hbase := hloc.add (hT₂.abs.add (hloc.const_mul 2))
    exact (hbase.add (hF₂.abs.add (hloc.const_mul 4))).add h₂.abs
  refine ⟨W, fun p ↦ W p ^ 2 + (12 * V p ^ 2 + ‖A p‖ ^ 2), hw, powerWeight_L2 hc' hc' 100,
    (hw.pow_const 2).add ((measurable_const.mul (hm.pow_const 2)).add (hA.norm.pow_const 2)),
    (powerWeight_L2 hc' hc' 100).integrable_sq.add ((hi.const_mul 12).add hA₂.norm.integrable_sq),
    fun p ↦ by positivity, min (min t z) (1 / 2), lt_min (lt_min ht hz) (by norm_num), ?_⟩
  intro p hp hn h
  obtain ⟨hh',hp'⟩ := lt_min_iff.mp hn
  have hu' := (lt_min_iff.mp hh').1
  have hx := hlog (show min p (1 - p) ∈ Ioo 0 z from
    ⟨lt_min hp.1 (sub_pos.mpr hp.2), (min_le_right _ _).trans_lt (lt_min_iff.mp hh').2⟩)
  constructor
  · intro hy
    exact (htail p hp hu' h hy).trans
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (sq_nonneg _))
  intro hh hq hf
  have hdom : q ∈ domain := ⟨hs, ⟨by linarith [ha.1], ha.2.le⟩, ⟨hb.1, by linarith [hb.2]⟩⟩
  apply le_trans _ (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (sq_nonneg _)) (sq_nonneg _))
  refine combine (norm_nonneg h) (le_add_of_nonneg_right (abs_nonneg _)) (norm_nonneg (A p))
    (absorb_log hp hc0 (hc0.trans hd) hx.le)
    (fun he ↦ (le_abs_self _).trans (htail p hp hu' h he)) ?_
  have hf' := contribution_bound (b := q.2.2) ha.2 hp
  have hpow : p ^ (-q.2.1) ≤ 2 := by
    apply (rpow_le_rpow_of_exponent_ge hp.1 hp.2.le
      (show (-1 : ℝ) ≤ -q.2.1 by linarith [ha.2])).trans
    rw [rpow_neg_one, inv_le_iff_one_le_mul₀ hp.1]
    linarith
  have hloc : |locationScore q.2.1 q.2.2 p| ≤ |U p| + 2 := by
    apply (abs_sub _ _).trans
    apply add_le_add le_rfl
    exact hf'.trans (by nlinarith [ha.1,ha.2])
  have hscale : |scaleScore q.2.1 q.2.2 p| ≤ |T p| + 2 * (|U p| + 2) := by
    have ht0 : 0 < q.2.1 := by linarith [ha.1]
    have he : scaleScore q.2.1 q.2.2 p = T p - locationScore q.2.1 q.2.2 p / q.2.1 := by
      simp [T, FKMLMixed.score]
    rw [he]
    apply (abs_sub _ _).trans
    apply add_le_add le_rfl
    rw [abs_div, abs_of_pos ht0, div_le_iff₀ ht0]
    linarith only [hloc, mul_le_mul_of_nonneg_left ha.1 (show 0 ≤ |U p| + 2 by positivity)]
  have hfast : |leftScore q.2.1 q.2.2 p| ≤ |F p| + 4 * (|U p| + 2) := by
    have ht : (1 / 2 : ℝ) ^ 2 ≤ q.2.1 ^ 2 := pow_le_pow_left₀ (by norm_num) ha.1 _
    have ht0 : 0 < q.2.1 ^ 2 := by linarith
    have he : leftScore q.2.1 q.2.2 p = F p + locationScore q.2.1 q.2.2 p / q.2.1 ^ 2 := by
      simp [F, FKMLMixed.score]
    rw [he]
    apply (abs_add_le _ _).trans
    apply add_le_add le_rfl
    rw [abs_div, abs_of_pos ht0, div_le_iff₀ ht0]
    linarith only [hloc, mul_le_mul_of_nonneg_left ht (show 0 ≤ |U p| + 2 by positivity)]
  have hj : |⟪scoreVector q.2.1 q.2.2 p, h⟫| ≤ ‖A p‖ * ‖h‖ := by
    rw [vector_inner, fullScore, projection, mul_comm ‖A p‖,
      norm_eq_abs, abs_of_nonneg (show 0 ≤ A p by unfold A; positivity)]
    unfold A
    rw [mul_add, mul_add ‖h‖ (_ + _), mul_add ‖h‖ (|U p| + 2)]
    apply (abs_add_le _ _).trans
    apply add_le_add
    · apply (abs_add_le _ _).trans
      apply add_le_add
      · apply (abs_add_le _ _).trans
        rw [abs_mul, abs_mul]
        exact add_le_add (mul_le_mul (PiLp.norm_apply_le h 0) hloc (by positivity) (by positivity))
          (mul_le_mul (PiLp.norm_apply_le h 1) hscale (by positivity) (by positivity))
      rw [abs_mul]
      exact mul_le_mul (PiLp.norm_apply_le h 2) hfast (by positivity) (by positivity)
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_right (PiLp.norm_apply_le h 3) (abs_nonneg _)
  unfold residual
  linarith only [(abs_le.mp hj).1, crude hdom hp hh hq hf]

end

variable {q : Chart} (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb


theorem right_bounds_all :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 - p < δ → ∀ h : ScoreSpace,
        (‖h‖ * |w p| < 1 → |residual q h p| ≤ ‖h‖ ^ 2 * B p) ∧
        (‖h‖ ≤ 1 → move q h ∈ domain → 0 < density (physical q p) (move q h) →
          residual q h p ≤ ‖h‖ ^ 2 * B p) :=
  right_bounds_all_closed hs ⟨ha.1.le, ha.2⟩ hb

/-- The location, scale and slow shape may vary simultaneously. -/
theorem right_bounds_fixed :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 - p < δ → ∀ h : ScoreSpace, h 2 = 0 →
        (‖h‖ * |w p| < 1 → |residual q h p| ≤ ‖h‖ ^ 2 * B p) ∧
        (‖h‖ ≤ 1 → move q h ∈ domain → 0 < density (physical q p) (move q h) →
          residual q h p ≤ ‖h‖ ^ 2 * B p) := by
  obtain ⟨w, B, hw, hw₂, hB, hi, hpos, δ, hδ, H⟩ := right_bounds_all hs ha hb
  exact ⟨w, B, hw, hw₂, hB, hi, hpos, δ, hδ, fun p hp h v _ ↦ H p hp h v⟩

theorem right_bounds :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 - p < δ → ∀ m x : ℝ,
        let h := stepLS m x
        (‖h‖ * |w p| < 1 → |residual q h p| ≤ ‖h‖ ^ 2 * B p) ∧
        (‖h‖ ≤ 1 → move q h ∈ domain → 0 < density (physical q p) (move q h) →
          residual q h p ≤ ‖h‖ ^ 2 * B p) := by
  obtain ⟨w, B, hw, hw₂, hB, hi, hpos, δ, hδ, H⟩ := right_bounds_fixed hs ha hb
  refine ⟨w, B, hw, hw₂, hB, hi, hpos, δ, hδ, ?_⟩
  intro p hp h m x
  exact H p hp h (stepLS m x) (by simp [stepLS, locAxis, slowAxis])

end Asymptotics.FKMLRegular
