module

public import Asymptotics.Families.FKMLRegularBartlett
public import Asymptotics.Families.FKMLGlobalRadial
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-sided FKML likelihood control beyond the local windows

## Deviations
Issue #114. The upper bound applies to positive likelihood competitors.
Zero likelihood cannot beat the true parameter on an interior sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p c d : ℝ} {h : ScoreSpace}

theorem score_L2 {a b : ℝ} (ha : a ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : b ∈ Ico (-1 : ℝ) (1 / 2)) :
    MemLp (scoreVector a b) 2 unitLaw := by
  rw [memLp_piLp_iff]
  intro i
  fin_cases i
  · exact locationScore_memLp ha.2 hb.2
  · exact scaleScore_memLp ha.2 hb.2
  · exact leftScore_memLp ha.2 hb.2
  · exact rightScore_memLp ha.2 hb.2

private theorem crude (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hh : ‖h‖ ≤ 1) (hd : move q h ∈ domain)
    (hf : 0 < density (physical q p) (move q h)) :
    logAt q p h - logAt q p 0 ≤ 2 * (1 + |log (min p (1 - p))|) := by
  let m := min p (1 - p)
  have hm : 0 < m := lt_min hp.1 (sub_pos.mpr hp.2)
  have hpow {u a : ℝ} (hu : m ≤ u) (hu' : u ≤ 1) (ha : -1 ≤ a) :
      u ^ (a - 1) ≤ (m ^ 2)⁻¹ := by
    have hw := rpow_le_rpow_of_exponent_ge (hm.trans_le hu) hu'
      (show -(2 : ℝ) ≤ a - 1 by linarith)
    rw [rpow_neg (hm.trans_le hu).le, rpow_two] at hw
    exact hw.trans (inv_anti₀ (sq_pos_of_pos hm) (pow_le_pow_left₀ hm.le hu 2))
  have hl := hpow (min_le_left p (1 - p)) hp.2.le hq.2.1.1
  have hr := hpow (min_le_right p (1 - p)) (sub_le_self _ hp.1.le) hq.2.2.1
  have hs := hq.1
  have ht := log_le_log hf (density_scale hd _)
  rw [log_inv] at ht
  simp only [move, log_mul hs.ne' (exp_pos _).ne', log_exp] at ht
  have hD := slopeQ_pos q.2.1 q.2.2 hp
  unfold slopeQ at hD
  have hlog := log_le_log hD (add_le_add hl hr)
  rw [← two_mul, log_mul (by norm_num) (by positivity), log_inv, log_pow] at hlog
  rw [logAt, logAt, move_zero, density_on hq hp, FKMLGlobal.weight, log_inv,
    log_mul hs.ne' hD.ne']
  have h1 : |h 1| ≤ 1 := (PiLp.norm_apply_le h 1).trans hh
  change _ ≤ 2 * (1 + |log m|)
  norm_num at hlog
  unfold move
  linarith only [ht, hlog, (abs_le.mp h1).1, neg_le_abs (log m),
    log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)]

private theorem weight_range (hp : p ∈ Ioo (0 : ℝ) 1) (hc : 0 < c) :
    100 * (min p (1 - p)) ^ (-c) ≤ powerWeight c c 100 p ∧
    powerWeight c c 100 p ≤ 200 * (min p (1 - p)) ^ (-c) := by
  have hl := hp.1
  have hr := sub_pos.mpr hp.2
  unfold powerWeight
  rcases le_total p (1 - p) with h|h
  · rw [min_eq_left h]
    have := rpow_le_rpow_of_nonpos hl h (neg_nonpos.mpr hc.le)
    constructor <;> linarith [rpow_pos_of_pos hr (-c)]
  rw [min_eq_right h]
  have := rpow_le_rpow_of_nonpos hr h (neg_nonpos.mpr hc.le)
  constructor <;> linarith [rpow_pos_of_pos hl (-c)]

private theorem absorb_log (hp : p ∈ Ioo (0 : ℝ) 1) (hc : 0 < c) (hd : 0 < d)
    (hlog : min p (1 - p) ^ (2 * (d - c)) * (1 + |log (min p (1 - p))|) ≤ 1) :
    powerWeight c c 100 p ^ 2 * (1 + |log (min p (1 - p))|) ≤
      4 * powerWeight d d 100 p ^ 2 := by
  let m := min p (1 - p)
  have hm : 0 < m := lt_min hp.1 (sub_pos.mpr hp.2)
  have h1 := (weight_range hp hc).2
  have h2 := (weight_range hp hd).1
  have hn : 0 ≤ powerWeight c c 100 p :=
    (mul_nonneg (by norm_num) (rpow_nonneg hm.le _)).trans (weight_range hp hc).1
  calc
    _ ≤ (200 * m ^ (-c)) ^ 2 * (1 + |log m|) :=
      mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hn h1 _) (by positivity)
    _ = 4 * (100 * m ^ (-d)) ^ 2 * (m ^ (2 * (d - c)) * (1 + |log m|)) := by
      have he : (m ^ (-c)) ^ 2 = (m ^ (-d)) ^ 2 * m ^ (2 * (d - c)) := by
        rw [sq, sq, ← rpow_add hm, ← rpow_add hm, ← rpow_add hm]
        congr 1
        ring
      rw [mul_pow, he, mul_pow]
      ring
    _ ≤ 4 * (100 * m ^ (-d)) ^ 2 := mul_le_of_le_one_right (by positivity) hlog
    _ ≤ _ := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) h2 _) (by norm_num)

private theorem combine {r W V L S X : ℝ}
    (hr : 0 ≤ r) (hL : 1 ≤ L) (hS : 0 ≤ S)
    (hw : W ^ 2 * L ≤ 4 * V ^ 2)
    (ht : r * |W| < 1 → X ≤ r ^ 2 * W ^ 2) (hb : X ≤ 2 * L + S * r) :
    X ≤ r ^ 2 * (12 * V ^ 2 + S ^ 2) := by
  have hW : W ^ 2 ≤ 4 * V ^ 2 := (le_mul_of_one_le_right (sq_nonneg W) hL).trans hw
  by_cases h : r * |W| < 1
  · exact (ht h).trans (mul_le_mul_of_nonneg_left (by nlinarith [sq_nonneg S]) (sq_nonneg _))
  have h1 := le_of_not_gt h
  have h2 := pow_le_pow_left₀ zero_le_one h1 2
  rw [mul_pow, sq_abs, one_pow] at h2
  have h3 : L ≤ r ^ 2 * (4 * V ^ 2) :=
    (le_mul_of_one_le_left (by linarith : 0 ≤ L) h2).trans
      (by rw [mul_assoc]; exact mul_le_mul_of_nonneg_left hw (sq_nonneg _))
  have h4 := mul_le_mul_of_nonneg_left h1 (mul_nonneg hS hr)
  have h5 : S * |W| ≤ 4 * V ^ 2 + S ^ 2 := by
    have := sq_nonneg (S - |W|)
    nlinarith [sq_abs W]
  linarith only [hb, h3, h4, mul_le_mul_of_nonneg_left h5 (sq_nonneg r)]

/-- In both tails a single integrable upper bound works throughout
the unit ball, even for shifts larger than the Taylor radius. -/
theorem upper_tails (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core δ → ∀ h : ScoreSpace,
        ‖h‖ ≤ 1 → move q h ∈ domain → 0 < density (physical q p) (move q h) →
        residual q h p ≤ ‖h‖ ^ 2 * B p := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2)
    (max_lt ha.2 hb.2))
  obtain ⟨hc0, hab⟩ := max_lt_iff.mp hc
  obtain ⟨hca, hcb⟩ := max_lt_iff.mp hab
  obtain ⟨d, hd, hd'⟩ := exists_between hc'
  obtain ⟨t, ht, htail⟩ := quadratic_tails hs ha hb hc0 hca hcb
  obtain ⟨z, hz, hlog⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    ((power_log (show 0 < 2 * (d - c) by linarith)).eventually_lt_const zero_lt_one)
  let V := powerWeight d d 100
  let S := scoreVector q.2.1 q.2.2
  have hm : Measurable V := by unfold V powerWeight; fun_prop
  have hi := (powerWeight_L2 hd' hd' 100).integrable_sq
  refine ⟨fun p ↦ 12 * V p ^ 2 + ‖S p‖ ^ 2,
    (measurable_const.mul (hm.pow_const 2)).add ((measurable_vector _ _).norm.pow_const 2),
    (hi.const_mul 12).add (score_L2 ha hb).norm.integrable_sq, fun p ↦ by positivity,
    min t z, lt_min ht hz, ?_⟩
  intro p hp hn h hh hq hf
  have hm' : min p (1 - p) < min t z := by
    by_contra! hle
    exact hn ⟨(le_min_iff.mp hle).1, by linarith [(le_min_iff.mp hle).2]⟩
  have hnot : p ∉ core t := fun h ↦ (not_le.mpr (hm'.trans_le (min_le_left _ _)))
    (le_min h.1 (by linarith [h.2]))
  have hx := hlog (show min p (1 - p) ∈ Ioo 0 z from
    ⟨lt_min hp.1 (sub_pos.mpr hp.2), hm'.trans_le (min_le_right _ _)⟩)
  have hdom : q ∈ domain := ⟨hs, ⟨ha.1, by linarith [ha.2]⟩, ⟨hb.1, by linarith [hb.2]⟩⟩
  refine combine (norm_nonneg h) (le_add_of_nonneg_right (abs_nonneg _)) (norm_nonneg (S p))
    (absorb_log hp hc0 (hc0.trans hd) hx.le)
    (fun he ↦ (le_abs_self _).trans (htail p hp hnot h he)) ?_
  exact sub_le_iff_le_add.mpr (by
    have hw := (neg_le_abs _).trans (abs_real_inner_le_norm (S p) h)
    unfold S at *
    linarith only [hw, crude hdom hp hh hq hf])

end Asymptotics.FKMLRegular
