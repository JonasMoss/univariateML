module

public import Asymptotics.Families.FKMLShiftNear
import all Asymptotics.Families.FKMLShiftNear
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform slow-shape remainder near a varying fast FKML endpoint

## Deviations
Issue #114. Location and scale are fixed. At each perturbed fast shape
the observation is indexed by its probability in that chart. The slow
shape expansion is uniform in these probabilities and fast shapes.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p a : ℝ}

/-- Use the upper endpoint of the shape window for the small power of p
and a fixed lower bound for the derivative coefficient. -/
private theorem both_cost (b : ℝ) (ha : a < 1) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, p ∈ Ioo (0 : ℝ) (1 / 2) ∧
      1 + |log (1 - p)| ≤ 2 ∧ ∀ t ∈ Icc (0 : ℝ) a,
      cost b (1 - p) ≤ min p (1 - p) * slopeQ t b p ∧
      cost b (1 - p) ≤ p ^ t * slopeFloor t := by
  have hC : ContinuousAt (fun p : ℝ ↦ 1 + |log (1 - p)|) 0 := by
    fun_prop (disch := norm_num)
  have ht := hC.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    ht.eventually_lt_const (show 1 + |log (1 - (0 : ℝ))| < 2 by norm_num),
    (shift_cost b ha).eventually_lt_const (lt_min zero_lt_one (slopeFloor_pos 0))]
    with p (hp : 0 < p) hp' hlog hd
  rw [lt_min_iff, rpow_neg hp.le, inv_mul_lt_iff₀ (by positivity),
    inv_mul_lt_iff₀ (by positivity)] at hd
  refine ⟨⟨hp, hp'⟩, hlog.le, fun t h ↦ ?_⟩
  have hpow := rpow_le_rpow_of_exponent_ge hp (by linarith : p ≤ 1) h.2
  have hfloor : slopeFloor 0 ≤ slopeFloor t := by
    unfold slopeFloor
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    exact rpow_le_rpow_of_exponent_le (by norm_num) (by linarith [h.1])
  refine ⟨?_, hd.2.le.trans (mul_le_mul hpow hfloor (slopeFloor_pos 0).le (by positivity))⟩
  rw [min_eq_left (by linarith : p ≤ 1 - p), slopeQ, mul_add, rpow_sub_one hp.ne',
    mul_div_cancel₀ _ hp.ne']
  have : 0 < 1 - p := by linarith
  exact ((hd.1.le.trans_eq (mul_one _)).trans hpow).trans
    (le_add_of_nonneg_right (by positivity))


private theorem both_inverse (ha : q.2.1 ≤ 1) (hp : 0 < p) (hp' : p < 1 / 2)
    (hlog : 1 + |log (1 - p)| ≤ 2)
    (hd : cost q.2.2 (1 - p) ≤ p ^ q.2.1 * slopeFloor q.2.1)
    (h : ScoreSpace) (hm : h 0 = 0) (hl : h 1 = 0) (hx : h 2 = 0) (hr : ‖h‖ ≤ 1 / 2) :
    inverseAt q h p (2 * ‖h‖) := by
  have hp₁ : 0 < 1 - p := by linarith
  have hL := slopeFloor_pos q.2.1
  have h2 : 2 * p < 1 := by linarith
  have h₂ : ‖h‖ * (1 + |log (1 - p)|) ≤ 1 := by
    linarith only [hr, mul_le_mul_of_nonneg_left hlog (norm_nonneg h)]
  have hD : |trial q.2.1 q.2.2 0 0 0 (h 3) p - quantile q.2.1 q.2.2 p| ≤
      ‖h‖ * cost q.2.2 (1 - p) := by
    have hi := scaled_tail (p := 1 - p) ⟨hp₁, sub_lt_self _ hp⟩ q.2.2
      (l := 0) (by rw [abs_zero]; exact norm_nonneg h) (PiLp.norm_apply_le h 3) h₂
    simpa [trial, quantile] using hi
  let L := slopeFloor q.2.1 * p ^ (q.2.1 - 1)
  have hpos : 0 < L := by unfold L; positivity
  have ht' : ‖h‖ * cost q.2.2 (1 - p) ≤ L * (‖h‖ * p) := by
    refine (mul_le_mul_of_nonneg_left hd (norm_nonneg h)).trans_eq ?_
    unfold L
    rw [rpow_sub_one hp.ne']
    field_simp
  have hzero : |(0 : ℝ)| ≤ 0 := abs_zero.le
  obtain ⟨u, hu, hu', hub⟩ := bracket hp hpos hD
    (ht'.trans (mul_le_mul_of_nonneg_left (by nlinarith) hpos.le))
    (fun _ h ↦ (trial_deriv _ _ _ _ _ _
      ⟨(half_pos hp).trans_le h.1, h.2.trans_lt h2⟩).continuousAt.continuousWithinAt)
    (fun _ _ ↦ trial_gap hp h2 (by simpa using ha) hzero hzero (by simp) q.2.2 0 (h 3))
  have hue : u ∈ Ioo (0 : ℝ) 1 := ⟨(half_pos hp).trans_le hu.1, hu.2.trans_lt h2⟩
  have hum := le_of_mul_le_mul_left (hub.trans ht') hpos
  have hv : |1 - u - (1 - p)| ≤ ‖h‖ * (1 - p) := by
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg]
    exact hum.trans (mul_le_mul_of_nonneg_left (by linarith) (norm_nonneg h))
  refine ⟨u, hue, ?_, log_relative hp hue.1 (norm_nonneg h) hr hum,
    log_relative hp₁ (sub_pos.mpr hue.2) (norm_nonneg h) hr hv⟩
  unfold trial quantile at hu'
  simp only [physical, move, hm, hl, hx]
  linear_combination q.1.2 * hu'

/-- Uniform control of the slow-shape inverse and Taylor error even for
observations arbitrarily close to the perturbed fast endpoint. -/
theorem both_near (hs : 0 < q.1.2) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ m x : ℝ,
      |m| ≤ d → |x| ≤ d →
      let z : Chart := (q.1, q.2.1 + m, q.2.2)
      |residual z (x • slowAxis) p| ≤ C * x ^ 2 ∧
      inverseAt z (x • slowAxis) p (2 * ‖x • slowAxis‖) := by
  obtain ⟨a, ha, ha'⟩ := exists_between ht.2
  obtain ⟨δ, hδ, hcost⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (both_cost q.2.2 ha')
  refine ⟨724, by norm_num, min δ (min (a - q.2.1) (1 / 200)),
    lt_min hδ (lt_min (sub_pos.mpr ha) (by norm_num)), ?_⟩
  intro p hp m x hm hx z
  obtain ⟨hp', hl, hc⟩ := hcost (show p ∈ Ioo 0 δ from ⟨hp.1, (lt_min_iff.mp hp.2).1⟩)
  have hpm : p ∈ Ioo (0 : ℝ) 1 := ⟨hp'.1, by linarith [hp'.2]⟩
  simp only [le_min_iff] at hm hx
  have hfast : z.2.1 ∈ Icc (0 : ℝ) a := by
    change q.2.1 + m ∈ Icc _ _
    constructor <;> linarith [(abs_le.mp hm.2.1).2, (abs_le.mp hm.2.2).1, ht.1]
  have ht' := hfast.2.trans ha'.le
  obtain ⟨hc₁, hc₂⟩ := hc _ hfast
  let v := x • slowAxis
  have hn : ‖v‖ = |x| := by simp [v, norm_smul, norm_slowAxis]
  have h₁ : v 1 = 0 := by simp [v, slowAxis]
  have h₂ : v 2 = 0 := by simp [v, slowAxis]
  have hi := both_inverse (q := z) ht' hp'.1 hp'.2 hl hc₂ v
    (by simp [v, slowAxis]) h₁ h₂ (by linarith [hx.2.2])
  have hR : ‖v‖ * (1 + |log (1 - p)|) ≤ 2 * ‖v‖ := by
    rw [mul_comm 2]
    exact mul_le_mul_of_nonneg_left hl (norm_nonneg v)
  have hbound : ‖v‖ * cost q.2.2 (1 - p) ≤
      2 * ‖v‖ * min p (1 - p) * slopeQ z.2.1 q.2.2 p := by
    have hp0 : 0 < min p (1 - p) := lt_min hpm.1 (sub_pos.mpr hpm.2)
    have hQ := slopeQ_pos z.2.1 q.2.2 hpm
    linarith only [mul_le_mul_of_nonneg_left hc₁ (norm_nonneg v),
      mul_nonneg (norm_nonneg v) (mul_pos hp0 hQ).le]
  have ha₁ : |z.2.1 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [hfast.1]
  have hb₁ : |q.2.2 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [hr.1, hr.2]
  have he := shift_error (q := z) hs hpm ha₁ hb₁ h₁ h₂ hR (by linarith [hx.2.2]) hbound hi
  refine ⟨he.1.trans_eq ?_, hi⟩
  rw [hn, mul_pow, sq_abs]
  ring

end Asymptotics.FKMLRegular
