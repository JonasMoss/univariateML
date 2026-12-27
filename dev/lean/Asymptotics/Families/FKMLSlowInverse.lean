module

public import Asymptotics.Families.FKMLSlowBasic
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML inverse control when only the slow shape varies

## Deviations
Issue #114. The fast shape is on the left. Holding that shape, location
and scale fixed keeps the left endpoint fixed. At small probabilities the
right-tail quantile cost is of order at most the probability itself.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b c : ℝ} {q : Chart}

private theorem slow_cost (b : ℝ) (ha : a < 1) (hc : 0 < c) :
    Tendsto (fun p : ℝ ↦ p ^ (c - a) * cost b (1 - p)) (𝓝[>] 0) (𝓝 0) := by
  have hC : ContinuousAt
      (fun p : ℝ ↦ 4 * (1 + |log (1 - p)|) * (1 + (1 - p) ^ b)) 0 := by
    fun_prop (disch := norm_num)
  have hl := (power_zero (show 0 < c - a + 1 by linarith)).mul
    (hC.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0)))
  rw [zero_mul] at hl
  refine squeeze_zero' ?_ ?_ hl
  · filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
      (gt_mem_nhds zero_lt_one)] with p (hp : 0 < p) hp'
    have : 0 < 1 - p := by linarith
    unfold cost
    positivity
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2))] with p (hp : 0 < p) hp'
  have h1 : 0 < 1 - p := by linarith
  have hb := log_relative zero_lt_one h1 hp.le hp'.le (by
    rw [show 1 - p - 1 = -p by ring, abs_neg, abs_of_pos hp, mul_one])
  rw [log_one, sub_zero] at hb
  rw [cost, rpow_add_one hp.ne']
  calc
    _ ≤ p ^ (c - a) * (2 * (1 + |log (1 - p)|) * (2 * p * (1 + (1 - p) ^ b))) := by
      gcongr
    _ = _ := by ring

private theorem slow_ready_left (ha : q.2.1 < 1) (hc : 0 < c) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, SlowReady q p (p ^ c) := by
  have hC : ContinuousAt (fun t : ℝ ↦ 1 + |log (1 - t)|) 0 := by
    fun_prop (disch := norm_num)
  have ht := (power_zero hc).mul (hC.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0)))
  rw [zero_mul] at ht
  have hL := slopeFloor_pos q.2.1
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    (power_log hc).eventually_lt_const zero_lt_one, ht.eventually_lt_const zero_lt_one,
    (slow_cost q.2.2 ha hc).eventually_lt_const (lt_min zero_lt_one (half_pos hL))]
    with p (hp : 0 < p) hp' hlog hlog' hd
  have hp₁ : 0 < 1 - p := by linarith
  rw [lt_min_iff, rpow_sub hp] at hd
  refine ⟨hlog.le, hlog'.le, ?_, ?_⟩
  · have h := hd.1
    rw [div_mul_eq_mul_div, div_lt_one (by positivity)] at h
    rw [min_eq_left (by linarith : p ≤ 1 - p), slopeQ, mul_add, rpow_sub_one hp.ne',
      mul_div_cancel₀ _ hp.ne']
    exact h.le.trans (le_add_of_nonneg_right (by positivity))
  intro h hm hl hx hr
  have h2 : 2 * p < 1 := by linarith
  have h₁ : ‖h‖ * (1 + |log p|) ≤ 1 :=
    (mul_le_mul_of_nonneg_right hr (by positivity)).trans hlog.le
  have h₂ : ‖h‖ * (1 + |log (1 - p)|) ≤ 1 :=
    (mul_le_mul_of_nonneg_right hr (by positivity)).trans hlog'.le
  have hD : |trial q.2.1 q.2.2 0 0 0 (h 3) p - quantile q.2.1 q.2.2 p| ≤
      ‖h‖ * cost q.2.2 (1 - p) := by
    have hi := scaled_tail (p := 1 - p) ⟨hp₁, sub_lt_self _ hp⟩ q.2.2
      (l := 0) (by rw [abs_zero]; exact norm_nonneg h) (PiLp.norm_apply_le h 3) h₂
    simpa [trial, quantile] using hi
  let L := slopeFloor q.2.1 * p ^ (q.2.1 - 1)
  let R := ‖h‖ / p ^ c / 2
  have hpos : 0 < L := by unfold L; positivity
  have hR : 0 ≤ R := by unfold R; positivity
  have ht' : ‖h‖ * cost q.2.2 (1 - p) ≤ L * (R * p) := by
    have hh := mul_le_mul_of_nonneg_right hd.2.le (norm_nonneg h)
    unfold L R
    rw [rpow_sub_one hp.ne']
    field_simp at hh ⊢
    linarith
  have hsmall : R ≤ 1 / 2 := div_le_div_of_nonneg_right
    ((div_le_one (by positivity)).mpr hr) (by norm_num)
  have hzero : |(0 : ℝ)| ≤ ‖h‖ := by rw [abs_zero]; exact norm_nonneg _
  obtain ⟨u, hu, hu', hub⟩ := bracket hp hpos hD
    (ht'.trans (mul_le_mul_of_nonneg_left (by nlinarith) hpos.le))
    (fun _ h ↦ (trial_deriv _ _ _ _ _ _
      ⟨(half_pos hp).trans_le h.1, h.2.trans_lt h2⟩).continuousAt.continuousWithinAt)
    (fun _ _ ↦ trial_gap hp h2 (by simpa using ha.le) hzero hzero h₁ q.2.2 0 (h 3))
  have hue : u ∈ Ioo (0 : ℝ) 1 := ⟨(half_pos hp).trans_le hu.1, hu.2.trans_lt h2⟩
  have hum := le_of_mul_le_mul_left (hub.trans ht') hpos
  have hv : |1 - u - (1 - p)| ≤ R * (1 - p) := by
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg]
    exact hum.trans (mul_le_mul_of_nonneg_left (by linarith) hR)
  have he : 2 * R = ‖h‖ / p ^ c := by unfold R; ring
  refine ⟨u, hue, ?_, (log_relative hp hue.1 hR hsmall hum).trans_eq he,
    (log_relative hp₁ (sub_pos.mpr hue.2) hR hsmall hv).trans_eq he⟩
  unfold trial quantile at hu'
  simp only [physical, move, hm, hl, hx]
  linear_combination q.1.2 * hu'

private theorem slow_ready_right (hb : q.2.2 < 1) (hc : 0 < c) (hbc : q.2.2 < c) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, SlowReady q (1 - p) (p ^ c) := by
  filter_upwards [self_mem_nhdsWithin,
    eventually_nhdsWithin_of_eventually_nhds (gt_mem_nhds zero_lt_one),
    ready_left q.2.1 hc hbc, inverse_right hb hc hbc zero_lt_one]
    with p (hp : 0 < p) hp' h hi
  have h' := h.reflect
  refine ⟨h'.1, h'.2.1, ?_, ?_⟩
  · apply le_trans _ h'.2.2
    have : 0 < 1 - p := by linarith
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    unfold drift
    apply le_add_of_le_of_nonneg (le_add_of_nonneg_left zero_le_one)
    unfold cost
    positivity
  intro h _ _ _ hr
  simpa only [one_mul] using hi h hr

/-- The local inverse radius on both tails can use an exponent below one
half, regardless of the fast shape. -/
theorem slow_ready_tails (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {c : ℝ} (hc : 0 < c) (hbc : q.2.2 < c) :
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core d →
      SlowReady q p (min p (1 - p) ^ c) := by
  have hl := slow_ready_left (q := q) ha.2 hc
  have hr := slow_ready_right (q := q) (by linarith [hb.2]) hc hbc
  obtain ⟨d, hd, hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hl.and hr)
  refine ⟨d, hd, ?_⟩
  intro p hp hout
  rcases le_total p (1 - p) with h|h
  · rw [min_eq_left h]
    have hpd : p < d := by
      by_contra! hle
      exact hout ⟨hle, by linarith⟩
    exact (hsub (show p ∈ Ioo 0 d from ⟨hp.1, hpd⟩)).1
  rw [min_eq_right h]
  have hpd : 1 - p < d := by
    by_contra! hle
    exact hout ⟨by linarith, by linarith⟩
  have hv := (hsub (show 1 - p ∈ Ioo 0 d from ⟨sub_pos.mpr hp.2, hpd⟩)).2
  rwa [sub_sub_cancel] at hv

end Asymptotics.FKMLRegular
