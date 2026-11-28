module

public import UnivariateML.Family.Paralogistic

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Filter Set Real
open scoped Topology

namespace UnivariateML.Paralogistic

open BurrHeld (avg softplus logRatios)

variable {n : ℕ}

private theorem j6_softplus_pos (z : ℝ) : 0 < softplus z :=
  log_pos (by linarith [exp_pos z])

private theorem j6_softplus_ge (z : ℝ) : z ≤ softplus z := by
  calc
    z = log (exp z) := (log_exp z).symm
    _ ≤ softplus z := log_le_log (exp_pos _) (by linarith)

private theorem j6_held_formula (hn : 0 < n) (x : Fin n → ℝ) (a s : ℝ) :
    logLik x a s = 2 * log a - avg (fun i ↦
      a * softplus (a * logRatios x s i) + softplus (-(a * logRatios x s i))) -
      avg (fun i ↦ log (x i)) := by
  rw [logLik, BurrHeld.logLik_eq_scale hn]
  simp only [BurrHeld.scaleLik, BurrHeld.G, BurrHeld.R, avg,
    Finset.sum_add_distrib, ← Finset.mul_sum, add_div]
  ring

private theorem j6_penalty_nonneg {a : ℝ} (ha : 0 ≤ a) (z : ℝ) :
    0 ≤ a * softplus z + softplus (-z) :=
  add_nonneg (mul_nonneg ha (j6_softplus_pos z).le) (j6_softplus_pos _).le

private theorem j6_penalty_lower {a : ℝ} (ha : 0 ≤ a) (z : ℝ) :
    a * z ≤ a * softplus z + softplus (-z) ∧
    -z ≤ a * softplus z + softplus (-z) :=
  ⟨(mul_le_mul_of_nonneg_left (j6_softplus_ge z) ha).trans
      (le_add_of_nonneg_right (j6_softplus_pos _).le),
    (j6_softplus_ge (-z)).trans
      (le_add_of_nonneg_left (mul_nonneg ha (j6_softplus_pos _).le))⟩

private theorem j6_one_term (hn : 0 < n) (x : Fin n → ℝ) (i : Fin n) {a s : ℝ}
    (ha : 0 ≤ a) :
    logLik x a s ≤ 2 * log a -
      (a * softplus (a * logRatios x s i) + softplus (-(a * logRatios x s i))) / n -
      avg (fun j ↦ log (x j)) := by
  rw [j6_held_formula hn]
  apply sub_le_sub_right
  apply sub_le_sub_left
  exact div_le_div_of_nonneg_right (Finset.single_le_sum
    (f := fun j ↦ a * softplus (a * logRatios x s j) + softplus (-(a * logRatios x s j)))
    (fun j _ ↦ j6_penalty_nonneg ha _) (Finset.mem_univ i)) (Nat.cast_nonneg n)

/-- Atlas paralogis / shape / failure. With positive shape held, both
ends of the positive scale domain have log likelihood tending to minus infinity. -/
theorem j6_heldShape_no_escape (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) :
    Tendsto (logLik x a) (𝓝[>] 0) atBot ∧ Tendsto (logLik x a) atTop atBot := by
  let i : Fin n := ⟨0, hn⟩
  let z (s : ℝ) := a * logRatios x s i
  let c := 2 * log a - avg (fun j ↦ log (x j))
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have he (s : ℝ) (hs : 0 < s) : z s = a * (log (x i) - log s) := by
    simp [z, logRatios, log_div (hx i).ne' hs.ne']
  have h0 : Tendsto z (𝓝[>] 0) atTop := by
    apply ((tendsto_atTop_add_const_left _ (log (x i))
      (tendsto_neg_atBot_atTop.comp tendsto_log_nhdsGT_zero)).const_mul_atTop ha).congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    simpa only [Function.comp_apply, ← sub_eq_add_neg] using (he s hs).symm
  have hLarge : Tendsto (fun s ↦ -z s) atTop atTop := by
    have ht := tendsto_atTop_add_const_right atTop (-log (x i)) tendsto_log_atTop
    apply (ht.const_mul_atTop ha).congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
    rw [he s hs]
    ring
  have bound (s : ℝ) := j6_one_term hn x i (s := s) ha.le
  refine ⟨?_, ?_⟩
  · apply tendsto_atBot_mono (f := fun s ↦ -(a * z s / n) + c) _
      (tendsto_atBot_add_const_right _ c
        (tendsto_neg_atTop_atBot.comp ((h0.const_mul_atTop ha).atTop_div_const hn')))
    intro s
    have hh := div_le_div_of_nonneg_right (j6_penalty_lower ha.le (z s)).1 hn'.le
    dsimp only [c, z] at hh ⊢
    linarith [bound s]
  · apply tendsto_atBot_mono (f := fun s ↦ -(-z s / n) + c) _
      (tendsto_atBot_add_const_right _ c
        (tendsto_neg_atTop_atBot.comp (hLarge.atTop_div_const hn')))
    intro s
    have hh := div_le_div_of_nonneg_right (j6_penalty_lower ha.le (z s)).2 hn'.le
    dsimp only [c, z] at hh ⊢
    linarith [bound s]

/-- Atlas paralogis / scale / failure. With positive scale held, both
ends of the positive shape domain have log likelihood tending to minus infinity. -/
theorem j6_heldScale_no_escape (hn : 0 < n) {x : Fin n → ℝ}
    (_hx : ∀ i, 0 < x i) {s : ℝ} (_hs : 0 < s) :
    Tendsto (fun a ↦ logLik x a s) (𝓝[>] 0) atBot ∧
    Tendsto (fun a ↦ logLik x a s) atTop atBot := by
  let i : Fin n := ⟨0, hn⟩
  let y := logRatios x s i
  let c := avg (fun j ↦ log (x j))
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hb (a : ℝ) (ha : 0 ≤ a) := j6_one_term hn x i (s := s) ha
  constructor
  · apply tendsto_atBot_mono' _ ?_ (tendsto_atBot_add_const_right _ (-c)
      ((tendsto_const_mul_atBot_of_pos (by norm_num : (0 : ℝ) < 2)).mpr
        tendsto_log_nhdsGT_zero))
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with a ha
    have hp := div_nonneg (j6_penalty_nonneg ha.le (a * y)) hn'.le
    linarith [hb a ha.le]
  · have hb' : ∃ d > 0, ∀ a ≥ 1,
        d * a ≤ a * softplus (a * y) + softplus (-(a * y)) := by
      rcases lt_trichotomy y 0 with hy | hy | hy
      · refine ⟨-y, neg_pos.mpr hy, fun a ha ↦ ?_⟩
        convert (j6_penalty_lower (by linarith : 0 ≤ a) (a * y)).2 using 1
        ring
      · refine ⟨softplus 0, j6_softplus_pos _, fun a ha ↦ ?_⟩
        rw [hy, mul_zero, neg_zero, mul_comm (softplus 0) a]
        exact le_add_of_nonneg_right (j6_softplus_pos 0).le
      · refine ⟨y, hy, fun a ha ↦ ?_⟩
        have h := (j6_penalty_lower (by linarith : 0 ≤ a) (a * y)).1
        nlinarith [mul_nonneg (sub_nonneg.mpr ha) (mul_nonneg (by linarith : 0 ≤ a) hy.le)]
    obtain ⟨d, hd, h⟩ := hb'
    let δ := d / n
    have hδ : 0 < δ := div_pos hd hn'
    let B := 4 / δ
    have hB : 0 < B := by dsimp [B]; positivity
    have hrate : 2 / B = δ / 2 := by dsimp [B]; field_simp; norm_num
    have hlin : Tendsto (fun a : ℝ ↦ (2 * log B - 2 - c) + (-(δ / 2)) * a)
        atTop atBot :=
      tendsto_atBot_add_const_left _ _
        ((tendsto_const_mul_atBot_of_neg (by linarith)).mpr tendsto_id)
    apply tendsto_atBot_mono' _ ?_ hlin
    filter_upwards [eventually_ge_atTop (1 : ℝ)] with a ha
    have ha' : 0 < a := by linarith
    have hlog := log_le_sub_one_of_pos (div_pos ha' hB)
    rw [log_div ha'.ne' hB.ne'] at hlog
    have hpen := div_le_div_of_nonneg_right (h a ha) hn'.le
    rw [show d * a / n = δ * a by dsimp [δ]; ring] at hpen
    linarith [hb a ha'.le, congrArg (fun t : ℝ ↦ t * a) hrate,
      show 2 * (a / B) = (2 / B) * a by ring]

end UnivariateML.Paralogistic

end
