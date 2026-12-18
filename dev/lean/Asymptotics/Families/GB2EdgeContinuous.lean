module

public import Asymptotics.Families.GB2EdgePenalty
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Joint convergence of the two-width GB2 penalty

For positive limiting first width the exponential penalty has rational
upper and lower bounds. At the other open axis the hinge approximation
has error controlled by the first width, even for moving observations.

## Deviations

The hard corner with both limiting widths zero is excluded.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge

private theorem exp_squeeze {u k : ℝ} (hu : 0 < u) (hk : 0 ≤ k) (z : ℝ) :
    u * exp (-z/u) / (u + k + k * exp (-z/u)) ≤ penalty u k z ∧
      penalty u k z ≤ exp (-z/u) := by
  rw [penalty, ite_eq_left hu]
  rcases hk.eq_or_lt with rfl|h
  · simp [hu.ne']
  rw [ite_eq_left h]
  let v := exp (-z/u)
  have hv : 0 < v := exp_pos _
  have hp : 0 < 1 + v / (1 + u/k) := by positivity
  constructor
  · refine le_trans ?_ (mul_le_mul_of_nonneg_left (one_sub_inv_le_log_of_pos hp)
      (div_pos hu h).le)
    change u * v / (u + k + k * v) ≤ _
    apply le_of_eq
    field_simp
    unfold v
    ring_nf
  · refine le_trans (mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hp)
      (div_pos hu h).le) ?_
    rw [add_sub_cancel_left]
    change u/k * (v / (1 + u/k)) ≤ v
    rw [← mul_div_assoc, div_le_iff₀ (by positivity : 0 < 1 + u/k)]
    linarith

private theorem hinge_log {p : ℝ} (hp : 0 < p) (x : ℝ) :
    max x 0 - log (1+p) ≤ log (1 + exp x / (1+p)) ∧
      log (1 + exp x / (1+p)) ≤ max x 0 + log 2 := by
  have hd : 1 ≤ 1 + p := by linarith
  have h1 := div_le_self (exp_pos x).le hd
  have h2 := exp_le_exp.mpr (le_max_left x 0)
  have h3 := one_le_exp_iff.mpr (le_max_right x 0)
  constructor
  · rw [← exp_le_exp, exp_sub, exp_log (by positivity), exp_log (by positivity)]
    rcases le_total 0 x with hx|hx
    · rw [max_eq_left hx]
      linarith
    · rw [max_eq_right hx, exp_zero]
      linarith [div_le_self zero_le_one hd, div_pos (exp_pos x) (by positivity : 0 < 1+p)]
  · rw [← exp_le_exp, exp_add, exp_log (by positivity), exp_log (by positivity)]
    linarith

private theorem hinge_squeeze {u k : ℝ} (hu : 0 ≤ u) (hk : 0 < k) (z : ℝ) :
    (max (-z) 0 - u * log (1 + u/k)) / k ≤ penalty u k z ∧
      penalty u k z ≤ (max (-z) 0 + u * log 2) / k := by
  rcases hu.eq_or_lt with rfl|h
  · simp [penalty]
  rw [penalty, ite_eq_left h, ite_eq_left hk]
  obtain ⟨hl,hr⟩ := hinge_log (div_pos h hk) (-z/u)
  have he : u * max (-z/u) 0 = max (-z) 0 := by
    rw [← zero_div u, max_div_div_right h.le, mul_div_cancel₀ _ h.ne', zero_div]
  rw [div_mul_eq_mul_div, div_le_div_iff_of_pos_right hk, div_le_div_iff_of_pos_right hk]
  constructor
  · rw [← he, ← mul_sub]
    exact mul_le_mul_of_nonneg_left hl h.le
  · rw [← he, ← mul_add]
    exact mul_le_mul_of_nonneg_left hr h.le

theorem penalty_limit {u k z : ℕ → ℝ} {U K Z : ℝ}
    (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n) (hw : 0 < U + K)
    (tu : Tendsto u atTop (𝓝 U)) (tk : Tendsto k atTop (𝓝 K))
    (tz : Tendsto z atTop (𝓝 Z)) :
    Tendsto (fun n ↦ penalty (u n) (k n) (z n)) atTop (𝓝 (penalty U K Z)) := by
  have hU : 0 ≤ U := ge_of_tendsto tu (.of_forall hu)
  have hK : 0 ≤ K := ge_of_tendsto tk (.of_forall hk)
  rcases hU.eq_or_lt with rfl|hU
  · have h : 0 < K := by linarith
    have tmax := tz.neg.max (tendsto_const_nhds (x := (0 : ℝ)))
    have tlog := ((tu.div tk h.ne').const_add 1).log (by simp)
    have tl := (tmax.sub (tu.mul tlog)).div tk h.ne'
    have tr := (tmax.add (tu.mul_const (log 2))).div tk h.ne'
    simp only [zero_mul, sub_zero, add_zero] at tl tr
    simp only [penalty, lt_self_iff_false, ite_false]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tl tr
      ((tk.eventually_const_lt h).mono fun n hn ↦ (hinge_squeeze (hu n) hn (z n)).1)
      ((tk.eventually_const_lt h).mono fun n hn ↦ (hinge_squeeze (hu n) hn (z n)).2)
  have tv := (tz.neg.div tu hU.ne').rexp
  rcases hK.eq_or_lt with rfl|hK
  · have tl := (tu.mul tv).div ((tu.add tk).add (tk.mul tv)) (by simpa using hU.ne')
    simp only [add_zero, zero_mul, mul_div_cancel_left₀ _ hU.ne'] at tl
    simp only [penalty, ite_eq_left hU, lt_self_iff_false, ite_false]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tl tv
      ((tu.eventually_const_lt hU).mono fun n hn ↦ (exp_squeeze hn (hk n) (z n)).1)
      ((tu.eventually_const_lt hU).mono fun n hn ↦ (exp_squeeze hn (hk n) (z n)).2)
  have tp := tu.div tk hK.ne'
  have tq := (tv.div (tp.const_add 1) (by positivity)).const_add 1
  rw [penalty, ite_eq_left hU, ite_eq_left hK]
  apply (tp.mul (tq.log (by positivity))).congr'
  filter_upwards [tu.eventually_const_lt hU, tk.eventually_const_lt hK] with n hun hkn
  simp [penalty, hun, hkn]

end Asymptotics.GB2Edge
end
