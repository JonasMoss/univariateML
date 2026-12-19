module

public import Asymptotics.Families.GB2EdgeRanks
public import Asymptotics.Families.GB2EdgeContinuous
public import Asymptotics.Families.GB2EdgeEnvelope
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Summing GB2 edge costs along moving trials

The centered exponential depth is bounded below by the
centered arrival mark at every sampled rank. The arrival strong law
then supplies a summable exponential envelope. This controls moving
trials even when one of the two widths vanishes.

## Deviations

This is a deterministic pathwise statement. The total width has a
strictly positive finite limit. The width fractions sum to one.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge

variable {E : ℕ → ℝ}

theorem marks_summable (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    {c : ℝ} (hc : 0 < c) :
    Summable (fun i ↦ exp (-(c * (E i - E 0)))) := by
  have ht : Tendsto (fun i ↦ (E i - E 0) / (i:ℝ)) atTop (𝓝 1) := by
    simp_rw [sub_div]
    simpa only [sub_zero] using
      hE.sub ((tendsto_const_nhds (x := E 0)).div_atTop tendsto_natCast_atTop_atTop)
  apply Summable.of_norm_bounded_eventually_nat
    (summable_exp_nat_mul_iff.mpr (show -(c / 2) < 0 from neg_lt_zero.mpr (half_pos hc)))
  filter_upwards [ht.eventually_const_lt (half_lt_self one_pos), eventually_gt_atTop 0]
    with i hi hi'
  have he := (lt_div_iff₀ (Nat.cast_pos.mpr hi')).mp hi
  rw [Real.norm_of_nonneg (exp_pos _).le, exp_le_exp]
  linarith [mul_lt_mul_of_pos_left he hc]

theorem cost_summable (h : StrictMono E) (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    {W U K : ℝ} (hW : 0 < W) (hu : 0 ≤ U) (hk : 0 ≤ K) (hwid : U + K = 1) (B : ℝ) :
    Summable (fun i ↦ penalty U K ((E i - E 0) / W - B)) := by
  apply Summable.of_nonneg_of_le (fun _ ↦ penalty_nonneg hu hk _)
    _ ((marks_summable hE (inv_pos.mpr hW)).mul_left ((1 + penalty U K (-B)) * exp B))
  intro i
  rw [← div_eq_inv_mul]
  exact penalty_shift_bound hu hk hwid B
    (div_nonneg (sub_nonneg.mpr (h.monotone (Nat.zero_le i))) hW.le)

theorem cost_limit (h : StrictMono E) (h0 : 0 < E 0)
    (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {w ρ u k b : ℕ → ℝ} {W U K B : ℝ}
    (hw : ∀ n, 0 < w n) (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n)
    (hwid : ∀ n, u n + k n = 1) (hW : 0 < W) (tw : Tendsto w atTop (𝓝 W))
    (tρ : Tendsto ρ atTop (𝓝 1)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 K)) (tb : Tendsto b atTop (𝓝 B)) :
    Tendsto (fun n ↦ ∑ i ∈ Finset.range (N n),
      penalty (u n) (k n) (ρ n * depth E (N n) i / w n - b n)) atTop
      (𝓝 (∑' i, penalty U K ((E i - E 0) / W - B))) := by
  have hUK : 0 < U + K := by
    have he := tendsto_nhds_unique (tu.add tk)
      (tendsto_const_nhds.congr (fun n ↦ (hwid n).symm))
    rw [he]
    exact one_pos
  let c := W⁻¹ / 2
  have hc : 0 < c := half_pos (inv_pos.mpr hW)
  have tc : Tendsto (fun n ↦ ρ n / w n) atTop (𝓝 W⁻¹) := by
    simpa only [Pi.div_def, one_div] using tρ.div tw hW.ne'
  let A (n : ℕ) := (1 + penalty (u n) (k n) (-(b n))) * exp (b n)
  let L := (1 + penalty U K (-B)) * exp B
  have tA : Tendsto A atTop (𝓝 L) :=
    ((penalty_limit hu hk hUK tu tk tb.neg).const_add 1).mul
      ((Real.continuous_exp.tendsto B).comp tb)
  let C := |L| + 1
  have hC : 0 < C := by unfold C; positivity
  let F (n i : ℕ) := if i < N n then
      penalty (u n) (k n) (ρ n * depth E (N n) i / w n - b n) else 0
  have tf (i : ℕ) : Tendsto (fun n ↦ F n i) atTop (𝓝 (penalty U K ((E i - E 0) / W - B))) := by
    have tz := ((tρ.mul ((depth_fixed hE i).comp hN)).div tw hW.ne').sub tb
    rw [one_mul] at tz
    apply (penalty_limit hu hk hUK tu tk tz).congr'
    filter_upwards [hN.eventually (eventually_gt_atTop i)] with n hn
    exact (ite_eq_left hn).symm
  have hb : ∀ᶠ n in atTop, ∀ i, ‖F n i‖ ≤ C * exp (-(c * (E i - E 0))) := by
    filter_upwards [tc.eventually_const_lt (half_lt_self (inv_pos.mpr hW)),
      tρ.eventually_const_lt one_pos, tA.eventually_lt_const
        (show L < C by unfold C; linarith [le_abs_self L])] with n hn hρn hAn
    intro i
    by_cases hi : i < N n
    · have hD : c * (E i - E 0) ≤ ρ n * depth E (N n) i / w n := by
        have ht := mul_le_mul_of_nonneg_right hn.le
          (sub_nonneg.mpr (h.monotone (Nat.zero_le i)))
        refine ht.trans ?_
        rw [div_mul_eq_mul_div]
        exact div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_left (depth_lower h h0 hi) hρn.le) (hw n).le
      have hz := (mul_nonneg hc.le (sub_nonneg.mpr (h.monotone (Nat.zero_le i)))).trans hD
      rw [show F n i = _ from ite_eq_left hi, Real.norm_of_nonneg (penalty_nonneg (hu n) (hk n) _)]
      apply (penalty_shift_bound (hu n) (hk n) (hwid n) (b n) hz).trans
      exact mul_le_mul hAn.le (exp_le_exp.mpr (neg_le_neg hD)) (exp_pos _).le hC.le
    · rw [show F n i = 0 from ite_eq_right hi, norm_zero]
      exact mul_nonneg hC.le (exp_pos _).le
  apply (tendsto_tsum_of_dominated_convergence ((marks_summable hE hc).mul_left C) tf hb).congr
  intro n
  rw [tsum_eq_sum (s := Finset.range (N n))
    (fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi))]
  exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)

end Asymptotics.GB2Edge
end
