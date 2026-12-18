module

public import Asymptotics.Families.GB2EdgeArea
public import Asymptotics.Families.GB2EdgeTail
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # Continuity of the joint GB2 edge experiment

Center the arrivals at the first mark and express widths as a positive
total times a point on the unit segment. A summable exponential envelope
controls the score series locally, including at either endpoint of the
segment.

## Deviations

The arrival path is strictly increasing and satisfies the strong law.
The zero-width choice has its own hard criterion and is excluded here.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def score (E : ℕ → ℝ) (w u k b : ℝ) :=
  w * (b + area (penalty u k)) - ∑' i, penalty u k ((E i - E 0) / w - b)

variable {E : ℕ → ℝ}

theorem score_limit (h : StrictMono E) (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    {w u k b : ℕ → ℝ} {W U K B : ℝ}
    (hw : ∀ n, 0 < w n) (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n)
    (hwid : ∀ n, u n + k n = 1) (hW : 0 < W)
    (tw : Tendsto w atTop (𝓝 W)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 K)) (tb : Tendsto b atTop (𝓝 B)) :
    Tendsto (fun n ↦ score E (w n) (u n) (k n) (b n)) atTop (𝓝 (score E W U K B)) := by
  have hd : Tendsto (fun n ↦ area (penalty (u n) (k n))) atTop (𝓝 (area (penalty U K))) := by
    simpa only [drift, lt_self_iff_false, ite_false] using
      drift_limit (R := fun _ ↦ 0) (fun _ ↦ le_rfl) hu hk hwid tendsto_const_nhds tu tk
  have hUK : 0 < U + K := by
    have hsum : U + K = 1 := tendsto_nhds_unique (tu.add tk)
      (tendsto_const_nhds.congr (fun n ↦ (hwid n).symm))
    exact hsum.symm ▸ zero_lt_one
  have hc := ((penalty_limit hu hk hUK tu tk tb.neg).const_add 1).mul tb.rexp
  let C := (1 + penalty U K (-B)) * exp B + 1
  let V := W + 1
  have hv : 0 < V := by unfold V; positivity
  unfold score
  apply (tw.mul (tb.add hd)).sub
  refine tendsto_tsum_of_dominated_convergence
    ((marks_summable hE (inv_pos.mpr hv)).mul_left C) ?_ ?_
  · intro i
    exact penalty_limit hu hk hUK tu tk ((tendsto_const_nhds.div tw hW.ne').sub tb)
  filter_upwards [tw.eventually_lt_const (show W < V by unfold V; linarith),
    hc.eventually_lt_const (show _ < C from lt_add_one _)] with n hn hcn
  intro i
  have hi := sub_nonneg.mpr (h.monotone (Nat.zero_le i))
  have hz := div_nonneg hi (hw n).le
  rw [← div_eq_inv_mul, Real.norm_of_nonneg (penalty_nonneg (hu n) (hk n) _)]
  apply (penalty_shift_bound (hu n) (hk n) (hwid n) (b n) hz).trans
  apply mul_le_mul hcn.le (exp_le_exp.mpr (neg_le_neg
    (div_le_div_of_nonneg_left hi (hw n) hn.le))) (exp_pos _).le
  exact le_trans (mul_nonneg (add_nonneg zero_le_one (penalty_nonneg (hu n) (hk n) _))
    (exp_pos _).le) hcn.le

end
end Asymptotics.GB2Edge
end
