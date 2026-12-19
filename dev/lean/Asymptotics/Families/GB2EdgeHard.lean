module

public import Asymptotics.Families.GB2EdgeContinuous
public import Asymptotics.Families.GB2EdgeEnvelope
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Excluding collapse onto the hard GB2 corner

A nonhard winner must pay at least the penalty from the first observation.
After dividing the widths by their sum, that cost forces a contradiction
as the sum vanishes. The rescaled contact need not have a finite limit.

## Deviations

The comparison is deterministic. The correction must have a finite limit
along the given directions and a strictly negative limit on the kink axis.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge

theorem no_collapse {u k w b c : ℕ → ℝ} {U K C : ℝ}
    (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n) (hwid : ∀ n, u n + k n = 1)
    (hw : ∀ n, 0 < w n) (tu : Tendsto u atTop (𝓝 U)) (tk : Tendsto k atTop (𝓝 K))
    (tw : Tendsto w atTop (𝓝 0)) (tc : Tendsto c atTop (𝓝 C))
    (hC : U = 0 → C < 0)
    (hfit : ∀ᶠ n in atTop, penalty (u n) (k n) (-b n) ≤ w n * (b n + c n)) :
    False := by
  have hU : 0 ≤ U := ge_of_tendsto tu (.of_forall hu)
  have hK : 0 ≤ K := ge_of_tendsto tk (.of_forall hk)
  have hsum : U + K = 1 :=
    tendsto_nhds_unique (tu.add tk) (tendsto_const_nhds.congr fun n ↦ (hwid n).symm)
  have hlim := penalty_limit hu hk (show 0 < U + K by linarith) tu tk tc
  have hpos : 0 < penalty U K C := by
    rcases hU.eq_or_lt with h|h
    · have hc := hC h.symm
      have he : K = 1 := by linarith
      rw [← h, he, penalty, ite_eq_right (lt_irrefl _), div_one]
      exact (neg_pos.mpr hc).trans_le (le_max_left _ _)
    · exact penalty_pos h hK C
  have hle : (1-0) * penalty U K C ≤ 0 * C := by
    apply le_of_tendsto_of_tendsto ((tw.const_sub 1).mul hlim) (tw.mul tc)
    filter_upwards [hfit, tw.eventually_lt_const zero_lt_one] with n hn hw'
    have hp := penalty_nonneg (hu n) (hk n) (-b n)
    have hb : -b n ≤ c n := by
      have hc := nonneg_of_mul_nonneg_right (hp.trans hn) (hw n)
      linarith
    have hl := penalty_lower (hu n) (hk n) (show 0 < u n + k n by rw [hwid]; exact one_pos)
      (-b n)
    rw [neg_neg, hwid, one_mul] at hl
    refine (mul_le_mul_of_nonneg_left (penalty_anti (hu n) (hk n) hb)
      (sub_nonneg.mpr hw'.le)).trans ?_
    linarith only [hn, mul_le_mul_of_nonneg_left hl (hw n).le]
  linarith only [hpos, hle]

end Asymptotics.GB2Edge
end
