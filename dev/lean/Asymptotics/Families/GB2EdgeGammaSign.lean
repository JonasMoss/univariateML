module

public import Asymptotics.Families.GB2EdgeGammaSecant

set_option linter.style.header false

/-! # The inward derivative at a winning inverse transformed gamma fit

For each positive second width, compare fixed trials on arbitrarily
long finite rows. A diagonal choice makes their difference quotient
at most the width. The moving secant limit then gives its sign.

## Deviations

The conclusion is a weak inequality for every winning gamma trial.
Strictness requires excluding a vanishing derivative separately.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

private def inwardTrial (q : Trial) {k : ℝ} (hk : 0 < k) : Trial where
  w := q.w + k
  u := q.w / (q.w + k)
  k := k / (q.w + k)
  b := q.w * q.b / (q.w + k)
  pos := add_pos q.pos hk
  left := (div_pos q.pos (add_pos q.pos hk)).le
  right := (div_pos hk (add_pos q.pos hk)).le
  unit := by rw [← add_div, div_self (add_pos q.pos hk).ne']

private theorem row_bound {E : ℕ → ℝ} {q : Trial} (h : Arrival E) (hk : q.k = 0)
    (hq : Wins (limit E) (some q)) {k : ℝ} (hp : 0 < k) (i : ℕ) :
    ∃ n > i, (axisScore (scaledDepth E n 1) n (1 / n) (q.w * q.b) q.w k -
      axisScore (scaledDepth E n 1) n (1 / n) (q.w * q.b) q.w 0) / k ≤ k := by
  have ht (r : Trial) : Tendsto (fun n ↦ sample E n 1 (some r)) atTop
      (𝓝 (limit E (some r))) := fixed_limit h tendsto_id tendsto_const_nhds _
  have hdiff := ((ht (inwardTrial q hp)).sub (ht q)).div_const k
  have hle := div_nonpos_of_nonpos_of_nonneg
    (sub_nonpos.mpr (hq (some (inwardTrial q hp)))) hp.le
  obtain ⟨n,hn,hb⟩ := ((eventually_gt_atTop i).and
    (hdiff.eventually_lt_const (hle.trans_lt hp))).exists
  have hn' : 0 < n := (Nat.zero_le _).trans_lt hn
  have hu : q.u = 1 := by simpa only [hk,add_zero] using q.unit
  refine ⟨n,hn,?_⟩
  rw [sample_axis E hn', sample_axis E hn'] at hb
  simpa only [inwardTrial,mul_div_cancel₀ _ (add_pos q.pos hp).ne',hu,hk,mul_one,mul_zero]
    using hb.le

theorem inward_nonpos {E : ℕ → ℝ} {q : Trial} (h : Arrival E) (hk : q.k = 0)
    (hq : Wins (limit E) (some q)) : inward E q.w (q.w * q.b) ≤ 0 := by
  let k (i : ℕ) := 1 / ((i:ℝ) + 1)
  have hp (i : ℕ) : 0 < k i := by unfold k; positivity
  have tk : Tendsto k atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  choose N hN hb using fun i ↦ row_bound h hk hq (hp i) i
  have tN : Tendsto N atTop atTop := tendsto_atTop_mono (fun i ↦ (hN i).le) tendsto_id
  have hn (i : ℕ) : 0 < N i := (Nat.zero_le _).trans_lt (hN i)
  have hs := gamma_secant (ρ := fun _ ↦ 1) (u := fun _ ↦ q.w) (d := fun _ ↦ q.w * q.b)
    h tN hn (fun _ ↦ q.pos) hp q.pos tendsto_const_nhds tendsto_const_nhds tk tendsto_const_nhds
  exact le_of_tendsto_of_tendsto hs tk (.of_forall hb)

end
end Asymptotics.GB2Edge
end
