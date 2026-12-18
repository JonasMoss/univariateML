module

public import Asymptotics.Families.GB2EdgeGain

set_option linter.style.header false

/-! # Excluding positive limiting width for crowded arrivals

If every fixed mark approaches the first, every fixed prefix of the
penalty series converges to its length times one common penalty. An
arbitrarily long prefix exceeds the bounded gain available to a trial
converging to positive width.

## Deviations

This is a deterministic exclusion for convergent trials. Compactness
of nonhard competitors on the paths under consideration is separate.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge

theorem no_crowd {E : ℕ → ℕ → ℝ} (h : ∀ n, Arrival (E n))
    (hz : ∀ i, Tendsto (fun n ↦ E n i - E n 0) atTop (𝓝 0)) {p : ℕ → Trial} {q : Trial}
    (ha : Approaches p q) (hp : ∀ n, 0 ≤ limit (E n) (some (p n))) : False := by
  obtain ⟨tw,tu,tk,tb⟩ := ha
  have ta : Tendsto (fun n ↦ area (penalty (p n).u (p n).k)) atTop
      (𝓝 (area (penalty q.u q.k))) := by
    simpa only [drift, lt_self_iff_false, ite_false] using
      drift_limit (R := fun _ ↦ 0) (fun _ ↦ le_rfl) (fun n ↦ (p n).left)
        (fun n ↦ (p n).right) (fun n ↦ (p n).unit) tendsto_const_nhds tu tk
  have tc (i : ℕ) : Tendsto (fun n ↦ penalty (p n).u (p n).k
      ((E n i - E n 0) / (p n).w - (p n).b)) atTop (𝓝 (penalty q.u q.k (-q.b))) := by
    apply penalty_limit (fun n ↦ (p n).left) (fun n ↦ (p n).right)
      (by rw [q.unit]; exact one_pos) tu tk
    simpa only [Pi.div_apply, zero_div, zero_sub] using ((hz i).div tw q.pos.ne').sub tb
  have hb (m : ℕ) : (m : ℝ) * penalty q.u q.k (-q.b) ≤ q.w * (q.b + area (penalty q.u q.k)) := by
    have ts := tendsto_finsetSum (Finset.range m) (fun i _ ↦ tc i)
    simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul] at ts
    apply le_of_tendsto_of_tendsto ts (tw.mul (tb.add ta))
    filter_upwards with n
    have hs := cost_summable (h n).strict (h n).growth (p n).pos (p n).left (p n).right
      (p n).unit (p n).b
    exact (hs.sum_le_tsum (Finset.range m)
      (fun _ _ ↦ penalty_nonneg (p n).left (p n).right _)).trans (sub_nonneg.mp (hp n))
  have hn : 0 ≤ q.b + area (penalty q.u q.k) := by
    apply nonneg_of_mul_nonneg_right _ q.pos
    simpa using hb 0
  have hc : 0 < penalty q.u q.k (-q.b) := by
    rcases q.left.eq_or_lt with hu|hu
    · have hk : q.k = 1 := by simpa only [← hu, zero_add] using q.unit
      rw [← hu, hk, kink_area] at hn
      rw [← hu, hk, penalty, ite_eq_right (lt_irrefl _), div_one, neg_neg]
      exact lt_of_lt_of_le (by linarith : 0 < q.b) (le_max_left _ _)
    · exact penalty_pos hu q.right _
  obtain ⟨m,hm⟩ := exists_nat_gt (q.w * (q.b + area (penalty q.u q.k)) /
    penalty q.u q.k (-q.b))
  exact (not_lt.mpr (hb m)) ((div_lt_iff₀ hc).mp hm)

end Asymptotics.GB2Edge
end
