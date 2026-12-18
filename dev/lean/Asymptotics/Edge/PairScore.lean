module

public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# A pair of perturbed endpoint optima

Each one-dimensional oracle has a quadratic likelihood gap on a
cleared neighborhood. If the interaction is smaller than half the gap
at the boundary of a common box, the joint likelihood has a local
maximum inside the box. The bound applies to every point in the box
that beats the oracle pair, including all compact maximizers.

## Deviations

This deterministic comparison requires continuity only on the box.
It imposes neither independence nor a relationship between the two
endpoint scales. Global optimality requires a separate argument.
-/

@[expose] public section

open Set Filter Topology

namespace Asymptotics.Edge.PairScore

/-- One-sided likelihood drop and feasibility on a neighborhood of
an oracle root, with a bound on the root in its own units. -/
structure Peak (f : ℝ → ℝ) (D : ℝ → Prop) (t M r c : ℝ) : Prop where
  bounded : |t| ≤ M
  feasible : ∀ u, |u - t| ≤ r → D u
  gap : ∀ u, |u - t| ≤ r → c * (u - t)^2 ≤ f t - f u

variable {f g : ℝ → ℝ} {D E : ℝ → Prop} {x y M N r s a b : ℝ}

theorem Peak.mono (h : Peak f D x M r a) (hM : M ≤ N) (hr : s ≤ r) (ha : b ≤ a) :
    Peak f D x N s b :=
  ⟨h.bounded.trans hM, fun u hu ↦ h.feasible u (hu.trans hr),
    fun u hu ↦ (mul_le_mul_of_nonneg_right ha (sq_nonneg _)).trans (h.gap u (hu.trans hr))⟩

variable {F : ℝ × ℝ → ℝ} {e k : ℝ}

theorem inside (hx : Peak f D x M r a) (hy : Peak g E y M r a)
    (ha : 0 < a) (he : 2 * e < a * r ^ 2)
    (h : ∀ z ∈ Metric.closedBall (x, y) r, |F z - f z.1 - g z.2 - k| ≤ e)
    {z : ℝ × ℝ} (hz : z ∈ Metric.closedBall (x, y) r) (hw : F (x, y) ≤ F z) :
    z ∈ Metric.ball (x, y) r := by
  have hr := Metric.mem_closedBall.mp hz
  have h0 : 0 ≤ r := dist_nonneg.trans hr
  have h1 := (abs_le.mp (h (x, y) (Metric.mem_closedBall_self h0))).1
  have h2 := (abs_le.mp (h z hz)).2
  rw [Prod.dist_eq, Real.dist_eq, Real.dist_eq] at hr
  have hx' := hx.gap z.1 (max_le_iff.mp hr).1
  have hy' := hy.gap z.2 (max_le_iff.mp hr).2
  have H : a * (z.1-x)^2 + a * (z.2-y)^2 < a * r ^ 2 := by
    dsimp only at h1
    linarith
  rw [Metric.mem_ball, Prod.dist_eq, Real.dist_eq, Real.dist_eq, max_lt_iff]
  constructor
  · by_contra! ht
    have hsq := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h0 ht 2) ha.le
    rw [sq_abs] at hsq
    linarith [mul_nonneg ha.le (sq_nonneg (z.2-y))]
  · by_contra! ht
    have hsq := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h0 ht 2) ha.le
    rw [sq_abs] at hsq
    linarith [mul_nonneg ha.le (sq_nonneg (z.1-x))]

/-- Every box maximizer is interior, so at least one feasible local
maximizer exists inside the prescribed radius. -/
theorem exists_local (hx : Peak f D x M r a) (hy : Peak g E y M r a)
    (hr : 0 < r) (ha : 0 < a) (he : 2 * e < a * r ^ 2)
    (h : ∀ z ∈ Metric.closedBall (x, y) r, |F z - f z.1 - g z.2 - k| ≤ e)
    (hc : ContinuousOn F (Metric.closedBall (x, y) r)) :
    ∃ z ∈ Metric.ball (x, y) r, D z.1 ∧ E z.2 ∧ IsLocalMax F z := by
  have ht := Metric.mem_closedBall_self (x := (x, y)) hr.le
  obtain ⟨z,hz,hm⟩ := (isCompact_closedBall (x, y) r).exists_isMaxOn ⟨_,ht⟩ hc
  have hi := inside hx hy ha he h hz (hm ht)
  have H := Metric.mem_closedBall.mp hz
  rw [Prod.dist_eq, Real.dist_eq, Real.dist_eq, max_le_iff] at H
  exact ⟨z,hi,hx.feasible _ H.1,hy.feasible _ H.2,
    hm.isLocalMax (Filter.mem_of_superset (Metric.isOpen_ball.mem_nhds hi)
      Metric.ball_subset_closedBall)⟩

end Asymptotics.Edge.PairScore
end
