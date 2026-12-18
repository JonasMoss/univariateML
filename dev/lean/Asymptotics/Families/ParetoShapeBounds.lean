module

public import Asymptotics.Families.ParetoJointTransfer
import Asymptotics.Families.ParetoShapeNormalizer
import all Asymptotics.Families.ParetoScaleBounds

set_option linter.style.header false

/-!
# Confinement of a Pareto threshold and upper shape

The upper shape multiplies an increasing positive penalty in the excess.
One observation near the true endpoint bounds every feasible threshold
from above. If at least half the sample is well above that observation,
the aggregate penalty dominates growth of the normalizing factor at
large shape. On the resulting shape interval a separate bound in the
excess controls arbitrarily low trial thresholds.

## Deviations

The lower exponent is fixed above one, and the physical scale is held.
The deterministic statement assumes two sample count bounds.
-/

public section

open Real Set
namespace Asymptotics.ParetoShapeGlobal

open ParetoClanMoving UnivariateML.Beta
open ParetoJointTransfer (region)

variable {p : GB2.Parameter}

private noncomputable def penalty (p : GB2.Parameter) (y : ℝ) :=
  log (1 + exp (p 0 * (log y - log (p 3))))

private theorem penalty_pos (p : GB2.Parameter) (y : ℝ) : 0 < penalty p y :=
  Real.log_pos (lt_add_of_pos_right _ (exp_pos _))

private theorem penalty_mono (hp : p ∈ GB2.domain) {δ y : ℝ} (hδ : 0 < δ) (hy : δ ≤ y) :
    penalty p δ ≤ penalty p y :=
  Real.log_le_log (by positivity) (add_le_add_right (Real.exp_le_exp.mpr
    (mul_le_mul_of_nonneg_left (sub_le_sub_right (Real.log_le_log hδ hy) _) hp.1.le)) _)

private theorem pointwise (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {x u q : ℝ} (hx : u < x) (hq : 0 < q) :
    let f := log (density u (p 3) (p 0) (p 1) q x)
    f ≤ log (p 0) - log (p 3) - logBeta (p 1, q) - penalty p (x - u) * q ∧
    f ≤ log (p 0) - logBeta (p 1, q) - log (x - u) := by
  dsimp only
  rw [density, ite_eq_left hx, log_exp, GB2LogLaw.logDensity_eq]
  have hl : p 0 * (log (x - u) - log (p 3)) ≤ penalty p (x - u) := by
    nth_rw 1 [← log_exp (p 0 * (log (x - u) - log (p 3)))]
    exact Real.log_le_log (exp_pos _) (le_add_of_nonneg_left zero_le_one)
  have h := mul_le_mul_of_nonneg_left hl hp.2.1.le
  have hpos := penalty_pos p (x - u)
  unfold penalty at *
  constructor
  · rcases le_total (log (x - u)) (log (p 3)) with he | he
    · linarith only [mul_nonneg (sub_nonneg.mpr ha.le) (sub_nonneg.mpr he),
        mul_nonneg hp.2.1.le hpos.le]
    · linarith only [h, he]
  · linarith only [h, mul_nonneg hq.le hpos.le]

private theorem shape_sum {n : ℕ} {d : ℕ → ℝ} {u q t δ : ℝ}
    (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (hq : 0 < q)
    (hv : ∀ i ∈ Finset.range n, u < d i) (hu : u ≤ t + δ) (hδ : 0 < δ)
    (hcount : (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤
      (n : ℝ) * (1 / 2)) :
    ∑ i ∈ Finset.range n, log (density u (p 3) (p 0) (p 1) q (d i)) ≤
      (n : ℝ) * (log (p 0) - log (p 3) - logBeta (p 1, q) - penalty p δ / 2 * q) := by
  let C := log (p 0) - log (p 3) - logBeta (p 1, q)
  let b := penalty p δ * q
  have hb : 0 < b := mul_pos (penalty_pos p δ) hq
  calc
    _ ≤ ∑ i ∈ Finset.range n, ((C - b) + (if d i ≤ t + 2 * δ then (1 : ℝ) else 0) * b) := by
      apply Finset.sum_le_sum
      intro i hi
      apply (pointwise hp ha (hv i hi) hq).1.trans
      split_ifs with he
      · rw [one_mul, sub_add_cancel]
        exact sub_le_self _ (mul_pos (penalty_pos _ _) hq).le
      · rw [zero_mul, add_zero]
        exact sub_le_sub_left (mul_le_mul_of_nonneg_right
          (penalty_mono hp hδ (by linarith)) hq.le) _
    _ ≤ (n : ℝ) * (C - b) + (n : ℝ) * (1 / 2) * b := by
      rw [Finset.sum_add_distrib, ← Finset.sum_mul, Finset.sum_const, Finset.card_range,
        nsmul_eq_mul]
      exact add_le_add le_rfl (mul_le_mul_of_nonneg_right hcount hb.le)
    _ = _ := by unfold C b; ring

/-- Outside one deterministic rectangle every candidate scores at most
the prescribed benchmark, under a pair of empirical count conditions. -/
theorem exterior_box (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t B : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, p 2) ∈ K ∧
    ∀ n (d : ℕ → ℝ), (∀ i, t < d i) → (∃ i ∈ Finset.range n, d i ≤ t + δ) →
      (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤
        (n : ℝ) * (1 / 2) →
      ∀ z ∈ region \ K, ∑ i ∈ Finset.range n, criterion p (d i) z ≤
        (((n : ℝ) * B : ℝ) : EReal) := by
  obtain ⟨l, r, C, hl, ht, hc, hb⟩ := normalizer_bounds hp.2.1 hp.2.2.1
    (half_pos (penalty_pos p δ)) (B - (log (p 0) - log (p 3)))
  let R := exp (log (p 0) + C - B)
  have hR : 0 < R := exp_pos _
  refine ⟨Icc (t - R) (t + δ) ×ˢ Icc l r, isCompact_Icc.prod isCompact_Icc,
    fun _ hz ↦ hl.trans_le hz.2.1,
    ⟨⟨sub_le_self _ hR.le, le_add_of_nonneg_right hδ.le⟩, ht⟩, ?_⟩
  rintro n d hd ⟨j,hj,hmin⟩ hcount ⟨u,q⟩ ⟨hpos,hbad⟩
  change 0 < q at hpos
  refine ParetoScaleGlobal.total_bound (p := params p q) (d := d) (u := u) (b := p 3) ?_
  intro hv
  change ∑ i ∈ Finset.range n, log (density u (p 3) (p 0) (p 1) q (d i)) ≤ (n : ℝ) * B
  have hu := (hv j hj).le.trans hmin
  by_cases hq : q ∈ Icc l r
  · have hlow : u < t - R := lt_of_not_ge fun h ↦ hbad ⟨⟨h, hu⟩, hq⟩
    have hsum (i : ℕ) (hi : i ∈ Finset.range n) :
        log (density u (p 3) (p 0) (p 1) q (d i)) ≤ B := by
      have he : log (p 0) + C - B < log (d i - u) :=
        (lt_log_iff_exp_lt (sub_pos.mpr (hv i hi))).mpr (show R < d i - u by linarith [hd i])
      exact (pointwise hp ha (hv i hi) hpos).2.trans (by linarith only [he, hc q hq])
    simpa using Finset.sum_le_sum hsum
  · refine (shape_sum hp ha hpos hv hu hδ hcount).trans ?_
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
    linarith only [hb q hpos hq]

end Asymptotics.ParetoShapeGlobal
end
