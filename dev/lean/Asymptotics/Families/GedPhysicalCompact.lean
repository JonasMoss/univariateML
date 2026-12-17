module

public import Asymptotics.Families.GedPhysicalScore
public import Asymptotics.Families.Ged

set_option linter.style.header false

/-! # Compact upper levels of the closed fixed-skew likelihood

A common linear penalty bound holds for finite powers at least one
and for the feasible hard interval. Two different observations force
a positive lower bound on the span. The log height then bounds the
span from above and the same penalty bounds the join.

## Deviations

We assume a nonconstant sample and a fixed interior skew fraction.
The bounds depend on the sample and likelihood level. They apply whether
or not the mean is held.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart

variable {n : ℕ} {r a d : ℝ} {held : Bool} {x : Fin n → ℝ} {p : Param}

private theorem distance_lower (hr : r ∈ Ioo (0 : ℝ) 1) (z : ℝ) :
    |z| ≤ distance r z := by
  rw [distance]
  have hp := hr.1
  have hq := sub_pos.mpr hr.2
  have hl := (le_div_iff₀ hp).mpr
    (mul_le_of_le_one_right (le_max_right (-z) 0) hr.2.le)
  have hu := (le_div_iff₀ hq).mpr
    (mul_le_of_le_one_right (le_max_right z 0) (sub_le_self 1 hp.le))
  refine le_trans ?_ (add_le_add hl hu)
  exact abs_le.mpr ⟨by linarith [le_max_left (-z) 0, le_max_right z 0],
    by linarith [le_max_right (-z) 0, le_max_left z 0]⟩

private theorem penalty_lower (hr : r ∈ Ioo (0 : ℝ) 1) (hd : 0 < d)
    (hmin : d ≤ 2 * halfExt p.2) (hp : feasible held x p) (i : Fin n) :
    d * |x i - join r p| / p.1.2 ≤ cap n p + 1 - score r x p := by
  have hW := hp.1.1
  have he : d * |x i - join r p| / p.1.2 ≤ edge r (x i) p := by
    rw [edge, breadth, ← div_eq_mul_inv, div_div_eq_mul_div]
    apply div_le_div_of_nonneg_right _ hW.le
    rw [mul_comm d]
    exact mul_le_mul (distance_lower hr _) hmin hd.le (distance_nn hr _)
  rcases hp.1.2.1.eq_or_lt with ht | ht
  · have h := (hard_iff hr ht.symm hp.1 (x i)).mpr (hp.2 ht.symm i)
    rw [score_hard r ht.symm]
    linarith only [he,h]
  have h := Ged.linear_loss (edge_nn hr hp.1 (x i)) ((one_le_div ht).mpr hp.1.2.2.1)
  linarith only [he, h, score_penalty (x := x) hr hp.1 ht i]

private theorem span_bounds {N D : ℝ} (ha : 0 < a) (hn : 0 < N) (hD : 0 < D) (L : ℝ) :
    ∃ l > 0, ∃ u > 0, ∀ s > 0, L ≤ -N * log (a * s) →
      2 * N * D / s ≤ -N * log (a * s) + 1 - L → s ∈ Icc l u := by
  let C := 1 + |1 - L - N - N * log (a * D)|
  have hc : 0 < C := by unfold C; positivity
  refine ⟨N * D / C, by positivity, exp (-L/N)/a, by positivity, ?_⟩
  intro s hs hl hu
  have h := log_le_sub_one_of_pos (div_pos hD hs)
  rw [log_div hD.ne' hs.ne'] at h
  rw [log_mul ha.ne' hs.ne'] at hl hu
  constructor
  · rw [div_le_iff₀ hc, mul_comm s, ← div_le_iff₀ hs]
    have hc' : 1 - L - N - N * log (a * D) ≤ C :=
      (le_abs_self _).trans (le_add_of_nonneg_left zero_le_one)
    rw [log_mul ha.ne' hD.ne'] at hc'
    simp only [div_eq_mul_inv] at hu h ⊢
    linarith only [hc', hu, mul_le_mul_of_nonneg_left h hn.le]
  · rw [le_div_iff₀ ha, ← log_le_iff_le_exp (mul_pos hs ha), log_mul hs.ne' ha.ne',
      le_div_iff₀ hn]
    linarith only [hl]

private theorem levels (hx : ∃ i j, x i ≠ x j) (held : Bool)
    (hr : r ∈ Ioo (0 : ℝ) 1) (L : ℝ) (ha : 0 < a) (hd : 0 < d)
    (hfact : ∀ t ∈ Icc (0 : ℝ) 1, a ≤ factor t)
    (hhalf : ∀ t ∈ Icc (0 : ℝ) 1, d ≤ 2 * halfExt t) :
    ∃ l > 0, ∃ u M, ∀ p, feasible held x p → L ≤ score r x p →
      p.1.2 ∈ Icc l u ∧ |p.1.1| ≤ M := by
  obtain ⟨i,j,hij⟩ := hx
  have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  let D := d * |x i - x j| / (4 * n)
  have hD : 0 < D := div_pos (mul_pos hd (abs_pos.mpr (sub_ne_zero.mpr hij))) (by positivity)
  obtain ⟨l,hl,u,hu,hbounds⟩ := span_bounds ha hn hD L
  let C := |- (n:ℝ) * log (a*l) + 1 - L|
  refine ⟨l,hl,u,|x i| + C * u / d + u/2,?_⟩
  intro p hp hc
  have hW := hp.1.1
  have hshape : p.2 ∈ Icc (0 : ℝ) 1 := ⟨hp.1.2.1,hp.1.2.2.1⟩
  have hcap : cap n p ≤ -(n:ℝ) * log (a * p.1.2) := by
    apply mul_le_mul_of_nonpos_left _ (neg_nonpos.mpr hn.le)
    apply log_le_log (mul_pos ha hW)
    rw [mul_comm a]
    exact mul_le_mul_of_nonneg_left (hfact _ hshape) hW.le
  have hpen := penalty_lower hr hd (hhalf _ hshape) hp
  have hspan : p.1.2 ∈ Icc l u := by
    apply hbounds _ hW ((hc.trans (score_le hr hp.1)).trans hcap)
    have h : d * |x i - x j| / p.1.2 ≤
        d * |x i - join r p| / p.1.2 + d * |x j - join r p| / p.1.2 := by
      rw [← add_div, ← mul_add]
      apply div_le_div_of_nonneg_right _ hW.le
      apply mul_le_mul_of_nonneg_left _ hd.le
      simpa only [abs_sub_comm (join r p) (x j)] using abs_sub_le (x i) (join r p) (x j)
    have he : 2 * n * D = d * |x i - x j| / 2 := by unfold D; field_simp; ring
    rw [he, div_right_comm]
    linarith only [h, hpen i, hpen j, hc, hcap]
  have hC : d * |x i - join r p| / p.1.2 ≤ C := by
    have h := mul_le_mul_of_nonpos_left
      (log_le_log (mul_pos ha hl) (mul_le_mul_of_nonneg_left hspan.1 ha.le))
      (neg_nonpos.mpr hn.le)
    apply le_trans _ (le_abs_self _)
    linarith only [hpen i, hc, h, hcap]
  have hj : |x i - join r p| ≤ C * u / d := by
    rw [le_div_iff₀ hd, mul_comm _ d]
    exact ((div_le_iff₀ hW).mp hC).trans (mul_le_mul_of_nonneg_left hspan.2 (abs_nonneg _))
  have hj' : |join r p - p.1.1| ≤ u/2 := by
    rw [join_eq r hp.1, sub_right_comm, sub_self, zero_sub, abs_neg, abs_div,
      abs_mul, abs_of_pos hW, abs_of_pos (two_pos : (0 : ℝ) < 2)]
    have h : |1 - 2*r| ≤ 1 := abs_le.mpr ⟨by linarith [hr.2], by linarith [hr.1]⟩
    exact div_le_div_of_nonneg_right ((mul_le_of_le_one_left hW.le h).trans hspan.2) zero_le_two
  refine ⟨hspan, abs_le.mpr ?_⟩
  constructor <;> linarith only [(abs_le.mp hj).1, (abs_le.mp hj).2,
    (abs_le.mp hj').1, (abs_le.mp hj').2, (abs_le.mp (le_refl |x i|)).1,
    (abs_le.mp (le_refl |x i|)).2]

/-- Compact containment of each finite superlevel in the full closure. -/
theorem compact (hx : ∃ i j, x i ≠ x j) (held : Bool) {r : ℝ}
    (hr : r ∈ Ioo (0 : ℝ) 1) (L : ℝ) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain held ∧
      ∀ p, feasible held x p → L ≤ score r x p → p ∈ K := by
  have hc : ContinuousOn factor (Icc 0 1) :=
    fun _ h ↦ (factor_cont h.1).continuousWithinAt
  have he : ContinuousOn (fun t ↦ 2 * halfExt t) (Icc 0 1) :=
    fun _ h ↦ (continuousAt_const.mul (half_cont h.1)).continuousWithinAt
  obtain ⟨t,ht,ha⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr zero_le_one) hc
  obtain ⟨s,hs,hd⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr zero_le_one) he
  obtain ⟨l,hl,u,M,h⟩ := levels hx held hr L (factor_pos ht.1)
    (mul_pos two_pos (half_pos hs.1)) (fun _ h ↦ ha h) (fun _ h ↦ hd h)
  let K : Set Param := ((Icc (-M) M ×ˢ Icc l u) ×ˢ Icc 0 1) ∩
    {p | held = true → p.1.1 = 1/2}
  refine ⟨K, ?_, ?_, ?_⟩
  · apply ((isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc).inter_right
    cases held
    · simp
    · simp only [true_implies]
      exact isClosed_eq (by fun_prop) continuous_const
  · exact fun _ hp ↦ ⟨hl.trans_le hp.1.1.2.1, hp.1.2.1, hp.1.2.2, hp.2⟩
  · intro p hp hc'
    obtain ⟨hw,hm⟩ := h p hp hc'
    exact ⟨⟨⟨abs_le.mp hm,hw⟩,hp.1.2.1,hp.1.2.2.1⟩,hp.1.2.2.2⟩

end Asymptotics.GedPhysical
