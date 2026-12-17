module

public import Asymptotics.Families.EdgeBothFit
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Local gain at the held-moment half-Laplace law

Differentiate with respect to the squared thin width on both sides
of zero. The Cauchy mean value theorem gives both the comparison between
trials and the second-order limit when the empirical mean tends to one.

## Deviations

This calculation concerns the uncrossed likelihood formula, extended to
a neighborhood of zero. It does not account for penalties after contact.
-/

@[expose] public section

open Set Filter Topology Real
namespace Asymptotics.ThinEdge

private noncomputable def quadSlope (M a : ℝ) :=
  1 / (lapWidth a * (a + lapWidth a)) + (1 + a - M) / (2 * lapWidth a ^ 3)

private theorem quadSlope_cont (M : ℝ) :
    ContinuousAt (fun p : ℝ × ℝ ↦ quadSlope p.1 p.2) (M, 0) := by
  unfold quadSlope lapWidth
  fun_prop (disch := norm_num)

private theorem lap_deriv (M : ℝ) {a : ℝ} (ha : |a| < 1 / 2) :
    HasDerivAt (lapGain M) (2 * a * quadSlope M a) a := by
  have ha' := abs_lt.mp ha
  have hb : 0 < 1 - a ^ 2 := by nlinarith
  have hw : 0 < lapWidth a := sqrt_pos.mpr hb
  have hs : 0 < a + lapWidth a := by
    have h := sq_sqrt hb.le
    change lapWidth a ^ 2 = _ at h
    nlinarith
  have hd := hasDerivAt_id' a
  have hdw : HasDerivAt lapWidth (-a / lapWidth a) a := by
    convert (((hd.pow 2).const_sub 1).sqrt hb.ne') using 1
    · rfl
    simp only [lapWidth, Pi.pow_apply, pow_one, Nat.cast_ofNat, Nat.reduceSub, mul_one]
    ring
  have hj := ((hd.const_add 1).sub hdw).div hdw hw.ne'
  have hm := ((((hasDerivAt_const a (1 : ℝ)).div hdw hw.ne').const_sub 1).mul_const M)
  convert (((hd.add hdw).log hs.ne').neg.add hj).add hm using 1
  · rfl
  simp only [quadSlope, Pi.add_apply, Pi.sub_apply]
  field_simp
  ring

private theorem lap_secant (M : ℝ) {a b : ℝ} (hab : a < b)
    (ha : -(1 / 2) < a) (hb : b < 1 / 2) (h : 0 ≤ a ∨ b ≤ 0) :
    ∃ c ∈ Ioo a b, lapGain M b - lapGain M a = (b ^ 2 - a ^ 2) * quadSlope M c := by
  have hf (x : ℝ) (hx : x ∈ Icc a b) := lap_deriv M
    (abs_lt.mpr ⟨ha.trans_le hx.1, hx.2.trans_lt hb⟩)
  obtain ⟨c, hc, he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (lapGain M) (fun x ↦ 2 * x * quadSlope M x) hab
    (fun x hx ↦ (hf x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ hf x (Ioo_subset_Icc_self hx)) (fun x ↦ x ^ 2) (fun x ↦ 2 * x)
      (by fun_prop) (fun x _ ↦ by convert (hasDerivAt_id' x).pow 2 using 1; simp)
  have hn : c ≠ 0 := by rcases h with h | h <;> linarith [hc.1, hc.2]
  refine ⟨c, hc, mul_right_cancel₀ (mul_ne_zero two_ne_zero hn) ?_⟩
  rw [← he]
  ring

theorem lapGain_step {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ M ∈ Icc (1 / 2 : ℝ) (3 / 2), ∀ a b : ℝ, 0 ≤ a → a < b → b ≤ δ →
      lapGain M a < lapGain M b ∧ lapGain M b - lapGain M a ≤ ε * (b - a) := by
  have hc (M : ℝ) : ContinuousAt (quadSlope M) 0 :=
    (quadSlope_cont M).comp (f := fun x ↦ (M, x)) (by fun_prop)
  have hp : ∀ᶠ x in 𝓝 (0 : ℝ), 0 < quadSlope (3 / 2) x ∧ quadSlope (1 / 2) x < 2 :=
    ((hc (3 / 2)).tendsto.eventually (lt_mem_nhds (by norm_num [quadSlope, lapWidth] :
      0 < quadSlope (3 / 2) 0))).and
      ((hc (1 / 2)).tendsto.eventually (gt_mem_nhds (by norm_num [quadSlope, lapWidth] :
        quadSlope (1 / 2) 0 < 2)))
  obtain ⟨d, hd, hh⟩ := Metric.eventually_nhds_iff.mp hp
  refine ⟨min d (min (1 / 4) (ε / 4)), by positivity, ?_⟩
  intro M hM a b ha hab hb
  obtain ⟨h₁, h₂, h₃⟩ : b ≤ d ∧ b ≤ 1 / 4 ∧ b ≤ ε / 4 := by simpa only [le_min_iff] using hb
  obtain ⟨c, hc', heq⟩ := lap_secant M hab (by linarith) (by linarith) (Or.inl ha)
  have hc₀ := ha.trans_lt hc'.1
  have hbd := hh (y := c) (by
    rw [dist_zero_right, Real.norm_eq_abs, abs_of_pos hc₀]
    exact hc'.2.trans_le h₁)
  have hmono : Antitone (fun u ↦ quadSlope u c) := by
    intro u w huw
    unfold quadSlope
    exact add_le_add le_rfl
      (div_le_div_of_nonneg_right (sub_le_sub_left huw _) (by unfold lapWidth; positivity))
  have hpos := hbd.1.trans_le (hmono hM.2)
  have hle := (hmono hM.1).trans_lt hbd.2
  rw [← sub_pos, heq, sq_sub_sq]
  constructor
  · exact mul_pos (mul_pos (by linarith) (by linarith)) hpos
  · calc
      _ = ((b + a) * quadSlope M c) * (b - a) := by ring
      _ ≤ ε * (b - a) := by
        apply mul_le_mul_of_nonneg_right _ (sub_nonneg.mpr hab.le)
        exact (mul_le_mul_of_nonneg_left hle.le (by linarith : 0 ≤ b + a)).trans (by linarith)

noncomputable def lapGainRatio (M a : ℝ) :=
  if a = 0 then 1 else lapGain M a / a ^ 2

theorem lapGain_eq (M a : ℝ) : lapGain M a = a ^ 2 * lapGainRatio M a := by
  by_cases ha : a = 0
  · simp [ha, lapGain, lapJoin, lapWidth]
  · simp [lapGainRatio, ha, mul_div_cancel₀ _ (pow_ne_zero 2 ha)]

private theorem ratio_secant (M : ℝ) {a : ℝ} (ha : |a| < 1 / 2) (hn : a ≠ 0) :
    ∃ c : ℝ, |c| ≤ |a| ∧ lapGainRatio M a = quadSlope M c := by
  have hz : lapGain M 0 = 0 := by simp [lapGain, lapJoin, lapWidth]
  rw [lapGainRatio, ite_eq_right hn]
  rcases hn.lt_or_gt with h | h
  · obtain ⟨c, hc, he⟩ := lap_secant M h (abs_lt.mp ha).1 (by norm_num) (Or.inr le_rfl)
    refine ⟨c, by rw [abs_of_neg hc.2, abs_of_neg h, neg_le_neg_iff]; exact hc.1.le, ?_⟩
    rw [div_eq_iff (pow_ne_zero 2 hn)]
    rw [hz, zero_pow (by decide : 2 ≠ 0)] at he
    linarith
  · obtain ⟨c, hc, he⟩ := lap_secant M h (by norm_num) (abs_lt.mp ha).2 (Or.inl le_rfl)
    refine ⟨c, by rw [abs_of_pos hc.1, abs_of_pos h]; exact hc.2.le, ?_⟩
    rw [div_eq_iff (pow_ne_zero 2 hn)]
    rw [hz, zero_pow (by decide : 2 ≠ 0)] at he
    linarith

theorem lapGainRatio_limit :
    Tendsto (fun p : ℝ × ℝ ↦ lapGainRatio p.1 p.2) (𝓝 (1, 0)) (𝓝 1) := by
  have hq := (quadSlope_cont 1).tendsto
  rw [show quadSlope 1 0 = 1 by norm_num [quadSlope, lapWidth]] at hq
  refine Metric.tendsto_nhds_nhds.mpr fun ε he ↦ ?_
  obtain ⟨δ, hd, h⟩ := Metric.tendsto_nhds_nhds.mp hq ε he
  refine ⟨min δ (1 / 2), by positivity, ?_⟩
  rintro ⟨M, a⟩ ha
  simp only [Prod.dist_eq, max_lt_iff, lt_min_iff, dist_zero_right, Real.norm_eq_abs] at ha
  by_cases hn : a = 0
  · simpa [lapGainRatio, hn] using he
  obtain ⟨c, hc, hq⟩ := ratio_secant M ha.2.2 hn
  change dist (lapGainRatio M a) 1 < ε
  rw [hq]
  apply h (x := (M, c))
  simpa only [Prod.dist_eq, max_lt_iff, dist_zero_right, Real.norm_eq_abs] using
    And.intro ha.1.1 (hc.trans_lt ha.1.2)

/-- Empirical first moment, in the oriented unit coordinates. -/
noncomputable def lapMean {n : ℕ} (x : Fin n → ℝ) := (∑ i, x i) / n

end Asymptotics.ThinEdge
