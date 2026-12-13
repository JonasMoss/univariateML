module

public import UnivariateML.Family.FellerParetoScores
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Entropy estimates for large Feller–Pareto powers

## Deviations

For small total shape we use two-sided elementary bounds on the shifted
digamma increments. Only comparison with the total shape is needed.
-/

@[expose] public section

namespace UnivariateML.FellerParetoEntropy
open Filter Topology Real FellerParetoScores Set
noncomputable section

/-- Uniform bounds for both shifted increments in the entropy equation. -/
theorem increment {p N : ℝ} (hp : 0 ≤ p) (hpN : p ≤ N) (hN : N ≤ 1) :
    (N - p) / 2 ≤ Gamma.digamma (N + 1) - Gamma.digamma (p + 1) ∧
    Gamma.digamma (N + 1) - Gamma.digamma (p + 1) ≤ 2 * (N - p) := by
  have h₁ : 0 < p + 1 := by linarith
  have h₂ : 0 < N + 1 := by linarith
  have h₃ := ShapeFacesFellerPareto.digamma_difference_bounds h₁ (add_le_add_left hpN 1)
  unfold Gamma.scoreGap at h₃
  have lo : (N - p) / 2 ≤ log (N + 1) - log (p + 1) := by
    have ht := log_le_sub_one_of_pos (div_pos h₁ h₂)
    rw [log_div h₁.ne' h₂.ne'] at ht
    have : (p + 1) / (N + 1) ≤ 1 - (N - p) / 2 := by
      rw [div_le_iff₀ h₂]
      nlinarith [mul_nonneg (sub_nonneg.mpr hpN) (sub_nonneg.mpr hN)]
    linarith
  have hi : log (N + 1) - log (p + 1) ≤ N - p := by
    rw [← log_div h₂.ne' h₁.ne']
    refine (log_le_sub_one_of_pos (div_pos h₂ h₁)).trans ?_
    rw [sub_le_iff_le_add, div_le_iff₀ h₁]
    nlinarith
  have h₄ : 0 ≤ 1 / (2 * (p + 1)) - 1 / (2 * (N + 1)) :=
    sub_nonneg.mpr (one_div_le_one_div_of_le (by positivity) (by linarith))
  have h₅ : 1 / (2 * (p + 1)) - 1 / (2 * (N + 1)) ≤ (N - p) / 2 := by
    rw [div_sub_div _ _ (by positivity) (by positivity)]
    rw [div_le_iff₀ (by positivity)]
    nlinarith [mul_nonneg (sub_nonneg.mpr hpN)
      (show 0 ≤ (p + 1) * (N + 1) - 1 by nlinarith)]
  have h₆ : 1 / (12 * (p + 1) ^ 2) - 1 / (12 * (N + 1) ^ 2) ≤ (N - p) / 2 := by
    rw [div_sub_div _ _ (by positivity) (by positivity)]
    rw [div_le_iff₀ (by positivity)]
    have h₇ : 1 ≤ (p + 1) ^ 2 * (N + 1) ^ 2 := one_le_mul_of_one_le_of_one_le
      (one_le_pow₀ (by linarith)) (one_le_pow₀ (by linarith))
    linarith [mul_nonneg (sub_nonneg.mpr hpN) (sub_nonneg.mpr h₇),
      mul_nonneg (sub_nonneg.mpr hpN) (show 0 ≤ 4 - (N + p + 2) by linarith)]
  constructor <;> linarith

theorem bounds {n : ℕ} (hn : 0 < n) {y : Fin n → ℝ} {c a p q : ℝ}
    (h : Scores y c a p q) (hp : 0 < p) (hq : 0 < q) (hN : p + q ≤ 1) :
    let m := p / (p + q)
    let H := avg (fun i ↦ entropy (t (y i) c a))
    m * (1 - m) * (p + q) ≤ H ∧ H ≤ 2 * (p + q) := by
  intro m H
  have hN' := add_pos hp hq
  have hm : 0 < m := div_pos hp hN'
  have hw : 0 < 1 - m := sub_pos.mpr ((div_lt_one hN').mpr (by linarith))
  have he : H = m * (Gamma.digamma (p + q + 1) - Gamma.digamma (p + 1)) +
      (1 - m) * (Gamma.digamma (p + q + 1) - Gamma.digamma (q + 1)) := by
    unfold H m
    rw [h.entropy_mean hn hp hq]
    ring
  have h₁ := increment hp.le (le_add_of_nonneg_right hq.le) hN
  have h₂ := increment hq.le (le_add_of_nonneg_left hp.le) hN
  rw [he]
  constructor
  · refine le_trans ?_ (add_le_add (mul_le_mul_of_nonneg_left h₁.1 hm.le)
      (mul_le_mul_of_nonneg_left h₂.1 hw.le))
    apply le_of_eq
    unfold m
    field_simp
    ring
  · linarith [mul_le_mul_of_nonneg_left h₁.2 hm.le, mul_le_mul_of_nonneg_left h₂.2 hw.le,
      mul_pos hm hp, mul_pos hw hq]

lemma lower {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) : t * (1 - t) ≤ entropy t := by
  have h := sub_pos.mpr ht.2
  have ht' := ht.1
  have hl := log_nonpos h.le (by linarith)
  unfold entropy
  nlinarith [mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos ht') ht'.le,
    mul_nonpos_of_nonneg_of_nonpos h.le hl]

lemma nonneg {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) : 0 ≤ entropy t :=
  le_trans (mul_nonneg ht.1.le (sub_pos.mpr ht.2).le) (lower ht)

private lemma zero_end {a s : ℕ → ℝ} {K : ℝ}
    (ha : ∀ k, 0 < a k) (hs : ∀ k, s k ∈ Ioo (0 : ℝ) 1)
    (h : Tendsto s atTop (𝓝 0)) (hH : Tendsto (fun k ↦ entropy (s k)) atTop (𝓝 0))
    (hb : ∀ᶠ k in atTop, a k * entropy (s k) ≤ K) :
    Tendsto (fun k ↦ a k * s k) atTop (𝓝 0) ∧
    Tendsto (fun k ↦ (log (s k) - log (1 - s k)) * entropy (s k)) atTop (𝓝 0) := by
  have ht : Tendsto (fun k ↦ -log (s k)) atTop atTop :=
    tendsto_neg_atBot_atTop.comp (tendsto_log_nhdsGT_zero.comp
      (tendsto_nhdsWithin_iff.mpr ⟨h, Eventually.of_forall fun k ↦ (hs k).1⟩))
  have hn (k) := neg_pos.mpr (log_neg (hs k).1 (hs k).2)
  constructor
  · refine squeeze_zero' (Eventually.of_forall fun k ↦
      (mul_pos (ha k) (hs k).1).le) ?_ (tendsto_const_nhds.div_atTop (a := K) ht)
    filter_upwards [hb] with k hk
    rw [le_div_iff₀ (hn k), mul_assoc]
    refine le_trans (mul_le_mul_of_nonneg_left ?_ (ha k).le) hk
    have hw := sub_pos.mpr (hs k).2
    have hs₀ := (hs k).1
    have hl := log_nonpos hw.le (by linarith)
    unfold entropy
    nlinarith [mul_nonpos_of_nonneg_of_nonpos hw.le hl]
  · have h₁ := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).comp ht
    have h₂ := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 2).comp ht
    have hu := h₁.add h₂
    simp only [Function.comp_def, pow_one, neg_neg, exp_log (hs _).1, zero_add] at hu
    have hv : Tendsto (fun k ↦ -log (s k) * entropy (s k)) atTop (𝓝 0) := by
      refine squeeze_zero (fun k ↦ mul_nonneg (hn k).le (nonneg (hs k))) (fun k ↦ ?_) hu
      have hw := sub_pos.mpr (hs k).2
      have hl := log_le_sub_one_of_pos (inv_pos.mpr hw)
      rw [log_inv] at hl
      have he := mul_le_mul_of_nonneg_left hl hw.le
      rw [mul_sub, mul_inv_cancel₀ hw.ne'] at he
      have hh : entropy (s k) ≤ -s k * log (s k) + s k := by
        unfold entropy
        linarith
      exact (mul_le_mul_of_nonneg_left hh (hn k).le).trans_eq (by ring)
    have hw := ((h.const_sub 1).log (by norm_num)).mul hH
    have hh := hv.neg.sub hw
    simp only [neg_zero, mul_zero, sub_zero, ← neg_mul, neg_neg, ← sub_mul] at hh
    exact hh

/-- Entropy bounded on the power scale forces an endpoint with vanishing
scaled error. Even after multiplication by the log odds the entropy vanishes. -/
theorem endpoints {a s : ℕ → ℝ} {K b : ℝ}
    (ha : Tendsto a atTop atTop) (hap : ∀ k, 0 < a k)
    (hs : ∀ k, s k ∈ Ioo (0 : ℝ) 1) (h : Tendsto s atTop (𝓝 b))
    (hb : ∀ᶠ k in atTop, a k * entropy (s k) ≤ K) :
    (b = 0 ∨ b = 1) ∧ Tendsto (fun k ↦ a k * (s k - b)) atTop (𝓝 0) ∧
    Tendsto (fun k ↦ (log (s k) - log (1 - s k)) * entropy (s k)) atTop (𝓝 0) := by
  have hH : Tendsto (fun k ↦ entropy (s k)) atTop (𝓝 0) := by
    refine squeeze_zero' (Eventually.of_forall fun k ↦ nonneg (hs k)) ?_
      (tendsto_const_nhds.div_atTop (a := K) ha)
    exact hb.mono fun k hk ↦ (le_div_iff₀ (hap k)).mpr (by rwa [mul_comm])
  have hz : b * (1 - b) = 0 := by
    apply tendsto_nhds_unique (h.mul (h.const_sub 1))
    exact squeeze_zero (fun k ↦ mul_nonneg (hs k).1.le (sub_pos.mpr (hs k).2).le)
      (fun k ↦ lower (hs k)) hH
  rcases mul_eq_zero.mp hz with h₀ | h₁
  · subst b
    refine ⟨Or.inl rfl, ?_⟩
    simpa only [sub_zero] using
      (zero_end hap hs h hH hb)
  · have he : b = 1 := by linarith
    have hw (k) : 1 - s k ∈ Ioo (0 : ℝ) 1 :=
      ⟨sub_pos.mpr (hs k).2, sub_lt_self _ (hs k).1⟩
    have hr (x : ℝ) : entropy (1 - x) = entropy x := by
      unfold entropy
      rw [sub_sub_cancel]
      ring
    have hu := h.const_sub 1
    rw [h₁] at hu
    obtain ⟨h₁', h₂'⟩ := zero_end hap hw hu (by simpa only [hr] using hH)
      (by simpa only [hr] using hb)
    simp only [hr, sub_sub_cancel] at h₂'
    refine ⟨Or.inr he, ?_, ?_⟩
    · simpa only [he, ← mul_neg, neg_sub, neg_zero] using h₁'.neg
    · simpa only [← neg_mul, neg_sub, neg_zero] using h₂'.neg

end
end UnivariateML.FellerParetoEntropy
