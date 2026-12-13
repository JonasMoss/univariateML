module

public import UnivariateML.Family.FellerParetoScores
import UnivariateML.Family.ShapeFacesFellerPareto
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Large powers exclude the shape-fraction endpoints

The empirical entropy and the digamma differences bound m + p away from zero.
If m tends to zero at large power, centering the covariance at the sigmoid of
the mean log excess gives a contradiction already from a single maximal level.
Reflection interchanges the two shapes.

## Deviations

The proof uses a nonsharp constant in the entropy bound. It excludes both
endpoint limits without assuming a lower bound on the total shape.
-/

@[expose] public section

namespace UnivariateML.FellerParetoFraction

open Real Set Filter Topology FellerParetoScores

noncomputable section

private theorem psi_upper {x z : ℝ} (hx : 1 ≤ x) (hz : x ≤ z) :
    Gamma.digamma z - Gamma.digamma x ≤ log z - log x + (1 / x - 1 / z) := by
  have hx' : 0 < x := by linarith
  have hz' := hx'.trans_le hz
  have h := (ShapeFacesFellerPareto.digamma_difference_bounds hx' hz).2
  unfold Gamma.scoreGap at h
  have hu : 1 / x ≤ 1 := (div_le_self (by norm_num) hx)
  have hv := one_div_le_one_div_of_le hx' hz
  have he (a : ℝ) (ha : 0 < a) :
      1 / (2 * a) + 1 / (12 * a ^ 2) = 1 / a / 2 + (1 / a) ^ 2 / 12 := by
    field_simp
  have hi : (1 / x) ^ 2 - (1 / z) ^ 2 ≤ 2 * (1 / x - 1 / z) := by
    nlinarith only [mul_nonneg (sub_nonneg.mpr hv)
      (show 0 ≤ 2 - (1 / x + 1 / z) by linarith)]
  linarith only [h, he x hx', he z hz', hi, hv]

private theorem psi_left {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    Gamma.digamma (p + q + 1) - Gamma.digamma (p + 1) ≤ log (p + q + 1) + 1 := by
  have h : 1 ≤ p + 1 := by linarith
  linarith only [psi_upper h (show p + 1 ≤ p + q + 1 by linarith),
    log_nonneg h, div_le_self zero_le_one h, show 0 < 1 / (p + q + 1) by positivity]

private theorem psi_right {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    q * (Gamma.digamma (p + q + 1) - Gamma.digamma (q + 1)) ≤ 2 * p := by
  have hz : 1 ≤ p + q + 1 := by linarith
  have hu : 1 ≤ q + 1 := by linarith
  have h := psi_upper hu (show q + 1 ≤ p + q + 1 by linarith)
  have hl := log_le_sub_one_of_pos (show 0 < (p + q + 1) / (q + 1) by positivity)
  rw [log_div (by positivity) (by positivity),
    show (p + q + 1) / (q + 1) - 1 = p / (q + 1) by field_simp; ring] at hl
  have hv : 1 / (q + 1) - 1 / (p + q + 1) ≤ p / (q + 1) := by
    rw [show 1 / (q + 1) - 1 / (p + q + 1) = p / (q + 1) / (p + q + 1) by
      field_simp; ring]
    exact div_le_self (by positivity) hz
  have he : q * (p / (q + 1)) ≤ p := by
    rw [← mul_div_assoc, div_le_iff₀ (by positivity)]
    nlinarith
  linarith only [mul_le_mul_of_nonneg_left (h.trans (add_le_add hl hv)) hq.le, he]

variable {n : ℕ} {y : Fin n → ℝ} {c a p q : ℝ}

private theorem model_entropy (hn : 0 < n) (hp : 0 < p) (hq : 0 < q)
    (h : Scores y c a p q) :
    avg (fun i ↦ entropy (t (y i) c a)) ≤ p / (p + q) * (log (p + q + 1) + 3) := by
  have hN := add_pos hp hq
  have hq' : 1 - p / (p + q) = q / (p + q) := by field_simp; ring
  rw [h.entropy_mean hn hp hq, hq']
  field_simp
  linarith only [mul_le_mul_of_nonneg_left (psi_left hp hq) hp.le, psi_right hp hq]

private theorem single_le_avg (hn : 0 < n) {v : Fin n → ℝ} (h : ∀ i, 0 ≤ v i)
    (j : Fin n) : v j ≤ n * avg v := by
  unfold avg
  rw [mul_div_cancel₀ _ (by exact_mod_cast hn.ne')]
  exact Finset.single_le_sum (fun i _ ↦ h i) (Finset.mem_univ _)

private theorem avg_mono {v w : Fin n → ℝ} (h : ∀ i, v i ≤ w i) : avg v ≤ avg w :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum (fun i _ ↦ h i)) (Nat.cast_nonneg _)

private theorem t_upper (hn : 0 < n) (h : Scores y c a p q) (i : Fin n) :
    t (y i) c a ≤ n * (p / (p + q)) := by
  rw [← h.mean]
  exact single_le_avg (v := fun i ↦ t (y i) c a) hn (fun _ ↦ (sigmoid_pos _).le) i

private theorem empirical_entropy (hn : 0 < n) (h : Scores y c a p q) :
    -(log (n * (p / (p + q)))) * (p / (p + q)) ≤ avg (fun i ↦ entropy (t (y i) c a)) := by
  let m := p / (p + q)
  have he : -(log (n * m)) * m =
      avg (fun i ↦ -(log (n * m)) * t (y i) c a) := by
    rw [avg_mul, h.mean]
  refine he.le.trans (avg_mono fun i ↦ ?_)
  have ht : 0 < t (y i) c a := sigmoid_pos _
  have hu : t (y i) c a < 1 := sigmoid_lt_one _
  have h₁ := mul_le_mul_of_nonneg_right (log_le_log ht (t_upper hn h i)) ht.le
  have h₂ := mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hu.le)
    (log_nonpos (sub_nonneg.mpr hu.le) (sub_le_self _ ht.le))
  unfold entropy m
  linarith only [h₁, h₂]

/-- Every stationary point has a sample-size dependent positive lower bound
on the sum of the lower shape and its fraction of total shape. -/
theorem entropy_bound (hn : 0 < n) (hp : 0 < p) (hq : 0 < q) (h : Scores y c a p q) :
    exp (-3) ≤ n * (p / (p + q) + p) := by
  have hm := div_pos hp (add_pos hp hq)
  have hu := (empirical_entropy hn h).trans (model_entropy hn hp hq h)
  rw [mul_comm, mul_le_mul_iff_right₀ hm] at hu
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have he : (n : ℝ) * (p / (p + q) + p) = n * (p / (p + q)) * (p + q + 1) := by
    field_simp
    ring
  rw [he, ← le_log_iff_exp_le (by positivity), log_mul (by positivity) (by positivity)]
  linarith

private theorem t_mono (ha : 0 < a) (c : ℝ) : Monotone (fun y ↦ t y c a) :=
  fun _ _ hy ↦ sigmoid_monotone (mul_le_mul_of_nonneg_left (sub_le_sub_right hy _) ha.le)

private theorem mean_lt_max (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (h : Scores y c a p q) {j : Fin n} (hj : ∀ i, y i ≤ y j) : avg y < y j := by
  by_contra! hy
  have h₀ : cov y c a ≤ 0 := by
    unfold cov avg
    exact div_nonpos_of_nonpos_of_nonneg (Finset.sum_nonpos fun i _ ↦
      mul_nonpos_of_nonneg_of_nonpos (sigmoid_pos _).le
        (sub_nonpos.mpr ((hj i).trans hy))) (Nat.cast_nonneg _)
  have hh := mul_nonpos_of_nonneg_of_nonpos (mul_pos ha (add_pos hp hq)).le h₀
  rw [h.power] at hh
  exact one_pos.not_ge hh

private theorem half_max {r s : ℝ} (ht : t r c a ≤ 1 / 2) (he : 3 ≤ exp (a * (r - s))) :
    t s c a ≤ t r c a / 2 := by
  unfold t at *
  rw [sigmoid_def, ← one_div, div_le_div_iff₀ (by positivity) (by norm_num)] at ht
  rw [sigmoid_def, sigmoid_def, ← one_div, ← one_div, div_div]
  rw [show exp (-(a * (s - c))) = exp (a * (r - s)) * exp (-(a * (r - c))) by
    rw [← exp_add]; congr 1; ring]
  rw [div_le_div_iff₀ (by positivity) (by positivity)]
  linarith only [ht, mul_le_mul_of_nonneg_right he (exp_pos (-(a * (r - c)))).le]

private theorem cov_lower (hn : 0 < n) (ha : 0 < a) (h : Scores y c a p q)
    {j : Fin n} (hj : ∀ i, y i ≤ y j) (hδ : avg y < y j)
    (ht : n * (p / (p + q)) ≤ 1 / 2)
    (he : 3 ≤ exp (a * (y j - avg y))) :
    p / (p + q) / 2 * (y j - avg y) ≤ n * cov y c a := by
  let v := fun i ↦ (t (y i) c a - t (avg y) c a) * (y i - avg y)
  have hv (i : Fin n) : 0 ≤ v i := by
    rcases le_total (y i) (avg y) with h' | h'
    · exact mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr (t_mono ha c h')) (sub_nonpos.mpr h')
    · exact mul_nonneg (sub_nonneg.mpr (t_mono ha c h')) (sub_nonneg.mpr h')
  have hcov : cov y c a = avg v := by
    simp only [cov, v, sub_mul, avg_sub, avg_mul, avg_const hn, sub_self, mul_zero, sub_zero]
  have h₀ : p / (p + q) ≤ t (y j) c a := by
    rw [← h.mean]
    exact (avg_mono (v := fun i ↦ t (y i) c a) (w := fun _ ↦ t (y j) c a)
      fun i ↦ t_mono ha c (hj i)).trans_eq (avg_const hn _)
  have h₁ := half_max ((t_upper hn h j).trans ht) he
  rw [hcov]
  exact le_trans (mul_le_mul_of_nonneg_right
    (show p / (p + q) / 2 ≤ t (y j) c a - t (avg y) c a by linarith) (sub_pos.mpr hδ).le)
    (single_le_avg hn hv j)

private theorem p_upper (hn : 0 < n) (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (h : Scores y c a p q) {j : Fin n} (hj : ∀ i, y i ≤ y j) (hδ : avg y < y j)
    (ht : n * (p / (p + q)) ≤ 1 / 2)
    (he : 3 ≤ exp (a * (y j - avg y))) :
    p ≤ (2 * n) * (a * (y j - avg y))⁻¹ := by
  have h₀ := cov_lower hn ha h hj hδ ht he
  have h₁ := mul_le_mul_of_nonneg_left h₀ (mul_pos ha (add_pos hp hq)).le
  have h₂ : p * (a * (y j - avg y)) / 2 ≤ (n : ℝ) := by
    calc
      _ = a * (p + q) * (p / (p + q) / 2 * (y j - avg y)) := by field_simp
      _ ≤ a * (p + q) * (n * cov y c a) := h₁
      _ = n := by rw [mul_left_comm, h.power, mul_one]
  rw [← div_eq_mul_inv, le_div_iff₀ (mul_pos ha (sub_pos.mpr hδ))]
  linarith

private theorem reflect (hn : 0 < n) (hp : 0 < p) (hq : 0 < q) (h : Scores y c a p q) :
    Scores (fun i ↦ -y i) (-c) a q p := by
  have ht (i : Fin n) : t (-y i) (-c) a = 1 - t (y i) c a := by
    unfold t
    rw [show a * (-y i - -c) = -(a * (y i - c)) by ring, sigmoid_neg]
  have hy : avg (fun i ↦ -y i) = -avg y := by simp [avg, neg_div]
  constructor
  · simp only [ht, avg_sub, avg_const hn, h.mean]
    field_simp
    ring
  · have hcov : cov (fun i ↦ -y i) (-c) a = cov y c a := by
      have he (i : Fin n) : t (-y i) (-c) a * (-y i - -avg y) =
          t (y i) c a * (y i - avg y) - (y i - avg y) := by
        rw [ht]
        ring
      simp only [cov, hy, he, avg_sub, avg_const hn, sub_self, sub_zero]
    rw [hcov, add_comm, h.power]
  · simp only [ht, h.right, add_comm q p]
  · simp only [ht, sub_sub_cancel, h.left, add_comm q p]

variable {c a p q : ℕ → ℝ} {u : ℝ}

private theorem nonzero (hn : 0 < n) (ha : Tendsto a atTop atTop)
    (hap : ∀ k, 0 < a k) (hp : ∀ k, 0 < p k) (hq : ∀ k, 0 < q k)
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k))
    (hm : Tendsto (fun k ↦ p k / (p k + q k)) atTop (𝓝 0)) : False := by
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ y
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hmax (i : Fin n) := hj i (Finset.mem_univ _)
  have hδ := mean_lt_max (hap 0) (hp 0) (hq 0) (hs 0) hmax
  have hδ' := ha.atTop_mul_const (sub_pos.mpr hδ)
  have hlim : Tendsto p atTop (𝓝 0) := by
    have hz := (tendsto_inv_atTop_zero.comp hδ').const_mul (2 * (n : ℝ))
    rw [mul_zero] at hz
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
      (Eventually.of_forall fun k ↦ (hp k).le) ?_
    have ht := hm.const_mul (n : ℝ)
    rw [mul_zero] at ht
    filter_upwards [ht.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
      (tendsto_exp_atTop.comp hδ').eventually (eventually_ge_atTop 3)] with k hk hk'
    exact p_upper hn (hap k) (hp k) (hq k) (hs k) hmax hδ hk.le hk'
  have h := ge_of_tendsto ((hm.add hlim).const_mul (n : ℝ))
    (Eventually.of_forall fun k ↦ entropy_bound hn (hp k) (hq k) (hs k))
  rw [add_zero, mul_zero] at h
  exact (exp_pos _).not_ge h

/-- Along a stationary sequence with divergent power, any limit of the
lower shape fraction lies strictly between zero and one. -/
theorem interior (hn : 0 < n) (ha : Tendsto a atTop atTop)
    (hap : ∀ k, 0 < a k) (hp : ∀ k, 0 < p k) (hq : ∀ k, 0 < q k)
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k))
    (hm : Tendsto (fun k ↦ p k / (p k + q k)) atTop (𝓝 u)) :
    u ∈ Ioo (0 : ℝ) 1 := by
  have hm' : Tendsto (fun k ↦ q k / (q k + p k)) atTop (𝓝 (1 - u)) := by
    refine (hm.const_sub 1).congr' (Eventually.of_forall fun k ↦ ?_)
    have hp' := hp k
    have hq' := hq k
    field_simp
    ring
  have hl := ge_of_tendsto hm (Eventually.of_forall fun k ↦
    (div_pos (hp k) (add_pos (hp k) (hq k))).le)
  have hr := ge_of_tendsto hm' (Eventually.of_forall fun k ↦
    (div_pos (hq k) (add_pos (hq k) (hp k))).le)
  constructor
  · exact hl.lt_of_ne (fun h ↦ nonzero hn ha hap hp hq hs (h.symm ▸ hm))
  · apply sub_pos.mp
    refine hr.lt_of_ne (fun h ↦ nonzero hn ha hap hq hp
      (c := fun k ↦ -c k) (y := fun i ↦ -y i)
      (fun k ↦ reflect hn (hp k) (hq k) (hs k)) ?_)
    rw [← h] at hm'
    exact hm'

end
end UnivariateML.FellerParetoFraction
