module

public import UnivariateML.Family.Powbend

set_option linter.style.header false

/-!
# Deterministic likelihood separation for power-bend

Finite cross-entropy comparisons suffice, even when rank has infinite
mean. Under a finite-entropy truth, convergence of each empirical atom
and of the empirical true log likelihood forces a likelihood-dominating
sequence to recover the first three log masses, hence both parameters.

## Deviations

The frequency and entropy limits are deterministic inputs here. Their
probabilistic justification is separate.
-/

@[expose] public section

open Filter Topology Set Real UnivariateML.Powbend

namespace Asymptotics.Powbend

noncomputable def slack (t : ℝ) := exp t - t - 1

theorem slack_nonneg (t : ℝ) : 0 ≤ slack t := by
  unfold slack
  linarith [add_one_le_exp t]

theorem slack_pos {t : ℝ} (ht : t ≠ 0) : 0 < slack t := by
  unfold slack
  linarith [add_one_lt_exp ht]

theorem slack_mono {a b : ℝ} (ha : 0 ≤ a) (hb : a ≤ b) : slack a ≤ slack b := by
  have he : exp a * (b - a + 1) ≤ exp b := by
    have hh := mul_le_mul_of_nonneg_left (add_one_le_exp (b-a)) (exp_pos a).le
    rwa [← exp_add, show a+(b-a) = b by ring] at hh
  unfold slack
  nlinarith [mul_le_mul_of_nonneg_right (one_le_exp_iff.mpr ha) (sub_nonneg.mpr hb)]

theorem slack_anti {a b : ℝ} (ha : a ≤ b) (hb : b ≤ 0) : slack b ≤ slack a := by
  have he : exp b * (a - b + 1) ≤ exp a := by
    have hh := mul_le_mul_of_nonneg_left (add_one_le_exp (a-b)) (exp_pos b).le
    rwa [← exp_add, show b+(a-b) = a by ring] at hh
  unfold slack
  nlinarith [mul_le_mul_of_nonneg_right (exp_le_one_iff.mpr hb) (sub_nonneg.mpr ha)]

theorem slack_control {t ε : ℝ} (hε : 0 < ε)
    (h : slack t < min (slack ε) (slack (-ε))) : |t| < ε := by
  rw [abs_lt]
  constructor
  · exact lt_of_not_ge (fun hw ↦ (h.trans_le (min_le_right _ _)).not_ge
      (slack_anti hw (neg_nonpos.mpr hε.le)))
  · exact lt_of_not_ge (fun hw ↦ (h.trans_le (min_le_left _ _)).not_ge
      (slack_mono hε.le hw))

noncomputable def entropyTerm (p : Param) (k : ℕ) :=
  exp (logMass k p) * (logMass k p - 1)

theorem mass_bound {p q : Param} (hq : q ∈ domain) (K : Finset ℕ) {j : ℕ} (hj : j ∈ K) :
    (∑ k ∈ K, exp (logMass k p) * logMass k q) +
      exp (logMass j p) * slack (logMass j q - logMass j p) ≤
      (∑ k ∈ K, entropyTerm p k) + 1 := by
  have hs : Summable (fun k ↦ exp (logMass k q)) := by
    simp only [logMass,exp_sub,exp_log (Z_pos hq)]
    exact (summable_weight hq).div_const _
  have ht := hs.sum_le_tsum K (fun k _ ↦ (exp_pos _).le)
  rw [normalized hq] at ht
  have hd : exp (logMass j p) * slack (logMass j q - logMass j p) ≤
      ∑ k ∈ K, exp (logMass k p) * slack (logMass k q - logMass k p) :=
    Finset.single_le_sum (f := fun k ↦ exp (logMass k p) *
      slack (logMass k q - logMass k p)) (fun k _ ↦ mul_nonneg (exp_pos _).le (slack_nonneg _)) hj
  refine (add_le_add_right hd _).trans ?_
  refine le_trans (b := (∑ k ∈ K, entropyTerm p k) + ∑ k ∈ K, exp (logMass k q))
    ?_ (add_le_add_right ht _)
  rw [← Finset.sum_add_distrib, ← Finset.sum_add_distrib]
  apply Finset.sum_le_sum
  intro k _
  unfold slack entropyTerm
  have he : exp (logMass k p) * exp (logMass k q - logMass k p) = exp (logMass k q) := by
    rw [← exp_add]; congr 1; ring
  linarith

/-- Frequency of a single atom in a triangular array of samples. -/
noncomputable def frequency {n : ℕ} (x : Fin n → ℕ) (k : ℕ) :=
  (n : ℝ)⁻¹ * ∑ i, if x i = k then (1 : ℝ) else 0

theorem truncation_bound {q : Param} (hq : q ∈ domain) (K : Finset ℕ)
    {n : ℕ} (x : Fin n → ℕ) :
    (n : ℝ)⁻¹ * logLik x q ≤ ∑ k ∈ K, frequency x k * logMass k q := by
  simp only [frequency, mul_assoc, ← Finset.mul_sum, Finset.sum_mul]
  rw [Finset.sum_comm]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply Finset.sum_le_sum
  intro i _
  by_cases hi : x i ∈ K
  · simp [ite_mul,hi]
  · simpa [ite_mul,hi] using (show logMass (x i) q ≤ 0 from sub_nonpos.mpr (potential_le hq _))

theorem mass_consistency {p : Param} (x : (n : ℕ) → Fin n → ℕ)
    (q : ℕ → Param) {M : ℝ} (hM : HasSum (entropyTerm p) (M - 1))
    (hll : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * logLik (x n) p) atTop (𝓝 M))
    (hf : ∀ k, Tendsto (fun n ↦ frequency (x n) k) atTop (𝓝 (exp (logMass k p))))
    (hq : ∀ᶠ n in atTop, q n ∈ domain ∧ logLik (x n) p ≤ logLik (x n) (q n))
    (j : ℕ) : Tendsto (fun n ↦ logMass j (q n)) atTop (𝓝 (logMass j p)) := by
  refine Metric.tendsto_nhds.mpr (fun ε hε ↦ ?_)
  let δ := exp (logMass j p) * min (slack ε) (slack (-ε))
  have hd : 0 < δ := mul_pos (exp_pos _) (lt_min (slack_pos hε.ne')
    (slack_pos (neg_ne_zero.mpr hε.ne')))
  have hs : Tendsto (fun K : Finset ℕ ↦ ∑ k ∈ K, entropyTerm p k) atTop (𝓝 (M - 1)) := hM
  obtain ⟨K,hK,hj⟩ := ((hs.eventually
    (Iio_mem_nhds (show M - 1 < M - 1 + δ / 2 by linarith))).and
    (eventually_ge_atTop ({j} : Finset ℕ))).exists
  have hj' : j ∈ K := hj (Finset.mem_singleton_self _)
  let L := (∑ k ∈ K, entropyTerm p k) + 1 - δ
  have hLM : L < M := by unfold L; linarith
  obtain ⟨a,ha,ha',hL⟩ : ∃ a : ℝ, 0 < a ∧ a < 1 ∧ a * L < M := by
    have h : ∀ᶠ a : ℝ in 𝓝 1, a * L < M :=
      (continuous_id.mul continuous_const).continuousAt.eventually
        (Iio_mem_nhds (by simpa using hLM : (1:ℝ) * L < M))
    have hs' : ∀ᶠ a in 𝓝[<] (1 : ℝ), 0 < a ∧ a < 1 ∧ a * L < M := by
      filter_upwards [self_mem_nhdsWithin,
        mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds (by norm_num : (0:ℝ)<1)),
        mem_nhdsWithin_of_mem_nhds h] with a ha ha' h'
      exact ⟨ha',ha,h'⟩
    exact hs'.exists
  have hh : ∀ᶠ n in atTop, ∀ k ∈ K, a * exp (logMass k p) ≤ frequency (x n) k := by
    apply (eventually_all_finset K).mpr
    intro k _
    exact (hf k).eventually (Ici_mem_nhds
      (mul_lt_of_lt_one_left (exp_pos _) ha'))
  filter_upwards [hh,hq,hll.eventually (Ioi_mem_nhds hL)] with n hfreq hn hm
  rw [Real.dist_eq]
  apply slack_control hε
  apply lt_of_mul_lt_mul_left _ (exp_pos (logMass j p)).le
  by_contra! hbad
  have hcmp : (n : ℝ)⁻¹ * logLik (x n) p ≤ a * L := by
    refine (mul_le_mul_of_nonneg_left hn.2 (by positivity : 0 ≤ (n : ℝ)⁻¹)).trans
      ((truncation_bound hn.1 K (x n)).trans ?_)
    refine le_trans (b := a * ∑ k ∈ K, exp (logMass k p) * logMass k (q n)) ?_ ?_
    · rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro k hk
      rw [← mul_assoc]
      exact mul_le_mul_of_nonpos_right (hfreq k hk) (sub_nonpos.mpr (potential_le hn.1 k))
    · apply mul_le_mul_of_nonneg_left _ ha.le
      unfold L
      exact le_sub_iff_add_le.mpr ((add_le_add_right hbad _).trans
        (mass_bound (p := p) hn.1 K hj'))
  exact (not_le.mpr (show a * L < _ from hm)) hcmp

/-- Two consecutive log odds determine both reported parameters. -/
theorem parameters_of_logMass {p : Param} {q : ℕ → Param}
    (h : ∀ k, Tendsto (fun n ↦ logMass k (q n)) atTop (𝓝 (logMass k p))) :
    Tendsto q atTop (𝓝 p) := by
  let D (p : Param) (k : ℕ) := logMass (k+1) p - logMass k p
  have hd (p : Param) (k : ℕ) : D p k = -p.1 * slope k - p.2 := by
    unfold D logMass
    rw [step]
    ring
  have he (p : Param) : (D p 1 - D p 0) / (slope 0 - slope 1) = p.1 := by
    rw [div_eq_iff (sub_pos.mpr (slope_antitone (by norm_num : 0 < 1))).ne', hd,hd]
    ring
  have ht (k : ℕ) : Tendsto (fun n ↦ D (q n) k) atTop (𝓝 (D p k)) :=
    (h (k+1)).sub (h k)
  have hu := ((ht 1).sub (ht 0)).div_const (slope 0 - slope 1)
  simp only [he] at hu
  have hw (p : Param) : -p.1 * slope 0 - D p 0 = p.2 := by rw [hd]; ring
  have hv := (hu.neg.mul_const (slope 0)).sub (ht 0)
  simp only [hw] at hv
  exact hu.prodMk_nhds hv

end Asymptotics.Powbend

end
