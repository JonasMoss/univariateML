module

public import UnivariateML.Family.AE17BNBinom
public import UnivariateML.Family.D8BNBinomAlpha
import all UnivariateML.Family.AE17BNBinom
import all UnivariateML.Family.Discrete3BNBinom
import UnivariateML.Generic.CX1Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-negative-binomial with alpha held: the finite list

For every sample with a positive count and every positive real held alpha, the pairs
`(size, beta)` at which both scores vanish are finite in number and the global maximizers are
exactly the pairs of greatest likelihood on that list. A maximizer always exists, so no face value
enters. The list and the set of maximizers are closed under exchanging the two shapes, and exactly
one stationary pair lies on the seam `size = beta`. Every other maximizer comes with its mirror
image, so the labeled maximizers number `2 * k` or `2 * k + 1`. All-zero samples have no maximizer.

## Proof

Write `R s` for the mean of `∑ j < X, 1 / (s + j)`. The size score is
`R r + digamma (a + r) - E digamma (a + r + b + X)`. It decreases in `b` with a strictly negative
derivative, so its zero set is the graph of an analytic function `b = B r` on all of `(0, ∞)`.
Choosing this coordinate avoids the nondegeneracy of the conditional optimum in `r` that the
written proof uses. The beta score along the graph is analytic. The two score equations bound both
shapes above and away from zero, by the written comparison of a linear with a logarithmic bound,
so the roots lie in a compact interval beyond which the function is nonzero.

## Deviations

None from the written statement of the finite list. No numerical bound on its length is given.
The equality of the opaque `Discrete3BNBinom.logLikelihood` with the explicit average log mass is
proved here, which carries the earlier attainment theorem to the explicit product of masses.
-/

@[expose] public section

open Set Filter
open scoped Topology BigOperators

open UnivariateML.Base8bBNBinom UnivariateML.AE17BNBinom

namespace UnivariateML.AE17BNBinomAlpha

noncomputable section

variable {n : ℕ}

/-- The earlier average log likelihood is the explicit average log mass. -/
theorem logLikelihood_eq (x : Fin n → ℕ) (r a b : ℝ) :
    Discrete3BNBinom.logLikelihood x r a b = FinishBNBinom.averageLogMass x r a b := by
  unfold Discrete3BNBinom.logLikelihood FinishBNBinom.averageLogMass Discrete3BNBinom.logMass
    Discrete3BNBinom.logGamma
  rfl

/-- The score in the first of two numerator shapes at held alpha. -/
def score (x : Fin n → ℕ) (a r b : ℝ) : ℝ :=
  harmonic x r - digammaGap b (a + r) - harmonic x (a + r + b)

private theorem beta_deriv (hn : 0 < n) (x : Fin n → ℕ) {r a b : ℝ} (hr : 0 < r) (ha : 0 < a)
    (hb : 0 < b) :
    HasDerivAt (fun t ↦ FinishBNBinom.averageLogMass x r a t) (score x a b r) b := by
  simp only [averageLogMass_swap x r a]
  exact size_deriv hn x hb ha hr

private theorem digamma_deriv {s : ℝ} (hs : 0 < s) :
    ∃ c > 0, HasDerivAt Gamma.digamma c s := by
  have hd := (digamma_analytic hs).differentiableAt.hasDerivAt
  have hs1 : 0 < s + 1 := by linarith
  have hd1 := (digamma_analytic hs1).differentiableAt.hasDerivAt
  have h0 : 0 ≤ deriv Gamma.digamma (s + 1) := by
    have h := (digamma_mono.derivWithin_nonneg (x := s + 1))
    rwa [derivWithin_of_isOpen isOpen_Ioi hs1] at h
  have h1 : HasDerivAt (fun t ↦ Gamma.digamma (t + 1)) (deriv Gamma.digamma (s + 1)) s := by
    simpa [Function.comp_def] using hd1.comp s ((hasDerivAt_id' s).add_const 1)
  have h2 := hd.fun_add ((hasDerivAt_id' s).fun_inv hs.ne')
  have he : (fun t ↦ Gamma.digamma (t + 1)) =ᶠ[𝓝 s] fun t ↦ Gamma.digamma t + t⁻¹ :=
    Eventually.mono (Ioi_mem_nhds hs) fun t ht ↦ digamma_step ht
  have h3 := h1.unique (h2.congr_of_eventuallyEq he)
  have h4 : 0 < 1 / s ^ 2 := by positivity
  refine ⟨_, ?_, hd⟩
  rw [neg_div] at h3
  linarith

/-- The mean digamma value over the shifted sample has a positive derivative. -/
private theorem mean_digamma_deriv (hn : 0 < n) (x : Fin n → ℕ) {s : ℝ} (hs : 0 < s) :
    ∃ c > 0, HasDerivAt (fun t ↦ Gamma.digamma t + harmonic x t) c s := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hx (i : Fin n) : 0 < s + (x i : ℝ) := by positivity
  choose c hc hd using fun i ↦ digamma_deriv (hx i)
  have h : HasDerivAt (fun t ↦ (∑ i, Gamma.digamma (t + (x i : ℝ))) / n) ((∑ i, c i) / n) s := by
    refine (HasDerivAt.fun_sum fun i _ ↦ ?_).div_const _
    simpa [Function.comp_def] using (hd i).comp s ((hasDerivAt_id' s).add_const (x i : ℝ))
  refine ⟨_, div_pos (Finset.sum_pos (fun i _ ↦ hc i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩) hn',
    h.congr_of_eventuallyEq ?_⟩
  filter_upwards [Ioi_mem_nhds hs] with t ht
  simp_rw [digamma_add_nat ht]
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, harmonic]
  field_simp

private theorem mean_digamma_strictMono (hn : 0 < n) (x : Fin n → ℕ) :
    StrictMonoOn (fun t ↦ Gamma.digamma t + harmonic x t) (Ioi 0) := by
  refine strictMonoOn_of_deriv_pos (convex_Ioi 0) (fun s hs ↦ ?_) (fun s hs ↦ ?_)
  · obtain ⟨c, _, h⟩ := mean_digamma_deriv hn x hs
    exact h.continuousAt.continuousWithinAt
  · rw [interior_Ioi] at hs
    obtain ⟨c, hc, h⟩ := mean_digamma_deriv hn x hs
    rwa [h.deriv]

private theorem score_eq (x : Fin n → ℕ) (a r b : ℝ) :
    score x a r b = harmonic x r + Gamma.digamma (a + r) -
      (Gamma.digamma (a + r + b) + harmonic x (a + r + b)) := by
  unfold score digammaGap; ring

private theorem score_strictAnti (hn : 0 < n) (x : Fin n → ℕ) {a r b c : ℝ} (ha : 0 < a)
    (hr : 0 < r) (hb : 0 ≤ b) (hbc : b < c) : score x a r c < score x a r b := by
  rw [score_eq, score_eq]
  have h := mean_digamma_strictMono hn x (show 0 < a + r + b by positivity)
    (show 0 < a + r + c by linarith) (show a + r + b < a + r + c by linarith)
  simp only at h
  linarith

private theorem score_analytic (x : Fin n → ℕ) {a r b : ℝ} (ha : 0 < a) (hr : 0 < r)
    (hb : 0 ≤ b) : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ score x a p.1 p.2) (r, b) := by
  have h1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.1) (r, b) := analyticAt_fst
  have h2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.2) (r, b) := analyticAt_snd
  have h3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ a + p.1) (r, b) := analyticAt_const.fun_add h1
  have h4 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ a + p.1 + p.2) (r, b) := h3.fun_add h2
  have hs : 0 < a + r := by positivity
  have hC : 0 < a + r + b := by positivity
  simp only [score_eq]
  exact ((AnalyticAt.comp_of_eq (g := harmonic x) (f := fun p : ℝ × ℝ ↦ p.1)
    (harmonic_analytic x hr) h1 rfl).fun_add
    (AnalyticAt.comp_of_eq (g := Gamma.digamma) (f := fun p : ℝ × ℝ ↦ a + p.1)
      (digamma_analytic hs) h3 rfl)).fun_sub
    ((AnalyticAt.comp_of_eq (g := Gamma.digamma) (f := fun p : ℝ × ℝ ↦ a + p.1 + p.2)
      (digamma_analytic hC) h4 rfl).fun_add
    (AnalyticAt.comp_of_eq (g := harmonic x) (f := fun p : ℝ × ℝ ↦ a + p.1 + p.2)
      (harmonic_analytic x hC) h4 rfl))

/-- At every value of one numerator shape its score vanishes at a positive value of the other. -/
private theorem score_root {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a r : ℝ} (ha : 0 < a)
    (hr : 0 < r) : ∃ b > 0, score x a r b = 0 := by
  have hs : 0 < a + r := by positivity
  let K := harmonic x r + Gamma.digamma (a + r) + (a + r)⁻¹
  have hB := Real.exp_pos K
  have h0 : 0 < score x a r 0 := by
    have h := harmonic_strictAnti hx hr hs (by linarith : r < a + r)
    simp only [score, digammaGap, add_zero, sub_self, sub_zero]
    linarith
  have h1 : score x a r (Real.exp K) ≤ 0 := by
    have hC : 0 < a + r + Real.exp K := by positivity
    have h2 := log_le_digamma hC
    have h3 : K ≤ Real.log (a + r + Real.exp K) := by
      rw [Real.le_log_iff_exp_le hC]; linarith
    have h4 := harmonic_nonneg x hC
    have h5 : (a + r + Real.exp K)⁻¹ ≤ (a + r)⁻¹ := inv_anti₀ hs (by linarith)
    rw [score_eq]
    simp only [K] at h3 h2 h4 h5 ⊢
    linarith
  have hc : ContinuousOn (score x a r) (Icc 0 (Real.exp K)) := fun b hb ↦ by
    have h := (score_analytic x ha hr hb.1).continuousAt
    have h' : ContinuousAt (fun t : ℝ ↦ (r, t)) b := by fun_prop
    exact (ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ score x a p.1 p.2) h h').continuousWithinAt
  obtain ⟨b, hb, he⟩ := intermediate_value_Icc' hB.le hc ⟨h1, h0.le⟩
  refine ⟨b, lt_of_le_of_ne hb.1 ?_, he⟩
  rintro rfl
  exact h0.ne' he

private theorem gap_lower {b s : ℝ} (hb : 0 < b) (hs : 0 < s) : b / (s + b) ≤ digammaGap b s := by
  have hB : Tendsto (fun s : ℝ ↦ b / (s + b)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right _ _ tendsto_id)
  have h := telescope_bound (g := fun t ↦ ((b / (t + b) : ℝ) : ℂ)) (B := digammaGap b) (S := s)
    (fun t ht ↦ ?_)
    (by simpa [Function.comp_def] using (Complex.continuous_ofReal.tendsto 0).comp hB)
    (gap_tendsto hb) le_rfl
  · rwa [Complex.norm_real, Real.norm_of_nonneg (by positivity)] at h
  · have ht0 : 0 < t := hs.trans_le ht
    have h1 := gap_step hb ht0
    have h2 : b / (t + b) - b / (t + 1 + b) = b / ((t + b) * (t + 1 + b)) := by
      field_simp; ring
    have h3 : 1 / t - 1 / (t + b) = b / ((t + b) * t) := by field_simp; ring
    have h4 : b / ((t + b) * (t + 1 + b)) ≤ b / ((t + b) * t) := by
      gcongr; linarith
    have h5 : 0 < b / ((t + b) * (t + 1 + b)) := by positivity
    rw [← Complex.ofReal_sub, Complex.norm_real, Real.norm_eq_abs, abs_sub_comm, h2,
      abs_of_pos h5]
    linarith

private theorem harmonic_sub_le (x : Fin n → ℕ) {s t : ℝ} (hs : 0 < s) (hst : s ≤ t) :
    harmonic x s - harmonic x t ≤ mu x * ((t - s) / (s * t)) := by
  have ht : 0 < t := hs.trans_le hst
  unfold harmonic mu
  rw [← sub_div, ← Finset.sum_sub_distrib, div_mul_eq_mul_div, Finset.sum_mul]
  refine div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ ?_) (Nat.cast_nonneg n)
  rw [← Finset.sum_sub_distrib]
  refine (Finset.sum_le_card_nsmul _ _ ((t - s) / (s * t)) fun j _ ↦ ?_).trans_eq ?_
  · have hj : (0 : ℝ) ≤ j := Nat.cast_nonneg j
    have h : (s + (j : ℝ))⁻¹ - (t + (j : ℝ))⁻¹ = (t - s) / ((s + j) * (t + j)) := by
      field_simp; ring
    rw [h]
    have : 0 ≤ t - s := sub_nonneg.mpr hst
    gcongr <;> linarith
  · rw [Finset.card_range, nsmul_eq_mul]

/-- The two score equations bound the second shape above. -/
private theorem stationary_upper {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    ∃ M > 0, ∀ y > 0, ∀ z > 0, score x a y z = 0 → score x a z y = 0 → z ≤ M := by
  have hn : (0 : ℝ) < n := by obtain ⟨i, _⟩ := hx; exact_mod_cast i.pos
  have hμ := mu_pos hx
  let K := 4 * mu x * n
  have hK : 0 < K := by positivity
  let Q := 1 / K + Real.log K - 1 + (1 + mu x) / a
  refine ⟨max (2 * mu x) (K * a * Q), lt_max_of_lt_left (by positivity), ?_⟩
  intro y hy z hz h1 h2
  by_contra! hM
  have hz1 : 2 * mu x < z := (le_max_left _ _).trans_lt hM
  have hz2 : K * a * Q < z := (le_max_right _ _).trans_lt hM
  have hC : 0 < a + z + y := by positivity
  -- the shape opposite a large one is small
  have h3 : y * z ≤ mu x * (a + y) := by
    have h4 := gap_lower hy (show 0 < a + z by positivity)
    have h5 := harmonic_sub_le x hz (show z ≤ a + z + y by linarith)
    have h6 : y / (a + z + y) ≤ mu x * ((a + z + y - z) / (z * (a + z + y))) := by
      unfold score at h2; linarith
    rw [show mu x * ((a + z + y - z) / (z * (a + z + y))) =
      (mu x * (a + y) / z) / (a + z + y) by field_simp; ring,
      div_le_div_iff_of_pos_right hC, le_div_iff₀ hz] at h6
    exact h6
  have h4 : y * z ≤ 2 * mu x * a := by nlinarith
  -- its score is large while the opposite terms grow logarithmically
  have h5 : z / (2 * mu x * a * n) ≤ harmonic x y := by
    refine le_trans ?_ (harmonic_lower hx hy)
    rw [inv_eq_one_div, div_div, div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith
  have hs : 0 < a + y := by positivity
  have h6 : harmonic x (a + y + z) ≤ mu x / a :=
    (harmonic_upper x (by positivity)).trans (by gcongr; linarith)
  have h7 : digammaGap z (a + y) ≤ Real.log (1 + z / a) + 1 / a := by
    have h8 := digamma_le_log (show 0 < a + y + z by positivity)
    have h9 := log_le_digamma hs
    have h10 : Real.log (a + y + z) - Real.log (a + y) ≤ Real.log (1 + z / a) := by
      rw [← Real.log_div (by positivity) hs.ne']
      refine Real.log_le_log (by positivity) ?_
      rw [show (a + y + z) / (a + y) = 1 + z / (a + y) by field_simp]
      gcongr; linarith
    have h11 : (a + y)⁻¹ ≤ 1 / a := by
      rw [one_div]; exact inv_anti₀ ha (by linarith)
    unfold digammaGap
    linarith
  have h8 : Real.log (1 + z / a) ≤ (1 + z / a) / K + Real.log K - 1 := by
    have h9 := Real.log_le_sub_one_of_pos (show 0 < (1 + z / a) / K by positivity)
    rw [Real.log_div (by positivity) hK.ne'] at h9
    linarith
  have h9 : z / (2 * mu x * a * n) ≤ z / (K * a) + Q := by
    have h10 : (1 + z / a) / K = 1 / K + z / (K * a) := by field_simp
    have h11 : (1 + mu x) / a = 1 / a + mu x / a := by ring
    unfold score at h1
    simp only [Q]
    linarith
  have h10 : z / (2 * mu x * a * n) = 2 * (z / (K * a)) := by
    simp only [K]; field_simp; ring
  have h11 : z / (K * a) ≤ Q := by linarith
  rw [div_le_iff₀ (by positivity)] at h11
  linarith

private theorem stationary_lower {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a M : ℝ} (ha : 0 < a)
    (hM : 0 < M) :
    ∃ δ > 0, ∀ y > 0, ∀ z > 0, z ≤ M → score x a y z = 0 → δ ≤ y := by
  have hn : (0 : ℝ) < n := by obtain ⟨i, _⟩ := hx; exact_mod_cast i.pos
  have hμ := mu_pos hx
  refine ⟨(n : ℝ)⁻¹ * a / (M + 1 + mu x), by positivity, fun y hy z hz hzM h ↦ ?_⟩
  have h1 := harmonic_lower hx hy
  have h2 : digammaGap z (a + y) ≤ (M + 1) / a :=
    (gap_upper hz (by positivity)).trans (by gcongr; linarith)
  have h3 : harmonic x (a + y + z) ≤ mu x / a :=
    (harmonic_upper x (by positivity)).trans (by gcongr; linarith)
  have h4 : (n : ℝ)⁻¹ / y ≤ (M + 1 + mu x) / a := by
    rw [add_div]; unfold score at h; linarith
  rw [div_le_div_iff₀ hy ha] at h4
  rw [div_le_iff₀ (by positivity)]
  linarith

/-- With alpha held at `a`, the pairs `(size, beta)` at which both coordinate scores vanish. -/
def alphaStationary (x : Fin n → ℕ) (a : ℝ) : Set (ℝ × ℝ) :=
  {q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0 |
    HasDerivAt (fun r ↦ FinishBNBinom.averageLogMass x r a q.2) 0 q.1 ∧
      HasDerivAt (fun b ↦ FinishBNBinom.averageLogMass x q.1 a b) 0 q.2}

/-- The stationary pairs at held alpha are the common zeros of the score and its mirror image. -/
theorem mem_alphaStationary_iff (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (q : ℝ × ℝ) :
    q ∈ alphaStationary x a ↔
      0 < q.1 ∧ 0 < q.2 ∧ score x a q.1 q.2 = 0 ∧ score x a q.2 q.1 = 0 := by
  constructor
  · rintro ⟨⟨hr, hb⟩, h1, h2⟩
    exact ⟨hr, hb, (h1.unique (size_deriv hn x hr ha hb)).symm,
      (h2.unique (beta_deriv hn x hr ha hb)).symm⟩
  · rintro ⟨hr, hb, h1, h2⟩
    exact ⟨⟨hr, hb⟩, (size_deriv hn x hr ha hb).congr_deriv h1,
      (beta_deriv hn x hr ha hb).congr_deriv h2⟩

/-- The stationary list at held alpha is closed under exchanging the two shapes. -/
theorem alphaStationary_swap (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (q : ℝ × ℝ) :
    q.swap ∈ alphaStationary x a ↔ q ∈ alphaStationary x a := by
  rw [mem_alphaStationary_iff hn x ha, mem_alphaStationary_iff hn x ha]
  simp only [Prod.fst_swap, Prod.snd_swap]
  tauto

/-- At every positive held alpha, a sample with a positive count has finitely many joint
stationary pairs. -/
theorem alphaStationary_finite (hn : 0 < n) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ}
    (ha : 0 < a) : (alphaStationary x a).Finite := by
  have hroot (r : ℝ) : ∃ b, 0 < r → 0 < b ∧ score x a r b = 0 := by
    by_cases hr : 0 < r
    · obtain ⟨b, hb, h⟩ := score_root hx ha hr
      exact ⟨b, fun _ ↦ ⟨hb, h⟩⟩
    · exact ⟨0, fun h ↦ absurd h hr⟩
  choose β hβ using hroot
  have huniq {r b : ℝ} (hr : 0 < r) (hb : 0 < b) (h : score x a r b = 0) : b = β r := by
    obtain ⟨h1, h2⟩ := hβ r hr
    rcases lt_trichotomy b (β r) with hlt | heq | hlt
    · exact absurd (score_strictAnti hn x ha hr hb.le hlt) (by rw [h, h2]; exact lt_irrefl _)
    · exact heq
    · exact absurd (score_strictAnti hn x ha hr h1.le hlt) (by rw [h, h2]; exact lt_irrefl _)
  have hβa : AnalyticOnNhd ℝ β (Ioi 0) := by
    intro r hr
    obtain ⟨hb, he⟩ := hβ r hr
    have hC : 0 < a + r + β r := add_pos (add_pos ha hr) hb
    obtain ⟨c, hc, hd⟩ := mean_digamma_deriv hn x hC
    have hd' : HasDerivAt (fun t ↦ score x a r t) (-c) (β r) := by
      simp only [score_eq]
      have h := (hd.comp (β r) ((hasDerivAt_id' (β r)).const_add (a + r))).const_sub
        (harmonic x r + Gamma.digamma (a + r))
      simpa [Function.comp_def] using h
    obtain ⟨G, hG, hG0, hz⟩ := CX1Analytic.implicit_second
      (score_analytic x ha hr hb.le) hd' (neg_neg_of_pos hc).ne
    refine hG.congr ?_
    filter_upwards [hz, Ioi_mem_nhds hr,
      hG.continuousAt.eventually (Ioi_mem_nhds (show 0 < G r by rwa [hG0]))] with t h1 h2 h3
    exact huniq h2 h3 (h1.trans he)
  let P (r : ℝ) := score x a (β r) r
  have hP : AnalyticOnNhd ℝ P (Ioi 0) := by
    intro r hr
    have hid : AnalyticAt ℝ (fun t : ℝ ↦ t) r := analyticAt_id
    exact AnalyticAt.comp_of_eq (g := fun p : ℝ × ℝ ↦ score x a p.1 p.2)
      (f := fun t ↦ (β t, t)) (score_analytic x ha (hβ r hr).1 (le_of_lt hr))
      ((hβa r hr).prod hid) rfl
  obtain ⟨M, hM, hup⟩ := stationary_upper hx ha
  obtain ⟨δ, hδ, hlow⟩ := stationary_lower hx ha hM
  have hM1 : M + 1 ∈ Ioi (0 : ℝ) := show 0 < M + 1 by linarith
  have hne : ∃ r ∈ Ioi (0 : ℝ), P r ≠ 0 := by
    refine ⟨M + 1, hM1, fun h ↦ ?_⟩
    have := hup _ (hβ _ hM1).1 _ hM1 h (hβ _ hM1).2
    linarith
  refine ((CX1Analytic.finite_zeros (convex_Ioi (0 : ℝ)).isPreconnected
    (isCompact_Icc (a := δ) (b := M)) (fun r hr ↦ hδ.trans_le hr.1) hP hne).image
      fun r ↦ (r, β r)).subset ?_
  intro q hq
  obtain ⟨hr, hb, h1, h2⟩ := (mem_alphaStationary_iff hn x ha q).mp hq
  have he := huniq hr hb h1
  refine ⟨q.1, ⟨⟨hlow _ hr _ hb (hup _ hr _ hb h1 h2) h1, hup _ hb _ hr h2 h1⟩, ?_⟩, ?_⟩
  · simp only [P]; rw [← he]; exact h2
  · simp only [← he]

/-- Exactly one stationary pair at held alpha lies on the seam `size = beta`. -/
theorem seam_unique (hn : 0 < n) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    ∃! d, (d, d) ∈ alphaStationary x a := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hμ := mu_pos hx
  have hstat (d : ℝ) : (d, d) ∈ alphaStationary x a ↔ 0 < d ∧ score x a d d = 0 := by
    rw [mem_alphaStationary_iff hn x ha]; tauto
  simp only [hstat]
  -- existence by a sign change on the diagonal
  let l := min 1 ((n : ℝ)⁻¹ * a / (2 + mu x))
  let u := max a (3 * mu x)
  have hl : 0 < l := lt_min one_pos (by positivity)
  have hu : 0 < u := lt_max_of_lt_left ha
  have h1 : 0 ≤ score x a l l := by
    have h2 := harmonic_lower hx hl
    have h3 : digammaGap l (a + l) ≤ 2 / a :=
      (gap_upper hl (by positivity)).trans (by
        have : l ≤ 1 := min_le_left _ _
        gcongr <;> linarith)
    have h4 : harmonic x (a + l + l) ≤ mu x / a :=
      (harmonic_upper x (by positivity)).trans (by gcongr; linarith)
    have h5 : (2 + mu x) / a ≤ (n : ℝ)⁻¹ / l := by
      have h6 : l ≤ (n : ℝ)⁻¹ * a / (2 + mu x) := min_le_right _ _
      rw [le_div_iff₀ (by positivity)] at h6
      rw [div_le_div_iff₀ ha hl]
      linarith
    rw [add_div] at h5
    unfold score
    linarith
  have h2 : score x a u u ≤ 0 := by
    have h3 := gap_lower hu (show 0 < a + u by positivity)
    have h4 := harmonic_nonneg x (show 0 < a + u + u by positivity)
    have h5 : harmonic x u ≤ 1 / 3 := by
      refine (harmonic_upper x hu).trans ?_
      have : 3 * mu x ≤ u := le_max_right _ _
      rw [div_le_iff₀ hu]
      linarith
    have h6 : 1 / 3 ≤ u / (a + u + u) := by
      have : a ≤ u := le_max_left _ _
      rw [le_div_iff₀ (by positivity)]
      linarith
    unfold score
    linarith
  have hcont : ContinuousOn (fun d ↦ score x a d d) (Ioi 0) := fun d hd ↦ by
    have h := (score_analytic x ha hd (le_of_lt hd)).continuousAt
    have h' : ContinuousAt (fun t : ℝ ↦ (t, t)) d := by fun_prop
    exact (ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ score x a p.1 p.2)
      (f := fun t : ℝ ↦ (t, t)) h h').continuousWithinAt
  obtain ⟨d, hd, hd0⟩ := (convex_Ioi (0 : ℝ)).isPreconnected.intermediate_value hu hl hcont
    ⟨h2, h1⟩
  -- uniqueness from the sign rule in one shape and strict decrease in the other
  have hno {c e : ℝ} (hc : 0 < c) (hce : c < e) (h3 : score x a c c = 0)
      (h4 : score x a e e = 0) : False := by
    have he : 0 < e := hc.trans hce
    obtain ⟨r, hr, hr0, hbefore, hafter, _⟩ := FinishBNBinom.size_score hn hx ha he
    have h5 : ¬ e < r := fun h ↦ by
      have := hbefore e ⟨he, h⟩
      rw [(size_deriv hn x he ha he).deriv] at this
      exact this.ne' h4
    have h6 : ¬ r < e := fun h ↦ by
      have := hafter e h
      rw [(size_deriv hn x he ha he).deriv] at this
      exact this.ne h4
    obtain rfl : r = e := le_antisymm (not_lt.mp h5) (not_lt.mp h6)
    have h7 := hbefore c ⟨hc, hce⟩
    rw [(size_deriv hn x hc ha he).deriv] at h7
    have h8 : score x a c r < score x a c c := score_strictAnti hn x ha hc hc.le hce
    rw [h3] at h8
    exact lt_asymm h7 h8
  refine ⟨d, ⟨hd, hd0⟩, fun e he ↦ ?_⟩
  rcases lt_trichotomy e d with h | h | h
  · exact (hno he.1 h he.2 hd0).elim
  · exact h
  · exact (hno hd h hd0 he.2).elim

/-- **Held alpha.** All-zero samples have no maximizer. For every sample with a positive count and
every positive held alpha, a global maximizer exists, the joint stationary pairs are finite in
number, and the global maximizers are exactly the stationary pairs of greatest likelihood among
them. Exchanging the two shapes maps maximizers to maximizers. -/
theorem held_alpha_finite_list (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 a q.2
    let S := alphaStationary x a
    ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i, 0 < x i) → S.Finite ∧ {q ∈ D | IsMaxOn L D q}.Finite ∧
      (∃ q ∈ D, IsMaxOn L D q) ∧
      (∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔ (q ∈ S ∧ ∀ s ∈ S, L s ≤ L q)) ∧
      ∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔ (q.swap ∈ D ∧ IsMaxOn L D q.swap)) := by
  intro D L S
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  constructor
  · intro hz
    exact (D8BNBinomAlpha.binary_maximizers hn x (fun i ↦ by simp [hz i]) ha).1 hz
  intro hx
  have horder {p q : ℝ × ℝ} (hp : p ∈ D) (hq : q ∈ D) : L p ≤ L q ↔
      FinishBNBinom.averageLogMass x p.1 a p.2 ≤ FinishBNBinom.averageLogMass x q.1 a q.2 := by
    simp only [L]
    rw [gamma_likelihood_eq_exp_averageLogMass hn x hp.1 ha hp.2,
      gamma_likelihood_eq_exp_averageLogMass hn x hq.1 ha hq.2, Real.exp_le_exp,
      mul_le_mul_iff_right₀ hn']
  have hS : S.Finite := alphaStationary_finite hn hx ha
  have hatt : ∃ q ∈ D, IsMaxOn L D q := by
    obtain ⟨p, hp, hm⟩ := Discrete3BNBinom.held_alpha_attained hn hx ha
    simp only [logLikelihood_eq] at hm
    exact ⟨p, hp, fun q hq ↦ (horder hq hp).mpr (hm hq)⟩
  have hst (q : ℝ × ℝ) (hq : q ∈ D) (hm : IsMaxOn L D q) : q ∈ S := by
    refine ⟨hq, ?_, ?_⟩
    · have hd := size_deriv hn x hq.1 ha hq.2
      have hl : IsLocalMax (fun r ↦ FinishBNBinom.averageLogMass x r a q.2) q.1 := by
        filter_upwards [Ioi_mem_nhds hq.1] with r hr
        have hrD : (r, q.2) ∈ D := ⟨hr, hq.2⟩
        exact (horder hrD hq).mp (hm hrD)
      exact hd.congr_deriv (hl.hasDerivAt_eq_zero hd)
    · have hd := beta_deriv hn x hq.1 ha hq.2
      have hl : IsLocalMax (fun b ↦ FinishBNBinom.averageLogMass x q.1 a b) q.2 := by
        filter_upwards [Ioi_mem_nhds hq.2] with b hb
        have hbD : (q.1, b) ∈ D := ⟨hq.1, hb⟩
        exact (horder hbD hq).mp (hm hbD)
      exact hd.congr_deriv (hl.hasDerivAt_eq_zero hd)
  have hLs (q : ℝ × ℝ) : L q.swap = L q :=
    Finset.prod_congr rfl fun i _ ↦ gammaMass_swap (x i) q.2 a q.1
  have hswap (q : ℝ × ℝ) (hq : q ∈ D ∧ IsMaxOn L D q) : q.swap ∈ D ∧ IsMaxOn L D q.swap := by
    refine ⟨⟨hq.1.2, hq.1.1⟩, fun s hs ↦ ?_⟩
    change L s ≤ L q.swap
    rw [hLs]
    exact hq.2 hs
  refine ⟨hS, hS.subset fun q hq ↦ hst q hq.1 hq.2, hatt, fun q ↦ ⟨?_, ?_⟩, fun q ↦
    ⟨hswap q, fun h ↦ by simpa using hswap q.swap h⟩⟩
  · rintro ⟨hq, hm⟩
    exact ⟨hst q hq hm, fun s hs ↦ hm hs.1⟩
  · rintro ⟨hq, hmax⟩
    obtain ⟨p, hp, hm⟩ := hatt
    exact ⟨hq.1, fun s hs ↦ (hm hs).trans (hmax p (hst p hp hm))⟩

end

end UnivariateML.AE17BNBinomAlpha
