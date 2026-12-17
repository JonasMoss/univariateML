module

public import Asymptotics.Families.SkewTHalfBulk
import all Asymptotics.Families.SkewTHalfBulk
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Shape sensitivity of the displaced half-Student bulk likelihood

Take the difference of the two log likelihoods before differentiating
in location. The change in location score is bounded by the inverse-df
change times the same envelope used for the bulk expansion. A bounded
sample-size-scaled displacement then gives a bounded slope for the gain.

## Deviations

The reciprocal degrees of freedom lie in [0,1] and the trial value must
be at least half the reference value. This includes the Gaussian endpoint.
The pathwise comparison assumes a bounded empirical envelope and a
bounded displacement in sample-size units.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.SkewTHalfBulkLip
open HalfStudentFiniteTruth (H)
open HalfStudentFiniteHeldDrift (locScore)
open SkewTHalfBulk

variable {b t r k m l : ℝ}

noncomputable def factor (b : ℝ) := 128 + 24 / b^2 * (1 + 36 / b^2)

theorem factor_pos (b : ℝ) : 0 < factor b := by unfold factor; positivity

private theorem env_nonneg (ht : 0 ≤ t) (y : ℝ) : 0 ≤ env b t y := by
  unfold env
  positivity

/-- Shifting the observation by at most one and keeping the trial scale
above half the reference scale preserves the envelope up to constants. -/
theorem env_bound (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hr : b / 2 ≤ r)
    (y : ℝ) {z : ℝ} (hz : |z| ≤ 1) :
    env r t (y-z) ≤ factor b * (1 + env b t y) := by
  let A := b^2 + t*y^2
  let B := r^2 + t*(y-z)^2
  have ht0 := ht.1
  have hr0 := (half_pos hb).trans_le hr
  have hA : 0 < A := by unfold A; positivity
  have hB : 0 < B := by unfold B; positivity
  have hbB : b^2 ≤ 4*B := by
    unfold B
    nlinarith only [pow_le_pow_left₀ (half_pos hb).le hr 2, mul_nonneg ht0 (sq_nonneg (y-z))]
  have hw : |y-z| ≤ |y| + 1 := (abs_sub _ _).trans (by gcongr)
  have he := env_nonneg (b := b) ht0 y
  have hscore : |locScore r t (y-z)| = (1+t)*|y-z|/B := by
    unfold locScore
    rw [abs_div, abs_mul, abs_of_pos (by positivity : 0 < 1+t), abs_of_pos hB]
  by_cases hy : |y| ≤ 2
  · have h3 : |y-z| ≤ 3 := by linarith
    have hs : |locScore r t (y-z)| ≤ 24 / b^2 := by
      rw [hscore]
      have h6 : (1+t)*|y-z| ≤ 6 := by
        nlinarith only [mul_le_mul (add_le_add_right ht.2 1) h3 (abs_nonneg _) (by norm_num)]
      apply (div_le_div_of_nonneg_right h6 hB.le).trans
      rw [div_le_div_iff₀ hB (by positivity)]
      linarith only [hbB]
    have hv : (y-z)^2 / B ≤ 36 / b^2 := by
      have h9 : (y-z)^2 ≤ 9 := by
        nlinarith only [sq_abs (y-z),
          pow_le_pow_left₀ (abs_nonneg (y-z)) h3 2]
      apply (div_le_div_of_nonneg_right h9 hB.le).trans
      rw [div_le_div_iff₀ hB (by positivity)]
      linarith only [hbB]
    refine le_trans (mul_le_mul hs (add_le_add_right hv 1) (by positivity) (by positivity)) ?_
    apply le_trans _ (le_mul_of_one_le_right (factor_pos b).le (by linarith))
    exact le_add_of_nonneg_left (by norm_num)
  have hx : |y| ≤ 2 * |y-z| := by
    have H := abs_add_le (y-z) z
    rw [sub_add_cancel] at H
    linarith
  have hx' : |y-z| ≤ 2*|y| := by linarith
  have hv : (y-z)^2 ≤ 4*y^2 := by
    nlinarith only [pow_le_pow_left₀ (abs_nonneg _) hx' 2, sq_abs (y-z),
      show (2*|y|)^2 = 4*y^2 by rw [mul_pow,sq_abs]; norm_num]
  have hAB : A ≤ 4*B := by
    have h : y^2 ≤ 4*(y-z)^2 := by
      nlinarith only [pow_le_pow_left₀ (abs_nonneg _) hx 2, sq_abs y,
        show (2*|y-z|)^2 = 4*(y-z)^2 by rw [mul_pow,sq_abs]; norm_num]
    unfold A B
    nlinarith only [pow_le_pow_left₀ (half_pos hb).le hr 2, mul_le_mul_of_nonneg_left h ht0]
  have hs : |locScore r t (y-z)| ≤ 8*|locScore b t y| := by
    rw [hscore, locScore, abs_div, abs_mul, abs_of_pos (by positivity : 0 < 1+t), abs_of_pos hA]
    rw [← mul_div_assoc, div_le_div_iff₀ hB hA]
    calc
      _ ≤ (1+t)*(2*|y|)*(4*B) := by gcongr
      _ = _ := by ring
  have hu : 1 + (y-z)^2 / B ≤ 16*(1 + y^2 / A) := by
    have h : (y-z)^2 / B ≤ 16*(y^2/A) := by
      rw [← mul_div_assoc, div_le_div_iff₀ hB hA]
      calc
        _ ≤ (4*y^2)*(4*B) := by gcongr
        _ = _ := by ring
    linarith only [h]
  calc
    _ ≤ 8*|locScore b t y| * (16*(1 + y^2 / A)) :=
      mul_le_mul hs hu (by positivity) (by positivity)
    _ = 128 * env b t y := by unfold env A; ring
    _ ≤ factor b * (1 + env b t y) := by
      have h : 128 ≤ factor b := le_add_of_nonneg_right (by positivity)
      gcongr
      linarith

theorem score_bound (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hr : b / 2 ≤ r)
    (hk : t / 2 ≤ k) (y : ℝ) {z : ℝ} (hz : |z| ≤ 1) :
    |locScore r k (y-z) - locScore r t (y-z)| ≤
      4 * factor b * |k-t| * (1 + env b t y) := by
  have h := SkewTHalfBulk.nuisance ((half_pos hb).trans_le hr) ht.1
    (show r^2 / 2 ≤ r^2 by nlinarith [sq_nonneg r]) hk (y-z)
  simp only [SkewTHalfBulk.err, sub_self, abs_zero, mul_zero, add_zero] at h
  exact h.trans ((mul_le_mul_of_nonneg_left (env_bound hb ht hr y hz)
    (by positivity : 0 ≤ 4 * |k-t|)).trans_eq (by ring))

theorem pointwise (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hr : b / 2 ≤ r)
    (hk : k ∈ Icc (0 : ℝ) 1) (hk' : t / 2 ≤ k) (hm : |m| ≤ 1) (hl : |l| ≤ 1) (y : ℝ) :
    |(log (H r k (y-l)) - log (H r k (y-m))) -
      (log (H r t (y-l)) - log (H r t (y-m)))| ≤
      4 * factor b * |k-t| * |l-m| * (1 + env b t y) := by
  let F (v : ℝ) := log (H r k (y-v)) - log (H r t (y-v))
  have hr' := (half_pos hb).trans_le hr
  have hd (v : ℝ) : HasDerivAt F (locScore r k (y-v) - locScore r t (y-v)) v :=
    (log_deriv hr' hk y v).sub (log_deriv hr' ht y v)
  have hbound (v : ℝ) (hv : v ∈ Icc (-1 : ℝ) 1) :
      ‖deriv F v‖ ≤ 4 * factor b * |k-t| * (1 + env b t y) := by
    rw [(hd v).deriv, Real.norm_eq_abs]
    exact score_bound hb ht hr hk' y (abs_le.mpr hv)
  have h := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun v _ ↦ (hd v).differentiableAt) hbound (convex_Icc _ _) (abs_le.mp hm) (abs_le.mp hl)
  rw [Real.norm_eq_abs, Real.norm_eq_abs] at h
  rw [show log (H r k (y-l)) - log (H r k (y-m)) -
    (log (H r t (y-l)) - log (H r t (y-m))) = F l - F m by unfold F; ring]
  exact h.trans_eq (by ring)

theorem gain_bound (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hr : b / 2 ≤ r)
    (hk : k ∈ Icc (0 : ℝ) 1) (hk' : t / 2 ≤ k) (hm : |m| ≤ 1) (hl : |l| ≤ 1)
    {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) :
    |gain y r k m l - gain y r t m l| ≤
      4 * factor b * (n * |l-m|) * (1 + avg y (env b t)) * |k-t| := by
  unfold gain
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply (Finset.sum_le_sum (fun i _ ↦ pointwise hb ht hr hk hk' hm hl (y i))).trans_eq
  rw [← Finset.mul_sum, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, mul_one, avg]
  have h : (n : ℝ) ≠ 0 := by positivity
  field_simp

variable {N : ℕ → ℕ} {y : ∀ j, Fin (N j) → ℝ} {R U M L : ℕ → ℝ}

/-- No relationship between the speed of nuisance convergence and the
sample size is needed. The factor is bounded along the whole row sequence. -/
theorem bounded_path (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hN : Tendsto N atTop atTop) {E : ℝ}
    (hy : ∀ᶠ j in atTop, avg (y j) (env b t) ≤ E)
    (hr : Tendsto R atTop (𝓝 b)) (hu : Tendsto U atTop (𝓝 t))
    (hu' : ∀ᶠ j in atTop, U j ∈ Icc (0 : ℝ) 1)
    (hm : Tendsto M atTop (𝓝 0)) (hl : Tendsto L atTop (𝓝 0))
    {B : ℝ} (hB : ∀ᶠ j in atTop, (N j : ℝ) * |L j - M j| ≤ B) :
    ∃ K > (0 : ℝ), ∀ᶠ j in atTop,
      |gain (y j) (R j) (U j) (M j) (L j) - gain (y j) (R j) t (M j) (L j)| ≤
        K * |U j - t| := by
  have hF := factor_pos b
  refine ⟨4 * factor b * (1 + |B|) * (1 + |E|), by positivity, ?_⟩
  have hU : ∀ᶠ j in atTop, t/2 ≤ U j := by
    rcases ht.1.eq_or_lt with ht' | ht'
    · exact hu'.mono fun j hj ↦ by simpa [← ht'] using hj.1
    exact hu.eventually (le_mem_nhds (half_lt_self ht'))
  have h1 : |(0 : ℝ)| < 1 := by norm_num
  filter_upwards [hN.eventually (eventually_gt_atTop 0), hy, hB,
    hr.eventually (le_mem_nhds (half_lt_self hb)), hu', hU,
    hm.abs.eventually (ge_mem_nhds h1), hl.abs.eventually (ge_mem_nhds h1)]
    with j hn he hB' hr' hU' hu'' hm' hl'
  refine (gain_bound hb ht hr' hU' hu'' hm' hl' hn (y j)).trans ?_
  have hB'' : (N j : ℝ) * |L j - M j| ≤ 1 + |B| :=
    hB'.trans ((le_abs_self B).trans (le_add_of_nonneg_left zero_le_one))
  have he' : avg (y j) (env b t) ≤ |E| := he.trans (le_abs_self E)
  have he0 : 0 ≤ avg (y j) (env b t) :=
    mul_nonneg (by positivity) (Finset.sum_nonneg fun _ _ ↦ env_nonneg ht.1 _)
  gcongr

theorem path (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hN : Tendsto N atTop atTop)
    (hy : Good b t y) (hr : Tendsto R atTop (𝓝 b)) (hu : Tendsto U atTop (𝓝 t))
    (hu' : ∀ᶠ j in atTop, U j ∈ Icc (0 : ℝ) 1)
    (hm : Tendsto M atTop (𝓝 0)) (hl : Tendsto L atTop (𝓝 0))
    {B : ℝ} (hB : ∀ᶠ j in atTop, (N j : ℝ) * |L j - M j| ≤ B) :
    ∃ K > (0 : ℝ), ∀ᶠ j in atTop,
      |gain (y j) (R j) (U j) (M j) (L j) - gain (y j) (R j) t (M j) (L j)| ≤
        K * |U j - t| :=
  bounded_path hb ht hN (hy.envelope.eventually (ge_mem_nhds (lt_add_one _)))
    hr hu hu' hm hl hB

end Asymptotics.SkewTHalfBulkLip
