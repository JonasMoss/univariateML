module

public import Asymptotics.Families.GenBetaRidgeReduction
import all Asymptotics.Families.GenBetaRidgeWindow
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.NumberTheory.ZetaValues

set_option linter.style.header false

/-! # The rate equation at a generalized beta ridge optimum

A finite winner solves the full rate equation. At a separated optimum
the two digamma arguments coalesce at one. The intermediate trigamma
therefore tends to the reciprocal square sum, uniformly over winners.

## Deviations

The exact identity requires a nonempty sample. The asymptotic ratio
is deterministic and assumes the separation event.
-/

public section
open Real Set Filter Topology

namespace Asymptotics.GenBetaRidge
variable {n : ℕ} {x : Fin n → ℝ} {a l q : ℝ}

private theorem rate_derivative (x : Fin n → ℝ) (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) :
    HasDerivAt (fun t ↦ gain x a t q)
      (n * (l⁻¹ + (psi (q + l/a) - psi (1 + l/a))/a) - ∑ j, x j) l := by
  have hd (b : ℝ) (hb : 0 < b) : HasDerivAt (fun t ↦ log (Real.Gamma (b + t/a)))
      (psi (b + l/a) / a) l := by
    have hg : HasDerivAt (log ∘ Real.Gamma) (psi (b + l/a)) (b + l/a) :=
      (Gamma.analyticAt_logGamma (by positivity)).differentiableAt.hasDerivAt
    simpa [Function.comp_def, div_eq_mul_inv] using
      hg.comp l (((hasDerivAt_id' l).div_const a).const_add b)
  have hp := ((hd q hq).sub_const (log (Real.Gamma q))).sub (hd 1 one_pos)
  have hh (j : Fin n) : HasDerivAt (fun t ↦ point a t q (x j) + x j)
      ((l⁻¹ + (psi (q + l/a) - psi (1 + l/a))/a) - x j) l := by
    have h := ((hasDerivAt_log hl.ne').sub ((hasDerivAt_id' l).mul_const (x j))).add hp
    convert (h.add_const ((q-1)*kernel (a*x j))).add_const (x j) using 1
    · rfl
    · ring
  simpa [gain, Finset.sum_sub_distrib, mul_add] using HasDerivAt.fun_sum (u := Finset.univ)
    (fun j _ ↦ hh j)

theorem Winner.rate_equation (hw : Winner x a l q) (hn : 0 < n) :
    1 / fittedRate x - 1 / l = (psi (q + l/a) - psi (1 + l/a)) / a := by
  have hm : IsLocalMax (fun t ↦ gain x a t q) l := by
    filter_upwards [Ioi_mem_nhds hw.2.1] with t ht
    exact hw.2.2.2 a t q hw.1 ht hw.2.2.1
  have he := hm.hasDerivAt_eq_zero (rate_derivative x hw.1 hw.2.1 hw.2.2.1)
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [fittedRate, one_div, inv_div, one_div, sub_eq_iff_eq_add, div_eq_iff hp.ne']
  linarith only [he]

theorem psi_deriv_one : deriv psi 1 = π ^ 2 / 6 := by
  rw [(psi_deriv_series one_pos).deriv, ← hasSum_zeta_two.tsum_eq]
  simpa [add_comm] using
    (hasSum_zeta_two.summable.tsum_eq_zero_add).symm

private theorem mvt {u v : ℝ} (hu : 0 < u) (h : u < v) :
    ∃ t ∈ Ioo u v, deriv psi t = (psi v - psi u) / (v-u) :=
  exists_deriv_eq_slope psi h
    (fun _ hz ↦ (psi_deriv_series (hu.trans_le hz.1)).continuousAt.continuousWithinAt)
    (fun _ hz ↦ (psi_deriv_series (hu.trans hz.1)).differentiableAt.differentiableWithinAt)

theorem Winner.rate_mvt (hw : Winner x a l q) (hn : 0 < n) (hx : 0 < ∑ j, x j)
    (hq : q ≠ 1) :
    ∃ t ∈ uIcc (1 + l/a) (q + l/a),
      a * (l - fittedRate x) / (q-1) = l * fittedRate x * deriv psi t := by
  have ha := hw.1
  have hl := hw.2.1
  have hp := div_pos hl ha
  have hq' := hw.2.2.1
  have hfit := fittedRate_pos x hx
  have he := hw.rate_equation hn
  have he' : a * (l - fittedRate x) = l * fittedRate x * (psi (q + l/a) - psi (1 + l/a)) := by
    generalize psi (q + l/a) - psi (1 + l/a) = D at he ⊢
    field_simp at he
    linarith only [he]
  rw [he', mul_div_assoc]
  rcases lt_or_gt_of_ne hq with h | h
  · obtain ⟨t, ht, ht'⟩ := mvt (add_pos hq' hp) (add_lt_add_left h (l/a))
    refine ⟨t, ?_, ?_⟩
    · rw [uIcc_of_ge (by linarith : q + l/a ≤ 1 + l/a)]
      exact Ioo_subset_Icc_self ht
    rw [ht', add_sub_add_right_eq_sub, ← neg_sub q 1, ← neg_sub (psi (q + l/a)), neg_div_neg_eq]
  · obtain ⟨t, ht, ht'⟩ := mvt (add_pos one_pos hp) (add_lt_add_left h (l/a))
    refine ⟨t, ?_, ?_⟩
    · rw [uIcc_of_le (by linarith : 1 + l/a ≤ q + l/a)]
      exact Ioo_subset_Icc_self ht
    rw [ht', add_sub_add_right_eq_sub]

private theorem scaled_coord {d R δ v y ε : ℝ} (hd : 0 < d) (hs : 1 ≤ δ * d)
    (hR : 1 ≤ R) (hg : 16 * ε < R ^ 2) (hy : |y| ≤ R / 2)
    (hv : (d * v - y) ^ 2 ≤ 4 * ε) : |v| ≤ R * δ := by
  have hz : |d * v - y| ≤ R / 2 := by
    nlinarith [sq_abs (d * v - y)]
  have hh : |d * v| ≤ R := by
    have := abs_add_le (d * v - y) y
    rw [sub_add_cancel] at this
    linarith
  simpa only [mul_div_cancel_left₀ _ hd.ne'] using scaled_small hd hs hh

theorem Winner.rate_local {ε : ℝ} (hw : Winner x a l q) (h : Accuracy x ε) (hs : Separated x)
    (hc : Central n a (small n)) (hr : radius n * small n ≤ 1 / 2) :
    |l - 1| ≤ radius n * small n ∧ |q - 1| ≤ radius n * small n ∧
    ∃ t, |t - 1| ≤ 3 * (radius n * small n) ∧
      a * (l - fittedRate x) / (q-1) = l * fittedRate x * deriv psi t := by
  have hR := h.ready.large
  have hn : 0 < (n : ℝ) := by exact_mod_cast hc.sample
  have ha := hw.1
  have hl := hw.2.1
  have hi := info_pos
  have hm := hw.matches h hs
  have hu := hs.control.2 a (hw.best h hs).1
  have hx := baseline_sum_pos x hc hR hr hs.control.1
  have hl' := scaled_coord (by positivity) hc.bulk hR h.ready.gap hs.control.1
    (le_trans (le_add_of_nonneg_right (sq_nonneg _)) hm.coordinates)
  have hq' := scaled_coord (by positivity) hc.edge hR h.ready.gap hu
    (le_trans (le_add_of_nonneg_left (sq_nonneg _)) hm.coordinates)
  have hq : q ≠ 1 := by
    intro he
    have := hm.same_sign
    simp [he] at this
  obtain ⟨t, ht, he⟩ := hw.rate_mvt hc.sample hx hq
  refine ⟨hl', hq', t, ?_, he⟩
  have hp : 0 < l/a := by positivity
  have hpp : l / a ≤ 2 * (radius n * small n) := by
    rw [← mul_one_div]
    exact (mul_le_mul (show l ≤ 2 by linarith [(abs_le.mp hl').2]) hc.inv
      (by positivity) (by norm_num)).trans (by nlinarith [hc.small])
  have ht' : t ∈ Icc (1 - 3 * (radius n * small n)) (1 + 3 * (radius n * small n)) :=
    uIcc_subset_Icc (by constructor <;> linarith)
      (by constructor <;> linarith [(abs_le.mp hq').1, (abs_le.mp hq').2]) ht
  exact abs_le.mpr ⟨by linarith [ht'.1], by linarith [ht'.2]⟩

/-- The rate correction converges to ζ(2) uniformly over separated samples and
all their ordinary winners. -/
theorem rate_ratio {η : ℝ} (hη : 0 < η) :
    ∀ᶠ n in atTop, ∀ (x : Fin n → ℝ) (a l q : ℝ), Separated x → Winner x a l q →
      |a * (l - fittedRate x) / (q - 1) - π^2/6| < η := by
  let F (z : ℝ × ℝ × ℝ) := z.1 * z.2.1⁻¹ * deriv psi z.2.2
  have hcont : ContinuousAt F (1, 1, 1) := by
    have hpsi : ContinuousAt (deriv psi) (1 : ℝ) := (psi_second_series one_pos).continuousAt
    have hlast : ContinuousAt (fun z : ℝ × ℝ × ℝ ↦ deriv psi z.2.2) (1, 1, 1) :=
      hpsi.comp (x := ((1, 1, 1) : ℝ × ℝ × ℝ)) (g := deriv psi)
        (f := fun z : ℝ × ℝ × ℝ ↦ z.2.2) (by fun_prop)
    apply ContinuousAt.mul _ hlast
    apply ContinuousAt.mul continuousAt_fst
    exact ContinuousAt.inv₀ (by fun_prop) one_ne_zero
  obtain ⟨δ, hδ, hbound⟩ := Metric.continuousAt_iff.mp hcont η hη
  have hzero : Tendsto (fun n ↦ radius n * small n) atTop (𝓝 0) := by
    simpa only [pow_one] using radius_power_zero (k := 1) (by decide)
  obtain ⟨ε, _, _, hε⟩ := accuracy
  filter_upwards [hε, central_window info_pos, hzero.eventually (gt_mem_nhds (by
    linarith : 0 < δ/3))] with n he hc hd x a l q hs hw
  obtain ⟨_, hR, hr, hwindow⟩ := hc
  have h := he x hs.control
  have ha : Central n a (small n) := by
    simpa only [exp_log hw.1] using hwindow (log a) (hw.matches h hs).central
  obtain ⟨hl, _, t, ht, heq⟩ := hw.rate_local h hs ha hr
  have hp : 0 < (n : ℝ) := by exact_mod_cast ha.sample
  have hfit : |(fittedRate x)⁻¹ - 1| ≤ radius n * small n := by
    rw [fittedRate, inv_div, baseline_sum x ha.sample, mul_div_cancel_left₀ _ hp.ne',
      add_sub_cancel_left]
    exact scaled_small (by positivity) ha.bulk (by rw [abs_neg]; linarith [hs.control.1])
  have hz : dist (l, (fittedRate x)⁻¹, t) ((1, 1, 1) : ℝ × ℝ × ℝ) < δ := by
    simp only [Prod.dist_eq, Real.dist_eq, max_lt_iff]
    exact ⟨by linarith, by linarith, by linarith⟩
  rw [heq]
  simpa only [Real.dist_eq, F, inv_inv, inv_one, one_mul, psi_deriv_one] using hbound hz

end Asymptotics.GenBetaRidge
end
