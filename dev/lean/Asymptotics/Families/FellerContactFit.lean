module

public import Asymptotics.Families.FellerContactBasic
import all Asymptotics.Threshold.ParetoContactFit
import all UnivariateML.Family.Endpoint3FellerParetoFreeScale
import UnivariateML.Family.Endpoint3FellerParetoHeldScale
import Mathlib.Analysis.Convex.Quasiconvex
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Feller–Pareto fits at unit lower power

The joint threshold and nuisance maxima from the finite-sample theory
lie at contact. On that slice the log likelihood is concave in the
upper shape or in the logarithm of the physical scale. Both coordinates
therefore give interval superlevel sets on their original scales.

## Deviations

The fit theorem assumes nonnegative gaps and exactly one zero. It applies
eventually in sample size to allow a strictly positive scale exponent.
The interval inequality holds at every sample size and allows ties.
-/

public section

open Real Set Filter UnivariateML

namespace Asymptotics.FellerContact

variable {p : GB2.Parameter} {n : ℕ}

private theorem scale_form (p : GB2.Parameter) (y t : ℝ) :
    ell p 3 y t = log (p 0) - Beta.logBeta (p 1, p 2) - log t -
      (p 1 + p 2) * log (1 + (y / t) ^ p 0) := by
  norm_num [ell, Function.update]

private theorem shape_form (p : GB2.Parameter) (y t : ℝ) :
    ell p 2 y t = log (p 0) - Beta.logBeta (p 1, t) - log (p 3) -
      (p 1 + t) * log (1 + (y / p 3) ^ p 0) := by
  norm_num [ell, Function.update]

private theorem scale_coeff (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1) :
    (1 + p 0 * p 2) / p 0 = p 1 + p 2 := by
  rw [← ha, ← mul_add, mul_div_cancel_left₀ _ hp.1.ne']

private theorem scale_fit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (hn : 2 ≤ n) (y : Fin n → ℝ) (hy : ∀ j, 0 ≤ y j) (hu : ∃! j, y j = 0)
    (hm : 1 < ((n : ℝ) - 1) * (p 0 * p 2)) :
    ∃! q, q ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun z ↦ ∑ j, ell p 3 (y j) z) (Ioi 0) q := by
  have hE : 0 < Endpoint2FellerParetoFreeScale.exponent y (p 0 * p 2) := by
    obtain ⟨j, hj, huniq⟩ := hu
    unfold Endpoint2FellerParetoFreeScale.exponent
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ j), ite_eq_left hj]
    have he (i : Fin n) (hi : i ∈ Finset.univ.erase j) :
        (if y i = 0 then (-1 : ℝ) else p 0 * p 2) = p 0 * p 2 :=
      ite_eq_right fun h ↦ (Finset.mem_erase.mp hi).1 (huniq i h)
    rw [Finset.sum_congr rfl he, Finset.sum_const, Finset.card_erase_of_mem (Finset.mem_univ j),
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Nat.cast_sub (by omega), Nat.cast_one]
    linarith
  let K := log (p 0) - Beta.logBeta (p 1, p 2)
  have hfit := Endpoint3FellerParetoFreeScale.fixed_shapes_unique
    hy hu.exists (mul_pos hp.1 hp.2.2.1) hp.1 (a := 1) (K := K) le_rfl hE
  apply Threshold.contact_slice_fit
    (L := Endpoint2FellerParetoFreeScale.logLik y 1 (p 0 * p 2) (p 0) K) (C := 0)
  · simpa [Endpoint2FellerParetoFreeScale.domain] using hfit
  · intro q _
    simp [Endpoint2FellerParetoFreeScale.logLik, Endpoint2FellerPareto.logLik, scale_form,
      scale_coeff hp ha, K]

private theorem shape_fit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (hn : 2 ≤ n) (y : Fin n → ℝ) (hy : ∀ j, 0 ≤ y j) (hu : ∃! j, y j = 0) :
    ∃! q, q ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun z ↦ ∑ j, ell p 2 (y j) z) (Ioi 0) q := by
  have hne : ∃ i, 0 < y i := by
    have : Nontrivial (Fin n) := Fin.nontrivial_iff_two_le.mpr hn
    obtain ⟨j, _, huniq⟩ := hu
    obtain ⟨i, hi⟩ := exists_ne j
    exact ⟨i, lt_of_le_of_ne (hy i) (fun h ↦ hi (huniq i h.symm))⟩
  apply Threshold.contact_slice_fit
    (L := fun v ↦ Endpoint2FellerPareto.interiorLogLik y (p 1) v.1 (p 0) (p 3) v.2) (C := 0)
  · exact Endpoint3FellerParetoHeldScale.unit_lower_power_unique
      hy hu.exists hne hp.2.1 hp.1 hp.2.2.2 ha
  · intro q hq
    have hβ : Beta.logBeta (p 1, q) =
        log (Gamma (p 1)) + log (Gamma q) - log (Gamma (p 1 + q)) := by
      unfold Beta.logBeta Beta.normalizer
      dsimp only
      rw [log_div (mul_pos (Gamma_pos_of_pos hp.2.1) (Gamma_pos_of_pos hq)).ne'
        (Gamma_pos_of_pos (add_pos hp.2.1 hq)).ne',
        log_mul (Gamma_pos_of_pos hp.2.1).ne' (Gamma_pos_of_pos hq).ne']
    have hc : (p 0 * p 1 + p 0 * q) / p 0 = p 1 + q := by
      rw [← mul_add, mul_div_cancel_left₀ _ hp.1.ne']
    simp only [Endpoint2FellerPareto.interiorLogLik, Endpoint2FellerPareto.logLik,
      hc, shape_form, hβ, add_zero, zero_add]
    apply Finset.sum_congr rfl
    intro j _
    rw [ha]
    ring

/-- At either free coordinate all sufficiently large gap samples with one
contact have a unique global fit. The sample size bound is independent of
the observed positive gaps. -/
theorem fits (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    {i : Fin 4} (hi : i = 2 ∨ i = 3) :
    ∀ᶠ n in atTop, ∀ y : Fin n → ℝ, (∀ j, 0 ≤ y j) → (∃! j, y j = 0) →
      ∃! q, q ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun z ↦ ∑ j, ell p i (y j) z) (Ioi 0) q := by
  filter_upwards [eventually_ge_atTop (2 : ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (1 / (p 0 * p 2) + 1))]
    with n hn hm
  intro y hy hu
  rcases hi with rfl | rfl
  · exact shape_fit hp ha hn y hy hu
  · exact scale_fit hp ha hn y hy hu
      ((div_lt_iff₀ (mul_pos hp.1 hp.2.2.1)).mp (lt_sub_iff_add_lt.mpr hm))

private theorem shape_concave (hp : p ∈ GB2.domain) (y : ℝ) :
    ConcaveOn ℝ (Ioi 0) (ell p 2 y) := by
  refine ⟨convex_Ioi _, ?_⟩
  intro u hu v hv a b ha hb hab
  have hβ := Beta.logBeta_strictConvex.convexOn.2
    (show (p 1, u) ∈ Beta.domain from ⟨hp.2.1, hu⟩)
    (show (p 1, v) ∈ Beta.domain from ⟨hp.2.1, hv⟩) ha hb hab
  have he : a • (p 1, u) + b • (p 1, v) = (p 1, a * u + b * v) := by
    ext
    · change a * p 1 + b * p 1 = p 1
      rw [← add_mul, hab, one_mul]
    · rfl
  rw [he] at hβ
  simp only [smul_eq_mul, shape_form] at hβ ⊢
  linarith only [hβ, congrArg (fun t : ℝ ↦ t *
    (log (p 0) - log (p 3) - p 1 * log (1 + (y / p 3) ^ p 0))) hab]

open Endpoint3FellerParetoFreeScale in
private theorem log_scale_concave (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    {y : ℝ} (hy : 0 ≤ y) :
    ConcaveOn ℝ univ (fun z ↦ ell p 3 y (exp z)) := by
  have hd (z : ℝ) : HasDerivAt (fun v ↦ ell p 3 y (exp v))
      (-1 + (1 + p 0 * p 2) * odds (p 0) (y / exp z)) z := by
    simpa only [scale_form, sub_self, zero_mul, add_zero, scale_coeff hp ha] using
      scale_cell_deriv (b := p 0 * p 2) (K := log (p 0) - Beta.logBeta (p 1, p 2))
        (z := z) hp.1 hy (Or.inr rfl : 0 < y ∨ (1 : ℝ) = 1)
  apply Antitone.concaveOn_univ_of_deriv (fun z ↦ (hd z).differentiableAt)
  intro x z hxz
  rw [(hd x).deriv, (hd z).deriv]
  exact add_le_add_right (mul_le_mul_of_nonneg_left
    ((odds_strictMono hp.1).monotoneOn (div_nonneg hy (exp_pos z).le)
      (div_nonneg hy (exp_pos x).le)
      (div_le_div_of_nonneg_left hy (exp_pos x) (exp_le_exp.mpr hxz)))
    (add_pos one_pos (mul_pos hp.1 hp.2.2.1)).le) _

private theorem concave_sum_between {D : Set ℝ} (hD : Convex ℝ D)
    (f : Fin n → ℝ → ℝ) (hf : ∀ j, ConcaveOn ℝ D (f j))
    {x z t : ℝ} (hx : x ∈ D) (ht : t ∈ D) (hxz : x ≤ z) (hzt : z ≤ t) :
    min (∑ j, f j x) (∑ j, f j t) ≤ ∑ j, f j z := by
  have hc : ConcaveOn ℝ D (fun u ↦ ∑ j, f j u) := by
    refine ⟨hD, ?_⟩
    intro u hu v hv a b ha hb hab
    rw [Finset.smul_sum, Finset.smul_sum, ← Finset.sum_add_distrib]
    exact Finset.sum_le_sum fun j _ ↦ (hf j).2 hu hv ha hb hab
  exact ((hc.quasiconcaveOn (min (∑ j, f j x) (∑ j, f j t))).ordConnected.out
    (show x ∈ _ from ⟨hx, min_le_left _ _⟩)
    (show t ∈ _ from ⟨ht, min_le_right _ _⟩) (show z ∈ Icc x t from ⟨hxz, hzt⟩)).2

/-- Superlevel sets of the contact likelihood are intervals in the
physical nuisance coordinate, including for a sample with tied minima. -/
theorem between (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    {i : Fin 4} (hi : i = 2 ∨ i = 3) {n : ℕ} (y : Fin n → ℝ) (hy : ∀ j, 0 ≤ y j)
    {x z t : ℝ} (hx : 0 < x) (hxz : x ≤ z) (hzt : z ≤ t) :
    min (∑ j, ell p i (y j) x) (∑ j, ell p i (y j) t) ≤ ∑ j, ell p i (y j) z := by
  have hz := hx.trans_le hxz
  have ht := hz.trans_le hzt
  rcases hi with rfl | rfl
  · exact concave_sum_between (convex_Ioi _) (fun j ↦ ell p 2 (y j))
      (fun j ↦ shape_concave hp (y j)) hx ht hxz hzt
  · simpa only [exp_log hx, exp_log hz, exp_log ht] using
      concave_sum_between convex_univ (fun j u ↦ ell p 3 (y j) (exp u))
        (fun j ↦ log_scale_concave hp ha (hy j)) (mem_univ _) (mem_univ _)
        (log_le_log hx hxz) (log_le_log hz hzt)

end Asymptotics.FellerContact

end
