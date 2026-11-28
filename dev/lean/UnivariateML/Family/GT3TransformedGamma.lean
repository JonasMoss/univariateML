module

public import UnivariateML.Family.GBTInvTrGamma

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # All-free transformed gamma and its reciprocal

## Deviations

The stationary witness keeps the power score at the fitted nuisance
coefficients. This comparison does not count the stationary powers.
The failure statements describe the two power-end envelopes and their
realizing paths. They do not classify joint nuisance escapes on compact
power intervals.
-/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GT3TransformedGamma

noncomputable section

private theorem power_differentiable {n : ℕ} (x : Fin n → ℝ) (k a : ℝ)
    {t : ℝ} (ht : 0 < t) :
    DifferentiableAt ℝ (fun p ↦ TransformedGamma.logLik x k p a) t := by
  have hlog := (Real.hasDerivAt_log ht.ne').differentiableAt
  have hsum : DifferentiableAt ℝ
      (fun p : ℝ ↦ ∑ i, (exp (p * (log (x i) - log a)) -
        k * (p * (log (x i) - log a)))) t :=
    DifferentiableAt.fun_sum fun i _ ↦ by fun_prop
  simpa only [TransformedGamma.logLik, TransformedGamma.loss, Gamma.avg] using
    (((hlog.sub_const (log (Real.Gamma k))).sub_const (Gamma.avgLog x)).fun_sub
      (hsum.div_const (n : ℝ)))

private theorem inverse_power_differentiable {n : ℕ} (x : Fin n → ℝ) (k a : ℝ)
    {t : ℝ} (ht : 0 < t) :
    DifferentiableAt ℝ (fun p ↦ InverseTransformedGamma.logLik x k p a) t := by
  simp only [InverseTransformedGamma.logLik_reciprocal]
  exact (power_differentiable (InverseTransformedGamma.reciprocal x) k a⁻¹ ht).add_const _

private theorem stationary_of_max {L : ℝ → ℝ} {p : ℝ} (hp : 0 < p)
    (hd : DifferentiableAt ℝ L p) (hm : ∀ t > 0, L t ≤ L p) :
    HasDerivAt L 0 p := by
  have hmax : IsMaxOn L (Ioi 0) p := isMaxOn_iff.mpr hm
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hp)).hasDerivAt_eq_zero hd.hasDerivAt
  simpa only [hz] using hd.hasDerivAt

/-- Attainment is equivalent to a finite power-stationary witness reaching
the fitted lognormal and power heights. The fitted point may tie an
excluded face. On constant positive data the likelihood is unbounded. -/
theorem criterion (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (j : Fin n) (hj : ∀ i, log (x i) ≤ log (x j)) :
    let V := UnivariateML.Gamma.avg (fun i ↦ (log (x i) - UnivariateML.Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - UnivariateML.Gamma.avgLog x
    let P := log (log (x j) - UnivariateML.Gamma.avgLog x)⁻¹ -
      UnivariateML.Gamma.avgLog x - 1
    ((∃ i j, x i ≠ x j) →
      ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
        ∃ k > 0, ∃ t > 0, ∃ a > 0,
          (∀ k' > 0, ∀ a' > 0, TransformedGamma.logLik x k' t a' ≤
              TransformedGamma.logLik x k t a) ∧
          HasDerivAt (fun p ↦ TransformedGamma.logLik x k p a) 0 t ∧
          max N P ≤ TransformedGamma.logLik x k t a)) ∧
    ((∀ i j, x i = x j) →
      ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a) := by
  intro V N P
  have h := GBTTrGamma.attainment_witness_criterion hn hx j hj
  dsimp only at h
  refine ⟨fun hne ↦ ?_, h.2⟩
  constructor
  · rintro ⟨k, hk, t, ht, a, ha, hm⟩
    have hz := stationary_of_max ht (power_differentiable x k a ht)
      (fun p hp ↦ hm k hk p hp a ha)
    obtain ⟨k', hk', t', ht', a', ha', hw⟩ := (h.1 hne).mp ⟨k, hk, t, ht, a, ha, hm⟩
    exact ⟨k, hk, t, ht, a, ha, fun b hb c hc ↦ hm b hb t ht c hc,
      hz, hw.trans (hm k' hk' t' ht' a' ha')⟩
  · rintro ⟨k, hk, t, ht, a, ha, _, _, hw⟩
    exact (h.1 hne).mpr ⟨k, hk, t, ht, a, ha, hw⟩

/-- Attainment is equivalent to a finite power-stationary witness reaching
the fitted lognormal and Pareto heights. The fitted point may tie an
excluded face. On constant positive data the likelihood is unbounded. -/
theorem inverse_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (j : Fin n) (hj : ∀ i, x j ≤ x i) :
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
    ((∃ i j, x i ≠ x j) →
      ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          InverseTransformedGamma.logLik x k' t' a' ≤
            InverseTransformedGamma.logLik x k t a) ↔
        ∃ k > 0, ∃ t > 0, ∃ a > 0,
          (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
              InverseTransformedGamma.logLik x k t a) ∧
          HasDerivAt (fun p ↦ InverseTransformedGamma.logLik x k p a) 0 t ∧
          max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
    ((∀ i j, x i = x j) →
      ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a) := by
  intro V N P
  have h := GBTInvTrGamma.attainment_witness_criterion hn hx j hj
  dsimp only at h
  refine ⟨fun hne ↦ ?_, h.2⟩
  constructor
  · rintro ⟨k, hk, t, ht, a, ha, hm⟩
    have hz := stationary_of_max ht (inverse_power_differentiable x k a ht)
      (fun p hp ↦ hm k hk p hp a ha)
    obtain ⟨k', hk', t', ht', a', ha', hw⟩ := (h.1 hne).mp ⟨k, hk, t, ht, a, ha, hm⟩
    exact ⟨k, hk, t, ht, a, ha, fun b hb c hc ↦ hm b hb t ht c hc,
      hz, hw.trans (hm k' hk' t' ht' a' ha')⟩
  · rintro ⟨k, hk, t, ht, a, ha, _, _, hw⟩
    exact (h.1 hne).mpr ⟨k, hk, t, ht, a, ha, hw⟩

/-- Constant divergence, both uniform power-end bounds and realizing
paths to the lognormal and power sample traces, with tied contacts. -/
theorem failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    let L := TransformedGamma.logLik x
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    ((∀ i j, x i = x j) → ∀ i,
      Tendsto (fun t : ℝ ↦ L 1 t (x i)) atTop atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ ε > 0, ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ k > 0, ∀ a > 0, L k t a < N + ε) ∧
      (∀ j : Fin n, (∀ i, x i ≤ x j) →
        ∀ ε > 0, ∀ᶠ t : ℝ in atTop, ∀ k > 0, ∀ a > 0,
          L k t a < log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1 + ε) ∧
      (∀ μ σ : ℝ, 0 < σ →
        Tendsto (fun j : ℕ ↦ L j (1 / (σ * sqrt j))
          (exp (μ - log j * (σ * sqrt j)))) atTop
          (𝓝 (Gamma.avg (fun i ↦ -log σ - log (2 * π) / 2 - log (x i) -
            ((log (x i) - μ) / σ)^2 / 2)))) ∧
      (∀ A d : ℝ, 0 < A → 0 < d → (∀ i, x i ≤ A) →
        Tendsto (fun q : ℝ ↦ L (d * q) q⁻¹ (exp (log A - q * log q))) (𝓝[>] 0)
          (𝓝 (log d - Gamma.avgLog x + Gamma.avg (fun i ↦ d * (log (x i) - log A)))))) := by
  intro L V N
  constructor
  · intro hc i
    have h : x = fun _ ↦ x i := funext fun j ↦ hc j i
    dsimp [L]
    exact (TransformedGamma.heldShape_constant_unbounded hn (x i) 1).congr
      (fun t ↦ congrArg (fun y ↦ TransformedGamma.logLik y 1 t (x i)) h.symm)
  · intro hne
    exact ⟨fun ε hε ↦ GBTTrGamma.lognormal_exterior hn hx hne hε,
      fun j hj ε hε ↦ GBTTrGamma.power_exterior hn hx hne j (fun i ↦ log_le_log (hx i) (hj i)) hε,
      fun μ σ hσ ↦ AllFreeTransformedGamma.lognormal_path hn x μ hσ,
      fun A d hA hd hsupport ↦
        AllFreeTransformedGamma.power_path hd hA (fun i ↦ ⟨hx i, hsupport i⟩)⟩

/-- Constant divergence, both uniform power-end bounds and realizing
paths to the lognormal and Pareto sample traces, with tied contacts. -/
theorem inverse_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    let L := InverseTransformedGamma.logLik x
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    ((∀ i j, x i = x j) → ∀ i,
      Tendsto (fun t : ℝ ↦ L 1 t (x i)) atTop atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ ε > 0, ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ k > 0, ∀ a > 0, L k t a < N + ε) ∧
      (∀ j : Fin n, (∀ i, x j ≤ x i) →
        ∀ ε > 0, ∀ᶠ t : ℝ in atTop, ∀ k > 0, ∀ a > 0,
          L k t a < log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1 + ε) ∧
      (∀ μ σ : ℝ, 0 < σ →
        Tendsto (fun j : ℕ ↦ L j (1 / (σ * sqrt j))
          (exp (-μ - log j * (σ * sqrt j)))⁻¹) atTop
          (𝓝 (Gamma.avg (fun i ↦ -log σ - log (2 * π) / 2 - log (x i) -
            ((log (x i) - μ) / σ)^2 / 2)))) ∧
      (∀ A d : ℝ, 0 < A → 0 < d → (∀ i, A ≤ x i) →
        Tendsto (fun q : ℝ ↦ L (d * q) q⁻¹ (exp (log A⁻¹ - q * log q))⁻¹) (𝓝[>] 0)
          (𝓝 (log d - Gamma.avgLog x + Gamma.avg (fun i ↦ d * (log A - log (x i))))))) := by
  intro L V N
  constructor
  · intro hc i
    have h : x = fun _ ↦ x i := funext fun j ↦ hc j i
    dsimp [L]
    exact (InverseTransformedGamma.heldShape_constant_unbounded hn (x i) 1).congr
      (fun t ↦ congrArg (fun y ↦ InverseTransformedGamma.logLik y 1 t (x i)) h.symm)
  · intro hne
    exact ⟨fun ε hε ↦ GBTInvTrGamma.lognormal_exterior hn hx hne hε,
      fun j hj ε hε ↦ GBTInvTrGamma.pareto_exterior hn hx hne j hj hε,
      fun μ σ hσ ↦ AllFreeTransformedGamma.inverse_lognormal_path hn x μ hσ,
      fun A d hA hd hsupport ↦ AllFreeTransformedGamma.inverse_power_path hd hA hsupport⟩

private theorem score_gap_upper {k : ℝ} (hk : 0 < k) :
    Gamma.scoreGap k ≤ k⁻¹ + log k - Gamma.digamma 1 := by
  let g : ℝ → ℝ := log ∘ Real.Gamma
  have hd {v : ℝ} (hv : 0 < v) : HasDerivAt g (Gamma.digamma v) v :=
    ((Real.hasDerivAt_Gamma_of_pos hv).log (Gamma_pos_of_pos hv).ne').differentiableAt.hasDerivAt
  have hshift := (hd (show 0 < k + 1 by positivity)).comp k ((hasDerivAt_id k).add_const 1)
  have hsame : (fun t ↦ log t + g t) =ᶠ[𝓝 k] g ∘ (fun t ↦ t + 1) := by
    filter_upwards [Ioi_mem_nhds hk] with t ht
    change log t + log (Real.Gamma t) = log (Real.Gamma (t + 1))
    rw [Real.Gamma_add_one ht.ne', log_mul ht.ne' (Gamma_pos_of_pos ht).ne']
  have hr : Gamma.digamma (k + 1) = k⁻¹ + Gamma.digamma k := by
    have h := ((hasDerivAt_log hk.ne').add (hd hk)).congr_of_eventuallyEq hsame.symm
    simpa using hshift.unique h
  have hmono : MonotoneOn Gamma.digamma (Ioi 0) :=
    convexOn_log_Gamma.monotoneOn_deriv (fun _ hv ↦ (hd hv).differentiableAt)
  have h := hmono one_pos (show 0 < k + 1 by positivity) (le_add_of_nonneg_left hk.le)
  unfold Gamma.scoreGap
  linarith

private theorem score_gap_lower {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (j : Fin n) (t : ℝ) :
    t * (log (x j) - Gamma.avgLog x) - log n ≤
      Gamma.jensenGap (TransformedGamma.powerSample x t) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  let z := TransformedGamma.powerSample x t
  have hz (i : Fin n) : 0 < z i := exp_pos _
  have hsum : z j ≤ ∑ i, z i :=
    Finset.single_le_sum (fun i _ ↦ (hz i).le) (Finset.mem_univ j)
  have h := log_le_log (div_pos (hz j) hn') (div_le_div_of_nonneg_right hsum hn'.le)
  rw [log_div (hz j).ne' hn'.ne'] at h
  change log (exp (t * log (x j))) - log n ≤ log (Gamma.avg z) at h
  rw [log_exp] at h
  have havg : Gamma.avgLog z = t * Gamma.avgLog x := by
    simp only [Gamma.avgLog, Gamma.avg, z, TransformedGamma.powerSample, log_exp, ← Finset.mul_sum]
    ring
  rw [Gamma.jensenGap, havg, mul_sub]
  linarith

/-- In the large-power exterior the fitted gamma shape has
power times shape strictly below the optimal cutoff rate. -/
theorem tail_shape_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (j : Fin n) {t k : ℝ} (_ht : 0 < t) (hk : 0 < k)
    (hs : Gamma.scoreGap k = Gamma.jensenGap (TransformedGamma.powerSample x t))
    (hlarge : (n : ℝ) * exp (-Gamma.digamma 1) < t * (log (x j) - Gamma.avgLog x)) :
    k < (t * (log (x j) - Gamma.avgLog x))⁻¹ := by
  let v := t * (log (x j) - Gamma.avgLog x)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hv : 0 < v := (mul_pos hn' (exp_pos _)).trans hlarge
  have hlog := log_lt_log (mul_pos hn' (exp_pos (-Gamma.digamma 1))) hlarge
  rw [log_mul hn'.ne' (exp_pos _).ne', log_exp, ← sub_eq_add_neg] at hlog
  have hupper := score_gap_upper (inv_pos.mpr hv)
  rw [inv_inv, log_inv] at hupper
  have hlower := score_gap_lower hn x j t
  have hcmp : Gamma.scoreGap v⁻¹ < Gamma.scoreGap k := by
    change log n - Gamma.digamma 1 < log v at hlog
    rw [hs]
    change v - log n ≤ _ at hlower
    linarith
  by_contra! h
  exact hcmp.not_ge (Gamma.scoreGap_strictAnti.antitoneOn (inv_pos.mpr hv) hk h)

/-- A positive power score excludes all stationary witnesses in the
large-power collar when shape and scale are fitted. -/
theorem tail_score_positive {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (j : Fin n) (hj : ∀ i, log (x i) ≤ log (x j)) {t k : ℝ} (ht : 0 < t) (hk : 0 < k)
    (hs : Gamma.scoreGap k = Gamma.jensenGap (TransformedGamma.powerSample x t))
    (hlarge : (n : ℝ) * exp (-Gamma.digamma 1) < t * (log (x j) - Gamma.avgLog x)) :
    0 < deriv (fun p ↦ TransformedGamma.logLik x k p (TransformedGamma.scale x k t)) t := by
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  let D := log (x j) - Gamma.avgLog x
  let a := TransformedGamma.scale x k t
  let z := TransformedGamma.powerSample x t
  let M := Gamma.avg z
  let d (i : Fin n) := log (x i) - log a
  let e (i : Fin n) := exp (t * d i)
  have hD : 0 < D :=
    pos_of_mul_pos_right ((mul_pos hnR (exp_pos _)).trans hlarge) ht.le
  have hM : 0 < M := div_pos
    (Finset.sum_pos (fun i _ ↦ exp_pos (t * log (x i))) ⟨j, Finset.mem_univ _⟩) hnR
  have he (i : Fin n) : e i = (k / M) * z i := by
    have hlog : log a = log (M / k) / t := by
      simp only [a, TransformedGamma.scale, log_exp, M, z]
    dsimp [e, d]
    rw [hlog, mul_sub, mul_div_cancel₀ _ ht.ne', exp_sub, exp_log (div_pos hM hk)]
    change z i / (M / k) = _
    field_simp [hM.ne', hk.ne']
  have hsumE : (∑ i, e i) = n * k := by
    simp only [he, ← Finset.mul_sum]
    have hM' : (∑ i, z i) = n * M := by
      dsimp [M, Gamma.avg]
      exact (mul_div_cancel₀ _ hnR.ne').symm
    rw [hM']
    field_simp [hM.ne']
  have hd (i : Fin n) : HasDerivAt (fun p : ℝ ↦ exp (p * d i) - k * (p * d i))
      ((e i - k) * d i) t := by
    have h := (hasDerivAt_id t).mul_const (d i)
    exact (h.exp.fun_sub (h.const_mul k)).congr_deriv (by simp only [e, id_eq, one_mul]; ring)
  have hsum := HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hd i)
  have hscore : HasDerivAt (fun p ↦ TransformedGamma.logLik x k p a)
      (t⁻¹ - (∑ i, (e i - k) * d i) / n) t := by
    simpa only [TransformedGamma.logLik, TransformedGamma.loss, Gamma.avg, d] using
      ((((hasDerivAt_log ht.ne').sub_const (log (Real.Gamma k))).sub_const
        (Gamma.avgLog x)).fun_sub (hsum.div_const (n : ℝ)))
  have hbound : (∑ i, (e i - k) * d i) / n ≤ k * D := by
    have hsum_le : (∑ i, e i * d i) ≤ ∑ i, e i * d j := by
      exact Finset.sum_le_sum fun i _ ↦
        mul_le_mul_of_nonneg_left (sub_le_sub_right (hj i) _) (exp_pos _).le
    calc
      (∑ i, (e i - k) * d i) / n =
          ((∑ i, e i * d i) - k * ∑ i, d i) / n := by
            simp only [sub_mul, Finset.sum_sub_distrib, ← Finset.mul_sum]
      _ ≤ ((∑ i, e i * d j) - k * ∑ i, d i) / n :=
        div_le_div_of_nonneg_right (sub_le_sub_right hsum_le _) hnR.le
      _ = k * D := by
        rw [← Finset.sum_mul, hsumE]
        simp only [d, D, Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib, Finset.sum_const,
          Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
        field_simp [hnR.ne']
        ring
  have hstrict : k * D < t⁻¹ := by
    have h := mul_lt_mul_of_pos_right (tail_shape_bound hn x j ht hk hs hlarge) hD
    change k * D < (t * D)⁻¹ * D at h
    have heq : (t * D)⁻¹ * D = t⁻¹ := by field_simp [ht.ne', hD.ne']
    rwa [heq] at h
  change 0 < deriv (fun p ↦ TransformedGamma.logLik x k p a) t
  rw [hscore.deriv]
  exact sub_pos.mpr (hbound.trans_lt hstrict)

end
end UnivariateML.GT3TransformedGamma
end
