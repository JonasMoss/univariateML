module

public import UnivariateML.Family.Shape3GenGamma
public import UnivariateML.Family.GBTInvTrGamma
public import UnivariateML.Family.ClosedForm

import Mathlib.Analysis.Calculus.Deriv.Abs
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Generalized-gamma compactification and its signed subfamilies

## Deviations

The face statements identify the supported limit with convergent positive
rate and finite contact penalty. The joint exhaustion concerns sample
log likelihoods. The criterion leaves the finiteness of the signed
stationary lists open.
-/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GT3GeneralizedGamma

noncomputable section

private def signedChart (ε k t a : ℝ) : ℝ × ℝ × ℝ :=
  (ε * (log a + log k / t), (sqrt k)⁻¹ / t, ε * (sqrt k)⁻¹)

private theorem signed_chart_likelihood {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {ε k t a : ℝ} (hε : |ε| = 1) (hk : 0 < k) (ht : 0 < t) :
    let y := fun i ↦ exp (ε * log (x i))
    GenGammaTwoPoint.sampleLogLik x (signedChart ε k t a) =
      TransformedGamma.logLik y k t a + (Gamma.avgLog y - Gamma.avgLog x) := by
  intro y
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hQ : 0 < (sqrt k)⁻¹ := inv_pos.mpr (sqrt_pos.mpr hk)
  have hε0 : ε ≠ 0 := by intro h; simp [h] at hε
  have hε2 : ε ^ 2 = 1 := by rw [← sq_abs, hε, one_pow]
  have hshape : 1 / (ε * (sqrt k)⁻¹)^2 = k := by
    rw [mul_pow, hε2, one_mul, inv_pow, one_div, inv_inv, sq_sqrt hk.le]
  have hpow : (sqrt k)⁻¹ / ((sqrt k)⁻¹ / t) = t := by
    field_simp [hQ.ne', ht.ne']
  have hpoint (i : Fin n) :
      GenGammaTwoPoint.logDensity (ε * (log a + log k / t)) ((sqrt k)⁻¹ / t)
        (ε * (sqrt k)⁻¹) (log (x i)) =
      log t - log (Real.Gamma k) -
        TransformedGamma.loss k (t * (log (y i) - log a)) := by
    have harg : (ε * (sqrt k)⁻¹) / ((sqrt k)⁻¹ / t) *
        (log (x i) - ε * (log a + log k / t)) =
        t * (log (y i) - log a) - log k := by
      have hp : (ε * (sqrt k)⁻¹) / ((sqrt k)⁻¹ / t) = ε * t := by
        rw [mul_div_assoc, hpow]
      rw [hp]
      dsimp [y]
      rw [log_exp]
      calc
        ε * t * (log (x i) - ε * (log a + log k / t)) =
            t * (ε * log (x i) - ε ^ 2 * (log a + log k / t)) := by ring
        _ = _ := by
          rw [hε2]
          field_simp [ht.ne']
          ring
    simp only [GenGammaTwoPoint.logDensity, mul_ne_zero hε0 hQ.ne', ite_false, hshape,
      abs_mul, hε, one_mul, abs_of_pos hQ, hpow, harg, exp_sub, exp_log hk,
      TransformedGamma.loss]
    field_simp [hk.ne']
    ring
  simp only [signedChart, GenGammaTwoPoint.sampleLogLik, hpoint, TransformedGamma.logLik,
    Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  field_simp [hnR]
  ring

private theorem signed_chart_surj (m σ Q : ℝ) (hσ : 0 < σ) (hQ : Q ≠ 0) :
    ∃ ε k t a, |ε| = 1 ∧ 0 < k ∧ 0 < t ∧ 0 < a ∧
      signedChart ε k t a = (m, σ, Q) := by
  let ε := Q / |Q|
  let k := 1 / Q ^ 2
  let t := |Q| / σ
  have hA : 0 < |Q| := abs_pos.mpr hQ
  have hε : |ε| = 1 := by simp [ε, abs_div, abs_abs, hA.ne']
  have hε2 : ε ^ 2 = 1 := by rw [← sq_abs, hε, one_pow]
  have hk : 0 < k := by dsimp [k]; positivity
  have ht : 0 < t := div_pos hA hσ
  have hroot : (sqrt k)⁻¹ = |Q| := by
    dsimp [k]
    rw [sqrt_div zero_le_one, sqrt_one, sqrt_sq_eq_abs, one_div, inv_inv]
  refine ⟨ε, k, t, exp (ε * m - log k / t), hε, hk, ht, exp_pos _, ?_⟩
  have hm : ε * (ε * m) = m := by
    rw [← mul_assoc, ← pow_two, hε2, one_mul]
  simp only [signedChart, hroot, log_exp, sub_add_cancel]
  rw [hm]
  have hs : |Q| / t = σ := by dsimp [t]; field_simp [hA.ne', hσ.ne']
  have hsign : ε * |Q| = Q := div_mul_cancel₀ _ hA.ne'
  rw [hs, hsign]

private theorem normal_profile {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    let μ := Gamma.avgLog x
    let V := Gamma.avg (fun i ↦ (log (x i) - μ)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - μ
    0 < sqrt V ∧ GenGammaTwoPoint.sampleLogLik x (μ, sqrt V, 0) = N ∧
      ∀ a σ, 0 < σ → GenGammaTwoPoint.sampleLogLik x (a, σ, 0) ≤ N := by
  intro μ V N
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  have hm := (Lognormal.jointMLE hn hx hne (μ, sqrt V)).mpr rfl
  have hs : 0 < sqrt V := hm.1.2
  have hv : 0 < V := sqrt_pos.mp hs
  have hchart (a σ : ℝ) (hσ : 0 < σ) :
      (n : ℝ) * GenGammaTwoPoint.sampleLogLik x (a, σ, 0) = Lognormal.logLik x a σ := by
    unfold GenGammaTwoPoint.sampleLogLik Lognormal.logLik
    rw [mul_div_cancel₀ _ hnR.ne', Normal.logLik_formula _ _ hσ]
    simp only [GenGammaTwoPoint.logDensity, ite_true, Lognormal.logSample, Normal.residual,
      Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, ← Finset.sum_div, div_pow]
    ring
  have hval : GenGammaTwoPoint.sampleLogLik x (μ, sqrt V, 0) = N := by
    have hterm (i : Fin n) : ((log (x i) - μ) / sqrt V)^2 / 2 =
        (log (x i) - μ)^2 / (2 * V) := by
      rw [div_pow, sq_sqrt hv.le, div_div, mul_comm V]
    simp only [GenGammaTwoPoint.sampleLogLik, GenGammaTwoPoint.logDensity, ite_true]
    simp_rw [hterm]
    simp only [log_sqrt hv.le, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, sub_div,
      mul_div_cancel_left₀ _ hnR.ne']
    rw [div_right_comm (∑ i, (log (x i) - μ)^2) (2 * V) (n : ℝ)]
    change -(log V / 2) - log (2 * π) / 2 - V / (2 * V) - μ = N
    dsimp [N]
    field_simp [hv.ne']
    ring
  refine ⟨hs, hval, fun a σ hσ ↦ ?_⟩
  have hh := hm.2 (show (a, σ) ∈ Normal.domain from ⟨mem_univ _, hσ⟩)
  change Lognormal.logLik x a σ ≤ Lognormal.logLik x μ (sqrt V) at hh
  rw [← hchart a σ hσ, ← hchart μ (sqrt V) hs, hval] at hh
  exact le_of_mul_le_mul_left hh hnR

private theorem greatest_union {S T : Set ℝ} {N B : ℝ}
    (hS : (∃ u ∈ S, max N B ≤ u) → ∃ u, IsGreatest S u)
    (hT : (∃ u ∈ T, max N B ≤ u) → ∃ u, IsGreatest T u)
    (h : ∃ u ∈ insert N (S ∪ T), B ≤ u) :
    ∃ u, IsGreatest (insert N (S ∪ T)) u := by
  let H := max N B
  have hN : N ≤ H := le_max_left _ _
  have hmake (u : ℝ) (hu : u ∈ insert N (S ∪ T)) (hHu : H ≤ u)
      (hSu : ∀ v ∈ S, v ≤ u) (hTu : ∀ v ∈ T, v ≤ u) :
      IsGreatest (insert N (S ∪ T)) u := by
    refine ⟨hu, ?_⟩
    intro v hv
    rcases mem_insert_iff.mp hv with rfl | hv
    · exact hN.trans hHu
    · rcases hv with hv | hv
      · exact hSu v hv
      · exact hTu v hv
  by_cases hSp : ∃ u ∈ S, H < u
  · obtain ⟨u, hu, huH⟩ := hSp
    obtain ⟨s, hs⟩ := hS ⟨u, hu, huH.le⟩
    have hsH : H ≤ s := huH.le.trans (hs.2 hu)
    by_cases hTp : ∃ u ∈ T, H < u
    · obtain ⟨v, hv, hvH⟩ := hTp
      obtain ⟨t, ht⟩ := hT ⟨v, hv, hvH.le⟩
      rcases le_total s t with hst | hts
      · exact ⟨t, hmake t (mem_insert_of_mem _ (Or.inr ht.1)) (hsH.trans hst)
          (fun w hw ↦ (hs.2 hw).trans hst) (fun w hw ↦ ht.2 hw)⟩
      · exact ⟨s, hmake s (mem_insert_of_mem _ (Or.inl hs.1)) hsH
          (fun w hw ↦ hs.2 hw) (fun w hw ↦ (ht.2 hw).trans hts)⟩
    · push Not at hTp
      exact ⟨s, hmake s (mem_insert_of_mem _ (Or.inl hs.1)) hsH
        (fun w hw ↦ hs.2 hw) (fun w hw ↦ (hTp w hw).trans hsH)⟩
  · push Not at hSp
    by_cases hTp : ∃ u ∈ T, H < u
    · obtain ⟨v, hv, hvH⟩ := hTp
      obtain ⟨t, ht⟩ := hT ⟨v, hv, hvH.le⟩
      have htH : H ≤ t := hvH.le.trans (ht.2 hv)
      exact ⟨t, hmake t (mem_insert_of_mem _ (Or.inr ht.1)) htH
        (fun w hw ↦ (hSp w hw).trans htH) (fun w hw ↦ ht.2 hw)⟩
    · push Not at hTp
      by_cases hb : B ≤ N
      · have he : H = N := max_eq_left hb
        exact ⟨N, hmake N (mem_insert _ _) he.le
          (fun w hw ↦ (hSp w hw).trans he.le) (fun w hw ↦ (hTp w hw).trans he.le)⟩
      · obtain ⟨u, hu, hub⟩ := h
        have huH : H ≤ u := (max_eq_right (le_of_not_ge hb)).le.trans hub
        exact ⟨u, hmake u hu huH
          (fun w hw ↦ (hSp w hw).trans huH) (fun w hw ↦ (hTp w hw).trans huH)⟩


private def boundaryPeak (k : ℝ) : ℝ :=
  k * log k - log (Real.Gamma (k + 1)) - k

private def boundaryLoss (k A z : ℝ) : ℝ :=
  k * (exp (A * z / k) - 1 - A * z / k)

private theorem boundary_peak_limit :
    Tendsto boundaryPeak (𝓝[>] (0 : ℝ)) (𝓝 0) := by
  have h0 : Tendsto (fun k : ℝ ↦ k) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h1 : Tendsto (fun k : ℝ ↦ k + 1) (𝓝[>] 0) (𝓝 1) := by
    simpa only [zero_add] using h0.add_const 1
  have hG := (Real.hasDerivAt_Gamma_of_pos (s := 1) one_pos).continuousAt.tendsto.comp h1
  have hkl : Tendsto (fun k : ℝ ↦ k * log k) (𝓝[>] 0) (𝓝 0) :=
    by simpa only [zero_mul] using
      (continuous_mul_log.continuousAt (x := (0 : ℝ))).tendsto.mono_left
        (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  unfold boundaryPeak
  simpa only [Function.comp_apply, Real.Gamma_one, log_one, sub_zero] using
    (hkl.sub (hG.log (by simp))).sub h0

private theorem boundary_loss_nonneg {k : ℝ} (hk : 0 < k) (A z : ℝ) :
    0 ≤ boundaryLoss k A z :=
  mul_nonneg hk.le (by linarith only [add_one_le_exp (A * z / k)])

private theorem boundary_loss_linear {k A : ℝ} (hk : 0 < k) (hA : 0 < A) (z : ℝ) :
    A * |z| - k ≤ boundaryLoss k A z := by
  let w := A * z / k
  have hw : |w| - 1 ≤ exp w - 1 - w := by
    by_cases hp : 0 ≤ w
    · rw [abs_of_nonneg hp]
      nlinarith only [quadratic_le_exp_of_nonneg hp, sq_nonneg (w - 1)]
    · rw [abs_of_nonpos (le_of_not_ge hp)]
      linarith only [exp_pos w]
  have he : k * |w| = A * |z| := by
    simp only [w, abs_div, abs_mul, abs_of_pos hA, abs_of_pos hk]
    field_simp [hk.ne']
  have h := mul_le_mul_of_nonneg_left hw hk.le
  rw [mul_sub, he, mul_one] at h
  exact h

private theorem boundary_likelihood_eq {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {μ k A ε : ℝ} (hk : 0 < k) (hA : 0 < A) (hε : |ε| = 1) :
    GenGammaTwoPoint.sampleLogLik x (μ, sqrt k / A, ε / sqrt k) =
      log A + boundaryPeak k - Gamma.avgLog x -
        (∑ i, boundaryLoss k A (ε * (log (x i) - μ))) / n := by
  have hkn : 0 < sqrt k := sqrt_pos.mpr hk
  have hε0 : ε ≠ 0 := by intro h; simp [h] at hε
  have hε2 : ε ^ 2 = 1 := by rw [← sq_abs, hε, one_pow]
  have hshape : 1 / (ε / sqrt k) ^ 2 = k := by
    rw [div_pow, hε2, sq_sqrt hk.le, div_div_eq_mul_div]
    simp
  have hrate : (sqrt k) * (sqrt k / A) = k / A := by
    rw [← mul_div_assoc, ← pow_two, sq_sqrt hk.le]
  have habs : |ε / sqrt k| / (sqrt k / A) = A / k := by
    rw [abs_div, hε, abs_of_pos hkn, div_div, hrate, div_div_eq_mul_div, one_mul]
  have hp (z : ℝ) : ε / sqrt k / (sqrt k / A) * z = A * (ε * z) / k := by
    rw [div_div, hrate]
    field_simp [hA.ne', hk.ne']
  have hΓ : log (Real.Gamma (k + 1)) = log k + log (Real.Gamma k) := by
    rw [Real.Gamma_add_one hk.ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne']
  have hpoint (z : ℝ) :
      GenGammaTwoPoint.logDensity μ (sqrt k / A) (ε / sqrt k) z =
        log A + boundaryPeak k - boundaryLoss k A (ε * (z - μ)) := by
    simp only [GenGammaTwoPoint.logDensity, div_ne_zero hε0 hkn.ne', ite_false, hshape,
      habs, hp, log_div hA.ne' hk.ne', boundaryPeak, boundaryLoss, hΓ]
    ring
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp only [GenGammaTwoPoint.sampleLogLik, hpoint, Gamma.avgLog, Gamma.avg,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, mul_comm (n : ℝ), sub_div, mul_div_cancel_right₀ _ hnR]
  ring

/-- In the small-gamma-shape chart, a nonconstant positive superlevel
confines the oriented cutoff and its effective log rate jointly.
Both orientations use the same bounds. -/
theorem small_shape_competitive_box {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (c : ℝ) :
    ∃ a₀ > 0, ∃ a₁ M : ℝ, ∀ (k A μ ε : ℝ), 0 < k → k ≤ 1 →
      k * log k - log (Real.Gamma (k + 1)) - k ≤ 1 → 0 < A → |ε| = 1 →
      c ≤ GenGammaTwoPoint.sampleLogLik x (μ, sqrt k / A, ε / sqrt k) →
      A ∈ Icc a₀ a₁ ∧ |μ| ≤ M := by
  obtain ⟨i, j, hij⟩ := hne
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  let J := Gamma.avgLog x
  let Δ := |log (x i) - log (x j)| / 2
  have hΔ : 0 < Δ := half_pos (abs_pos.mpr (sub_ne_zero.mpr
    (fun he ↦ hij (log_injOn_pos (hx i) (hx j) he))))
  let α := Δ / (2 * n)
  have hα : 0 < α := div_pos hΔ (mul_pos (by norm_num) hnR)
  let a₀ := exp (c + J - 1)
  let a₁ := max 1 ((1 - J - c + 1 / n - log α - 1) / α)
  have ha₀ : 0 < a₀ := exp_pos _
  have ha₁ : 0 < a₁ := zero_lt_one.trans_le (le_max_left _ _)
  let M := |log (x i)| + (n * (log a₁ + 1 - J - c) + 1) / a₀
  refine ⟨a₀, ha₀, a₁, M, fun k A μ ε hk hk1 hpeak hA hε hlevel ↦ ?_⟩
  rw [boundary_likelihood_eq hn x hk hA hε] at hlevel
  let U (l : Fin n) := boundaryLoss k A (ε * (log (x l) - μ))
  have hU (l : Fin n) : 0 ≤ U l := boundary_loss_nonneg hk _ _
  have hs (l : Fin n) : A * |log (x l) - μ| - k ≤ ∑ r, U r := by
    have hu := boundary_loss_linear hk hA (ε * (log (x l) - μ))
    rw [abs_mul, hε, one_mul] at hu
    exact hu.trans (Finset.single_le_sum (fun l _ ↦ hU l) (Finset.mem_univ l))
  have hsum : (∑ l, U l) ≤ n * (log A + 1 - J - c) := by
    rw [mul_comm (n : ℝ)]
    apply (div_le_iff₀ hnR).mp
    change c ≤ log A + boundaryPeak k - J - (∑ l, U l) / n at hlevel
    change boundaryPeak k ≤ 1 at hpeak
    linarith
  have hlower : a₀ ≤ A := by
    change exp (c + J - 1) ≤ A
    rw [← exp_log hA, exp_le_exp]
    have hnon := Finset.sum_nonneg (s := Finset.univ) (fun l _ ↦ hU l)
    have h' : 0 ≤ log A + 1 - J - c := nonneg_of_mul_nonneg_right (hnon.trans hsum) hnR
    linarith only [h']
  have hspan : A * Δ - k ≤ ∑ l, U l := by
    have ht : 2 * Δ ≤ |log (x i) - μ| + |log (x j) - μ| := by
      dsimp only [Δ]
      rw [show 2 * (|log (x i) - log (x j)| / 2) =
        |log (x i) - log (x j)| by ring, abs_sub_comm (log (x j)) μ]
      exact abs_sub_le _ _ _
    rcases le_total Δ |log (x i) - μ| with h | h
    · exact (sub_le_sub_right (mul_le_mul_of_nonneg_left h hA.le) _).trans (hs i)
    · have hj' : Δ ≤ |log (x j) - μ| := by linarith
      exact (sub_le_sub_right (mul_le_mul_of_nonneg_left hj' hA.le) _).trans (hs j)
  have hspan' : A * (2 * α) - k / n ≤ log A + 1 - J - c := by
    have h := (div_le_iff₀ hnR).mpr
      (show A * Δ - k ≤ (log A + 1 - J - c) * n by
        rw [mul_comm (log A + 1 - J - c) (n : ℝ)]
        exact hspan.trans hsum)
    rw [show A * (2 * α) - k / n = (A * Δ - k) / n by
      dsimp [α]; field_simp [hnR.ne']]
    exact h
  have hlog := log_le_sub_one_of_pos (mul_pos hA hα)
  rw [log_mul hA.ne' hα.ne'] at hlog
  have hupper : A ≤ a₁ := by
    refine le_trans ?_ (le_max_right _ _)
    apply (le_div_iff₀ hα).2
    linarith only [hspan', hlog, div_le_div_of_nonneg_right hk1 hnR.le]
  refine ⟨⟨hlower, hupper⟩, ?_⟩
  have hdist : a₀ * |log (x i) - μ| ≤ n * (log a₁ + 1 - J - c) + 1 := by
    have h := (hs i).trans hsum
    have hAlog := log_le_log hA hupper
    nlinarith only [h, hk1, mul_le_mul_of_nonneg_left hAlog hnR.le,
      mul_le_mul_of_nonneg_right hlower (abs_nonneg (log (x i) - μ))]
  have hdist' : |log (x i) - μ| ≤ (n * (log a₁ + 1 - J - c) + 1) / a₀ :=
    (le_div_iff₀ ha₀).2 (by rwa [mul_comm])
  change |μ| ≤ |log (x i)| + _
  have ht := abs_sub_le μ (log (x i)) 0
  simp only [sub_zero] at ht
  rw [abs_sub_comm μ (log (x i))] at ht
  linarith only [ht, hdist']
private theorem positive_penalty_diverges {k : ℕ → ℝ} (hk : Tendsto k atTop (𝓝[>] 0))
    {d : ℝ} (hd : 0 < d) :
    Tendsto (fun j ↦ k j * exp (d / k j)) atTop atTop := by
  have ht := (tendsto_inv_nhdsGT_zero.comp hk).const_mul_atTop hd
  have hf := ((tendsto_exp_div_pow_atTop 1).comp ht).const_mul_atTop hd
  apply hf.congr'
  filter_upwards [hk.eventually self_mem_nhdsWithin] with j hj
  have hk' : 0 < k j := hj
  change d * (exp (d * (k j)⁻¹) / (d * (k j)⁻¹) ^ (1 : ℕ)) = _
  rw [pow_one, ← div_eq_mul_inv]
  field_simp [hd.ne', hk'.ne']

/-- Every small-gamma-shape sequence on a nonconstant superlevel has
a supported face subsequence in its fixed orientation. The contact
penalty is nonnegative and common to all copies of the cutoff. -/
theorem small_shape_exhaustion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (C ε : ℝ) (hε : |ε| = 1)
    {k A μ : ℕ → ℝ} (hk : Tendsto k atTop (𝓝[>] 0)) (hA : ∀ j, 0 < A j)
    (hlevel : ∀ j, C ≤ GenGammaTwoPoint.sampleLogLik x
      (μ j, sqrt (k j) / A j, ε / sqrt (k j))) :
    ∃ (φ : ℕ → ℕ) (a m c : ℝ), StrictMono φ ∧ 0 < a ∧ 0 ≤ c ∧
      Tendsto (A ∘ φ) atTop (𝓝 a) ∧ Tendsto (μ ∘ φ) atTop (𝓝 m) ∧
      (∀ i, ε * (log (x i) - m) ≤ 0) ∧
      Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x
        (μ (φ j), sqrt (k (φ j)) / A (φ j), ε / sqrt (k (φ j)))) atTop
        (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
          (if ε * (log (x i) - m) = 0 then c else 0))) / n)) := by
  obtain ⟨a₀, ha₀, a₁, M, hbox⟩ := small_shape_competitive_box hn hx hne C
  have hk0 := hk.mono_right nhdsWithin_le_nhds
  have hkp := hk.eventually (self_mem_nhdsWithin (s := Ioi (0 : ℝ)))
  have hbox' : ∀ᶠ j in atTop, (A j, μ j) ∈ Icc a₀ a₁ ×ˢ Icc (-M) M := by
    filter_upwards [hkp, hk0.eventually (Iio_mem_nhds (zero_lt_one : (0 : ℝ) < 1)),
      (boundary_peak_limit.comp hk).eventually (Iio_mem_nhds (zero_lt_one : (0 : ℝ) < 1))]
      with j hj hj1 hjpeak
    have h := hbox (k j) (A j) (μ j) ε hj (le_of_lt hj1) (le_of_lt hjpeak)
      (hA j) hε (hlevel j)
    exact ⟨h.1, abs_le.mp h.2⟩
  obtain ⟨⟨a, m⟩, hm, φ, hφ, hlim⟩ :=
    (isCompact_Icc.prod isCompact_Icc).tendsto_subseq' hbox'.frequently
  have ha : 0 < a := ha₀.trans_le hm.1.1
  have hAt : Tendsto (A ∘ φ) atTop (𝓝 a) := (continuous_fst.tendsto _).comp hlim
  have hμ : Tendsto (μ ∘ φ) atTop (𝓝 m) := (continuous_snd.tendsto _).comp hlim
  have hkφ := hk.comp hφ.tendsto_atTop
  have hkpφ := hφ.tendsto_atTop.eventually hkp
  let z (j : ℕ) (i : Fin n) := ε * (log (x i) - μ (φ j))
  let z₀ (i : Fin n) := ε * (log (x i) - m)
  let P (j : ℕ) (i : Fin n) := k (φ j) * exp (A (φ j) * z j i / k (φ j))
  let U (j : ℕ) (i : Fin n) := boundaryLoss (k (φ j)) (A (φ j)) (z j i)
  have hz (i : Fin n) : Tendsto (fun j ↦ A (φ j) * z j i) atTop (𝓝 (a * z₀ i)) :=
    hAt.mul ((hμ.const_sub (log (x i))).const_mul ε)
  have hbase := (hAt.log ha.ne').add (boundary_peak_limit.comp hkφ) |>.sub_const (Gamma.avgLog x)
  have hsum_bound : ∀ᶠ j in atTop, (∑ i, U j i) / n ≤ log a - Gamma.avgLog x + 1 - C := by
    simp only [add_zero] at hbase
    filter_upwards [hkpφ, hbase.eventually (Iio_mem_nhds (lt_add_one _))] with j hj hjb
    have h := hlevel (φ j)
    rw [boundary_likelihood_eq hn x hj (hA (φ j)) hε] at h
    change C ≤ log (A (φ j)) + boundaryPeak (k (φ j)) - Gamma.avgLog x - _ at h
    change log (A (φ j)) + boundaryPeak (k (φ j)) - Gamma.avgLog x < _ at hjb
    linarith
  have hp_bound (i : Fin n) : ∃ B : ℝ, ∀ᶠ j in atTop, P j i ∈ Icc 0 B := by
    have hnR : (0 : ℝ) < n := by exact_mod_cast hn
    let L := log a - Gamma.avgLog x + 1 - C
    refine ⟨n * L + 1 + (a * z₀ i + 1), ?_⟩
    filter_upwards [hkpφ, hsum_bound,
      (hkφ.mono_right nhdsWithin_le_nhds).eventually (Iio_mem_nhds one_pos),
      (hz i).eventually (Iio_mem_nhds (lt_add_one _))]
      with j hj hsum hj1 hjz
    have hsingle : U j i ≤ ∑ l, U j l :=
      Finset.single_le_sum (fun l _ ↦ boundary_loss_nonneg hj _ _) (Finset.mem_univ i)
    have hB := hsingle.trans ((div_le_iff₀ hnR).mp hsum)
    have hPU : P j i = U j i + k (φ j) + A (φ j) * z j i := by
      dsimp [P, U, boundaryLoss]
      rw [mul_sub, mul_sub, mul_one, mul_div_cancel₀ _ (show 0 < k (φ j) from hj).ne']
      ring
    refine ⟨mul_nonneg (show 0 < k (φ j) from hj).le (exp_pos _).le, ?_⟩
    rw [hPU]
    dsimp [L]
    change k (φ j) < 1 at hj1
    nlinarith only [hB, hj1, hjz]
  have hsupport (i : Fin n) : z₀ i ≤ 0 := by
    by_contra! hi
    let d := a * z₀ i / 2
    have hd : 0 < d := half_pos (mul_pos ha hi)
    have hlt : d < a * z₀ i := half_lt_self (mul_pos ha hi)
    have hdiv := positive_penalty_diverges hkφ hd
    obtain ⟨B, hB⟩ := hp_bound i
    obtain ⟨j, hj, hjrate, hjB, hjdiv⟩ := (hkpφ.and (((hz i).eventually (Ioi_mem_nhds hlt)).and
      (hB.and (hdiv.eventually (eventually_gt_atTop B))))).exists
    have hcmp : k (φ j) * exp (d / k (φ j)) ≤ P j i := by
      exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr
        (div_le_div_of_nonneg_right hjrate.le (show 0 < k (φ j) from hj).le))
        (show 0 < k (φ j) from hj).le
    exact hjdiv.not_ge (hcmp.trans hjB.2)
  by_cases hc : ∃ i, z₀ i = 0
  · obtain ⟨i, hi⟩ := hc
    obtain ⟨B, hB⟩ := hp_bound i
    obtain ⟨c, hc, ψ, hψ, hc_lim⟩ := isCompact_Icc.tendsto_subseq' hB.frequently
    have he : ∀ j, P j i =
        k (φ j) * exp (A (φ j) * (ε * (m - μ (φ j))) / k (φ j)) := by
      intro j
      have h : ε * (log (x i) - m) = 0 := hi
      have hz' : z j i = ε * (m - μ (φ j)) := by dsimp [z]; linarith only [h]
      simp only [P, hz']
    have ht : Tendsto (fun j ↦ k (φ (ψ j)) *
        exp (A (φ (ψ j)) * (ε * (m - μ (φ (ψ j)))) / k (φ (ψ j)))) atTop (𝓝 c) :=
      hc_lim.congr (fun j ↦ he (ψ j))
    exact ⟨φ ∘ ψ, a, m, c, hφ.comp hψ, ha, hc.1, hAt.comp hψ.tendsto_atTop,
      hμ.comp hψ.tendsto_atTop, hsupport,
      Shape3GenGamma.moving_mode_supported_face hn x m ε hε
        (hkφ.comp hψ.tendsto_atTop) (hAt.comp hψ.tendsto_atTop) ha
        (hμ.comp hψ.tendsto_atTop) ht hsupport⟩
  · have hp0 (i : Fin n) : Tendsto (fun j ↦ P j i) atTop (𝓝 0) := by
      have hneg : a * z₀ i < 0 := mul_neg_of_pos_of_neg ha
        (lt_of_le_of_ne (hsupport i) (fun h ↦ hc ⟨i, h⟩))
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (hkφ.mono_right nhdsWithin_le_nhds)
      · exact hkpφ.mono fun j hj ↦ mul_nonneg (show 0 < k (φ j) from hj).le (exp_pos _).le
      · filter_upwards [hkpφ, (hz i).eventually (Iio_mem_nhds hneg)] with j hj hjz
        have hp := exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg hjz.le
          (show 0 < k (φ j) from hj).le)
        change P j i ≤ k (φ j)
        simpa only [P, mul_one] using mul_le_mul_of_nonneg_left hp
          (show 0 < k (φ j) from hj).le
    have hlin (i : Fin n) := ((hz i).sub_const (log (x i))).sub (hp0 i)
    have ht := ((hAt.log ha.ne').add ((boundary_peak_limit.comp hkφ).add
      (hkφ.mono_right nhdsWithin_le_nhds))).add
        ((tendsto_finsetSum Finset.univ (fun i _ ↦ hlin i)).div_const (n : ℝ))
    simp only [sub_zero, add_zero] at ht
    refine ⟨φ, a, m, 0, hφ, ha, le_rfl, hAt, hμ, hsupport, ?_⟩
    simp only [ite_self, sub_zero]
    apply ht.congr'
    filter_upwards [hkpφ] with j hj
    rw [boundary_likelihood_eq hn x hj (hA (φ j)) hε]
    have he (i : Fin n) : U j i = P j i - k (φ j) - A (φ j) * z j i := by
      dsimp [U, P, boundaryLoss]
      rw [mul_sub, mul_sub, mul_one, mul_div_cancel₀ _ (show 0 < k (φ j) from hj).ne']
    have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    change _ = log (A (φ j)) + boundaryPeak (k (φ j)) - Gamma.avgLog x -
      (∑ i, U j i) / n
    simp only [Function.comp_apply, he, Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    field_simp [hnR]
    ring

private def strip_loss (Q z : ℝ) : ℝ :=
  if Q = 0 then z ^ 2 / 2 else (exp (Q * z) - 1 - Q * z) / Q ^ 2

private theorem strip_loss_nonneg (Q z : ℝ) : 0 ≤ strip_loss Q z := by
  by_cases h : Q = 0
  · rw [strip_loss, ite_eq_left h]
    positivity
  · rw [strip_loss, ite_eq_right h]
    exact div_nonneg (by linarith [add_one_le_exp (Q * z)]) (sq_nonneg Q)

private theorem strip_loss_convex (Q : ℝ) : ConvexOn ℝ univ (strip_loss Q) := by
  change ConvexOn ℝ univ (fun z ↦ if Q = 0 then z ^ 2 / 2
    else (exp (Q * z) - 1 - Q * z) / Q ^ 2)
  by_cases hQ : Q = 0
  · simp only [ite_eq_left hQ]
    refine ⟨convex_univ, fun x _ y _ a b ha hb hab ↦ ?_⟩
    change (a * x + b * y) ^ 2 / 2 ≤ a * (x ^ 2 / 2) + b * (y ^ 2 / 2)
    have he : a * x ^ 2 + b * y ^ 2 - (a * x + b * y) ^ 2 =
        a * b * (x - y) ^ 2 := by
      linear_combination -(a * x ^ 2 + b * y ^ 2) * hab
    nlinarith only [he, mul_nonneg (mul_nonneg ha hb) (sq_nonneg (x - y))]
  · simp only [ite_eq_right hQ]
    have he : ConvexOn ℝ univ (fun z : ℝ ↦ exp (Q * z)) := by
      refine ⟨convex_univ, fun x _ y _ a b ha hb hab ↦ ?_⟩
      change exp (Q * (a * x + b * y)) ≤ a * exp (Q * x) + b * exp (Q * y)
      rw [show Q * (a * x + b * y) = a * (Q * x) + b * (Q * y) by ring]
      exact convexOn_exp.2 (mem_univ _) (mem_univ _) ha hb hab
    refine ⟨convex_univ, fun x _ y _ a b ha hb hab ↦ ?_⟩
    change _ / Q ^ 2 ≤ a * (_ / Q ^ 2) + b * (_ / Q ^ 2)
    have hh := he.2 (mem_univ x) (mem_univ y) ha hb hab
    change exp (Q * (a * x + b * y)) ≤ a * exp (Q * x) + b * exp (Q * y) at hh
    rw [← mul_div_assoc, ← mul_div_assoc, ← add_div]
    apply div_le_div_of_nonneg_right _ (sq_nonneg Q)
    linear_combination hh + hab

private theorem strip_exp_defect_bound {M w : ℝ} (hM : 0 ≤ M) (hw : |w| ≤ M) :
    exp (-M) * w ^ 2 / 2 ≤ exp w - 1 - w := by
  by_cases hw0 : 0 ≤ w
  · have h := quadratic_le_exp_of_nonneg hw0
    have hE := exp_le_one_iff.mpr (neg_nonpos.mpr hM)
    nlinarith only [h, mul_le_mul_of_nonneg_right hE (sq_nonneg w)]
  · have hv : -w ∈ Icc (0 : ℝ) M := ⟨by linarith, neg_le.mpr (abs_le.mp hw).1⟩
    let f := fun v : ℝ ↦ exp (-v) - 1 + v - exp (-M) * v ^ 2 / 2
    have hd (v : ℝ) : HasDerivAt f (-exp (-v) + 1 - exp (-M) * v) v := by
      refine (((((hasDerivAt_id v).neg.exp).sub_const 1).add (hasDerivAt_id v)).sub
        ((((hasDerivAt_id v).pow 2).const_mul (exp (-M))).div_const 2)).congr_deriv ?_
      simp only [Pi.neg_apply, id_eq]
      ring
    have hD (v : ℝ) (h : v ∈ Icc (0 : ℝ) M) : 0 ≤ -exp (-v) + 1 - exp (-M) * v := by
      have hE := exp_le_exp.mpr (neg_le_neg h.2)
      have h1 := mul_le_mul_of_nonneg_left (add_one_le_exp v) (exp_pos (-v)).le
      have he : exp (-v) * exp v = 1 := by rw [← exp_add, neg_add_cancel, exp_zero]
      rw [he] at h1
      nlinarith only [h1, mul_le_mul_of_nonneg_right hE h.1]
    have hm := monotoneOn_of_deriv_nonneg (convex_Icc (0 : ℝ) M)
      (fun v _ ↦ (hd v).continuousAt.continuousWithinAt)
      (fun v _ ↦ (hd v).differentiableAt.differentiableWithinAt) (fun v hv ↦ by
        rw [(hd v).deriv]
        exact hD v (interior_subset hv))
    have h := hm (show (0 : ℝ) ∈ Icc 0 M from ⟨le_rfl, hM⟩) hv hv.1
    dsimp [f] at h
    simp only [neg_zero, exp_zero, neg_neg, neg_sq] at h
    linarith only [h]

private theorem strip_loss_uniform {Q M : ℝ} (hM : 0 ≤ M) (hQ : |Q| ≤ M) (z : ℝ) :
    exp (-M) / 2 * (|z| - 1) ≤ strip_loss Q z := by
  let c := exp (-M) / 2
  have hc : 0 < c := half_pos (exp_pos _)
  by_cases hz : |z| ≤ 1
  · exact (mul_nonpos_of_nonneg_of_nonpos hc.le (sub_nonpos.mpr hz)).trans (strip_loss_nonneg Q z)
  have hz1 : 1 < |z| := lt_of_not_ge hz
  have hzpos := zero_lt_one.trans hz1
  let v := z / |z|
  have hv : |v| = 1 := by dsimp [v]; rw [abs_div, abs_abs, div_self hzpos.ne']
  have hV : c ≤ strip_loss Q v := by
    by_cases h0 : Q = 0
    · simp only [strip_loss, ite_eq_left h0]
      have he : v ^ 2 = 1 := by rw [← sq_abs, hv, one_pow]
      rw [he]
      exact div_le_div_of_nonneg_right (exp_le_one_iff.mpr (neg_nonpos.mpr hM)) (by norm_num)
    · simp only [strip_loss, ite_eq_right h0]
      apply (le_div_iff₀ (sq_pos_of_ne_zero h0)).2
      have h := strip_exp_defect_bound hM (show |Q * v| ≤ M by rw [abs_mul, hv, mul_one]; exact hQ)
      have he : v ^ 2 = 1 := by rw [← sq_abs, hv, one_pow]
      rw [mul_pow, he, mul_one] at h
      simpa only [c, div_mul_eq_mul_div] using h
  have hα : |z|⁻¹ ≤ 1 := inv_le_one_of_one_le₀ hz1.le
  have hcv := (strip_loss_convex Q).2 (mem_univ z) (mem_univ 0)
    (inv_nonneg.mpr hzpos.le) (sub_nonneg.mpr hα) (by ring : |z|⁻¹ + (1 - |z|⁻¹) = 1)
  change strip_loss Q (|z|⁻¹ * z + (1 - |z|⁻¹) * 0) ≤
    |z|⁻¹ * strip_loss Q z + (1 - |z|⁻¹) * strip_loss Q 0 at hcv
  have h0 : strip_loss Q 0 = 0 := by simp [strip_loss]
  simp only [h0, mul_zero, add_zero] at hcv
  have hh : |z|⁻¹ * z = v := by dsimp [v]; ring
  rw [hh] at hcv
  have hcv' := mul_le_mul_of_nonneg_left (hV.trans hcv) hzpos.le
  rw [← mul_assoc, mul_inv_cancel₀ hzpos.ne', one_mul] at hcv'
  change c * (|z| - 1) ≤ _
  linarith only [hcv', hc]

private theorem strip_log_density_peak {σ : ℝ} (hσ : 0 < σ) (Q μ y : ℝ) :
    GenGammaTwoPoint.logDensity μ σ Q y ≤ 1 - log σ - strip_loss Q ((y - μ) / σ) := by
  by_cases hQ : Q = 0
  · rw [GenGammaTwoPoint.logDensity, ite_eq_left hQ, strip_loss, ite_eq_left hQ]
    have h := log_nonneg (show 1 ≤ 2 * π by linarith [Real.pi_gt_three])
    linarith
  · let k := 1 / Q ^ 2
    have hk : 0 < k := div_pos one_pos (sq_pos_of_ne_zero hQ)
    have hQp : 0 < |Q| := abs_pos.mpr hQ
    have h := GenGammaTwoPoint.profile_lt_face hQp hk
    have hcos : GenGammaTwoPoint.cumulant |Q| ≤ |Q| ^ 2 / 2 := by
      unfold GenGammaTwoPoint.cumulant
      simpa only [log_exp] using log_le_log (cosh_pos _) (cosh_le_exp_half_sq |Q|)
    have he : k * (|Q| ^ 2 / 2) = 1 / 2 := by dsimp [k]; rw [sq_abs]; field_simp
    have hpeak : log |Q| + (k * log k - k - log (Gamma k)) ≤ 1 := by
      unfold GenGammaTwoPoint.profile at h
      linarith only [h, he, mul_le_mul_of_nonneg_left hcos hk.le]
    rw [GenGammaTwoPoint.logDensity, ite_eq_right hQ, strip_loss, ite_eq_right hQ,
      log_div hQp.ne' hσ.ne']
    change _ + (k * log k - k - log (Gamma k)) - _ ≤ _
    have hz : Q / σ * (y - μ) = Q * ((y - μ) / σ) := by ring
    rw [hz]
    let w := Q * ((y - μ) / σ)
    have hw : (exp w - 1 - w) / Q ^ 2 = k * (exp w - 1 - w) := by
      dsimp [k]
      ring
    change log |Q| - log σ + (k * log k - k - log (Gamma k)) -
      k * (exp w - 1 - w) ≤ 1 - log σ - (exp w - 1 - w) / Q ^ 2
    rw [hw]
    linarith only [hpeak]

/-- On every bounded signed-shape strip, the nonconstant superlevel
confines the free mode and the positive scale to a fixed compact box. -/
theorem bounded_shape_competitive_box {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) {R : ℝ} (hR : 0 ≤ R) (b : ℝ) :
    ∃ lo hi M : ℝ, 0 < lo ∧ ∀ μ σ Q : ℝ, 0 < σ → |Q| ≤ R →
      b ≤ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q) → σ ∈ Icc lo hi ∧ |μ| ≤ M := by
  obtain ⟨i, j, hij⟩ := hne
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  let J := Gamma.avgLog x
  let c := exp (-R) / 2 / (n : ℝ)
  let Δ := |log (x i) - log (x j)| / 2
  let d := c * Δ
  have hc : 0 < c := by dsimp [c]; positivity
  have hΔ : 0 < Δ := half_pos (abs_pos.mpr (sub_ne_zero.mpr
    (fun he ↦ hij (log_injOn_pos (hx i) (hx j) he))))
  have hd : 0 < d := mul_pos hc hΔ
  let hi := exp (1 - J - b)
  have hhi : 0 < hi := exp_pos _
  let B := 1 - J + c - log (d / 2) - 1 - b
  let lo := (d / 2) / max 1 B
  have hlo : 0 < lo := div_pos (half_pos hd) (zero_lt_one.trans_le (le_max_left _ _))
  let M := |log (x i)| + (1 - log lo - J - b + c) * hi / c
  refine ⟨lo, hi, M, hlo, fun μ σ Q hσ hQ hb ↦ ?_⟩
  let U (l : Fin n) := strip_loss Q ((log (x l) - μ) / σ)
  have hsum := Finset.sum_le_sum (s := Finset.univ) fun l _ ↦
    sub_le_sub_right (strip_log_density_peak hσ Q μ (log (x l))) (log (x l))
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at hsum
  have hlb : b ≤ (1 - log σ) - J - (∑ l, U l) / n := by
    simp only [GenGammaTwoPoint.sampleLogLik, Finset.sum_sub_distrib] at hb
    have hl := hb.trans (div_le_div_of_nonneg_right hsum hnR.le)
    rw [sub_div, sub_div, ← mul_sub, mul_comm (n : ℝ) (1 - log σ),
      mul_div_cancel_right₀ _ hnR.ne'] at hl
    dsimp [J, Gamma.avgLog, Gamma.avg, U]
    linarith only [hl]
  have hsum0 : 0 ≤ ∑ l, U l := Finset.sum_nonneg fun l _ ↦ strip_loss_nonneg Q _
  have hupper : σ ≤ hi := by
    change σ ≤ exp (1 - J - b)
    rw [← exp_log hσ, exp_le_exp]
    linarith only [hlb, div_nonneg hsum0 hnR.le]
  have hlower (l : Fin n) : c * |log (x l) - μ| / σ - c ≤ (∑ r, U r) / n := by
    apply (le_div_iff₀ hnR).2
    have he := strip_loss_uniform hR hQ ((log (x l) - μ) / σ)
    rw [abs_div, abs_of_pos hσ] at he
    have hc' : c * n = exp (-R) / 2 := by dsimp [c]; field_simp [hnR.ne']
    have heq : (c * |log (x l) - μ| / σ - c) * n =
        exp (-R) / 2 * (|log (x l) - μ| / σ - 1) := by
      linear_combination (|log (x l) - μ| / σ - 1) * hc'
    rw [heq]
    exact he.trans (Finset.single_le_sum (f := U)
      (fun r _ ↦ strip_loss_nonneg Q _) (Finset.mem_univ l))
  have hΔ_bound : d / σ - c ≤ (∑ r, U r) / n := by
    have htot : 2 * Δ ≤ |log (x i) - μ| + |log (x j) - μ| := by
      dsimp only [Δ]
      rw [show 2 * (|log (x i) - log (x j)| / 2) = |log (x i) - log (x j)| by ring,
        abs_sub_comm (log (x j)) μ]
      exact abs_sub_le _ _ _
    have hcases : Δ ≤ |log (x i) - μ| ∨ Δ ≤ |log (x j) - μ| := by
      rcases le_total Δ |log (x i) - μ| with h | h
      · exact Or.inl h
      · exact Or.inr (by linarith only [htot, h])
    rcases hcases with h | h
    · exact (sub_le_sub_right (div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_left h hc.le) hσ.le) _).trans (hlower i)
    · exact (sub_le_sub_right (div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_left h hc.le) hσ.le) _).trans (hlower j)
  have ht := log_le_sub_one_of_pos (div_pos (half_pos hd) hσ)
  rw [log_div (half_pos hd).ne' hσ.ne'] at ht
  have hbound : d / 2 / σ ≤ B := by
    dsimp [B]
    linarith only [ht, hlb, hΔ_bound, show d / 2 / σ = (d / σ) / 2 by ring]
  have hlow : lo ≤ σ := by
    apply (div_le_iff₀ (zero_lt_one.trans_le (le_max_left (1 : ℝ) B))).2
    rw [mul_comm]
    exact (div_le_iff₀ hσ).1 (hbound.trans (le_max_right _ _))
  refine ⟨⟨hlow, hupper⟩, ?_⟩
  let K := 1 - log lo - J - b + c
  have hdist : c * |log (x i) - μ| / σ ≤ K := by
    dsimp only [K]
    linarith only [hlower i, hlb, log_le_log hlo hlow]
  have hK : 0 ≤ K := (div_nonneg (mul_nonneg hc.le (abs_nonneg _)) hσ.le).trans hdist
  have hdist' : |log (x i) - μ| ≤ K * hi / c := by
    apply (le_div_iff₀ hc).2
    rw [mul_comm _ c]
    exact ((div_le_iff₀ hσ).1 hdist).trans (mul_le_mul_of_nonneg_left hupper hK)
  change |μ| ≤ |log (x i)| + K * hi / c
  have ht' := abs_sub_le μ (log (x i)) 0
  simp only [sub_zero] at ht'
  rw [abs_sub_comm μ (log (x i))] at ht'
  linarith only [ht', hdist']

private theorem either_signed_end {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (B ε : ℝ) (hε : |ε| = 1)
    {μ σ Q : ℕ → ℝ} (hσ : ∀ j, 0 < σ j)
    (hQ : Tendsto (fun j ↦ ε * Q j) atTop atTop)
    (hB : ∀ j, B ≤ GenGammaTwoPoint.sampleLogLik x (μ j, σ j, Q j)) :
    ∃ (φ : ℕ → ℕ) (a m c : ℝ), StrictMono φ ∧ 0 < a ∧ 0 ≤ c ∧
      Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
      (∀ i, ε * (log (x i) - m) ≤ 0) ∧
      Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x (μ (φ j), σ (φ j), Q (φ j)))
        atTop (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
          (if ε * (log (x i) - m) = 0 then c else 0))) / n)) := by
  obtain ⟨J, hJ⟩ := eventually_atTop.mp (hQ.eventually (eventually_gt_atTop (0 : ℝ)))
  let s (j : ℕ) := j + J
  have hs : StrictMono s := fun _ _ h ↦ Nat.add_lt_add_right h J
  let r (j : ℕ) := ε * Q (s j)
  have hr (j : ℕ) : 0 < r j := hJ (s j) (Nat.le_add_left J j)
  have ht : Tendsto r atTop atTop := hQ.comp hs.tendsto_atTop
  let k (j : ℕ) := 1 / (r j) ^ 2
  have hkpos (j : ℕ) : 0 < k j := div_pos one_pos (sq_pos_of_pos (hr j))
  have hk : Tendsto k atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, .of_forall hkpos⟩
    exact (tendsto_inv_atTop_zero.comp ((tendsto_pow_atTop (n := 2) (by decide)).comp ht)).congr
      (fun j ↦ (one_div ((r j)^2)).symm)
  let A (j : ℕ) := sqrt (k j) / σ (s j)
  have hA (j : ℕ) : 0 < A j := div_pos (sqrt_pos.mpr (hkpos j)) (hσ (s j))
  have hchart (j : ℕ) :
      (μ (s j), sqrt (k j) / A j, ε / sqrt (k j)) = (μ (s j), σ (s j), Q (s j)) := by
    have hroot : sqrt (k j) = (r j)⁻¹ := by
      change sqrt (1 / (r j) ^ 2) = (r j)⁻¹
      rw [sqrt_div zero_le_one, sqrt_one, sqrt_sq_eq_abs, abs_of_pos (hr j), one_div]
    have hε2 : ε ^ 2 = 1 := by rw [← sq_abs, hε, one_pow]
    have hsd : sqrt (k j) / A j = σ (s j) := by
      dsimp [A]
      field_simp [(sqrt_pos.mpr (hkpos j)).ne', (hσ (s j)).ne']
    have hsg : ε / sqrt (k j) = Q (s j) := by
      rw [hroot, div_inv_eq_mul]
      dsimp [r]
      rw [← mul_assoc, ← pow_two, hε2, one_mul]
    rw [hsd, hsg]
  have hlevel (j : ℕ) :
      B ≤ GenGammaTwoPoint.sampleLogLik x (μ (s j), sqrt (k j) / A j, ε / sqrt (k j)) := by
    rw [hchart]
    exact hB _
  obtain ⟨φ, a, m, c, hφ, ha, hc, _, _, hsup, hlim⟩ :=
    small_shape_exhaustion hn hx hne B ε hε hk hA hlevel
  refine ⟨s ∘ φ, a, m, c, hs.comp hφ, ha, hc, ht.comp hφ.tendsto_atTop, hsup, ?_⟩
  exact hlim.congr fun j ↦ congrArg (GenGammaTwoPoint.sampleLogLik x) (hchart (φ j))

/-- Every nonconstant positive superlevel sequence has a subsequence
converging in the finite Prentice chart or reaching a supported power or
Pareto trace. Normal fits are included in the finite alternative. -/
theorem joint_exhaustion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (B : ℝ)
    {μ σ Q : ℕ → ℝ} (hσ : ∀ j, 0 < σ j)
    (hB : ∀ j, B ≤ GenGammaTwoPoint.sampleLogLik x (μ j, σ j, Q j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ m s q : ℝ, 0 < s ∧
          Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (m, s, q))) ∨
        (∃ ε a m c : ℝ, |ε| = 1 ∧ 0 < a ∧ 0 ≤ c ∧
          Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
          (∀ i, ε * (log (x i) - m) ≤ 0) ∧
          Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x (μ (φ j), σ (φ j), Q (φ j)))
            atTop (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
              (if ε * (log (x i) - m) = 0 then c else 0))) / n)))) := by
  obtain ⟨q, f, hf, hq⟩ := CompactSpace.tendsto_subseq (fun j ↦ (Q j : EReal))
  have hend (ε : ℝ) (hε : |ε| = 1)
      (hs : Tendsto (fun j ↦ ε * Q (f j)) atTop atTop) :
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ∃ a m c : ℝ, 0 < a ∧ 0 ≤ c ∧
          Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
          (∀ i, ε * (log (x i) - m) ≤ 0) ∧
          Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x (μ (φ j), σ (φ j), Q (φ j)))
            atTop (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
              (if ε * (log (x i) - m) = 0 then c else 0))) / n)) := by
    obtain ⟨φ, a, m, c, hφ, ha, hc, ht, hsupport, hlim⟩ :=
      either_signed_end hn hx hne B ε hε (fun j ↦ hσ (f j)) hs (fun j ↦ hB (f j))
    exact ⟨f ∘ φ, hf.comp hφ, a, m, c, ha, hc, ht, hsupport, hlim⟩
  cases q using EReal.rec with
  | bot =>
    have ht := tendsto_neg_atBot_atTop.comp (EReal.tendsto_coe_nhds_bot_iff.mp hq)
    obtain ⟨φ, hφ, a, m, c, ha, hc, he, hsup, hlim⟩ := hend (-1) (by simp)
      (ht.congr fun _ ↦ (neg_one_mul _).symm)
    exact ⟨φ, hφ, Or.inr ⟨-1, a, m, c, by simp, ha, hc, he, hsup, hlim⟩⟩
  | top =>
    obtain ⟨φ, hφ, a, m, c, ha, hc, he, hsup, hlim⟩ := hend 1 (by simp)
      ((EReal.tendsto_coe_nhds_top_iff.mp hq).congr fun _ ↦ (one_mul _).symm)
    exact ⟨φ, hφ, Or.inr ⟨1, a, m, c, by simp, ha, hc, he, hsup, hlim⟩⟩
  | coe q =>
    have hQ := EReal.tendsto_coe.mp hq
    let R := |q| + 1
    have hR : 0 ≤ R := add_nonneg (abs_nonneg _) zero_le_one
    obtain ⟨lo, hi, M, hlo, hbox⟩ := bounded_shape_competitive_box hn hx hne hR B
    have hfreq : ∀ᶠ j in atTop, (μ (f j), σ (f j), Q (f j)) ∈
        Icc (-M) M ×ˢ (Icc lo hi ×ˢ Icc (-R) R) := by
      have hlim : Tendsto (fun j ↦ |Q (f j)|) atTop (𝓝 |q|) :=
        (continuous_abs.tendsto _).comp hQ
      filter_upwards [hlim.eventually (Iio_mem_nhds (lt_add_one |q|))] with j hj
      have h := hbox _ _ _ (hσ (f j)) hj.le (hB (f j))
      exact ⟨abs_le.mp h.2, h.1, abs_le.mp hj.le⟩
    obtain ⟨⟨m, s, u⟩, hmem, φ, hφ, hlim⟩ :=
      (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).tendsto_subseq' hfreq.frequently
    exact ⟨f ∘ φ, hf.comp hφ, Or.inl ⟨m, s, u, hlo.trans_le hmem.2.1.1, hlim⟩⟩

/-- Constants collapse at every fixed signed shape. Both orientations
reach the full supported trace, and a moving mode incurs the indicated
nonnegative penalty at every tied contact. -/
theorem failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let L := GenGammaTwoPoint.sampleLogLik x
    ((∀ i j, x i = x j) → ∀ i Q,
      Tendsto (fun σ : ℝ ↦ L (log (x i), σ, Q)) (𝓝[>] 0) atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ (μ d ε : ℝ), 0 < d → |ε| = 1 → (∀ i, ε * (log (x i) - μ) ≤ 0) →
        Tendsto (fun q : ℝ ↦ L (μ, d * sqrt q, ε / sqrt q)) (𝓝[>] 0)
          (𝓝 ((∑ i, (-log d + ε * (log (x i) - μ) / d - log (x i))) / n))) ∧
      (∀ (μ₀ ε : ℝ), |ε| = 1 → (∀ i, ε * (log (x i) - μ₀) ≤ 0) →
        ∀ (k A μ : ℕ → ℝ) (a c : ℝ), 0 < a →
          Tendsto k atTop (𝓝[>] 0) → Tendsto A atTop (𝓝 a) → Tendsto μ atTop (𝓝 μ₀) →
          Tendsto (fun j ↦ k j * exp (A j * (ε * (μ₀ - μ j)) / k j)) atTop (𝓝 c) →
          0 ≤ c ∧ Tendsto (fun j ↦ L (μ j, sqrt (k j) / A j, ε / sqrt (k j))) atTop
            (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - μ₀)) - log (x i) -
              (if ε * (log (x i) - μ₀) = 0 then c else 0))) / n))) ∧
      (∀ (B : ℝ) (μ σ Q : ℕ → ℝ), (∀ j, 0 < σ j) →
        (∀ j, B ≤ L (μ j, σ j, Q j)) →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ m s q : ℝ, 0 < s ∧
              Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (m, s, q))) ∨
            (∃ ε a m c : ℝ, |ε| = 1 ∧ 0 < a ∧ 0 ≤ c ∧
              Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
              (∀ i, ε * (log (x i) - m) ≤ 0) ∧
              Tendsto (fun j ↦ L (μ (φ j), σ (φ j), Q (φ j))) atTop
                (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
                  (if ε * (log (x i) - m) = 0 then c else 0))) / n)))))) := by
  intro L
  constructor
  · intro hc i Q
    exact AllFreeGenGamma.constant_concentration hn (log (x i)) Q
      (fun j ↦ by rw [exp_log (hx i), hc j i])
  · intro hne
    refine ⟨fun μ d ε hd hε hs ↦ AllFreeGenGamma.held_location_face_path hd ε hε hs, ?_,
      fun B μ σ Q hσ hB ↦ joint_exhaustion hn hx hne B hσ hB⟩
    intro μ₀ ε hε hs k A μ a c ha hk hA hμ hc
    refine ⟨ge_of_tendsto hc ?_,
      Shape3GenGamma.moving_mode_supported_face hn x μ₀ ε hε hk hA ha hμ hc hs⟩
    filter_upwards [hk.eventually self_mem_nhdsWithin] with j hj
    exact mul_nonneg (show 0 < k j from hj).le (exp_pos _).le

/-- Every finite fit dominates the optimized full-contact trace at
every supported cutoff in either orientation. This applies at both
sample extrema with any number of contacts. -/
theorem face_bound_of_max {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j)
    {p : ℝ × ℝ × ℝ} (hm : IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p)
    (μ ε : ℝ) (hε : |ε| = 1) (hs : ∀ i, ε * (log (x i) - μ) ≤ 0) :
    let D := -(∑ i, ε * (log (x i) - μ)) / n
    (-1 - log D - Gamma.avgLog x ≤ GenGammaTwoPoint.sampleLogLik x p) := by
  intro D
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  have hε0 : ε ≠ 0 := by
    intro h
    simp [h] at hε
  obtain ⟨i, j, hij⟩ := hne
  obtain ⟨r, hr⟩ : ∃ i, ε * (log (x i) - μ) < 0 := by
    by_contra! h
    have he (i : Fin n) : log (x i) = μ :=
      sub_eq_zero.mp ((mul_eq_zero.mp ((hs i).antisymm (h i))).resolve_left hε0)
    exact hij (log_injOn_pos (hx i) (hx j) ((he i).trans (he j).symm))
  have hD : 0 < D := by
    apply div_pos _ hnR
    rw [← Finset.sum_neg_distrib]
    exact Finset.sum_pos' (fun i _ ↦ neg_nonneg.mpr (hs i))
      ⟨r, Finset.mem_univ _, neg_pos.mpr hr⟩
  have hlim := AllFreeGenGamma.held_location_face_path (x := x) hD ε hε hs
  have h := le_of_tendsto hlim (by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with q hq
    exact hm (show (μ, D * sqrt q, ε / sqrt q) ∈ GenGammaTwoPoint.domain from
      mul_pos hD (sqrt_pos.mpr hq)))
  have he :
      (∑ i, (-log D + ε * (log (x i) - μ) / D - log (x i))) / n =
        -1 - log D - Gamma.avgLog x := by
    simp only [Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib, Finset.sum_add_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
      ← Finset.sum_div, sub_div, add_div, mul_div_cancel_left₀ _ hnR.ne']
    rw [div_right_comm (∑ i, ε * (log (x i) - μ)) D (n : ℝ)]
    have hneg : (∑ i, ε * (log (x i) - μ)) / n = -D := by simp [D, neg_div]
    rw [hneg, neg_div, div_self hD.ne']
    ring
  rwa [he] at h

private theorem differentiable_signed {n : ℕ} (x : Fin n → ℝ)
    (p : ℝ × ℝ × ℝ) (hσ : 0 < p.2.1) (hQ : p.2.2 ≠ 0) :
    DifferentiableAt ℝ (GenGammaTwoPoint.sampleLogLik x) p := by
  let X := ℝ × ℝ × ℝ
  let m : X → ℝ := Prod.fst
  let s : X → ℝ := fun z ↦ z.2.1
  let q : X → ℝ := fun z ↦ z.2.2
  let k : X → ℝ := fun z ↦ 1 / q z ^ 2
  have dm : DifferentiableAt ℝ m p := differentiableAt_fst
  have ds : DifferentiableAt ℝ s p :=
    differentiableAt_fst.comp _ differentiableAt_snd
  have dq : DifferentiableAt ℝ q p :=
    differentiableAt_snd.comp _ differentiableAt_snd
  have hk : 0 < k p := div_pos one_pos (sq_pos_of_ne_zero hQ)
  have d2 : DifferentiableAt ℝ (fun z : X ↦ q z ^ 2) p := dq.fun_pow 2
  have hkne : q p ^ 2 ≠ 0 := pow_ne_zero 2 hQ
  have dk : DifferentiableAt ℝ k p := by
    simpa only [k, one_div] using d2.fun_inv hkne
  have dg : DifferentiableAt ℝ (fun z ↦ log (Real.Gamma (k z))) p :=
    ((Real.hasDerivAt_Gamma_of_pos hk).log (Gamma_pos_of_pos hk).ne').differentiableAt.comp _ dk
  have dsi := ds.fun_inv hσ.ne'
  have dabs := (differentiableAt_abs hQ).comp p dq
  have dnormal := (dabs.fun_mul dsi).log
    (mul_ne_zero (abs_ne_zero.mpr hQ) (inv_ne_zero hσ.ne'))
  unfold GenGammaTwoPoint.sampleLogLik
  simp only [div_eq_mul_inv]
  apply DifferentiableAt.mul_const
  apply DifferentiableAt.fun_sum
  intro i _
  let w : X → ℝ := fun z ↦ q z / s z * (log (x i) - m z)
  have dw : DifferentiableAt ℝ w p := by
    simpa only [w, div_eq_mul_inv] using (dq.fun_mul dsi).fun_mul (dm.const_sub (log (x i)))
  have hdiff := ((dnormal.fun_add (((dk.fun_mul (dk.log hk.ne')).fun_sub dk).fun_sub dg)).fun_sub
    (dk.fun_mul ((dw.exp.sub_const 1).fun_sub dw))).sub_const (log (x i))
  apply hdiff.congr_of_eventuallyEq
  have hne : ∀ᶠ z : X in 𝓝 p, q z ≠ 0 :=
    dq.continuousAt.eventually_ne hQ
  filter_upwards [hne] with z hz
  simp only [GenGammaTwoPoint.logDensity, show z.2.2 ≠ 0 from hz, ite_false,
    m, s, q, k, w, Function.comp_apply, div_eq_mul_inv]

/-- A finite generalized-gamma fit exists exactly when a normal seam
height or a signed stationary height reaches both fitted endpoint values.
Constants collapse even at shape zero. -/
theorem stationary_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (lo hi : Fin n) (hlo : ∀ i, x lo ≤ x i) (hhi : ∀ i, x i ≤ x hi) :
    let F := GenGammaTwoPoint.sampleLogLik x
    let μ := Gamma.avgLog x
    let V := Gamma.avg (fun i ↦ (log (x i) - μ)^2)
    let P := log (log (x hi) - μ)⁻¹ - μ - 1
    let R := log (μ - log (x lo))⁻¹ - μ - 1
    ((∀ i j, x i = x j) → ∀ C : ℝ, ∃ p ∈ GenGammaTwoPoint.domain, C < F p) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ p ∈ GenGammaTwoPoint.domain, IsMaxOn F GenGammaTwoPoint.domain p) ↔
        ∃ p ∈ GenGammaTwoPoint.domain, max P R ≤ F p ∧
          (p = (μ, sqrt V, 0) ∨ (p.2.2 ≠ 0 ∧ HasFDerivAt (𝕜 := ℝ) F 0 p)))) := by
  intro F μ V P R
  constructor
  · intro hc C
    let i : Fin n := ⟨0, hn⟩
    have ht := (failure hn hx).1 hc i 0
    obtain ⟨σ, hσ, hlt⟩ := (eventually_mem_nhdsWithin.and
      (ht.eventually (eventually_gt_atTop C))).exists
    exact ⟨(log (x i), σ, 0), hσ, hlt⟩
  · intro hne
    constructor
    · rintro ⟨p, hp, hm⟩
      have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
      have hgap (m ε : ℝ) :
          -(∑ i, ε * (log (x i) - m)) / n = ε * (m - μ) := by
        simp only [← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const,
          Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
        dsimp [μ, Gamma.avgLog, Gamma.avg]
        field_simp [hnR]
        ring
      have hP := face_bound_of_max hn hx hne hm (log (x hi)) 1 (by simp)
        (fun i ↦ by simpa only [one_mul, sub_nonpos] using log_le_log (hx i) (hhi i))
      have hR := face_bound_of_max hn hx hne hm (log (x lo)) (-1) (by simp)
        (fun i ↦ by simpa only [neg_one_mul, neg_nonpos, sub_nonneg] using
          log_le_log (hx lo) (hlo i))
      dsimp only at hP hR
      rw [hgap, one_mul] at hP
      rw [hgap, neg_one_mul, neg_sub] at hR
      have hB : max P R ≤ F p := by
        apply max_le
        · dsimp [P]
          rw [log_inv]
          linarith only [hP]
        · dsimp [R]
          rw [log_inv]
          linarith only [hR]
      by_cases hq : p.2.2 = 0
      · obtain ⟨hs, he, hbest⟩ := normal_profile hn hx hne
        have hle : F p ≤ F (μ, sqrt V, 0) := by
          rcases p with ⟨u, s, q⟩
          change q = 0 at hq
          subst q
          have hb := hbest u s (show 0 < s from hp)
          exact hb.trans_eq he.symm
        exact ⟨(μ, sqrt V, 0), hs, hB.trans hle, Or.inl rfl⟩
      · refine ⟨p, hp, hB, Or.inr ⟨hq, ?_⟩⟩
        have hs : 0 < p.2.1 := hp
        have hd := (differentiable_signed x p hs hq).hasFDerivAt
        have hopen : IsOpen GenGammaTwoPoint.domain :=
          isOpen_lt continuous_const (continuous_fst.comp continuous_snd)
        have hz := (hm.isLocalMax (hopen.mem_nhds hp)).hasFDerivAt_eq_zero hd
        simpa only [hz] using hd
    · intro hw
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - μ
      let S : Set ℝ := {v | ∃ k > 0, ∃ t > 0, ∃ a > 0, v = TransformedGamma.logLik x k t a}
      let T : Set ℝ := {v | ∃ k > 0, ∃ t > 0, ∃ a > 0, v = InverseTransformedGamma.logLik x k t a}
      have ⟨hs, hnormal, hnormal_max⟩ := normal_profile hn hx hne
      change 0 < sqrt V at hs
      change F (μ, sqrt V, 0) = N at hnormal
      change ∀ a σ, 0 < σ → F (a, σ, 0) ≤ N at hnormal_max
      have hplus (k t a : ℝ) (hk : 0 < k) (ht : 0 < t) :
          F (signedChart 1 k t a) = TransformedGamma.logLik x k t a := by
        have hy : (fun i ↦ exp (1 * log (x i))) = x :=
          funext fun i ↦ by rw [one_mul, exp_log (hx i)]
        simpa only [hy, sub_self, add_zero] using
          signed_chart_likelihood hn x (by simp : |(1 : ℝ)| = 1) (a := a) hk ht
      have hminus (k t a : ℝ) (hk : 0 < k) (ht : 0 < t) :
          F (signedChart (-1) k t a) = InverseTransformedGamma.logLik x k t a⁻¹ := by
        have hy : (fun i ↦ exp ((-1) * log (x i))) = InverseTransformedGamma.reciprocal x :=
          funext fun i ↦ by rw [neg_one_mul, exp_neg, exp_log (hx i)]; rfl
        have havg : Gamma.avgLog (InverseTransformedGamma.reciprocal x) = -μ := by
          simp [μ, Gamma.avgLog, Gamma.avg, InverseTransformedGamma.reciprocal, log_inv,
            Finset.sum_neg_distrib, neg_div]
        have he := signed_chart_likelihood hn x (by simp : |(-1 : ℝ)| = 1) (a := a) hk ht
        dsimp only at he
        rw [hy, havg] at he
        change GenGammaTwoPoint.sampleLogLik x (signedChart (-1) k t a) =
          InverseTransformedGamma.logLik x k t a⁻¹
        rw [InverseTransformedGamma.logLik_reciprocal, inv_inv, he]
        ring
      have hsplit (p : ℝ × ℝ × ℝ) (hp : p ∈ GenGammaTwoPoint.domain) :
          F p ≤ N ∨ F p ∈ S ∪ T := by
        rcases p with ⟨m, σ, Q⟩
        have hσ : 0 < σ := hp
        by_cases hQ : Q = 0
        · exact Or.inl (hQ ▸ hnormal_max m σ hσ)
        · obtain ⟨ε, k, t, a, hε, hk, ht, ha, he⟩ := signed_chart_surj m σ Q hσ hQ
          right
          rw [← he]
          by_cases hpos : 0 ≤ ε
          · rw [abs_of_nonneg hpos] at hε
            exact Or.inl ⟨k, hk, t, ht, a, ha, hε ▸ hplus k t a hk ht⟩
          · rw [abs_of_neg (lt_of_not_ge hpos)] at hε
            have h : ε = -1 := neg_eq_iff_eq_neg.mp hε
            exact Or.inr ⟨k, hk, t, ht, a⁻¹, inv_pos.mpr ha, h ▸ hminus k t a hk ht⟩
      have hreal (v : ℝ) (hv : v ∈ insert N (S ∪ T)) :
          ∃ p ∈ GenGammaTwoPoint.domain, F p = v := by
        rcases mem_insert_iff.mp hv with rfl | hv
        · exact ⟨(μ, sqrt V, 0), hs, hnormal⟩
        · rcases hv with ⟨k, hk, t, ht, a, ha, rfl⟩ | ⟨k, hk, t, ht, a, ha, rfl⟩
          · exact ⟨signedChart 1 k t a, div_pos (inv_pos.mpr (sqrt_pos.mpr hk)) ht,
              hplus k t a hk ht⟩
          · refine ⟨signedChart (-1) k t a⁻¹, div_pos (inv_pos.mpr (sqrt_pos.mpr hk)) ht, ?_⟩
            rw [hminus k t a⁻¹ hk ht, inv_inv]
      have hS (hw : ∃ u ∈ S, max N (max P R) ≤ u) : ∃ u, IsGreatest S u := by
        obtain ⟨u, ⟨k, hk, t, ht, a, ha, rfl⟩, hu⟩ := hw
        have hm := (GBTTrGamma.attainment_witness_criterion hn hx hi
          (fun i ↦ log_le_log (hx i) (hhi i))).1 hne
        have hb : max N P ≤ TransformedGamma.logLik x k t a := max_le
          (le_max_left _ _ |>.trans hu) (le_max_left P R |>.trans ((le_max_right N _).trans hu))
        obtain ⟨b, hb', s, hs', c, hc', hm'⟩ := hm.mpr ⟨k, hk, t, ht, a, ha, hb⟩
        refine ⟨_, ⟨b, hb', s, hs', c, hc', rfl⟩, ?_⟩
        rintro v ⟨d, hd, w, hw, f, hf, rfl⟩
        exact hm' d hd w hw f hf
      have hT (hw : ∃ u ∈ T, max N (max P R) ≤ u) : ∃ u, IsGreatest T u := by
        obtain ⟨u, ⟨k, hk, t, ht, a, ha, rfl⟩, hu⟩ := hw
        have hm := (GBTInvTrGamma.attainment_witness_criterion hn hx lo hlo).1 hne
        have hb : max N R ≤ InverseTransformedGamma.logLik x k t a := max_le
          (le_max_left _ _ |>.trans hu) (le_max_right P R |>.trans ((le_max_right N _).trans hu))
        obtain ⟨b, hb', s, hs', c, hc', hm'⟩ := hm.mpr ⟨k, hk, t, ht, a, ha, hb⟩
        refine ⟨_, ⟨b, hb', s, hs', c, hc', rfl⟩, ?_⟩
        rintro v ⟨d, hd, w, hw, f, hf, rfl⟩
        exact hm' d hd w hw f hf
      obtain ⟨w, hw, hwB, _⟩ := hw
      have hB : ∃ u ∈ insert N (S ∪ T), max P R ≤ u := by
        rcases hsplit w hw with hn' | hu
        · exact ⟨N, mem_insert _ _, hwB.trans hn'⟩
        · exact ⟨F w, mem_insert_of_mem _ hu, hwB⟩
      obtain ⟨u, hu⟩ := greatest_union hS hT hB
      obtain ⟨p, hp, hpu⟩ := hreal u hu.1
      refine ⟨p, hp, fun q hq ↦ ?_⟩
      change F q ≤ F p
      rw [hpu]
      rcases hsplit q hq with hqN | hqST
      · exact hqN.trans (hu.2 (mem_insert _ _))
      · exact hu.2 (mem_insert_of_mem _ hqST)

/-- Failure classification on a single signed Prentice chart.
The zero-shape normal limit lies outside either signed chart. -/
def OrientedFailure {n : ℕ} (x : Fin n → ℝ) (ε : ℝ) : Prop :=
  let F := GenGammaTwoPoint.sampleLogLik x
  ((∀ i j, x i = x j) → ∀ i,
    Tendsto (fun σ : ℝ ↦ F (log (x i), σ, ε)) (𝓝[>] 0) atTop) ∧
  ((∃ i j, x i ≠ x j) →
    (∀ (B : ℝ) (μ σ Q : ℕ → ℝ), (∀ j, 0 < σ j) → (∀ j, 0 < ε * Q j) →
      (∀ j, B ≤ F (μ j, σ j, Q j)) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ m s q, 0 < s ∧ 0 ≤ ε * q ∧
          Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (m, s, q)) ∧
          Tendsto (fun j ↦ F (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (F (m, s, q)))) ∨
        (∃ a m c : ℝ, 0 < a ∧ 0 ≤ c ∧
          Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
          (∀ i, ε * (log (x i) - m) ≤ 0) ∧
          Tendsto (fun j ↦ F (μ (φ j), σ (φ j), Q (φ j))) atTop
            (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
              (if ε * (log (x i) - m) = 0 then c else 0))) / n))))) ∧
    (∀ m s : ℝ, 0 < s → Tendsto (fun q : ℝ ↦ F (m, s, ε * q)) (𝓝[>] 0)
      (𝓝 (F (m, s, 0)))) ∧
    (∀ m d : ℝ, 0 < d → (∀ i, ε * (log (x i) - m) ≤ 0) →
      Tendsto (fun k : ℝ ↦ F (m, d * sqrt k, ε / sqrt k)) (𝓝[>] 0)
        (𝓝 ((∑ i, (-log d + ε * (log (x i) - m) / d - log (x i))) / n))))

private theorem oriented_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {ε : ℝ} (hε : |ε| = 1) : OrientedFailure x ε := by
  let F := GenGammaTwoPoint.sampleLogLik x
  let D := GenGammaTwoPoint.domain
  have hcont := Shape3GenGamma.likelihood_continuous x
  constructor
  · intro hc i
    exact AllFreeGenGamma.constant_concentration hn (log (x i)) ε
      (fun j ↦ by rw [exp_log (hx i), hc j i])
  · intro hne
    refine ⟨?_, ?_, fun m d hd hs ↦ AllFreeGenGamma.held_location_face_path hd ε hε hs⟩
    · intro B μ σ Q hσ hQ hB
      obtain ⟨φ, hφ, hlim⟩ := joint_exhaustion hn hx hne B hσ hB
      refine ⟨φ, hφ, ?_⟩
      rcases hlim with ⟨m, s, q, hs, h⟩ | ⟨δ, a, m, c, hδ, ha, hc, hδQ, hsup, h⟩
      · have hq : Tendsto (fun j ↦ ε * Q (φ j)) atTop (𝓝 (ε * q)) :=
          (((continuous_snd.comp continuous_snd).tendsto (m, s, q)).comp h).const_mul ε
        have hq' : 0 ≤ ε * q := ge_of_tendsto hq (.of_forall fun j ↦ (hQ (φ j)).le)
        have hsD : (m, s, q) ∈ D := hs
        have ht : Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝[D] (m, s, q)) :=
          tendsto_nhdsWithin_iff.mpr ⟨h, .of_forall fun j ↦ hσ (φ j)⟩
        exact Or.inl ⟨m, s, q, hs, hq', h, (hcont (m, s, q) hsD).tendsto.comp ht⟩
      · have heq : δ = ε := by
          have hsq := abs_eq_iff_mul_self_eq.mp (hδ.trans hε.symm)
          have hz : (δ - ε) * (δ + ε) = 0 := by nlinarith only [hsq]
          rcases mul_eq_zero.mp hz with hz | hz
          · exact sub_eq_zero.mp hz
          · have hneg : δ = -ε := by linarith only [hz]
            obtain ⟨j, hj⟩ := (hδQ.eventually (eventually_gt_atTop (0 : ℝ))).exists
            change 0 < δ * Q (φ j) at hj
            rw [hneg, neg_mul] at hj
            exact ((neg_pos.mp hj).not_ge (hQ (φ j)).le).elim
        subst δ
        exact Or.inr ⟨a, m, c, ha, hc, hδQ, hsup, h⟩
    · intro m s hs
      have h0 : Tendsto (fun q : ℝ ↦ q) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
      have hQ : Tendsto (fun q : ℝ ↦ ε * q) (𝓝[>] 0) (𝓝 0) := by
        simpa only [mul_zero] using h0.const_mul ε
      have ht : Tendsto (fun q : ℝ ↦ (m, s, ε * q)) (𝓝[>] 0) (𝓝[D] (m, s, 0)) := by
        refine tendsto_nhdsWithin_iff.mpr ⟨?_, .of_forall fun _ ↦ hs⟩
        rw [nhds_prod_eq, nhds_prod_eq]
        exact tendsto_const_nhds.prodMk (tendsto_const_nhds.prodMk hQ)
      exact (hcont (m, s, 0) (show (m, s, 0) ∈ D from hs)).tendsto.comp ht

/-- The transformed-gamma chart has only the excluded lognormal seam
and the supported upper-cutoff power exterior. Both are reachable,
and constant data have unbounded likelihood. -/
theorem trgamma_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∀ k t a : ℝ, 0 < k → 0 < t →
      GenGammaTwoPoint.sampleLogLik x
        (log a + log k / t, (sqrt k)⁻¹ / t, (sqrt k)⁻¹) =
        TransformedGamma.logLik x k t a) ∧ OrientedFailure x 1 := by
  refine ⟨fun k t a hk ht ↦ ?_, oriented_failure hn hx (by simp)⟩
  have hy : (fun i ↦ exp (1 * log (x i))) = x :=
    funext fun i ↦ by rw [one_mul, exp_log (hx i)]
  have he := signed_chart_likelihood hn x (by simp : |(1 : ℝ)| = 1) (a := a) hk ht
  dsimp only at he
  rw [hy, sub_self, add_zero] at he
  simpa only [signedChart, one_mul] using he

/-- Reciprocity gives the same exhaustion with the supported lower-cutoff
Pareto exterior and the excluded lognormal seam. Constant data have
unbounded likelihood. -/
theorem invtrgamma_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∀ k t a : ℝ, 0 < k → 0 < t →
      GenGammaTwoPoint.sampleLogLik x
        (log a - log k / t, (sqrt k)⁻¹ / t, -(sqrt k)⁻¹) =
        InverseTransformedGamma.logLik x k t a) ∧ OrientedFailure x (-1) := by
  refine ⟨fun k t a hk ht ↦ ?_, oriented_failure hn hx (by simp)⟩
  have hy : (fun i ↦ exp ((-1) * log (x i))) = InverseTransformedGamma.reciprocal x :=
    funext fun i ↦ by rw [neg_one_mul, exp_neg, exp_log (hx i)]; rfl
  have havg : Gamma.avgLog (InverseTransformedGamma.reciprocal x) = -Gamma.avgLog x := by
    simp [Gamma.avgLog, Gamma.avg, InverseTransformedGamma.reciprocal, log_inv,
      Finset.sum_neg_distrib, neg_div]
  have he := signed_chart_likelihood hn x (by simp : |(-1 : ℝ)| = 1) (a := a⁻¹) hk ht
  dsimp only at he
  rw [hy, havg] at he
  simp only [signedChart, neg_one_mul, log_inv, neg_add_rev, neg_neg] at he
  rw [show -(log k / t) + log a = log a - log k / t by ring] at he
  rw [InverseTransformedGamma.logLik_reciprocal, he]
  ring

end
end UnivariateML.GT3GeneralizedGamma
end
