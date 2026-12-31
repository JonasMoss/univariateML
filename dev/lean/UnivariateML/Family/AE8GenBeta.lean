module

public import UnivariateML.Family.AE3GenBeta
public import UnivariateML.Family.AE2GenBetaUnit
public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.Endpoint2GeneralizedBeta

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Physical fixed-endpoint beta likelihoods.

## Deviations

Uniqueness is relative to finite attainment. The global height criteria are
`GB3MovingPower.held_scale_criterion` and
`GB3HeldScaleShape2.held_scale_shape2_criterion`. Stationary-power finiteness
and face separation remain open. -/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE8GenBeta

noncomputable section

private theorem chart {n : ℕ} {P : Type*} (s : ℝ) (param : P → AE3GenBeta.Parameters)
    (w : Fin n → ℕ)
    (h : ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain (AE3GenBeta.support s param))
        (AE3WeightedChart.likelihood (AE3GenBeta.kernel s param)
          (AE3GenBeta.normalizer s param) w) x p →
        UniqueAE.Winner (AE3WeightedChart.domain (AE3GenBeta.support s param))
          (AE3WeightedChart.likelihood (AE3GenBeta.kernel s param)
            (AE3GenBeta.normalizer s param) w) x q → p = q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ∈ Ioo 0 s) →
      4 ≤ (Finset.univ.image x).card →
      let D := {p | 0 < (param p).1 ∧ 0 < (param p).2.1 ∧ 0 < (param p).2.2}
      let L := fun p ↦ Endpoint2GeneralizedBeta.logLik (AE5Lomax.expanded w x)
        s (param p).1 (param p).2.1 (param p).2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  classical
  filter_upwards [h] with x hx hpos hlevels
  obtain ⟨i, _⟩ := Finset.card_pos.mp
    (show 0 < (Finset.univ.image x).card by omega)
  obtain ⟨j, _, _⟩ := Finset.mem_image.mp ‹i ∈ Finset.univ.image x›
  have hs : 0 < s := (hpos j).1.trans (hpos j).2
  let D := {p | 0 < (param p).1 ∧ 0 < (param p).2.1 ∧ 0 < (param p).2.2}
  let L := fun p ↦ Endpoint2GeneralizedBeta.logLik (AE5Lomax.expanded w x)
    s (param p).1 (param p).2.1 (param p).2.2
  let W := AE3WeightedChart.likelihood (AE3GenBeta.kernel s param)
    (AE3GenBeta.normalizer s param) w
  have eq_sum (p : P) : L p = W p x := by
    let f := fun t ↦ log (param p).2.2 - log t -
      Beta.logBeta ((param p).1, (param p).2.1) +
      (param p).1 * log ((t / s) ^ (param p).2.2) +
      ((param p).2.1 - 1) * log (1 - (t / s) ^ (param p).2.2)
    change (∑ k, f (AE5Lomax.expanded w x k)) = _
    calc
      _ = ∑ k : Σ i, Fin (w i), f (x k.1) :=
        (Fintype.sum_equiv (Fintype.equivFin _) _ _
          (fun k ↦ by simp [AE5Lomax.expanded])).symm
      _ = ∑ i, (w i : ℝ) * f (x i) := by rw [Fintype.sum_sigma]; simp
      _ = _ := by
        unfold W AE3WeightedChart.likelihood
        apply Finset.sum_congr rfl
        intro k _
        congr 1
        dsimp [f, AE3GenBeta.kernel, AE3GenBeta.normalizer, ExpSumSeparation.genbetaKernel]
        rw [rpow_def_of_pos (div_pos (hpos k).1 hs), log_exp,
          mul_comm (log (x k / s)), log_div (hpos k).1.ne' hs.ne']
        ring
  have winner (p : P) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      UniqueAE.Winner (AE3WeightedChart.domain (AE3GenBeta.support s param)) W x p := by
    refine ⟨fun i ↦ ⟨hp.1, hp.2.1, hp.2.2, (hpos i).1, (hpos i).2⟩, fun q hq ↦ ?_⟩
    rw [← eq_sum, ← eq_sum]
    exact hm ⟨(hq j).1, (hq j).2.1, (hq j).2.2.1⟩
  change (∃ p ∈ D, IsMaxOn L D p) → _
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hlevels q p
    (winner q hq hqm) (winner p hp hm)⟩

/-- Almost every interior sample on each positive count stratum with at
least four levels has at most one physical winner at fixed endpoint. -/
theorem held_scale (s : ℝ) (hs : 0 < s) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, x i ∈ Ioo 0 s) →
      ∀ c > 0,
      let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x s p.1 p.2 c
      ((∃ p ∈ Beta.domain, IsMaxOn L Beta.domain p) ↔ ∃ i j, x i ≠ x j) ∧
        ((∃! p, p ∈ Beta.domain ∧ IsMaxOn L Beta.domain p) ↔ ∃ i j, x i ≠ x j)) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ∈ Ioo 0 s) →
        4 ≤ (Finset.univ.image x).card →
        let D : Set AE3GenBeta.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3GenBeta.Parameters ↦ Endpoint2GeneralizedBeta.logLik
          (AE5Lomax.expanded w x) s p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) :=
  ⟨fun _ hn hx _ hc ↦ Endpoint2GeneralizedBeta.held_scale_power_criterion hn hs hc hx,
    fun w hw ↦ chart s id w (AE3GenBeta.held_scale_ae_unique s w hw)⟩

private theorem unit_ridge {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (s : ℝ)
    (hx : ∀ i, x i ∈ Ioo 0 s) :
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x s p.1 1 p.2
    {p ∈ D | IsMaxOn L D p} =
      {p ∈ D | p.1 * p.2 = (n : ℝ) / ∑ i, (log s - log (x i))} := by
  intro D L
  have hs : 0 < s := (hx ⟨0, hn⟩).1.trans (hx ⟨0, hn⟩).2
  have eq_L (p : ℝ × ℝ) (hp : p ∈ D) :
      L p = AE2GenBetaUnit.likelihood (fun _ ↦ 1) x s p - ∑ i, log (x i) := by
    have hp₁ : 0 < p.1 := hp.1
    have hp₂ : 0 < p.2 := hp.2
    have hB : Beta.normalizer (p.1, 1) = 1 / p.1 := by
      unfold Beta.normalizer
      simp only [Gamma_one, Gamma_add_one hp₁.ne']
      have hg := (Gamma_pos_of_pos hp₁).ne'
      field_simp
    dsimp [L, Endpoint2GeneralizedBeta.logLik, Endpoint2GeneralizedBeta.unitData]
    simp only [Beta.logBeta, hB, log_div one_ne_zero hp₁.ne', log_one, zero_sub,
      sub_neg_eq_add, sub_self, zero_mul, add_zero]
    have aux (i : Fin n) :
        log ((x i / s) ^ p.2) = p.2 * (log (x i) - log s) := by
      rw [rpow_def_of_pos (div_pos (hx i).1 hs), log_exp, mul_comm,
        log_div (hx i).1.ne' hs.ne']
    simp only [aux, log_mul hp₁.ne' hp₂.ne', AE2GenBetaUnit.likelihood,
      AE2GenBetaUnit.logDistance, Nat.cast_one, one_mul]
    rw [Finset.sum_mul, Finset.mul_sum, ← Finset.sum_sub_distrib,
      ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    ring
  have hr := AE2GenBetaUnit.held_scale_unit_ridge (fun _ : Fin n ↦ 1)
    (fun _ ↦ Nat.zero_lt_one) x s (fun i ↦ (hx i).1) (fun i ↦ (hx i).2) hn
  ext p
  change (p ∈ D ∧ IsMaxOn L D p) ↔ _
  by_cases hp : p ∈ D
  · simp only [hp, true_and, mem_ofPred_eq]
    have he : IsMaxOn L D p ↔ IsMaxOn (AE2GenBetaUnit.likelihood (fun _ ↦ 1) x s) D p := by
      simp only [isMaxOn_iff]
      exact forall₂_congr fun q hq ↦ by rw [eq_L q hq, eq_L p hp, sub_le_sub_iff_right]
    rw [he]
    have h := Set.ext_iff.mp hr p
    change (p ∈ D ∧ IsMaxOn (AE2GenBetaUnit.likelihood (fun _ ↦ 1) x s) D p) ↔
      (p ∈ D ∧ p.1 * p.2 = _) at h
    simpa [hp, AE2GenBetaUnit.logDistance] using h
  · simp [hp]

/-- Unit upper shape gives the full rate ridge. Nonunit upper shape gives
an almost-everywhere singleton on attaining interior four-level strata. -/
theorem held_scale_shape2 (s : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, x i ∈ Ioo 0 s) →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x s p.1 1 p.2
      {p ∈ D | IsMaxOn L D p} =
        {p ∈ D | p.1 * p.2 = (n : ℝ) / ∑ i, (log s - log (x i))}) ∧
    (∀ u : ℝ, 0 < u → u ≠ 1 → ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ∈ Ioo 0 s) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2}
        let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik
          (AE5Lomax.expanded w x) s p.1 u p.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx ↦ unit_ridge hn x s hx, ?_⟩
  intro u hu hu1 n w hw
  simpa [hu] using chart s (fun p : ℝ × ℝ ↦ (p.1, u, p.2)) w
    (AE3GenBeta.held_scale_shape2_ae_unique s u hu1 w hw)

/-- At endpoint and upper shape one, the two observations 1/2 and 1/4
give the exact ridge rate in the atlas example. -/
theorem unit_ridge_example :
    let x : Fin 2 → ℝ := ![1 / 2, 1 / 4]
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x 1 p.1 1 p.2
    {p ∈ D | IsMaxOn L D p} =
      {p ∈ D | p.1 * p.2 = 2 / (3 * log 2)} := by
  dsimp only
  have hx (i : Fin 2) : (![1 / 2, 1 / 4] : Fin 2 → ℝ) i ∈ Ioo 0 1 := by
    fin_cases i <;> norm_num
  have hr := unit_ridge (by decide : 0 < 2) _ 1 hx
  have he : (∑ i : Fin 2, (log 1 - log ((![1 / 2, 1 / 4] : Fin 2 → ℝ) i))) =
      3 * log 2 := by
    simp only [log_one, one_div, zero_sub, Finset.sum_neg_distrib, Fin.sum_univ_two, Fin.isValue,
      Matrix.cons_val_zero, log_inv, Matrix.cons_val_one, Matrix.cons_val_fin_one, neg_add_rev,
      neg_neg]
    rw [show (4 : ℝ) = 2 * 2 by norm_num, log_mul (by norm_num) (by norm_num)]
    ring
  simpa only [he, Nat.cast_ofNat] using hr

end

end UnivariateML.AE8GenBeta

end
