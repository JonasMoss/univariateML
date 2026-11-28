module

public import UnivariateML.Family.AE3GenGamma
public import UnivariateML.Family.AE5Lomax

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The physical Prentice likelihood, including its normal member.

## Deviations

The held-scale claim omits the two-observation multiplicity
branch. The held-location and all-free claims leave face separation and
finite stationary lists open. -/

@[expose] public section

open Set MeasureTheory Real Filter Topology

namespace UnivariateML.AE8GenGamma

noncomputable section

private theorem chart {n : ℕ} {P : Type*} (param : P → AE3GenGamma.Parameters)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (h : ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain (AE3GenGamma.support param))
        (AE3WeightedChart.likelihood (AE3GenGamma.density param) (fun _ ↦ 0) w) x p →
        UniqueAE.Winner (AE3WeightedChart.domain (AE3GenGamma.support param))
          (AE3WeightedChart.likelihood (AE3GenGamma.density param) (fun _ ↦ 0) w) x q →
        p = q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
      let D := {p | 0 < (param p).2.1}
      let L := fun p ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (param p)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  classical
  filter_upwards [h] with x hx hpos hlevels
  obtain ⟨i, j, k, hij, hjk⟩ := hlevels
  have hn : 0 < Fintype.card (Σ i, Fin (w i)) :=
    Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hnR : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by exact_mod_cast hn
  let D := {p | 0 < (param p).2.1}
  let L := fun p ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (param p)
  have hL (p : P) :
      (Fintype.card (Σ i, Fin (w i)) : ℝ) * L p =
      AE3WeightedChart.likelihood (AE3GenGamma.density param) (fun _ ↦ 0) w p x := by
    dsimp [L, GenGammaTwoPoint.sampleLogLik, AE3WeightedChart.likelihood]
    rw [mul_div_cancel₀ _ hnR.ne']
    simp only [zero_add]
    change ∑ l, AE3GenGamma.density param (p, AE5Lomax.expanded w x l) = _
    calc
      _ = ∑ l : Σ i, Fin (w i), AE3GenGamma.density param (p, x l.1) :=
        (Fintype.sum_equiv (Fintype.equivFin _) _ _
          (fun l ↦ by simp [AE5Lomax.expanded])).symm
      _ = _ := by rw [Fintype.sum_sigma]; simp
  have winner (p : P) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      UniqueAE.Winner (AE3WeightedChart.domain (AE3GenGamma.support param))
        (AE3WeightedChart.likelihood (AE3GenGamma.density param) (fun _ ↦ 0) w) x p := by
    refine ⟨fun l ↦ ⟨hp, hpos l⟩, fun q hq ↦ ?_⟩
    rw [← hL, ← hL]
    exact mul_le_mul_of_nonneg_left (hm (hq i).1) hnR.le
  change (∃ p ∈ D, IsMaxOn L D p) → _
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx ⟨i, j, k, hij, hjk⟩ q p
    (winner q hq hqm) (winner p hp hm)⟩

/-- Three or more positive levels give a singleton almost everywhere whenever
the unrestricted physical likelihood attains. -/
theorem all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i j, x i = x j) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3GenGamma.Parameters := {p | 0 < p.2.1}
        let L := GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨?_, ?_, fun w hw ↦ chart id w hw (AE3GenGamma.all_free_ae_unique w hw)⟩
  · intro n x hn hx hc
    rintro ⟨p, hp, hm⟩
    let i : Fin n := ⟨0, hn⟩
    have ht := AllFreeGenGamma.constant_concentration hn (log (x i)) 0 (x := x)
      (fun j ↦ by rw [exp_log (hx i), hc j i])
    obtain ⟨σ, hσ, hlt⟩ := (eventually_mem_nhdsWithin.and
      (ht.eventually (eventually_gt_atTop (GenGammaTwoPoint.sampleLogLik x p)))).exists
    have hD : (log (x i), σ, 0) ∈ GenGammaTwoPoint.domain := hσ
    exact hlt.not_ge (hm hD)
  · intro n m hm e x a b ha hab hx
    exact (GenGammaTwoPoint.balanced_sample_noMLE hm e ha hab hx).2.2

/-- The held-location physical fit is unique almost everywhere on attaining
three-level strata. The pointwise symmetric result includes the normal seam. -/
theorem held_mu (μ : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
      let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∃ i, log (x i) ≠ μ) ∧
        ∃ p ∈ D,
          ((p.2 = 0 ∧ IsMaxOn (fun s ↦ L (s, 0)) (Ioi 0) p.1) ∨
            (p.2 ≠ 0 ∧ deriv (fun s ↦ L (s, p.2)) p.1 = 0 ∧
              deriv (fun q ↦ L (p.1, q)) p.2 = 0)) ∧
          ∀ ε, |ε| = 1 → ∀ a > 0, (∀ i, ε * (log (x i) - μ) ≤ 0) →
            log a + (∑ i : Fin n, (a * (ε * (log (x i) - μ)) - log (x i))) / n ≤ L p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∃ i, log (x i) ≠ μ) →
      ∀ e : Fin n ≃ Fin n, (∀ i, log (x (e i)) - μ = -(log (x i) - μ)) →
      let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
      let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
      ∃ s > 0, {p ∈ D | IsMaxOn L D p} = {(s, 0)}) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set (ℝ × ℝ) := {p | 0 < p.1}
        let L := fun p : ℝ × ℝ ↦
          GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (μ, p.1, p.2)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) :=
  ⟨fun x hn hx ↦ Shape3GenGamma.held_location_attains_iff hn x hx μ,
    fun x hn h e he ↦ Shape3GenGamma.held_location_symmetric_normal hn x μ h e he,
    fun w hw ↦ chart _ w hw (AE3GenGamma.held_mu_ae_unique μ w hw)⟩

/-- At held location and positive scale a fit always exists, is uniquely normal
at all-contact samples, and is unique almost everywhere on three-level strata. -/
theorem held_mu_sigma (μ σ : ℝ) (hσ : 0 < σ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n →
      let L := fun Q ↦ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q)
      (∃ Q, IsMaxOn L univ Q) ∧
      ((∀ i, log (x i) = μ) → {Q | IsMaxOn L univ Q} = {0})) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! Q, IsMaxOn
          (fun q ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (μ, σ, q))
          univ Q) := by
  refine ⟨fun x hn ↦ ⟨Shape3GenGamma.held_location_scale_attains hn x μ hσ,
    Shape3GenGamma.all_contact_held_location_scale_normal hn x hσ⟩, ?_⟩
  intro n w hw
  filter_upwards [chart _ w hw (AE3GenGamma.held_mu_sigma_ae_unique μ σ w hw)]
    with x hx hpos hlevels
  have h := hx hpos hlevels
  obtain ⟨i, _, _, _, _⟩ := hlevels
  have hn : 0 < Fintype.card (Σ i, Fin (w i)) :=
    Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hD : {p : ℝ | 0 < σ} = univ := by simp [hσ]
  dsimp only at h
  rw [hD] at h
  simpa using h (by simpa using
    Shape3GenGamma.held_location_scale_attains hn (AE5Lomax.expanded w x) μ hσ)

/-- At positive held scale a fit always exists and is unique almost everywhere
on positive three-level strata. -/
theorem held_sigma (σ : ℝ) (hσ : 0 < σ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n →
      ∃ p : ℝ × ℝ, IsMaxOn
        (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (q.1, σ, q.2)) univ p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! p : ℝ × ℝ, IsMaxOn
          (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
            (q.1, σ, q.2)) univ p) := by
  refine ⟨fun x hn ↦ Shape3GenGamma.held_scale_attains hn x hσ, ?_⟩
  intro n w hw
  filter_upwards [chart _ w hw (AE3GenGamma.held_sigma_ae_unique σ w hw)]
    with x hx hpos hlevels
  have h := hx hpos hlevels
  obtain ⟨i, _, _, _, _⟩ := hlevels
  have hn : 0 < Fintype.card (Σ i, Fin (w i)) :=
    Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hD : {p : ℝ × ℝ | 0 < σ} = univ := by simp [hσ]
  dsimp only at h
  rw [hD] at h
  simpa using h (by simpa using
    Shape3GenGamma.held_scale_attains hn (AE5Lomax.expanded w x) hσ)

end

end UnivariateML.AE8GenGamma

end
