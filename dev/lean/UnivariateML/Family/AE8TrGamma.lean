module

public import UnivariateML.Family.AE3TrGamma
public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.Shape3TrGamma
public import UnivariateML.Family.Shape2InvTrGamma
public import UnivariateML.Family.GBTInvTrGamma
public import UnivariateML.Family.AE8TrGammaFaces

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Held-scale transformed gamma and its inverse on expanded count strata.

## Deviations

The joined results cover attainment and uniqueness on the centered
and almost-everywhere branches. They do not assert a finite stationary list.
The all-free joins leave unequal-count two-level nonattainment, cutoff
separation and the exact exceptional ties open. -/

@[expose] public section

open Set MeasureTheory Real Filter Topology

namespace UnivariateML.AE8TrGamma

noncomputable section

private theorem sum_expanded {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE5Lomax.expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _
        (fun j ↦ by simp [AE5Lomax.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem weighted_eq {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (ε : ℝ) (p : AE3TrGamma.Parameters) (hn : 0 < Fintype.card (Σ i, Fin (w i))) :
    let y := AE5Lomax.expanded w x
    let N := Fintype.card (Σ i, Fin (w i))
    AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
      (AE3TrGamma.normalizer id) w p x =
      (N : ℝ) * (log p.2.1 - log (Real.Gamma p.1) - Gamma.avgLog y -
        Gamma.avg (fun i ↦ TransformedGamma.loss p.1
          ((ε * p.2.1) * (log (y i) - log p.2.2)))) := by
  dsimp [AE3WeightedChart.likelihood, AE3TrGamma.kernel, AE3TrGamma.normalizer]
  rw [← sum_expanded w x (fun t ↦ log p.2.1 - log (Real.Gamma p.1) +
    (p.1 * ((ε * p.2.1) * (log t - log p.2.2)) - exp ((ε * p.2.1) * (log t - log p.2.2)) - log t))]
  simp only [Gamma.avgLog, Gamma.avg, TransformedGamma.loss,
    Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, nsmul_eq_mul, Fintype.card_fin]
  have hN : (Fintype.card (Σ i, Fin (w i)) : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  field_simp
  ring

private theorem held_ae {n : ℕ} (a ε : ℝ) (ha : 0 < a) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (hε : ε = 1 ∨ ε = -1) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      let y := AE5Lomax.expanded w x
      let L := fun p : ℝ × ℝ ↦ if ε = 1 then TransformedGamma.logLik y p.1 p.2 a
        else InverseTransformedGamma.logLik y p.1 p.2 a
      (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
      ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p := by
  let param : ℝ × ℝ → AE3TrGamma.Parameters := fun z ↦ (z.1, z.2, a)
  have hae :
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support param))
          (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε param)
            (AE3TrGamma.normalizer param) w) x p →
          UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support param))
            (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε param)
              (AE3TrGamma.normalizer param) w) x q → p = q := by
    rcases hε with rfl | rfl
    · exact AE3TrGamma.trgamma_held_scale_ae_unique a w hw
    · exact AE3TrGamma.invtrgamma_held_scale_ae_unique a w hw
  filter_upwards [hae] with x hx hpos hlevels
  obtain ⟨i, j, k, hij, hjk⟩ := hlevels
  have hn : 0 < Fintype.card (Σ i, Fin (w i)) :=
    Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hnR : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by exact_mod_cast hn
  let y := AE5Lomax.expanded w x
  let L := fun p : ℝ × ℝ ↦ if ε = 1 then TransformedGamma.logLik y p.1 p.2 a
    else InverseTransformedGamma.logLik y p.1 p.2 a
  have heq (p : ℝ × ℝ) :
      AE3WeightedChart.likelihood (AE3TrGamma.kernel ε param)
        (AE3TrGamma.normalizer param) w p x =
      (Fintype.card (Σ i, Fin (w i)) : ℝ) * L p := by
    change AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
      (AE3TrGamma.normalizer id) w (p.1, p.2, a) x = _
    rw [weighted_eq w x ε (p.1, p.2, a) hn]
    rcases hε with rfl | rfl
    · simp [L, TransformedGamma.logLik, y]
    · simp only [L, show (-1 : ℝ) ≠ 1 by norm_num, ite_false,
        InverseTransformedGamma.logLik, y]
      congr 3
      funext l
      congr 1
      ring
  have winner (p : ℝ × ℝ) (hp : p ∈ Gamma.domain) (hm : IsMaxOn L Gamma.domain p) :
      UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support param))
        (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε param)
          (AE3TrGamma.normalizer param) w) x p := by
    refine ⟨fun l ↦ ⟨hp.1, hp.2, ha, hpos l⟩, fun q hq ↦ ?_⟩
    rw [heq, heq]
    exact mul_le_mul_of_nonneg_left (hm ⟨(hq i).1, (hq i).2.1⟩) hnR.le
  change (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) → _
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx ⟨i, j, k, hij, hjk⟩ q p
    (winner q hq hqm) (winner p hp hm)⟩

private theorem free_ae {n : ℕ} (ε : ℝ) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (hε : ε = 1 ∨ ε = -1) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let y := AE5Lomax.expanded w x
      let L := fun p : AE3TrGamma.Parameters ↦
        if ε = 1 then TransformedGamma.logLik y p.1 p.2.1 p.2.2
        else InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  have hae :
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id))
          (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
            (AE3TrGamma.normalizer id) w) x p →
          UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id))
            (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
              (AE3TrGamma.normalizer id) w) x q → p = q := by
    rcases hε with rfl | rfl
    · exact AE3TrGamma.trgamma_all_free_ae_unique w hw
    · exact AE3TrGamma.invtrgamma_all_free_ae_unique w hw
  filter_upwards [hae] with x hx hpos hlevels
  obtain ⟨i, j, k, hij, hjk⟩ := hlevels
  have hn : 0 < Fintype.card (Σ i, Fin (w i)) :=
    Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hnR : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by exact_mod_cast hn
  let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
  let y := AE5Lomax.expanded w x
  let L := fun p : AE3TrGamma.Parameters ↦
    if ε = 1 then TransformedGamma.logLik y p.1 p.2.1 p.2.2
    else InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
  have heq (p : AE3TrGamma.Parameters) :
      AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
        (AE3TrGamma.normalizer id) w p x =
      (Fintype.card (Σ i, Fin (w i)) : ℝ) * L p := by
    rw [weighted_eq w x ε p hn]
    rcases hε with rfl | rfl
    · simp [L, TransformedGamma.logLik, y]
    · simp only [L, show (-1 : ℝ) ≠ 1 by norm_num, ite_false,
        InverseTransformedGamma.logLik, y]
      congr 3
      funext l
      congr 1
      ring
  have winner (p : AE3TrGamma.Parameters) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id))
        (AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
          (AE3TrGamma.normalizer id) w) x p := by
    refine ⟨fun l ↦ ⟨hp.1, hp.2.1, hp.2.2, hpos l⟩, fun q hq ↦ ?_⟩
    rw [heq, heq]
    exact mul_le_mul_of_nonneg_left (hm ⟨(hq i).1, (hq i).2.1, (hq i).2.2.1⟩)
      hnR.le
  change (∃ p ∈ D, IsMaxOn L D p) → _
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx ⟨i, j, k, hij, hjk⟩ q p
    (winner q hq hqm) (winner p hp hm)⟩

private theorem normal_face_ae {n : ℕ} (ε : ℝ) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (hε : ε = 1 ∨ ε = -1) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let y := AE5Lomax.expanded w x
      let L := fun p : AE3TrGamma.Parameters ↦
        if ε = 1 then TransformedGamma.logLik y p.1 p.2.1 p.2.2
        else InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
      ∀ p ∈ D, IsMaxOn L D p →
        ∀ (μ σ : ℝ), 0 < σ →
          Gamma.avg (fun i ↦ AE8TrGammaFaces.normalDensity ((μ, σ), y i)) < L p := by
  have hε0 : ε ≠ 0 := by rcases hε with rfl | rfl <;> norm_num
  filter_upwards [AE8TrGammaFaces.finite_normal_height_ne ε hε0 w hw]
    with x hx hpos hlevels
  obtain ⟨i, j, k, hij, hjk⟩ := hlevels
  let m := Fintype.card (Σ i, Fin (w i))
  have hn : 0 < m := Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hw i⟩⟩⟩
  have hnR : (0 : ℝ) < m := by exact_mod_cast hn
  let y := AE5Lomax.expanded w x
  let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
  let L := fun p : AE3TrGamma.Parameters ↦
    if ε = 1 then TransformedGamma.logLik y p.1 p.2.1 p.2.2
    else InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
  let N := fun q : ℝ × ℝ ↦ Gamma.avg (fun l ↦ AE8TrGammaFaces.normalDensity (q, y l))
  let W := AE3WeightedChart.likelihood (fun z ↦ AE3TrGamma.normalizer id z.1 +
    AE3TrGamma.kernel ε id z) (fun _ ↦ 0) w
  let B := AE3WeightedChart.likelihood AE8TrGammaFaces.normalDensity (fun _ ↦ 0) w
  have hN (q : ℝ × ℝ) : B q x = (m : ℝ) * N q := by
    simp only [N, Gamma.avg, B, AE3WeightedChart.likelihood, zero_add]
    change _ = (m : ℝ) * ((∑ l, AE8TrGammaFaces.normalDensity (q, y l)) / (m : ℝ))
    rw [mul_div_cancel₀ _ hnR.ne']
    exact (sum_expanded w x (fun t ↦ AE8TrGammaFaces.normalDensity (q, t))).symm
  have hL (p : AE3TrGamma.Parameters) : W p x = (m : ℝ) * L p := by
    have he : W p x = AE3WeightedChart.likelihood (AE3TrGamma.kernel ε id)
        (AE3TrGamma.normalizer id) w p x := by
      simp only [W, AE3WeightedChart.likelihood, zero_add]
    rw [he, weighted_eq w x ε p hn]
    rcases hε with rfl | rfl
    · simp [L, TransformedGamma.logLik, y, m]
    · simp only [L, show (-1 : ℝ) ≠ 1 by norm_num, ite_false,
        InverseTransformedGamma.logLik, y]
      congr 3
      funext l
      congr 1
      ring
  change ∀ p ∈ D, IsMaxOn L D p → ∀ μ σ, 0 < σ → N (μ, σ) < L p
  intro p hp hm μ σ hσ
  have hb (q : ℝ × ℝ) (hq : 0 < q.2) : N q ≤ L p := by
    rcases hε with rfl | rfl
    · apply le_of_tendsto (AllFreeTransformedGamma.lognormal_path hn y q.1 hq)
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with j hj
      have hj' : (0 : ℝ) < j := by exact_mod_cast hj
      have hD : ((j : ℝ), 1 / (q.2 * sqrt (j : ℝ)),
          exp (q.1 - log (j : ℝ) * (q.2 * sqrt (j : ℝ)))) ∈ D :=
        ⟨hj', one_div_pos.mpr (mul_pos hq (sqrt_pos.mpr hj')), exp_pos _⟩
      simpa [L] using (isMaxOn_iff.mp hm) _ hD
    · apply le_of_tendsto (AllFreeTransformedGamma.inverse_lognormal_path hn y q.1 hq)
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with j hj
      have hj' : (0 : ℝ) < j := by exact_mod_cast hj
      have hD : ((j : ℝ), 1 / (q.2 * sqrt (j : ℝ)),
          (exp (-q.1 - log (j : ℝ) * (q.2 * sqrt (j : ℝ))))⁻¹) ∈ D :=
        ⟨hj', one_div_pos.mpr (mul_pos hq (sqrt_pos.mpr hj')), inv_pos.mpr (exp_pos _)⟩
      simpa only [L, show (-1 : ℝ) ≠ 1 by norm_num, ite_false] using
        (isMaxOn_iff.mp hm) _ hD
  apply lt_of_le_of_ne (hb (μ, σ) hσ)
  intro he
  have hwp : UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id)) W x p := by
    refine ⟨fun l ↦ ⟨hp.1, hp.2.1, hp.2.2, hpos l⟩, fun q hq ↦ ?_⟩
    rw [hL, hL]
    exact mul_le_mul_of_nonneg_left (hm ⟨(hq i).1, (hq i).2.1, (hq i).2.2.1⟩) hnR.le
  have hwq : UniqueAE.Winner (AE3WeightedChart.domain AE8TrGammaFaces.normalSupport) B x
      (μ, σ) := by
    refine ⟨fun l ↦ ⟨hσ, hpos l⟩, fun q hq ↦ ?_⟩
    rw [hN, hN, he]
    exact mul_le_mul_of_nonneg_left (hb q (hq i).1) hnR.le
  apply hx ⟨i, j, k, hij, hjk⟩ p (μ, σ) hwp hwq
  change W p x = B (μ, σ) x
  rw [hL, hN, he]

private theorem ae_distinct {n : ℕ} {i j : Fin n} (hij : i ≠ j) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
  classical
  let f : (Fin n → ℝ) →L[ℝ] ℝ :=
    (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj j
  have hker : LinearMap.ker f.toLinearMap ≠ ⊤ := by
    intro he
    let e : Fin n → ℝ := Pi.single i 1
    have hm : e ∈ LinearMap.ker f.toLinearMap := by simp [he]
    have hz := LinearMap.mem_ker.mp hm
    change e i - e j = 0 at hz
    simp [e, Pi.single_eq_of_ne hij.symm] at hz
  rw [ae_iff]
  have hs : {x : Fin n → ℝ | ¬ x i ≠ x j} = (LinearMap.ker f.toLinearMap : Set _) := by
    ext x
    simp [f, sub_eq_zero]
  rw [hs]
  exact Measure.addHaar_submodule volume _ hker

private theorem ordinary_three_levels {n : ℕ} (hn : 3 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∃ i j k, x i < x j ∧ x j < x k := by
  let i : Fin n := ⟨0, by omega⟩
  let j : Fin n := ⟨1, by omega⟩
  let k : Fin n := ⟨2, by omega⟩
  have hij : i ≠ j := by intro h; have := congrArg Fin.val h; simp [i, j] at this
  have hik : i ≠ k := by intro h; have := congrArg Fin.val h; simp [i, k] at this
  have hjk : j ≠ k := by intro h; have := congrArg Fin.val h; simp [j, k] at this
  filter_upwards [ae_distinct hij, ae_distinct hik, ae_distinct hjk] with x h₁ h₂ h₃
  rcases lt_or_gt_of_ne h₁ with h₁ | h₁ <;>
    rcases lt_or_gt_of_ne h₂ with h₂ | h₂ <;>
    rcases lt_or_gt_of_ne h₃ with h₃ | h₃
  all_goals first
    | exact ⟨i, j, k, h₁, h₃⟩
    | exact ⟨i, k, j, h₂, h₃⟩
    | exact ⟨j, i, k, h₁, h₂⟩
    | exact ⟨j, k, i, h₃, h₂⟩
    | exact ⟨k, i, j, h₂, h₁⟩
    | exact ⟨k, j, i, h₃, h₁⟩

private theorem ordinary_ae {n : ℕ} (hn : 3 ≤ n) (ε : ℝ) (hε : ε = 1 ∨ ε = -1) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦
        if ε = 1 then TransformedGamma.logLik x p.1 p.2.1 p.2.2
        else InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  let w : Fin n → ℕ := fun _ ↦ 1
  filter_upwards [free_ae ε w (fun _ ↦ Nat.zero_lt_one) hε, ordinary_three_levels hn]
    with x hx hlevels hpos
  have h := hx hpos hlevels
  have hN : Fintype.card (Σ _ : Fin n, Fin 1) = n := by simp [Fintype.card_sigma]
  have hmean (f : ℝ → ℝ) :
      Gamma.avg (fun i ↦ f (AE5Lomax.expanded w x i)) = Gamma.avg (fun i ↦ f (x i)) := by
    rw [Gamma.avg, Gamma.avg, sum_expanded]
    simp [w, hN]
  have htr (p : AE3TrGamma.Parameters) :
      TransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2 =
        TransformedGamma.logLik x p.1 p.2.1 p.2.2 := by
    simp only [TransformedGamma.logLik, Gamma.avgLog, hmean log]
    rw [hmean (fun t ↦ TransformedGamma.loss p.1 (p.2.1 * (log t - log p.2.2)))]
  have hinv (p : AE3TrGamma.Parameters) :
      InverseTransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2 =
        InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2 := by
    simp only [InverseTransformedGamma.logLik, Gamma.avgLog, hmean log]
    rw [hmean (fun t ↦ TransformedGamma.loss p.1 (p.2.1 * (log p.2.2 - log t)))]
  simpa only [htr, hinv] using h

/-- The exact held-scale attainment criterion, the centered singleton and
almost-everywhere uniqueness on each positive count stratum. -/
theorem trgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≥ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log (x i) - log a) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ TransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i, x i ≤ a) → ∀ d > 0,
      let B := log d - Gamma.avgLog x + d * Gamma.avg (fun i ↦ log (x i) - log a) -
        Gamma.avg (fun i ↦ if x i = a then 1 else 0)
      ∃ k > 0, ∃ t > 0, B < TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) := by
  refine ⟨fun x hn hx ↦ ⟨Shape3TrGamma.held_scale_attains_iff hn hx ha,
    Shape2TrGamma.held_scale_centered_mle hn hx ha⟩,
    fun x hn hx _ ht ↦ TransformedGamma.heldScalePower hn hx ha ht,
    fun x hn hx hside d hd ↦ ((Shape3TrGamma.held_scale_trace_and_concentration hn hx ha).2
      hside d hd).2, ?_⟩
  intro n w hw
  simpa using held_ae a 1 ha w hw (Or.inl rfl)

/-- The reciprocal held-scale attainment criterion, the centered singleton
and almost-everywhere uniqueness on each positive count stratum. -/
theorem invtrgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≤ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log a - log (x i)) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i, a ≤ x i) → ∀ d > 0,
      let B := log d - Gamma.avgLog x + d * Gamma.avg (fun i ↦ log a - log (x i)) -
        Gamma.avg (fun i ↦ if x i = a then 1 else 0)
      ∃ k > 0, ∃ t > 0, B < InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦
          InverseTransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) := by
  refine ⟨fun x hn hx ↦ ⟨Shape3TrGamma.inverse_held_scale_attains_iff hn hx ha,
    Shape2InvTrGamma.held_scale_centered_mle hn hx ha⟩,
    fun x hn hx _ ht ↦ InverseTransformedGamma.heldScalePower hn hx ha ht,
    fun x hn hx hside d hd ↦ ((Shape3TrGamma.inverse_held_scale_trace_and_concentration hn hx ha).2
      hside d hd).2, ?_⟩
  intro n w hw
  simpa only [show (-1 : ℝ) ≠ 1 by norm_num, ite_false] using
    held_ae a (-1) ha w hw (Or.inr rfl)

private theorem signed_density_eq {k t a x : ℝ} (hk : 0 < k) (ht : 0 < t) :
    let Q := (sqrt k)⁻¹
    let z := t * (log x - log a)
    GenGammaTwoPoint.logDensity (log a + log k / t) (Q / t) Q (log x) =
      log t - log (Real.Gamma k) - TransformedGamma.loss k z := by
  dsimp only
  have hQ : 0 < (sqrt k)⁻¹ := inv_pos.mpr (sqrt_pos.mpr hk)
  have hshape : 1 / ((sqrt k)⁻¹)^2 = k := by
    rw [inv_pow, one_div, inv_inv, sq_sqrt hk.le]
  have hpow : (sqrt k)⁻¹ / ((sqrt k)⁻¹ / t) = t := by
    field_simp [hQ.ne', ht.ne']
  have hz : t * (log x - (log a + log k / t)) = t * (log x - log a) - log k := by
    field_simp [ht.ne']
    ring
  simp only [GenGammaTwoPoint.logDensity, hQ.ne', ite_false, hshape, abs_of_pos hQ, hpow,
    hz, exp_sub, exp_log hk, TransformedGamma.loss]
  field_simp [hk.ne']
  ring

private theorem signed_sample_eq {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {k t a : ℝ} (hk : 0 < k) (ht : 0 < t) :
    let Q := (sqrt k)⁻¹
    GenGammaTwoPoint.sampleLogLik x (log a + log k / t, Q / t, Q) =
      TransformedGamma.logLik x k t a := by
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp only [GenGammaTwoPoint.sampleLogLik, signed_density_eq hk ht, TransformedGamma.logLik,
    Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  field_simp
  ring

private theorem balanced_avg {n m : ℕ} (hm : 0 < m) (e : Fin n ≃ Fin 2 × Fin m)
    {x : Fin n → ℝ} {a b : ℝ} (hx : ∀ i, x i = if (e i).1 = 0 then a else b)
    (f : ℝ → ℝ) :
    Gamma.avg (fun i ↦ f (x i)) = (f a + f b) / 2 := by
  let F : Fin 2 × Fin m → ℝ := fun j ↦ f (if j.1 = 0 then a else b)
  have hn : n = 2 * m := by simpa using Fintype.card_congr e
  simp only [Gamma.avg, hx]
  change (∑ i, F (e i)) / n = _
  rw [e.sum_comp F, Fintype.sum_prod_type]
  simp [F, Fin.sum_univ_two, hn]
  have hmR : (m : ℝ) ≠ 0 := by exact_mod_cast hm.ne'
  field_simp

private theorem balanced_nonattainment {n m : ℕ} (hm : 0 < m) (e : Fin n ≃ Fin 2 × Fin m)
    {x : Fin n → ℝ} {a b : ℝ} (ha : 0 < a) (hab : a < b)
    (hx : ∀ i, x i = if (e i).1 = 0 then a else b) :
    ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
      TransformedGamma.logLik x k' t' s' ≤ TransformedGamma.logLik x k t s := by
  rintro ⟨k, hk, t, ht, s, _, hmax⟩
  have hn : 0 < n := Nat.zero_lt_of_lt (e.symm (0, ⟨0, hm⟩)).isLt
  let d := (log b - log a) / 2
  let c := (log a + log b) / 2
  have hd : 0 < d := by dsimp [d]; linarith [log_lt_log ha hab]
  let Q := (sqrt k)⁻¹
  have hQ : 0 < Q := inv_pos.mpr (sqrt_pos.mpr hk)
  have hfit : TransformedGamma.logLik x k t s < -1 - log d - c := by
    rw [← signed_sample_eq hn x (a := s) hk ht]
    exact (GenGammaTwoPoint.balanced_sample_noMLE hm e ha hab hx).2.1
      (log s + log k / t, Q / t, Q) (div_pos hQ ht)
  have hall (i : Fin n) : 0 < x i ∧ x i ≤ b := by
    rw [hx]
    split <;> simp [ha, hab.le, ha.trans hab]
  have hpath := AllFreeTransformedGamma.power_path (inv_pos.mpr hd) (ha.trans hab) hall
  have hmean : Gamma.avgLog x = c := balanced_avg hm e hx log
  have hz : Gamma.avg (fun i ↦ d⁻¹ * (log (x i) - log b)) = -1 := by
    rw [balanced_avg hm e hx (fun v ↦ d⁻¹ * (log v - log b))]
    have he : log a - log b = -(2 * d) := by dsimp [d]; ring
    rw [he, sub_self]
    field_simp [hd.ne']
    ring
  rw [hmean, hz, log_inv, show -log d - c + -1 = -1 - log d - c by ring] at hpath
  obtain ⟨q, hq, hbetter⟩ := (eventually_mem_nhdsWithin.and
    (hpath.eventually (eventually_gt_nhds hfit))).exists
  exact hbetter.not_ge (hmax _ (mul_pos (inv_pos.mpr hd) hq) _
    (inv_pos.mpr hq) _ (exp_pos _))

private theorem inverse_balanced_nonattainment {n m : ℕ} (hm : 0 < m)
    (e : Fin n ≃ Fin 2 × Fin m) {x : Fin n → ℝ} {a b : ℝ} (ha : 0 < a) (hab : a < b)
    (hx : ∀ i, x i = if (e i).1 = 0 then a else b) :
    ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
      InverseTransformedGamma.logLik x k' t' s' ≤
        InverseTransformedGamma.logLik x k t s := by
  let r : Fin 2 ≃ Fin 2 := Equiv.swap 0 1
  let e' := e.trans (Equiv.prodCongr r (Equiv.refl (Fin m)))
  let y := InverseTransformedGamma.reciprocal x
  have hy (i : Fin n) : y i = if (e' i).1 = 0 then b⁻¹ else a⁻¹ := by
    dsimp [y, InverseTransformedGamma.reciprocal, e']
    rw [hx]
    have h : (e i).1 = 0 ∨ (e i).1 = 1 := by omega
    rcases h with h | h <;> simp [r, h]
  rintro ⟨k, hk, t, ht, s, hs, hmax⟩
  apply balanced_nonattainment hm e' (inv_pos.mpr (ha.trans hab))
    ((inv_lt_inv₀ (ha.trans hab) ha).mpr hab) hy
  refine ⟨k, hk, t, ht, s⁻¹, inv_pos.mpr hs, fun k' hk' t' ht' s' hs' ↦ ?_⟩
  have h := hmax k' hk' t' ht' s'⁻¹ (inv_pos.mpr hs')
  rw [InverseTransformedGamma.logLik_reciprocal, InverseTransformedGamma.logLik_reciprocal,
    inv_inv, add_le_add_iff_right] at h
  exact h

private theorem ordinary_small_cases {n : ℕ} (hn : 0 < n) (h2 : n ≤ 2)
    (x : Fin n → ℝ) :
    (∀ i j, x i = x j) ∨
      ∃ e : Fin n ≃ Fin 2 × Fin 1, ∃ a b : ℝ, a < b ∧
        (∃ i, x i = a) ∧ (∀ i, x i = if (e i).1 = 0 then a else b) := by
  interval_cases n
  · left
    intro i j
    rw [Subsingleton.elim i j]
  · let e : Fin 2 ≃ Fin 2 × Fin 1 :=
      ⟨fun i ↦ (i, 0), Prod.fst, fun _ ↦ rfl,
        fun q ↦ Prod.ext rfl (Subsingleton.elim _ _)⟩
    rcases lt_trichotomy (x 0) (x 1) with hl | he | hg
    · right
      refine ⟨e, x 0, x 1, hl, ⟨0, rfl⟩, fun i ↦ ?_⟩
      fin_cases i <;> simp [e]
    · left
      intro i j
      fin_cases i <;> fin_cases j <;> simp [he]
    · right
      let e' := (Equiv.swap (0 : Fin 2) 1).trans e
      refine ⟨e', x 1, x 0, hg, ⟨1, rfl⟩, fun i ↦ ?_⟩
      fin_cases i <;> simp [e', e]

/-- Finite attainment is equivalent to reaching both faces, with an unbounded
constant branch and a physical almost-everywhere singleton on three levels. -/
theorem trgamma_all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ j : Fin n, (∀ i, log (x i) ≤ log (x j)) →
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
          ∃ k > 0, ∃ t > 0, ∃ a > 0, max N P ≤ TransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a)) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
        TransformedGamma.logLik x k' t' s' ≤ TransformedGamma.logLik x k t s) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik
          (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let y := AE5Lomax.expanded w x
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik y p.1 p.2.1 p.2.2
        ∀ p ∈ D, IsMaxOn L D p →
          ∀ (μ σ : ℝ), 0 < σ →
            Gamma.avg (fun i ↦ AE8TrGammaFaces.normalDensity ((μ, σ), y i)) < L p) ∧
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx j hj ↦ GBTTrGamma.attainment_witness_criterion hn hx j hj,
    fun hm e _ _ _ ha hab hx ↦ balanced_nonattainment hm e ha hab hx, ?_, ?_, ?_, ?_⟩
  · intro n x hn h2 hx
    rcases ordinary_small_cases hn h2 x with h | ⟨e, a, b, hab, ⟨i, hi⟩, he⟩
    · let j : Fin n := ⟨0, hn⟩
      have hj (i : Fin n) : log (x i) ≤ log (x j) := by
        rw [h i j]
      rintro ⟨k, hk, t, ht, a, ha, hm⟩
      obtain ⟨k', hk', t', ht', a', ha', hbetter⟩ :=
        (GBTTrGamma.attainment_witness_criterion hn hx j hj).2 h
          (TransformedGamma.logLik x k t a)
      exact hbetter.not_ge (hm k' hk' t' ht' a' ha')
    · exact balanced_nonattainment Nat.zero_lt_one e (hi ▸ hx i) hab he
  · intro n w hw
    simpa using free_ae 1 w hw (Or.inl rfl)
  · intro n w hw
    simpa using
      normal_face_ae 1 w hw (Or.inl rfl)
  · intro n hn
    simpa using ordinary_ae hn 1 (Or.inl rfl)

/-- Finite attainment is equivalent to reaching both faces, with an unbounded
constant branch and a physical almost-everywhere singleton on three levels. -/
theorem invtrgamma_all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ j : Fin n, (∀ i, x j ≤ x i) →
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
          ∃ k > 0, ∃ t > 0, ∃ a > 0, max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a)) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
        InverseTransformedGamma.logLik x k' t' s' ≤ InverseTransformedGamma.logLik x k t s) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik
          (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let y := AE5Lomax.expanded w x
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
        ∀ p ∈ D, IsMaxOn L D p →
          ∀ (μ σ : ℝ), 0 < σ →
            Gamma.avg (fun i ↦ AE8TrGammaFaces.normalDensity ((μ, σ), y i)) < L p) ∧
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx j hj ↦ GBTInvTrGamma.attainment_witness_criterion hn hx j hj,
    fun hm e _ _ _ ha hab hx ↦ inverse_balanced_nonattainment hm e ha hab hx, ?_, ?_, ?_, ?_⟩
  · intro n x hn h2 hx
    rcases ordinary_small_cases hn h2 x with h | ⟨e, a, b, hab, ⟨i, hi⟩, he⟩
    · let j : Fin n := ⟨0, hn⟩
      have hj (i : Fin n) : x j ≤ x i := by
        rw [h i j]
      rintro ⟨k, hk, t, ht, a, ha, hm⟩
      obtain ⟨k', hk', t', ht', a', ha', hbetter⟩ :=
        (GBTInvTrGamma.attainment_witness_criterion hn hx j hj).2 h
          (InverseTransformedGamma.logLik x k t a)
      exact hbetter.not_ge (hm k' hk' t' ht' a' ha')
    · exact inverse_balanced_nonattainment Nat.zero_lt_one e (hi ▸ hx i) hab he
  · intro n w hw
    simpa only [show (-1 : ℝ) ≠ 1 by norm_num, ite_false] using free_ae (-1) w hw (Or.inr rfl)
  · intro n w hw
    simpa only [show (-1 : ℝ) ≠ 1 by norm_num, ite_false] using
      normal_face_ae (-1) w hw (Or.inr rfl)
  · intro n hn
    simpa only [show (-1 : ℝ) ≠ 1 by norm_num, ite_false] using
      ordinary_ae hn (-1) (Or.inr rfl)

end

end UnivariateML.AE8TrGamma

end
