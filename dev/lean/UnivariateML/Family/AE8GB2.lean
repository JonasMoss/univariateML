module

public import UnivariateML.Family.AE3GB2
public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.GBTFellerPareto
public import UnivariateML.Family.Endpoint2FellerParetoHeld

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Transport of the four-level comparison to the physical positive-excess fit.

## Deviations

The existence scope is actual finite attainment. Face separation and
stationary-component finiteness remain open. The exceptional Burr crossing is in
`BW1Joined.gb2_held_shape1` and `BW1Joined.gb2_held_shape3`. -/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE8GB2

noncomputable section

private theorem chart {n : ℕ} {P : Type*} (m : ℝ) (param : P → AE3GB2.Parameters)
    (w : Fin n → ℕ)
    (h : ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      ∀ p q, UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x p →
        UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x q → p = q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
      let D := {p | 0 < (param p).1 ∧ 0 < (param p).2.1 ∧
        0 < (param p).2.2.1 ∧ 0 < (param p).2.2.2}
      let L := fun p ↦ ShapeFacesFellerPareto.logLikelihood (AE5Lomax.expanded w x) m
        (param p).2.1 (param p).2.2.2 ((param p).2.2.1, (param p).1)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  classical
  filter_upwards [h] with x hx hpos hlevels
  let y := AE5Lomax.expanded w x
  let D := {p | 0 < (param p).1 ∧ 0 < (param p).2.1 ∧
    0 < (param p).2.2.1 ∧ 0 < (param p).2.2.2}
  let L := fun p ↦ ShapeFacesFellerPareto.logLikelihood y m
    (param p).2.1 (param p).2.2.2 ((param p).2.2.1, (param p).1)
  have heq (p : P) (hp : p ∈ D) : L p = AE3GB2.likelihood m param w p x := by
    have hs : 0 < (param p).2.2.2 := hp.2.2.2
    let f := fun t ↦ log (param p).2.1 - log (t - m) -
      Beta.logBeta ((param p).2.2.1, (param p).1) +
      (param p).2.2.1 * (param p).2.1 * log ((t - m) / (param p).2.2.2) -
      ((param p).2.2.1 + (param p).1) *
        log (1 + ((t - m) / (param p).2.2.2) ^ (param p).2.1)
    change ∑ j, f (y j) = _
    calc
      _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
        (Fintype.sum_equiv (Fintype.equivFin _) _ _
          (fun j ↦ by simp [y, AE5Lomax.expanded])).symm
      _ = ∑ i, (w i : ℝ) * f (x i) := by rw [Fintype.sum_sigma]; simp
      _ = _ := by
        unfold AE3GB2.likelihood
        apply Finset.sum_congr rfl
        intro i _
        congr 1
        dsimp [f, ExpSumSeparation.gb2Kernel]
        rw [rpow_def_of_pos (div_pos (sub_pos.mpr (hpos i)) hs),
          log_div (sub_pos.mpr (hpos i)).ne' hs.ne']
        rw [show (log (x i - m) - log (param p).2.2.2) * (param p).2.1 =
          (param p).2.1 * log (x i - m) - (param p).2.1 * log (param p).2.2.2 by ring,
          exp_sub, div_eq_mul_inv, ← exp_neg, neg_mul]
        rw [mul_comm (exp ((param p).2.1 * log (x i - m)))]
        ring
  have winner (p) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x p := by
    refine ⟨⟨hp.1, hp.2.1, hp.2.2.1, hp.2.2.2, hpos⟩, fun q hq ↦ ?_⟩
    have hqD : q ∈ D := ⟨hq.1, hq.2.1, hq.2.2.1, hq.2.2.2.1⟩
    rw [← heq p hp, ← heq q hqD]
    exact hm hqD
  change (∃ p ∈ D, IsMaxOn L D p) → _
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hlevels q p
    (winner q hq hqm) (winner p hp hm)⟩

/-- The physical fit is unique almost everywhere on attaining four-level strata. -/
theorem fpareto_held_min (m : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ l u : ℝ, 0 < l → 0 < u →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (AE3GB2.Parameters) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2}
        let L := fun p : AE3GB2.Parameters ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.2.1 p.2.2.2 (p.2.2.1, p.1)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx hne l u hl hu ↦
    Endpoint2FellerParetoHeld.conditional_power_scale hn hx hl hu hne, ?_⟩
  intro n w hw
  simpa [id] using chart m (id : AE3GB2.Parameters → AE3GB2.Parameters) w
    (AE3GB2.fpareto_held_min_ae_unique m w hw)

/-- The physical fit is unique almost everywhere on attaining four-level strata. -/
theorem fpareto_held_min_shape1 (m u : ℝ) (hu : 0 < u) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ l : ℝ, 0 < l →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.1 p.2.2 (p.2.1, u)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx hne l hl ↦
    Endpoint2FellerParetoHeld.conditional_power_scale hn hx hl hu hne, ?_⟩
  intro n w hw
  simpa [hu] using chart m (fun z : ℝ × ℝ × ℝ ↦ (u, z.1, z.2.1, z.2.2)) w
    (AE3GB2.fpareto_held_min_shape1_ae_unique m u w hw)

/-- The physical fit is unique almost everywhere on attaining four-level strata. -/
theorem fpareto_held_min_shape3 (m l : ℝ) (hl : 0 < l) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ u : ℝ, 0 < u →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.2.1 p.2.2 (l, p.1)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  refine ⟨fun x hn hx hne u hu ↦
    Endpoint2FellerParetoHeld.conditional_power_scale hn hx hl hu hne, ?_⟩
  intro n w hw
  simpa [hl, and_comm, and_left_comm] using
    chart m (fun z : ℝ × ℝ × ℝ ↦ (z.1, z.2.1, l, z.2.2)) w
      (AE3GB2.fpareto_held_min_shape3_ae_unique m l w hw)

/-- The physical fit is unique almost everywhere on attaining four-level strata. -/
theorem gb2_held_shape1 (u : ℝ) (hu : 0 < u) {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.1 (p.2.1, u)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  have h := chart 0 (fun z : ℝ × ℝ × ℝ ↦ (u, z.1, z.2.1, z.2.2)) w
    (AE3GB2.gb2_held_shape1_ae_unique u w hw)
  filter_upwards [h] with x hx hpos hlevels
  have h' := hx hpos hlevels
  dsimp only at h' ⊢
  have he (p : ℝ × ℝ × ℝ) (hs : 0 < p.2.2) :
      ShapeFacesFellerPareto.logLikelihood (AE5Lomax.expanded w x) 0 p.1 p.2.2 (p.2.1, u) =
        Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.1 (p.2.1, u) := by
    have hy (i) : 0 < AE5Lomax.expanded w x i := hpos _
    simpa only [sub_zero] using
      GBTFellerPareto.logLik_positive_excess (μ := 0) hy hs p.1 (p.2.1, u)
  let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
  have hD : {p : ℝ × ℝ × ℝ | 0 < u ∧ 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2} = D := by
    simp [hu, D]
  change (∃ p ∈ D, _) → ∃! p, p ∈ D ∧ _
  rw [hD] at h'
  have equiv (p : ℝ × ℝ × ℝ) (hp : p ∈ D) :
      IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
        (AE5Lomax.expanded w x) 0 q.1 q.2.2 (q.2.1, u)) D p ↔
      IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik
        (AE5Lomax.expanded w x) q.2.2 q.1 (q.2.1, u)) D p := by
    simp only [isMaxOn_iff]
    constructor <;> intro hm q hq
    · simpa only [he p hp.2.2, he q hq.2.2] using hm q hq
    · simpa only [he p hp.2.2, he q hq.2.2] using hm q hq
  rintro ⟨p, hp, hm⟩
  obtain ⟨q, ⟨hq, hqm⟩, huniq⟩ := h' ⟨p, hp, (equiv p hp).2 hm⟩
  exact ⟨q, ⟨hq, (equiv q hq).1 hqm⟩, fun t ⟨ht, htm⟩ ↦
    huniq t ⟨ht, (equiv t ht).2 htm⟩⟩

/-- The physical fit is unique almost everywhere on attaining four-level strata. -/
theorem gb2_held_shape3 (l : ℝ) (hl : 0 < l) {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.2.1 (l, p.1)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  have h := chart 0 (fun z : ℝ × ℝ × ℝ ↦ (z.1, z.2.1, l, z.2.2)) w
    (AE3GB2.gb2_held_shape3_ae_unique l w hw)
  filter_upwards [h] with x hx hpos hlevels
  have h' := hx hpos hlevels
  dsimp only at h' ⊢
  have he (p : ℝ × ℝ × ℝ) (hs : 0 < p.2.2) :
      ShapeFacesFellerPareto.logLikelihood (AE5Lomax.expanded w x) 0 p.2.1 p.2.2 (l, p.1) =
        Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.2.1 (l, p.1) := by
    have hy (i) : 0 < AE5Lomax.expanded w x i := hpos _
    simpa only [sub_zero] using
      GBTFellerPareto.logLik_positive_excess (μ := 0) hy hs p.2.1 (l, p.1)
  let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
  have hD : {p : ℝ × ℝ × ℝ | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < l ∧ 0 < p.2.2} = D := by
    simp [hl, D]
  change (∃ p ∈ D, _) → ∃! p, p ∈ D ∧ _
  rw [hD] at h'
  have equiv (p : ℝ × ℝ × ℝ) (hp : p ∈ D) :
      IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
        (AE5Lomax.expanded w x) 0 q.2.1 q.2.2 (l, q.1)) D p ↔
      IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik
        (AE5Lomax.expanded w x) q.2.2 q.2.1 (l, q.1)) D p := by
    simp only [isMaxOn_iff]
    constructor <;> intro hm q hq
    · simpa only [he p hp.2.2, he q hq.2.2] using hm q hq
    · simpa only [he p hp.2.2, he q hq.2.2] using hm q hq
  rintro ⟨p, hp, hm⟩
  obtain ⟨q, ⟨hq, hqm⟩, huniq⟩ := h' ⟨p, hp, (equiv p hp).2 hm⟩
  exact ⟨q, ⟨hq, (equiv q hq).1 hqm⟩, fun t ⟨ht, htm⟩ ↦
    huniq t ⟨ht, (equiv t ht).2 htm⟩⟩

end

end UnivariateML.AE8GB2

end
