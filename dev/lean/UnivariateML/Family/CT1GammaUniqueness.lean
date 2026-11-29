module

public import UnivariateML.Family.AE8TrGamma
public import UnivariateML.Family.CT1ReplicatedOutlier
public import UnivariateML.Family.GG4InverseTransformedGamma

/-! The joined all-free uniqueness claims, with exact witness paths. -/

@[expose] public section

namespace UnivariateML.CT1GammaUniqueness

open Real Set MeasureTheory

noncomputable section

/-- All-free conditional uniqueness on ordinary samples and on occupied
count strata, with the exact exceptions and pointwise comparison. -/
theorem trgamma_uniqueness :
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ),
      let I := {i : Fin n // 0 < w i}
      let e := Fintype.equivFin I
      let count : Fin (Fintype.card I) → ℕ := fun j ↦ w (e.symm j).1
      ∀ᵐ x : Fin (Fintype.card I) → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik
          (AE5Lomax.expanded count x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∃ a : ℕ, CT1ReplicatedOutlier.TailSeparator a ∧ (∀ a', CT1ReplicatedOutlier.TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      CT1ReplicatedOutlier.ReplicateTests a d m G ∧
      (∀ d' m', CT1ReplicatedOutlier.ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (CT1ReplicatedOutlier.sample t m) k p a +
            Gamma.avgLog (CT1ReplicatedOutlier.sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = CT1ReplicatedOutlier.replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k p a ≤
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k p a ≤
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k₂ p₂ a₂) ∧
        CT1ReplicatedOutlier.replicatedNormal h m < F (h,p₁) ∧ CT1ReplicatedOutlier.replicatedPower h m < F (h,p₁)) ∧
    (∃ h ∈ Ioc (0 : ℝ) 2,
      CT1GammaPath.normalHeight h < CT1GammaPath.powerHeight h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h) k p a = CT1GammaPath.powerHeight h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h) k p a ≤ CT1GammaPath.powerHeight h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h') k p a < CT1GammaPath.powerHeight h') := by
  classical
  refine ⟨AE8TrGamma.trgamma_all_free.2.2.2.2.2, AE8TrGamma.trgamma_all_free.2.2.1, ?_,
    CT1ReplicatedOutlier.replicated_crossing, CT1GammaPath.first_finite_power_equality⟩
  intro n w I e count
  exact AE8TrGamma.trgamma_all_free.2.2.2.1 count (fun j ↦ (e.symm j).2)

/-- All-free conditional uniqueness on ordinary samples and on occupied
count strata, with the exact exceptions and pointwise comparison. -/
theorem invtrgamma_uniqueness :
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ),
      let I := {i : Fin n // 0 < w i}
      let e := Fintype.equivFin I
      let count : Fin (Fintype.card I) → ℕ := fun j ↦ w (e.symm j).1
      ∀ᵐ x : Fin (Fintype.card I) → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik
          (AE5Lomax.expanded count x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∃ a : ℕ, CT1ReplicatedOutlier.TailSeparator a ∧ (∀ a', CT1ReplicatedOutlier.TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      CT1ReplicatedOutlier.ReplicateTests a d m G ∧
      (∀ d' m', CT1ReplicatedOutlier.ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (CT1ReplicatedOutlier.sample t m) k p a +
            Gamma.avgLog (CT1ReplicatedOutlier.sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = CT1ReplicatedOutlier.replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      let y := InverseTransformedGamma.reciprocal (CT1ReplicatedOutlier.sample h m)
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₂ p₂ a₂) ∧
        CT1ReplicatedOutlier.replicatedNormal h m < F (h,p₁) ∧ CT1ReplicatedOutlier.replicatedPower h m < F (h,p₁)) ∧
    (∀ {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i),
      ∃ j : Fin n, (∀ i, x j ≤ x i) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ GG4InverseTransformedGamma.Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
                InverseTransformedGamma.logLik x k t a) ∧
              max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a)) := by
  classical
  refine ⟨AE8TrGamma.invtrgamma_all_free.2.2.2.2.2, AE8TrGamma.invtrgamma_all_free.2.2.1, ?_,
    CT1ReplicatedOutlier.reciprocal_replicated_crossing, fun {_} hn {_} hx ↦ GG4InverseTransformedGamma.all_free_criterion hn hx⟩
  intro n w I e count
  exact AE8TrGamma.invtrgamma_all_free.2.2.2.1 count (fun j ↦ (e.symm j).2)

end
end UnivariateML.CT1GammaUniqueness
end
