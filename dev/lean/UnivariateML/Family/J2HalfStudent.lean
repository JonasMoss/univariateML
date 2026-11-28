module

public import UnivariateML.Family.AE7Student

@[expose] public section

open Set MeasureTheory
open UnivariateML.AE7Student

namespace UnivariateML.J2HalfStudent

variable {n : ℕ}

/-- Atlas: ht, sigma held, uniqueness. Join the fixed-count almost-everywhere
result and the pointwise one-magnitude decision with endpoint identification
for every sample, including constant samples and ties at the minimum. -/
theorem ht_sigma_joined {s : ℝ} (hs : 0 < s) (j : Fin (n + 1))
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (hk : 0 < k) :
    (∀ᵐ x : Fin (n+1) → ℝ ∂volume, (∀ i, x j ≤ x i) →
      let y := withCenter w (fun i ↦ x (j.succAbove i)) (x j) k
      let D := {p : ℝ × ℝ | (∀ i, p.1 ≤ y i) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → p.1 = x j ∧
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity (x j) s (y i)) < L p) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ), 0 < N → ∀ i, (∀ j, y i ≤ y j) →
      ∀ d : ℝ, (∀ j, y j = y i ∨ y j = y i+d) →
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun j ↦ y j ≠ y i)).card : ℝ)/N
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      Set.Subsingleton {p ∈ D | IsMaxOn L D p} ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 < W*(Q^2-2*Q))) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ) (i : Fin N), (∀ j, y i ≤ y j) →
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      let P := fun v ↦ SkewLSHalfT.likelihood y (y i) v s
      let G := ∏ j, 2 * SkewLSGaussian.φ ((y j-y i)/s)/s
      (∀ p ∈ D, IsMaxOn L D p → p.1 = y i) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ v ≥ 1, (v = 1 ∨ HasDerivAt P 0 v) ∧ G ≤ P v)) := by
  obtain ⟨hae, htwo, hc⟩ := ht_sigma hs j w hw k hk
  refine ⟨hae, htwo, fun y i hi ↦ ⟨?_, hc y i hi⟩⟩
  intro p hp hm
  obtain ⟨a, ha, haMax⟩ :=
    StudentHalf.held_shape_scale_endpoint y i.isLt.pos (zero_lt_one.trans_le hp.2) hs
  have hpMax : IsMaxOn (fun m ↦ SkewLSHalfT.likelihood y m p.2 s)
      {m | ∀ j, m ≤ y j} p.1 := fun m hm' ↦ hm (show (m,p.2) ∈ _ from ⟨hm',hp.2⟩)
  exact ((haMax p.1).mp ⟨hp.1,hpMax⟩).trans (le_antisymm (ha i) (hi a))

end UnivariateML.J2HalfStudent

end
