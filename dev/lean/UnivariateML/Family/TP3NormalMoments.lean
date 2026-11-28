module

public import UnivariateML.Family.TwoPiece2Normal

@[expose] public section

namespace UnivariateML.TP3NormalMoments

open Set Real TwoPieceNormal TwoPiece2Normal
variable {n : ℕ}

/-- The complete finite maximizing set with both moments held. A stationary
interval contributes every point at the winning level. Observation joins
are tested by the ordinary derivative, as the likelihood is smooth there. -/
theorem maximizers (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    let f := heldMeanSd x μ σ
    let y := fun (left : Bool) ↦ if left then fun i ↦ -x i else x
    let H := 1 - halfMean^2
    let b := σ / sqrt H
    let z := fun (left : Bool) ↦ (if left then -μ else μ) - halfMean*b
    let C := fun (left : Bool) ↦ halfLogLik (y left) (z left) b -
      ((Finset.univ.filter fun i ↦ y left i = z left).card : ℝ) * (halfMean^2/(8*H^2))
    {w | w ∈ Ioo (0 : ℝ) 1 ∧ IsMaxOn f (Ioo 0 1) w} =
      {w | w ∈ Ioo (0 : ℝ) 1 ∧ deriv f w = 0 ∧
        (∀ left : Bool, (∀ i, z left ≤ y left i) → C left ≤ f w) ∧
        ∀ v ∈ Ioo (0 : ℝ) 1, deriv f v = 0 → f v ≤ f w} := by
  classical
  intro f y H b z C
  have hc := heldMeanSd_criterion x μ hσ
  ext w
  constructor
  · rintro ⟨hw, hm⟩
    have hd := (hm.isLocalMax (Ioo_mem_nhds hw.1 hw.2)).deriv_eq_zero
    refine ⟨hw, hd, ?_, fun _ hv _ ↦ hm hv⟩
    obtain ⟨v, hv, _, hC⟩ := hc.mp ⟨w, hw, hm⟩
    exact fun l hl ↦ (hC l hl).trans (hm hv)
  · rintro ⟨hw, hd, hC, hstat⟩
    obtain ⟨v, hv, hm⟩ := hc.mpr ⟨w, hw, hd, hC⟩
    have hvd := (hm.isLocalMax (Ioo_mem_nhds hv.1 hv.2)).deriv_eq_zero
    exact ⟨hw, fun t ht ↦ (hm ht).trans (hstat v hv hvd)⟩

end UnivariateML.TP3NormalMoments

end
