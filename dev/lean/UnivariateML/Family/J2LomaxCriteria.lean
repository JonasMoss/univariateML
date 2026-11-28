module

public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.Endpoint2ParetoII

@[expose] public section

open Set MeasureTheory
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.J2LomaxCriteria
open Lomax

/-- Atlas: lomax, all free held, criterion. The pointwise criterion on every
compatible sample is joined to the fixed-count almost-everywhere comparison. -/
theorem lomax_criterion_joined :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let L := fun p : ℝ × ℝ ↦ Lomax.logLik y p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {x : Fin n → ℝ}, (∀ i, 0 < x i) →
    ((∃ p ∈ domain, IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain p) ↔
      ∃ u ∈ Ioo 0 (uBar x), psi x u ≤ 0)) :=
  ⟨fun w hw ↦ (AE5Lomax.lomax).1 w hw, fun {_} hn {_} hx ↦ Lomax.exists_max_iff hn hx⟩

/-- Atlas: invpareto, all free held, criterion. The pointwise criterion on every
compatible sample is joined to the fixed-count almost-everywhere comparison. -/
theorem invpareto_criterion_joined :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let z := Transfer.reciprocal y
        let L := fun p : ℝ × ℝ ↦ Transfer.InvPareto.logLik y p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ} {x : Fin n → ℝ}, 0 < n → (∀ i, 0 < x i) →
      let z := Transfer.reciprocal x
      ((∃ p ∈ Lomax.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        Transfer.InvPareto.logLik x q.1 q.2) Lomax.domain p) ↔
        ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0)) :=
  ⟨fun w hw ↦ AE5Lomax.invpareto.1 w hw, fun hn hx ↦ Transfer.InvPareto.exists_max_iff hn hx⟩

/-- Atlas: pareto2, min held, criterion. The pointwise criterion on every
compatible sample is joined to the fixed-count almost-everywhere comparison. -/
theorem pareto2_criterion_joined (m : ℝ) :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let z := Transfer.ParetoII.excess y m
        let L := fun p : ℝ × ℝ ↦ Transfer.ParetoII.logLik y m p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ} {x : Fin n → ℝ}, 0 < n → (∀ i, m ≤ x i) →
      let z := Transfer.ParetoII.excess x m
      ((∃ p ∈ Lomax.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        Transfer.ParetoII.logLik x m q.1 q.2) Lomax.domain p) ↔
        (∀ i, m < x i) ∧ ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0)) :=
  ⟨fun w hw ↦ (AE5Lomax.pareto2 m).1 w hw,
    fun hn hx ↦ Endpoint2ParetoII.held_threshold_criterion hn hx⟩

end UnivariateML.J2LomaxCriteria

end
