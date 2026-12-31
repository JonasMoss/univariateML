module

public import Asymptotics.Families.FKMLContactRegularVectorCost
public import Asymptotics.Families.FKMLContactLeftVectorLinear

set_option linter.style.header false

/-! # Profiled quadratic cost in the regular FKML contact window, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Vector

variable {t R ε : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw)

theorem shifted_cost_perturbed (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.Perturbed (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
        n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • z))| ≤ ε*(1+n*‖z‖^2) :=
  shifted_cost_of_score_on s Regular.Perturbed (fun _ _ _ _ _ _ h ↦ h) ht hR he
    (score_shift_perturbed s ht hR he)

theorem shifted_cost (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
        n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • z))| ≤ ε*(1+n*‖z‖^2) :=
  shifted_cost_of_score s ht hR he (score_shift s ht hR he)

end Asymptotics.FKMLContact.Vector
