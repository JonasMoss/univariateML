module

public import Mathlib.Probability.CentralLimitTheorem
public import Mathlib.Probability.CramerWold
public import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic

set_option linter.style.header false

/-! # Limit laws for regular estimation

Slutsky's theorem is available as
`MeasureTheory.TendstoInDistribution.add_of_tendstoInMeasure_const`.
The vector CLT uses scalar projections, including those of zero variance.
-/

public section

open MeasureTheory ProbabilityTheory Filter RealInnerProductSpace

namespace Asymptotics

variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Finite-variance vector CLT. The centered Gaussian limit is characterized by
the variances of all its linear projections. -/
theorem iid_vector_clt {X : ℕ → Ω → E} {Z : Ω' → E}
    (hind : iIndepFun X P) (hiid : ∀ n, IdentDistrib (X n) (X 0) P P)
    (hZ : HasGaussianLaw Z Q)
    (h₂ : ∀ t : E, MemLp (fun ω ↦ ⟪X 0 ω, t⟫) 2 P)
    (hmean : ∀ t : E, (∫ ω, ⟪X 0 ω, t⟫ ∂P) = 0)
    (hZmean : ∀ t : E, (∫ ω, ⟪Z ω, t⟫ ∂Q) = 0)
    (hvar : ∀ t : E, Var[fun ω ↦ ⟪Z ω, t⟫; Q] = Var[fun ω ↦ ⟪X 0 ω, t⟫; P]) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, X i ω)
      atTop Z (fun _ ↦ P) Q := by
  apply TendstoInDistribution.of_inner hZ.aemeasurable
  · intro n
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hiid i).aemeasurable_fst).const_smul _
  intro t
  let L : E →L[ℝ] ℝ := innerSL ℝ t
  have hL (x : E) : L x = ⟪x, t⟫ := real_inner_comm x t
  have hLm : Measurable L := L.continuous.measurable
  have hG : HasGaussianLaw (L ∘ Z) Q := hZ.map_of_measurable L hLm
  have hY : HasLaw (fun ω ↦ ⟪Z ω, t⟫)
      (gaussianReal 0 Var[fun ω ↦ ⟪X 0 ω, t⟫; P].toNNReal) Q := by
    have he : (L ∘ Z) = (fun ω ↦ ⟪Z ω, t⟫) := funext fun ω ↦ hL _
    refine ⟨?_, ?_⟩
    · rw [← he]
      exact hG.aemeasurable
    · rw [← he, hG.map_eq_gaussianReal, he, hZmean t, hvar t]
  have hproj : Measurable (fun x : E ↦ ⟪x, t⟫) := by fun_prop
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (X := fun n ω ↦ ⟪X n ω, t⟫) hY (h₂ t)
    (hind.comp (fun _ (x : E) ↦ ⟪x, t⟫) (fun _ ↦ hproj))
    (fun n ↦ (hiid n).comp hproj)
  rw [hmean t] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all Q fun _ ↦ rfl)
  simp [inner_smul_left, sum_inner]

end Asymptotics

end
