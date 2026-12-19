module

public import Asymptotics.Families.GenBetaRidgeIndependent
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-! # Independent copies of the Gaussian ridge grid

Read each independent block once for every sign index. This gives a
single Gaussian vector for the comparison theorem. Two entries in
distinct blocks have zero covariance.

## Deviations

The sign index duplicates the observation without applying a sign.
Signs enter in the inequalities defining the excursion event.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {J S : Type} [Fintype J]

def copies (S : Type) (t : J → ℝ) (m : ℕ) :=
  (Measure.pi (fun _ : Fin m ↦ blockLaw t)).map
    (fun w (a : S × Fin m × J) ↦ w a.2.1 a.2.2)

private theorem row_law (t : J → ℝ) (m : ℕ) (i : Fin m) :
    HasLaw (fun w ↦ w i) (blockLaw t) (Measure.pi (fun _ : Fin m ↦ blockLaw t)) :=
  (measurePreserving_eval (fun _ : Fin m ↦ blockLaw t) i).hasLaw

private theorem row_indep (t : J → ℝ) (m : ℕ) :
    iIndepFun (fun (i : Fin m) w ↦ w i) (Measure.pi (fun _ : Fin m ↦ blockLaw t)) :=
  iIndepFun_pi (X := fun _ ↦ id) (fun _ ↦ aemeasurable_id)

instance [Finite S] (t : J → ℝ) (m : ℕ) : IsGaussian (copies S t m) := by
  let := Fintype.ofFinite S
  let F : (Fin m → J → ℝ) →L[ℝ] (S × Fin m × J → ℝ) :=
    .pi (fun a ↦ (ContinuousLinearMap.proj a.2.2 : StrongDual ℝ (J → ℝ)).comp
      (ContinuousLinearMap.proj a.2.1 : (Fin m → J → ℝ) →L[ℝ] (J → ℝ)))
  have h := (row_indep t m).hasGaussianLaw (fun i ↦ (row_law t m i).hasGaussianLaw)
  exact (h.map F).isGaussian_map

private theorem copies_law (t : J → ℝ) (m : ℕ) :
    HasLaw (fun w (a : S × Fin m × J) ↦ w a.2.1 a.2.2)
      (copies S t m) (Measure.pi (fun _ : Fin m ↦ blockLaw t)) := by
  refine ⟨Measurable.aemeasurable ?_, rfl⟩
  exact Measurable.of_eval fun a ↦
    (measurable_pi_apply a.2.2).comp (measurable_pi_apply a.2.1)

private theorem row_mean (t : J → ℝ) (m : ℕ) (i : Fin m) (j : J) :
    (∫ w, w i j ∂Measure.pi (fun _ : Fin m ↦ blockLaw t)) = 0 :=
  ((row_law t m i).integral_comp (f := fun x ↦ x j)
    (measurable_pi_apply j).aestronglyMeasurable).trans (grid_mean _ _)

theorem copies_mean (t : J → ℝ) (m : ℕ) (i : S × Fin m × J) :
    (∫ x, x i ∂copies S t m) = 0 :=
  ((copies_law t m).integral_comp (f := fun x ↦ x i)
    (measurable_pi_apply i).aestronglyMeasurable).symm.trans (row_mean t m i.2.1 i.2.2)

theorem copies_second (t : J → ℝ) (m : ℕ) (i j : S × Fin m × J) :
    (∫ x, x i * x j ∂copies S t m) =
      if i.2.1 = j.2.1 then corr (t j.2.2 - t i.2.2) else 0 := by
  rw [← (copies_law t m).integral_comp (f := fun x ↦ x i * x j)
    ((measurable_pi_apply i).mul (measurable_pi_apply j)).aestronglyMeasurable]
  simp only [Function.comp_apply]
  split
  next h =>
    rw [h]
    refine ((row_law t m j.2.1).integral_comp (f := fun x ↦ x i.2.2 * x j.2.2)
      (by fun_prop)).trans ?_
    simp [blockLaw, grid_second, targetCov, exp_ne_zero]
  next h =>
    have hi : IndepFun (fun w ↦ w i.2.1 i.2.2) (fun w ↦ w j.2.1 j.2.2)
        (Measure.pi (fun _ : Fin m ↦ blockLaw t)) :=
      ((row_indep t m).indepFun h).comp (measurable_pi_apply i.2.2) (measurable_pi_apply j.2.2)
    rw [hi.integral_fun_mul_eq_mul_integral
      ((measurable_pi_apply (X := fun _ : J ↦ ℝ) i.2.2).comp
        (measurable_pi_apply (X := fun _ : Fin m ↦ J → ℝ) i.2.1)).aestronglyMeasurable
      ((measurable_pi_apply (X := fun _ : J ↦ ℝ) j.2.2).comp
        (measurable_pi_apply (X := fun _ : Fin m ↦ J → ℝ) j.2.1)).aestronglyMeasurable,
      row_mean, zero_mul]

theorem copies_prob [Finite S] (t : J → ℝ) (m : ℕ) (σ : S → ℝ) (u : ℝ) :
    (copies S t m).real {x | ∀ i, σ i.1 * x i ≤ u} =
      (Measure.pi (fun _ : Fin m ↦ blockLaw t)).real (noHit (J := J) m σ u) := by
  have hm : MeasurableSet {x : S × Fin m × J → ℝ | ∀ i, σ i.1 * x i ≤ u} := by
    rw [Set.ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ measurableSet_le (by fun_prop) measurable_const
  rw [← (copies_law t m).measureReal_eq hm]
  congr 1
  ext w
  simp only [Set.mem_ofPred_eq, Prod.forall, noHit]
  exact forall_comm

end
end Asymptotics.GenBetaRidge
end
