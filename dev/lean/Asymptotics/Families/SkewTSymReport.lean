module

public import Asymptotics.Families.SkewTSymFit

set_option linter.style.header false

/-! # Mixed rates of the direct skew-t parameters at symmetry

At standard normal truth, remove the linear scale adjustment and apply
the inverse cubic skew-normal chart. The resulting slant, location
and scale limits depend on one signed cube root. The direct report
retains reciprocal degrees of freedom and any accompanying statistics.

## Deviations

A joint limit in the centred coordinates is the input. No optimality
assumption is needed for this transformation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (N V)
open Singular.SkewNormal (truth truthAt truthAt_standard sixthScale sixthScale_square
  directScale directScale_continuous directLimitMap directLimitMap_continuous tOfGamma b
  inverseTriangular inverseTriangular_uniform inverseTriangular_agree)
open SkewTFace (reported)

noncomputable section
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
  {m : EstimatorSequence Ω V}

def mixed (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : V :=
  let q := (reported m).estimate n ω
  WithLp.toLp 2 ![sixthScale n * q 0, (n : ℝ) ^ (1/3 : ℝ) * (q 1 - 1),
    sixthScale n * q 2, sqrt n * q 3]

def mixedLimit (v : V) : V :=
  let T := tOfGamma (v 2)
  WithLp.toLp 2 ![-T, T ^ 2 / 2, T / b, v 3]

def adjusted (v : V) : N := WithLp.toLp 2 ![v 0, v 1 - v 3, v 2]

theorem continuous_adjusted : Continuous adjusted := by
  unfold adjusted
  fun_prop

theorem adjusted_error (n : ℕ) (r : V) :
    adjusted (sqrt (n : ℝ) • (r - 0)) = sqrt (n : ℝ) • (ctr r - truthAt 0 1) := by
  ext i
  fin_cases i <;> simp [adjusted, ctr, truthAt]
  ring

theorem triangular_agree (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    inverseTriangular 1 n (adjusted (rootNError (centered m).estimate 0 n ω)) =
      directScale n (nuisance ((reported m).estimate n ω) - truth) := by
  rw [rootNError, adjusted_error, inverseTriangular_agree, truthAt_standard,
    ← nuisance_phys, centered_phys]

def packDirect (p : N) (t : ℝ) : V := WithLp.toLp 2 ![p 0, p 1, p 2, t]

theorem continuous_packDirect : Continuous (fun y : N × ℝ ↦ packDirect y.1 y.2) := by
  unfold packDirect
  fun_prop

theorem packDirect_agree (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    packDirect (directScale n (nuisance ((reported m).estimate n ω) - truth))
      (rootNError (centered m).estimate 0 n ω 3) = mixed m n ω := by
  ext i
  fin_cases i <;> simp [packDirect, directScale, truth, sixthScale_square, nuisance,
    rootNError, mixed, centered_last, SkewTFace.reported, SkewTFace.direct]

theorem packDirect_limit (v : V) :
    packDirect (directLimitMap 1 (adjusted v)) (v 3) = mixedLimit v := by
  ext i
  fin_cases i <;> simp [packDirect, directLimitMap, adjusted,
    Singular.SkewNormal.Tshape, mixedLimit]

/-- Preserve the original joint statistic, including scores or likelihood
gains, when reporting the four direct parameters at different rates. -/
theorem joint_mixed {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E]
    [BorelSpace E] [SecondCountableTopology E] {Y : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) Q)
    {f : E → V} (hf : Continuous f)
    (he : ∀ n ω, f (Y n ω) = rootNError (centered m).estimate 0 n ω) :
    TendstoInDistribution (fun n ω ↦ (Y n ω, mixed m n ω)) atTop
      (fun ω ↦ (Z ω, mixedLimit (f (Z ω)))) (fun _ ↦ P) Q := by
  let J : E → E × N := fun y ↦ (y, adjusted (f y))
  have hJ : Continuous J := continuous_id.prodMk (continuous_adjusted.comp hf)
  let g (n : ℕ) (y : E × N) := (y.1, inverseTriangular 1 n y.2)
  let G (y : E × N) := (y.1, directLimitMap 1 y.2)
  have hg : Continuous G :=
    continuous_fst.prodMk ((directLimitMap_continuous _).comp continuous_snd)
  have ha (n : ℕ) : g n ∘ (J ∘ Y n) = fun ω ↦
      (Y n ω, directScale n (nuisance ((reported m).estimate n ω) - truth)) := by
    funext ω
    simp only [g, J, Function.comp_apply, he, triangular_agree]
  have hm (n : ℕ) : AEMeasurable (g n ∘ (J ∘ Y n)) P := by
    rw [ha]
    have hn : Continuous nuisance := by unfold nuisance; fun_prop
    exact (h.forall_aemeasurable n).prodMk ((directScale_continuous n).measurable.comp
      ((hn.measurable.comp ((reported m).measurable_estimate n)).sub_const truth)).aemeasurable
  have hu : ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop, ∀ y : E × N, ‖y‖ ≤ R →
      ‖g n y - G y‖ < ε := by
    intro R ε hε
    filter_upwards [inverseTriangular_uniform 1 R ε hε] with n hn y hy
    simpa [g, G, Prod.norm_def, hε] using hn _ ((norm_snd_le y).trans hy)
  have ht := Chaining.scaled_map_limit (h.continuous_comp hJ) hg hm hu
  let F : E × N → E × V := fun y ↦ (y.1, packDirect y.2 (f y.1 3))
  have hF : Continuous F := continuous_fst.prodMk (continuous_packDirect.comp
    (continuous_snd.prodMk ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).comp
      (hf.comp continuous_fst))))
  refine (ht.continuous_comp hF).congr (fun n ↦ ae_of_all _ fun ω ↦ ?_)
    (ae_of_all _ fun ω ↦ ?_)
  · simp only [ha, Function.comp_apply, F, he, packDirect_agree]
  simp only [G, J, F, Function.comp_apply, packDirect_limit]

theorem mixed_law {Z : Ω' → V}
    (h : TendstoInDistribution (rootNError (centered m).estimate 0) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦ (rootNError (centered m).estimate 0 n ω, mixed m n ω))
      atTop (fun ω ↦ (Z ω, mixedLimit (Z ω))) (fun _ ↦ P) Q :=
  joint_mixed h continuous_id (fun _ _ ↦ rfl)

end
end Asymptotics.SkewTSym
end
