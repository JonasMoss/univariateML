module

public import Asymptotics.Families.GenBetaRidgeComparison
import Asymptotics.Families.GenBetaRidgeGridLaw
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Comparing the scan jointly with the bulk score

Add the bulk score as a single extra coordinate. In the Gaussian law
its covariance with every scan coordinate vanishes, so the Gaussian
bounds factor into the scan probability and a standard normal CDF.

## Deviations

The independence is exact for the Gaussian comparison law. On the
empirical side both statistics use the same sample.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

def normalCDF (z : ℝ) := (gaussianReal 0 1).real (Iic z)

theorem normalCDF_continuous : Continuous normalCDF := by
  let : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  apply continuous_iff_continuousAt.mpr
  intro z
  have hi : IntegrableOn (fun _ ↦ (1 : ℝ)) (Iic (z + 1)) (gaussianReal 0 1) :=
    (integrable_const _).integrableOn
  unfold normalCDF
  simpa only [setIntegral_one_eq_measureReal] using
    hi.continuousOn_Iic_primitive_Iic.continuousAt (Iic_mem_nhds (lt_add_one z))

private theorem gaussian_factor {J : Type} [Fintype J] (a : J → ℝ)
    (ha : ∀ j, a j ≠ 0) (σ b : J → ℝ) (z : ℝ) :
    (gridGaussian (Option.elim' 0 a)).real
      {x | x none ≤ z ∧ ∀ j, σ j * x (some j) ≤ b j} =
    (gridGaussian a).real {x | ∀ j, σ j * x j ≤ b j} * normalCDF z := by
  have hm : MeasurableSet {x : J → ℝ | ∀ j, σ j * x j ≤ b j} := by
    rw [Set.ofPred_forall]
    exact MeasurableSet.iInter fun j ↦ measurableSet_le (by fun_prop) measurable_const
  have h := grid_independent (a := Option.elim' 0 a) none rfl some ha
  have hp := grid_project (a := Option.elim' 0 a) (b := a) some (fun _ _ ↦ rfl)
  rw [mul_comm]
  refine Eq.trans ?_ (congrArg₂ (· * ·)
    ((grid_marginal (Option.elim' 0 a) none).measureReal_eq (p := fun x ↦ x ≤ z) measurableSet_Iic)
    (hp.measureReal_eq hm))
  exact (congrArg ENNReal.toReal
    (h.measure_inter_preimage_eq_mul (Iic z) _ measurableSet_Iic hm)).trans ENNReal.toReal_mul

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem bulk_grid (s : IIDSample P (expMeasure 1)) (A : ℝ) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
    ∀ᶠ n : ℕ in atTop, ∀ {J : Type} [Fintype J],
      (Fintype.card J : ℝ) ≤ A * log n * sqrt (log n) →
      ∀ a : J → ℝ, (∀ j, a j ∈ powers n) → ∀ σ : J → ℝ, (∀ j, |σ j| = 1) →
      ∀ (b : J → ℝ) (z : ℝ),
      let p := P.real {w | (∀ j, σ j * scan (fun i : Fin n ↦ s.obs i w) (a j) ≤ b j) ∧
        bulk (fun i : Fin n ↦ s.obs i w) ≤ z}
      (gridGaussian a).real {x | ∀ j, σ j * x j ≤ b j - padding n} *
        normalCDF (z - padding n) - err n ≤ p ∧
      p ≤ (gridGaussian a).real {x | ∀ j, σ j * x j ≤ b j + padding n} *
        normalCDF (z + padding n) + err n := by
  obtain ⟨err, he, h⟩ := grid_comparison.{_, 0} s (A + 1)
  refine ⟨err, he, ?_⟩
  filter_upwards [h, (tendsto_log_atTop.comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_ge_atTop 1)] with n hn hl
  intro J _ hj a ha σ hσ b z p
  change 1 ≤ log n at hl
  have hc : (Fintype.card (Option J) : ℝ) ≤ (A + 1) * log n * sqrt (log n) := by
    rw [Fintype.card_option, Nat.cast_add, Nat.cast_one]
    have hs : 1 ≤ sqrt (log n) := by simpa using sqrt_le_sqrt hl
    linarith [one_le_mul_of_one_le_of_one_le hl hs]
  have hv : ∀ i, Valid n (Option.elim' 0 a i) :=
    Option.forall.mpr ⟨Or.inl rfl, fun j ↦ Or.inr (ha j)⟩
  have hg : ∀ i, |Option.elim' 1 σ i| = 1 :=
    Option.forall.mpr ⟨abs_one, hσ⟩
  have ha' (j : J) : a j ≠ 0 := (power_pos (ha j)).ne'
  have hm := hn hc _ hv _ hg (Option.elim' z b)
  simp only [Option.forall, Option.elim', statistic, ite_true, ha', ite_false, one_mul] at hm
  rw [← gaussian_factor a ha' σ (fun j ↦ b j - padding n),
    ← gaussian_factor a ha' σ (fun j ↦ b j + padding n)]
  simpa only [p, and_comm] using hm

end
end Asymptotics.GenBetaRidge
end
