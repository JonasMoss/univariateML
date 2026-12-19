module

public import Asymptotics.Families.GenBetaRidgeRowBounds
public import Asymptotics.Families.GenBetaRidgeGridSum
public import Asymptotics.Families.GenBetaRidgeBudget
public import Asymptotics.Basic.IIDCompare

set_option linter.style.header false

/-! # Uniform signed grid comparison on the ridge

On all grids of order at most log n to the three halves, signed
thresholds for the empirical scan and its bulk score are squeezed
between two stationary Gaussian grid probabilities. The probability
error and threshold shift are independent of the grid and thresholds.

## Deviations

All positive powers must lie in the central window. Index zero
denotes the bulk. This finite-dimensional comparison does not
require a coupling of continuous paths or a nonsingular covariance.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section


open LindebergReplace
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def statistic {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :=
  if a = 0 then bulk x else scan x a

theorem row_sum {n : ℕ} (x : Fin n → ℝ) {a : ℝ} (ha : Valid n a) :
    (∑ i, row a (x i)) / sqrt n = statistic x a := by
  rcases ha with rfl | ha
  · simp [statistic, row_zero, bulk, rateSum]
  have hp := power_pos ha
  have hi := info_pos
  simp only [statistic, hp.ne', ↓reduceIte, row_ne_zero hp.ne', scoreOne, ← Finset.sum_div,
    ← Finset.mul_sum, scan, shapeSum, sqrt_div (by positivity : 0 ≤ n * info),
    sqrt_mul (by positivity : 0 ≤ (n : ℝ))]
  rw [div_div_eq_mul_div, div_div]
  ring

def padding (n : ℕ) := 1 / (radius n) ^ 2

theorem grid_comparison (s : IIDSample P (expMeasure 1)) (A : ℝ) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
    ∀ᶠ n : ℕ in atTop, ∀ {J : Type*} [Fintype J],
      (Fintype.card J : ℝ) ≤ A * log n * sqrt (log n) →
      ∀ a : J → ℝ, (∀ j, Valid n (a j)) → ∀ σ : J → ℝ, (∀ j, |σ j| = 1) →
      ∀ b : J → ℝ,
      let p := P.real {w | ∀ j, σ j * statistic (fun i : Fin n ↦ s.obs i w) (a j) ≤ b j}
      (gridGaussian a).real {x | ∀ j, σ j * x j ≤ b j - padding n} - err n ≤ p ∧
        p ≤ (gridGaussian a).real {x | ∀ j, σ j * x j ≤ b j + padding n} + err n := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  obtain ⟨D, hD, hd⟩ := iid_comparison (P := P) (ν := expMeasure 1)
  obtain ⟨K, hK, hk⟩ := row_bounds
  refine ⟨compareError D K A, compareError_zero _ _ _, ?_⟩
  filter_upwards [hk, eventually_gt_atTop (0 : ℕ), radius_atTop.eventually
    (eventually_gt_atTop 0), (tendsto_log_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_gt_atTop 0)]
    with n hn hpos hr hl
  intro J _ hcard a ha σ hσ b p
  let f (y : ℝ) := fun j ↦ row (a j) y
  have hm : MomentMatch (expMeasure 1) (gridGaussian a) f
      (K / (log n)^5) (K * sqrt n / (log n)^5) := by
    refine ⟨Measurable.of_eval fun j ↦ row_measurable (a j), fun j ↦ row_memLp (ha j),
      grid_memLp_three a, fun j ↦ (row_mean (ha j)).trans (grid_mean a j).symm, ?_, ?_⟩
    · intro j k
      rw [grid_second]
      exact hn.1 _ _ (ha j) (ha k)
    · intro j
      rw [grid_third]
      exact hn.2 _ (ha j)
  have hpad : 0 < padding n := by unfold padding; positivity
  have ht := hd hm s hpos (grid_sum_law (rightSample _ _) hpos) σ hσ b _ hpad
  change 0 < log n at hl
  have he : budget D (padding n) (K / (log n)^5) (K * sqrt n / (log n)^5)
      (Fintype.card J) n ≤ compareError D K A n := by
    unfold budget compareError padding
    gcongr
  have hp : P.real {w | ∀ j, signedSum n σ f (fun i ↦ s.obs i w) j ≤ b j} = p := by
    have hs (w : Ω) (j : J) : signedSum n σ f (fun i ↦ s.obs i w) j =
        σ j * statistic (fun i : Fin n ↦ s.obs i w) (a j) :=
      congrArg (σ j * ·) (row_sum _ (ha j))
    simp only [hs, p]
  dsimp only at ht
  rw [hp] at ht
  exact ⟨(sub_le_sub_left he _).trans ht.1, ht.2.trans (add_le_add le_rfl he)⟩


end
end Asymptotics.GenBetaRidge
end
