module

public import Asymptotics.Families.NIGBoundaryNormalInformation
public import Asymptotics.Families.LeftEMGHighPolynomial
public import Asymptotics.Families.Supp3BhattVarianceChart
public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Face.ExactSelection
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # The joint normal limit for the two convolution scores

The standardized location and scale scores, the EMG cubic score and
the Bhattacharjee quartic score have diagonal covariance. Their joint
CLT applies to the same observations. Each shape score has either sign
with limiting probability one half.

## Deviations

The scores are evaluated at the true standard normal law. Relating a
sign to the selected branch requires separate likelihood arguments.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.EMGNormalMoments

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1
abbrev V := EuclideanSpace ℝ (Fin 4)

noncomputable def score (x : ℝ) : V :=
  WithLp.toLp 2 ![x, x^2-1, LeftEMGHighPolynomial.p3 x, Supp3BhattVarianceChart.score x]

noncomputable def information : Matrix (Fin 4) (Fin 4) ℝ :=
  Matrix.diagonal ![1,2,2/3,1/1350]

noncomputable def law := multivariateGaussian (0 : V) information

instance : IsProbabilityMeasure law := by unfold law; infer_instance

theorem scoreMoments : ScoreMoments N score information := by
  have he (v : V) (x : ℝ) : ⟪score x, v⟫ =
      NIGBoundaryNormalInformation.projection (v 0) (2*v 1) (2*v 2/3) (-2*v 3/45) x := by
    simp [score, PiLp.inner_apply, Fin.sum_univ_four, LeftEMGHighPolynomial.p3,
      Supp3BhattVarianceChart.score, NIGBoundaryNormalInformation.projection]
    ring
  have hl (v : V) : MemLp (fun x ↦ ⟪score x, v⟫) 2 N := by
    simp_rw [he]
    exact NIGBoundaryNormalInformation.projection_memLp _ _ _ _
  have hm (v : V) : (∫ x, ⟪score x, v⟫ ∂N) = 0 := by
    simp_rw [he]
    exact NIGBoundaryNormalInformation.projection_mean _ _ _ _
  refine ⟨?_, ?_, hl, hm, ?_⟩
  · apply Matrix.posDef_diagonal_iff.mpr
    intro i
    fin_cases i <;> norm_num
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact measurable_id
    · exact (measurable_id.pow_const (2:ℕ)).sub_const (1:ℝ)
    · exact (show Measurable LeftEMGHighPolynomial.p3 by
        unfold LeftEMGHighPolynomial.p3; fun_prop)
    · exact (show Measurable Supp3BhattVarianceChart.score by
        unfold Supp3BhattVarianceChart.score; fun_prop)
  · intro v
    rw [variance_eq_sub (hl v), hm, real_inner_comm, Matrix.inner_toEuclideanCLM]
    simp only [Pi.pow_apply, he, NIGBoundaryNormalInformation.projection_second]
    simp [information, Matrix.mulVec, dotProduct, Fin.sum_univ_four]
    ring

theorem joint (s : IIDSample P N) :
    TendstoInDistribution (normalizedScore s score) atTop id (fun _ ↦ P) law :=
  scoreMoments.clt s

noncomputable def scaled {n : ℕ} (x : Fin n → ℝ) (f : ℝ → ℝ) : ℝ :=
  sqrt n * ((∑ i, f (x i)) / (n:ℝ))

omit [IsProbabilityMeasure P] in
theorem at_coordinate (s : IIDSample P N) (n : ℕ) (ω : Ω) (i : Fin 4) :
    normalizedScore s score n ω i =
      scaled (fun j : Fin n ↦ s.obs j ω) (fun z ↦ score z i) := by
  rw [normalizedScore_eq_fin]
  simp only [finNormalizedScore, scaled, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply,
    smul_eq_mul]
  by_cases hn : n = 0
  · simp [hn]
  have hp : 0 < (n:ℝ) := by positivity
  have hs := sqrt_pos.mpr hp
  field_simp
  rw [sq_sqrt hp.le, mul_comm]

theorem coordinate (i : Fin 4) : HasLaw (fun z : V ↦ z i)
    (gaussianReal 0 (information i i).toNNReal) law := by
  let e : V := EuclideanSpace.single i 1
  have h := Face.gaussian_information_coordinate scoreMoments.posDef.posSemidef e
  rw [Matrix.inner_toEuclideanCLM] at h
  simpa [e, EuclideanSpace.inner_single_left, Matrix.mulVec, dotProduct, law] using h

theorem coordinate_clt (s : IIDSample P N) (i : Fin 4) :
    TendstoInDistribution (fun n ω ↦ normalizedScore s score n ω i)
      atTop id (fun _ ↦ P) (gaussianReal 0 (information i i).toNNReal) := by
  have h := (joint s).continuous_comp (show Continuous (fun z : V ↦ z i) by fun_prop)
  refine ⟨h.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert h.tendsto using 1
  simp [(coordinate i).map_eq, Function.comp_def]

theorem scaled_clt (s : IIDSample P N) (f : ℝ → ℝ) (i : Fin 4)
    (he : ∀ x, score x i = f x) :
    TendstoInDistribution (fun n ω ↦ scaled (fun j : Fin n ↦ s.obs j ω) f)
      atTop id (fun _ ↦ P) (gaussianReal 0 (information i i).toNNReal) := by
  refine (coordinate_clt s i).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [at_coordinate]
  simp_rw [he]

theorem cubic_clt (s : IIDSample P N) :
    TendstoInDistribution (fun n ω ↦ scaled (fun j : Fin n ↦ s.obs j ω)
      LeftEMGHighPolynomial.p3) atTop id (fun _ ↦ P) (gaussianReal 0 (2/3:ℝ).toNNReal) := by
  simpa [information] using scaled_clt s LeftEMGHighPolynomial.p3 2 (fun _ ↦ rfl)

theorem quartic_clt (s : IIDSample P N) :
    TendstoInDistribution (fun n ω ↦ scaled (fun j : Fin n ↦ s.obs j ω)
      Supp3BhattVarianceChart.score) atTop id (fun _ ↦ P)
        (gaussianReal 0 (1/1350:ℝ).toNNReal) := by
  simpa [information] using scaled_clt s Supp3BhattVarianceChart.score 3 (fun _ ↦ rfl)

theorem cubic_half (s : IIDSample P N) :
    Tendsto (fun n ↦ P {ω | scaled (fun j : Fin n ↦ s.obs j ω)
      LeftEMGHighPolynomial.p3 ≤ 0}) atTop (𝓝 (1/2)) := by
  apply Face.ExactSelection.gaussian_probability (by norm_num) (cubic_clt s)
  simp

theorem quartic_half (s : IIDSample P N) :
    Tendsto (fun n ↦ P {ω | scaled (fun j : Fin n ↦ s.obs j ω)
      Supp3BhattVarianceChart.score ≤ 0}) atTop (𝓝 (1/2)) := by
  apply Face.ExactSelection.gaussian_probability (by norm_num) (quartic_clt s)
  simp

theorem cubic_strip (s : IIDSample P N) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ γ > (0:ℝ), ∀ᶠ n in atTop, P {ω | |scaled (fun j : Fin n ↦ s.obs j ω)
      LeftEMGHighPolynomial.p3| ≤ γ} < η := by
  let := nullSingletonClass_gaussianReal (μ := 0)
    (show (2/3:ℝ).toNNReal ≠ 0 by norm_num)
  exact Face.ExactSelection.small_strip (cubic_clt s) (measure_singleton _) hη

theorem quartic_strip (s : IIDSample P N) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ γ > (0:ℝ), ∀ᶠ n in atTop, P {ω | |scaled (fun j : Fin n ↦ s.obs j ω)
      Supp3BhattVarianceChart.score| ≤ γ} < η := by
  let := nullSingletonClass_gaussianReal (μ := 0)
    (show (1/1350:ℝ).toNNReal ≠ 0 by norm_num)
  exact Face.ExactSelection.small_strip (quartic_clt s) (measure_singleton _) hη

end Asymptotics.EMGNormalMoments
