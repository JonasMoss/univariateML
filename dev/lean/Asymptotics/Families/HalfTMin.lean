module

public import Asymptotics.Threshold.JumpJoint
public import Asymptotics.Basic.ScoreCovariance
import Asymptotics.Basic.ScoreNorm
import all Asymptotics.Threshold.JumpReduction
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Scores evaluated at the sample minimum

At a positive jump the fitted minimum and the normalized vector of nuisance scores
evaluated there still have a product limit. At every fitted finite half-t shape
the weight and log denominator have globally bounded derivatives. This works even
at the active Cauchy bound without requiring a first moment of the observations.

## Deviations

The score moment identities are hypotheses. These are joint score limits, leaving
the global likelihood maximization and the exact shape decision to a separate step.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfTMin
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {D : Measure ℝ} {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- A plug-in score at the random location, retaining the joint limit with the minimum. -/
theorem score_at_minimum [IsProbabilityMeasure D] (s : IIDSample P D) {μ c : ℝ}
    (hc : 0 < c) (hslope : Tendsto (fun t : ℝ ↦ cdf D (μ + t) / t) (𝓝[>] 0) (𝓝 c))
    (g : ℝ → ℝ → V) (hg : Measurable (Function.uncurry g))
    {J : Matrix (Fin d) (Fin d) ℝ} (hm : ScoreMoments D (g μ) J)
    (L : ℝ → ℝ) (hL : Measurable L) (hi : Integrable L D) (hpos : ∀ x, 0 ≤ L x)
    (hlip : ∀ x t, ‖g t x - g μ x‖ ≤ |t - μ| * L x) :
    let := isProbabilityMeasure_expMeasure hc
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin s n ω - μ),
      normalizedScore s (g (sampleMin s n ω)) n ω))
      atTop id (fun _ ↦ P) ((expMeasure c).prod (multivariateGaussian 0 J)) := by
  let := isProbabilityMeasure_expMeasure hc
  have hj := jump_score_joint s hc hslope (g μ) hm.measurable_score hm.memLp
    hm.integral_eq_zero (hm.clt s)
  refine jump_joint_transfer hj
    (fun n ↦ ((aemeasurable_sampleMin s n).sub_const μ).const_mul _) ?_ ?_
  · intro n
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
      hg.comp_aemeasurable ((aemeasurable_sampleMin s n).prodMk
        (s.law i).aemeasurable)).const_smul ((Real.sqrt (n : ℝ))⁻¹)
  · have hh := jump_score_perturbation s g μ (sampleMin s) L hL hi hpos hlip
      (boundedInProbability_of_limit (lower_endpoint_limit s hc hslope))
    simpa only [normalizedScore, Finset.sum_sub_distrib, smul_sub] using hh

/-- A basis for all scale and finite-shape scores, allowing linear transformations
such as residualizing shape on scale. The constant absorbs the log of the shape. -/
noncomputable def finiteScore (ν σ : ℝ) (a b k : V) (t x : ℝ) : V :=
  let z := (x - t) / σ
  k + (z^2 / (ν + z^2)) • a + log (ν + z^2) • b

theorem log_lipschitz {ν : ℝ} (hν : 1 ≤ ν) (x y : ℝ) :
    |log (ν + x^2) - log (ν + y^2)| ≤ |x - y| := by
  have hp : 0 < ν := by linarith
  have hd (z : ℝ) : HasDerivAt (fun u ↦ log (ν + u^2)) (2 * z / (ν + z^2)) z := by
    simpa using (((hasDerivAt_id' z).pow 2).const_add ν).log
      (show ν + z^2 ≠ 0 by positivity)
  have hb (z : ℝ) (_ : z ∈ univ) : ‖deriv (fun u ↦ log (ν + u^2)) z‖ ≤ 1 := by
    rw [(hd z).deriv, norm_eq_abs, abs_div, abs_of_pos (by positivity : 0 < ν + z^2)]
    apply (div_le_one (by positivity : 0 < ν + z^2)).mpr
    exact abs_le.mpr ⟨by nlinarith [sq_nonneg (z + 1)], by nlinarith [sq_nonneg (z - 1)]⟩
  have h := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun z _ ↦ (hd z).differentiableAt) hb (convex_univ)
    (mem_univ y) (mem_univ x)
  simpa only [norm_eq_abs, one_mul] using h

theorem weight_lipschitz {ν : ℝ} (hν : 1 ≤ ν) (x y : ℝ) :
    |x^2 / (ν + x^2) - y^2 / (ν + y^2)| ≤ |x - y| := by
  have hp : 0 < ν := by linarith
  have he : x^2 / (ν + x^2) - y^2 / (ν + y^2) =
      (x - y) * (ν * (x + y) / ((ν + x^2) * (ν + y^2))) := by
    field_simp
    ring
  rw [he, abs_mul]
  apply mul_le_of_le_one_right (abs_nonneg _)
  rw [abs_div, abs_of_pos (by positivity : 0 < (ν + x^2) * (ν + y^2))]
  apply (div_le_one (by positivity)).mpr
  have h : |x + y| ≤ ν + (x^2 + y^2) := abs_le.mpr
    ⟨by nlinarith [sq_nonneg (x + 1), sq_nonneg (y + 1)],
     by nlinarith [sq_nonneg (x - 1), sq_nonneg (y - 1)]⟩
  rw [abs_mul, abs_of_pos hp]
  nlinarith only [mul_le_mul_of_nonneg_left h hp.le, sq_nonneg (x * y)]

theorem finite_lipschitz {ν σ : ℝ} (hν : 1 ≤ ν) (hσ : 0 < σ)
    (a b k : V) (μ x t : ℝ) :
    ‖finiteScore ν σ a b k t x - finiteScore ν σ a b k μ x‖ ≤
      |t - μ| * ((‖a‖ + ‖b‖) / σ) := by
  let u := (x - t) / σ
  let v := (x - μ) / σ
  have he : finiteScore ν σ a b k t x - finiteScore ν σ a b k μ x =
      (u^2 / (ν + u^2) - v^2 / (ν + v^2)) • a + (log (ν + u^2) - log (ν + v^2)) • b := by
    unfold finiteScore
    dsimp [u,v]
    rw [sub_smul, sub_smul]
    abel
  rw [he]
  apply (norm_add_le _ _).trans
  rw [norm_smul, norm_smul, norm_eq_abs, norm_eq_abs]
  apply (add_le_add (mul_le_mul_of_nonneg_right (weight_lipschitz hν u v) (norm_nonneg a))
    (mul_le_mul_of_nonneg_right (log_lipschitz hν u v) (norm_nonneg b))).trans_eq
  have hu : u - v = (μ - t) / σ := by unfold u v; ring
  rw [hu, abs_div, abs_of_pos hσ, abs_sub_comm μ t]
  ring

/-- Joint exponential and Gaussian law for either one or both nuisance coordinates. -/
theorem finite_joint {μ ν σ : ℝ} (hν : 1 ≤ ν) (hσ : 0 < σ)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (a b k : V)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hm : ScoreMoments (jumpLaw μ (htDensity μ σ ν)) (finiteScore ν σ a b k μ) J) :
    let c := htDensity μ σ ν μ
    let := isProbabilityMeasure_expMeasure (show 0 < c by
      have : 0 < ν := by linarith
      unfold c htDensity
      positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin s n ω - μ),
      normalizedScore s (finiteScore ν σ a b k (sampleMin s n ω)) n ω))
      atTop id (fun _ ↦ P) ((expMeasure c).prod (multivariateGaussian 0 J)) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hp : 0 < ν := by linarith
  have hd : Continuous (htDensity μ σ ν) := by
    unfold htDensity
    apply continuous_const.mul
    apply Continuous.rpow_const (by fun_prop)
    intro x
    left
    positivity
  have hs := jump_density_slope (θ := μ) hd (by intro x; unfold htDensity; positivity)
  exact score_at_minimum s (by unfold htDensity; positivity) hs (finiteScore ν σ a b k)
    (by unfold Function.uncurry finiteScore; fun_prop) hm _ measurable_const
    (integrable_const _) (fun _ ↦ by positivity) (finite_lipschitz hν hσ a b k μ)

/-- The same transfer only needs an envelope along feasible endpoint shifts.
For other shifts the proof extends the score by its true-endpoint value. -/
theorem feasible_joint {μ : ℝ} {f : ℝ → ℝ} (hf : Continuous f) (hf0 : ∀ x, 0 ≤ f x)
    (hc : 0 < f μ) (s : IIDSample P (jumpLaw μ f)) (g : ℝ → ℝ → V)
    (hg : Measurable (Function.uncurry g))
    {J : Matrix (Fin d) (Fin d) ℝ} (hm : ScoreMoments (jumpLaw μ f) (g μ) J)
    (L : ℝ → ℝ) (hL : Measurable L) (hi : Integrable L (jumpLaw μ f))
    (hpos : ∀ x, 0 ≤ L x)
    (hlip : ∀ x t, μ ≤ t → t ≤ x → ‖g t x - g μ x‖ ≤ |t - μ| * L x) :
    let := isProbabilityMeasure_expMeasure hc
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin s n ω - μ),
      normalizedScore s (g (sampleMin s n ω)) n ω))
      atTop id (fun _ ↦ P) ((expMeasure (f μ)).prod (multivariateGaussian 0 J)) := by
  let := isProbabilityMeasure_expMeasure hc
  let : IsProbabilityMeasure (jumpLaw μ f) := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let G := fun t x ↦ if μ ≤ t ∧ t ≤ x then g t x else g μ x
  have he : G μ = g μ := by funext x; simp [G]
  have hmG : ScoreMoments (jumpLaw μ f) (G μ) J := by rwa [he]
  have hgG : Measurable (Function.uncurry G) := by
    apply Measurable.ite _ hg (hm.measurable_score.comp measurable_snd)
    exact (measurableSet_le measurable_const measurable_fst).inter
      (measurableSet_le measurable_fst measurable_snd)
  have hG (x t : ℝ) : ‖G t x - G μ x‖ ≤ |t - μ| * L x := by
    rw [he]
    dsimp [G]
    split
    · rename_i h
      exact hlip x t h.1 h.2
    · rw [sub_self, norm_zero]
      exact mul_nonneg (abs_nonneg _) (hpos _)
  have hj := score_at_minimum s hc (jump_density_slope hf hf0) G hgG hmG L hL hi hpos hG
  refine hj.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hs : ∀ᵐ x ∂jumpLaw μ f, μ < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  have hx : ∀ᵐ ω ∂P, ∀ i, μ < s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p := fun x ↦ μ < x) (by fun_prop)).mpr hs
  filter_upwards [hx] with ω hω
  congr 1
  unfold normalizedScore
  congr 1
  apply Finset.sum_congr rfl
  intro i hi'
  have hn := Nat.zero_lt_of_lt (Finset.mem_range.mp hi')
  have hμ := (lt_sampleMin_iff s hn ω μ).mpr (fun j _ ↦ hω j)
  have hi'' : sampleMin s n ω ≤ s.obs i ω := by
    by_contra! h
    exact lt_irrefl _ ((lt_sampleMin_iff s hn ω _).mp h i (Finset.mem_range.mp hi'))
  exact ite_eq_left ⟨hμ.le, hi''⟩

/-- The half-normal nuisance scores use a polynomial basis in raw excesses.
Scale factors and the choice of nuisance coordinates are absorbed in the vectors. -/
noncomputable def normalScore (a b k : V) (t x : ℝ) : V :=
  k + (x - t)^2 • a + (x - t)^4 • b

theorem normal_bound (a b k : V) (μ x t : ℝ) (ht : μ ≤ t) (hx : t ≤ x) :
    ‖normalScore a b k t x - normalScore a b k μ x‖ ≤
      |t - μ| * ((1 + ((x - μ)^2)^2) * (2 * ‖a‖ + 4 * ‖b‖)) := by
  let u := x - t
  let v := x - μ
  have hu : 0 ≤ u := sub_nonneg.mpr hx
  have huv : u ≤ v := sub_le_sub_left ht _
  have hv := hu.trans huv
  have hdiff : |t - μ| = v - u := by rw [abs_of_nonneg (sub_nonneg.mpr ht)]; unfold u v; ring
  have hv1 : v ≤ 1 + (v^2)^2 := by
    rcases le_total v 1 with h|h
    · linarith [sq_nonneg (v^2)]
    · nlinarith [sq_nonneg (v^2 - 1)]
  have hv3 : v^3 ≤ 1 + (v^2)^2 := by
    rcases le_total v 1 with h|h
    · have hh := pow_le_one₀ hv h (n := 3)
      linarith [sq_nonneg (v^2)]
    · nlinarith [mul_nonneg (sub_nonneg.mpr h) (pow_nonneg hv 3)]
  have h2 : |u^2 - v^2| ≤ (v - u) * (2 * (1 + (v^2)^2)) := by
    rw [abs_of_nonpos (sub_nonpos.mpr (pow_le_pow_left₀ hu huv 2)),
      show -(u^2 - v^2) = (v - u) * (v + u) by ring]
    exact mul_le_mul_of_nonneg_left (by linarith) (by linarith)
  have h4 : |u^4 - v^4| ≤ (v - u) * (4 * (1 + (v^2)^2)) := by
    rw [abs_of_nonpos (sub_nonpos.mpr (pow_le_pow_left₀ hu huv 4)),
      show -(u^4 - v^4) = (v - u) * ((v + u) * (v^2 + u^2)) by ring]
    apply mul_le_mul_of_nonneg_left _ (sub_nonneg.mpr huv)
    calc
      _ ≤ (v + v) * (v^2 + v^2) := by gcongr
      _ ≤ _ := by linarith
  have he : normalScore a b k t x - normalScore a b k μ x =
      (u^2 - v^2) • a + (u^4 - v^4) • b := by
    unfold normalScore u v
    rw [sub_smul, sub_smul]
    abel
  rw [he, hdiff]
  apply (norm_add_le _ _).trans
  rw [norm_smul, norm_smul, norm_eq_abs, norm_eq_abs]
  apply (add_le_add (mul_le_mul_of_nonneg_right h2 (norm_nonneg a))
    (mul_le_mul_of_nonneg_right h4 (norm_nonneg b))).trans_eq
  unfold v
  ring

theorem normal_joint {μ σ : ℝ} (hσ : 0 < σ)
    (s : IIDSample P (jumpLaw μ (hnormDensity μ σ))) (a b k : V)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hm : ScoreMoments (jumpLaw μ (hnormDensity μ σ)) (normalScore a b k μ) J) :
    let c := hnormDensity μ σ μ
    let := isProbabilityMeasure_expMeasure (show 0 < c by unfold c hnormDensity; positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin s n ω - μ),
      normalizedScore s (normalScore a b k (sampleMin s n ω)) n ω))
      atTop id (fun _ ↦ P) ((expMeasure c).prod (multivariateGaussian 0 J)) := by
  let : IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ)) :=
    (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have h4 := (memLp_two_iff_integrable_sq (by fun_prop)).mp
    (hnorm_squared_moments (μ := μ) hσ).1
  refine feasible_joint (by unfold hnormDensity; fun_prop)
    (by intro x; unfold hnormDensity; positivity)
    (by unfold hnormDensity; positivity) s (normalScore a b k)
    (by unfold Function.uncurry normalScore; fun_prop) hm _ (by fun_prop) ?_
    (fun x ↦ by positivity) (normal_bound a b k μ)
  exact ((integrable_const (1 : ℝ)).add h4).mul_const _

#print axioms score_at_minimum
#print axioms finite_joint
#print axioms feasible_joint
#print axioms normal_joint

end Asymptotics.HalfTMin
