module

public import Asymptotics.Face.NBinom
public import Asymptotics.Basic.Gaussian
public import Asymptotics.Basic.Empirical
import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Analysis.Analytic.Binomial
public import UnivariateML.Family.NegBinomial

set_option linter.style.header false

/-! # Unconditional negative-binomial limits at a positive Poisson mean

The Poisson score and uncensored dispersion CLTs, one-sided joint
likelihood expansion, and global finite-prefix Wald separation discharge
the model-specific hypotheses of the cone theorem. The atom probability
uses the exact finite-sample escape criterion rather than weak convergence
of the constrained estimate.
-/

public section

open MeasureTheory ProbabilityTheory Filter RealInnerProductSpace Matrix
open scoped NNReal ENNReal

namespace Asymptotics.Face.NBinom

/-! ## Poisson moments and the score CLT -/

theorem integrable_factorial (r : ℝ≥0) (k : ℕ) :
    Integrable (fun n : ℕ ↦ (n.descFactorial k : ℝ)) (poissonMeasure r) := by
  rw [integrable_poissonMeasure_iff]
  apply (summable_nat_add_iff k).mp
  convert ((hasSum_one_poissonMeasure r).mul_left ((r : ℝ)^k)).summable using 1
  ext n
  rw [Real.norm_of_nonneg (by positivity)]
  have hf := Nat.factorial_mul_descFactorial (n := n + k) (k := k) (by omega)
  rw [Nat.add_sub_cancel] at hf
  have hf' : (n.factorial : ℝ) * ((n + k).descFactorial k : ℝ) =
      ((n + k).factorial : ℝ) := by exact_mod_cast hf
  have he : ((n + k).descFactorial k : ℝ) ≠ 0 := by
    exact_mod_cast (Nat.descFactorial_pos.mpr (by omega : k ≤ n + k)).ne'
  rw [pow_add, ← hf']
  field_simp

theorem factorial_succ_real (n k : ℕ) :
    (n.descFactorial (k+1) : ℝ) = ((n : ℝ) - k) * (n.descFactorial k : ℝ) := by
  by_cases h : k ≤ n
  · rw [Nat.descFactorial_succ, Nat.cast_mul, Nat.cast_sub h]
  · have h₁ := Nat.descFactorial_eq_zero_iff_lt.mpr (by omega : n < k)
    have h₂ := Nat.descFactorial_eq_zero_iff_lt.mpr (by omega : n < k+1)
    rw [h₁, h₂]; simp

theorem integrable_power (r : ℝ≥0) (k : ℕ) :
    Integrable (fun n : ℕ ↦ (n : ℝ)^k) (poissonMeasure r) := by
  have aux : ∀ a b : ℕ, Integrable (fun n : ℕ ↦ (n : ℝ)^a * (n.descFactorial b : ℝ))
      (poissonMeasure r) := by
    intro a
    induction a with
    | zero => intro b; simpa using integrable_factorial r b
    | succ a ih =>
      intro b
      convert (ih (b+1)).add ((ih b).const_mul (b : ℝ)) using 1
      ext n
      change (n : ℝ) ^ (a+1) * (n.descFactorial b : ℝ) = (n : ℝ)^a * (n.descFactorial (b+1) : ℝ) + (b : ℝ) * ((n : ℝ)^a * (n.descFactorial b : ℝ))
      rw [factorial_succ_real, pow_succ]
      ring
  simpa using aux k 0

private theorem factorial_two (n : ℕ) :
    (n.descFactorial 2 : ℝ) = (n : ℝ)^2 - n := by
  rw [show (2 : ℕ) = 1+1 by rfl, factorial_succ_real, Nat.descFactorial_one]
  ring

private theorem factorial_three (n : ℕ) :
    (n.descFactorial 3 : ℝ) = (n : ℝ)^3 - 3*(n : ℝ)^2 + 2*n := by
  rw [show (3 : ℕ) = 2+1 by rfl, factorial_succ_real, factorial_two]
  ring

private theorem factorial_four (n : ℕ) :
    (n.descFactorial 4 : ℝ) = (n : ℝ)^4 - 6*(n : ℝ)^3 + 11*(n : ℝ)^2 - 6*n := by
  rw [factorial_succ_real n 3, factorial_three]
  ring

theorem poisson_raw_moments (r : ℝ≥0) :
    (∫ n : ℕ, (n : ℝ) ∂poissonMeasure r) = r ∧
    (∫ n : ℕ, (n : ℝ)^2 ∂poissonMeasure r) = (r : ℝ)^2 + r ∧
    (∫ n : ℕ, (n : ℝ)^3 ∂poissonMeasure r) = (r : ℝ)^3 + 3*(r : ℝ)^2 + r ∧
    (∫ n : ℕ, (n : ℝ)^4 ∂poissonMeasure r) = (r : ℝ)^4 + 6*(r : ℝ)^3 + 7*(r : ℝ)^2 + r := by
  have h1 : Integrable (fun n : ℕ ↦ (n : ℝ)) (poissonMeasure r) := by
    simpa using integrable_power r 1
  have e1 := poisson_factorial_moment r 1
  simp only [Nat.descFactorial_one, pow_one] at e1
  have e2 := poisson_factorial_moment r 2
  simp_rw [factorial_two] at e2
  rw [integral_sub (integrable_power r 2) h1] at e2
  have e3 := poisson_factorial_moment r 3
  simp_rw [factorial_three] at e3
  rw [integral_add (f := fun n : ℕ ↦ (n : ℝ)^3 - 3*(n : ℝ)^2)
    ((integrable_power r 3).sub ((integrable_power r 2).const_mul 3))
    (h1.const_mul 2)] at e3
  rw [integral_sub (integrable_power r 3) ((integrable_power r 2).const_mul 3),
    integral_const_mul, integral_const_mul] at e3
  have e4 := poisson_factorial_moment r 4
  simp_rw [factorial_four] at e4
  rw [integral_sub (f := fun n : ℕ ↦ (n : ℝ)^4 - 6*(n : ℝ)^3 + 11*(n : ℝ)^2)
    (((integrable_power r 4).sub ((integrable_power r 3).const_mul 6)).add
    ((integrable_power r 2).const_mul 11)) (h1.const_mul 6)] at e4
  rw [integral_add (f := fun n : ℕ ↦ (n : ℝ)^4 - 6*(n : ℝ)^3)
    ((integrable_power r 4).sub ((integrable_power r 3).const_mul 6))
      ((integrable_power r 2).const_mul 11),
    integral_sub (integrable_power r 4) ((integrable_power r 3).const_mul 6),
    integral_const_mul, integral_const_mul, integral_const_mul] at e4
  refine ⟨e1, ?_, ?_, ?_⟩ <;> linarith

private theorem poly_integrable (r : ℝ≥0) (a b c d e : ℝ) :
    Integrable (fun n : ℕ ↦ a*(n : ℝ)^4 + b*(n : ℝ)^3 + c*(n : ℝ)^2 + d*n + e)
      (poissonMeasure r) := by
  have h1 : Integrable (fun n : ℕ ↦ (n : ℝ)) (poissonMeasure r) := by
    simpa using integrable_power r 1
  exact (((((integrable_power r 4).const_mul a).add
    ((integrable_power r 3).const_mul b)).add ((integrable_power r 2).const_mul c)).add
    (h1.const_mul d)).add (integrable_const e)

private theorem poly_integral (r : ℝ≥0) (a b c d e : ℝ) :
    (∫ n : ℕ, a*(n : ℝ)^4 + b*(n : ℝ)^3 + c*(n : ℝ)^2 + d*n + e
      ∂poissonMeasure r) =
      a*((r : ℝ)^4 + 6*(r : ℝ)^3 + 7*(r : ℝ)^2 + r) +
      b*((r : ℝ)^3 + 3*(r : ℝ)^2 + r) + c*((r : ℝ)^2 + r) + d*r + e := by
  have h1 : Integrable (fun n : ℕ ↦ (n : ℝ)) (poissonMeasure r) := by
    simpa using integrable_power r 1
  have h4 := (integrable_power r 4).const_mul a
  have h3 := (integrable_power r 3).const_mul b
  have h2 := (integrable_power r 2).const_mul c
  have hd := h1.const_mul d
  rw [integral_add (f := fun n : ℕ ↦ a*(n : ℝ)^4 + b*(n : ℝ)^3 + c*(n : ℝ)^2 + d*n)
    (((h4.add h3).add h2).add hd) (integrable_const e),
    integral_add (f := fun n : ℕ ↦ a*(n : ℝ)^4 + b*(n : ℝ)^3 + c*(n : ℝ)^2)
      ((h4.add h3).add h2) hd,
    integral_add (f := fun n : ℕ ↦ a*(n : ℝ)^4 + b*(n : ℝ)^3) (h4.add h3) h2,
    integral_add h4 h3]
  obtain ⟨e1,e2,e3,e4⟩ := poisson_raw_moments r
  simp only [integral_const_mul, e1,e2,e3,e4, integral_const]
  simp [Measure.real]

local notation "V" => EuclideanSpace ℝ (Fin 2)

private theorem score_projection {μ : ℝ} (hμ : 0 < μ) (t : V) (n : ℕ) :
    ⟪score μ n, t⟫ = (t 1 / 2)*(n : ℝ)^2 +
      (μ⁻¹*t 0 - (μ+1/2)*t 1)*n + (μ^2*t 1/2 - t 0) := by
  rw [PiLp.inner_apply, Fin.sum_univ_two]
  simp only [RCLike.inner_apply, conj_trivial]
  change t 0 * (((n : ℝ)-μ)/μ) + t 1 * ((((n : ℝ)-μ)^2-n)/2) = _
  field_simp
  ring

theorem score_centered {μ : ℝ} (hμ : 0 < μ) (t : V) :
    (∫ n : ℕ, ⟪score μ n, t⟫ ∂poissonMeasure (Real.toNNReal μ)) = 0 := by
  simp_rw [score_projection hμ]
  convert poly_integral (Real.toNNReal μ) 0 0 (t 1/2)
    (μ⁻¹*t 0 - (μ+1/2)*t 1) (μ^2*t 1/2-t 0) using 1
  · simp
  · rw [Real.coe_toNNReal _ hμ.le]
    field_simp
    ring

private theorem squared_poly {μ : ℝ} (hμ : 0 < μ) (t : V) (n : ℕ) :
    ⟪score μ n, t⟫^2 =
      let a := t 1/2
      let b := μ⁻¹*t 0 - (μ+1/2)*t 1
      let c := μ^2*t 1/2-t 0
      a^2*(n : ℝ)^4 + (2*a*b)*(n : ℝ)^3 + (b^2+2*a*c)*(n : ℝ)^2 +
        (2*b*c)*n + c^2 := by
  rw [score_projection hμ]
  dsimp
  ring

theorem score_square_integrable {μ : ℝ} (hμ : 0 < μ) (t : V) :
    MemLp (fun n : ℕ ↦ ⟪score μ n, t⟫) 2 (poissonMeasure (Real.toNNReal μ)) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).2
  simp_rw [squared_poly hμ]
  exact poly_integrable _ _ _ _ _ _

theorem score_variance {μ : ℝ} (hμ : 0 < μ) (t : V) :
    Var[fun n : ℕ ↦ ⟪score μ n, t⟫; poissonMeasure (Real.toNNReal μ)] =
      ⟪information μ t, t⟫ := by
  rw [variance_eq_integral Measurable.of_discrete.aemeasurable, score_centered hμ]
  simp_rw [sub_zero, squared_poly hμ]
  rw [poly_integral, Real.coe_toNNReal _ hμ.le, information_inner]
  field_simp
  ring

@[expose] noncomputable def scoreCovariance (μ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![μ⁻¹, μ^2/2]

theorem scoreCovariance_posDef {μ : ℝ} (hμ : 0 < μ) :
    (scoreCovariance μ).PosDef := by
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> simp <;> positivity

theorem scoreCovariance_operator (μ : ℝ) :
    Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ) (scoreCovariance μ) = information μ := by
  apply ContinuousLinearMap.ext
  intro x
  apply ext_inner_right ℝ
  intro y
  rw [information_inner]
  rw [real_inner_comm, inner_toEuclideanCLM]
  simp [scoreCovariance, Matrix.mulVec_diagonal, dotProduct, Fin.sum_univ_two]
  ring

theorem score_moments {μ : ℝ} (hμ : 0 < μ) :
    ScoreMoments (poissonMeasure (Real.toNNReal μ)) (score μ) (scoreCovariance μ) where
  posDef := scoreCovariance_posDef hμ
  measurable_score := Measurable.of_discrete
  square_integrable := score_square_integrable hμ
  centered := score_centered hμ
  variance t := by rw [scoreCovariance_operator]; exact score_variance hμ t

theorem score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInDistribution (normalizedScore sample (score μ)) atTop id
      (fun _ ↦ P) (multivariateGaussian 0 (scoreCovariance μ)) := by
  let Q := multivariateGaussian (0 : V) (scoreCovariance μ)
  have hm : Measurable (score μ) := Measurable.of_discrete
  apply iid_vector_clt (X := fun n ω ↦ score μ (sample.obs n ω))
    (Q := Q)
    (sample.independent.comp (fun _ ↦ score μ) (fun _ ↦ hm))
    (fun n ↦ (sample.identDistrib n 0).comp hm)
    IsGaussian.hasGaussianLaw_id
  · intro t
    exact (sample.law 0).memLp_comp (score_square_integrable hμ t)
  · intro t
    exact ((sample.law 0).integral_comp (score_square_integrable hμ t).aestronglyMeasurable).trans
      (score_centered hμ t)
  · intro t
    have he : (fun x : V ↦ ⟪id x, t⟫) = (innerSL ℝ t : V → ℝ) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    calc
      _ = innerSL ℝ t (∫ x : V, id x ∂Q) :=
        (innerSL ℝ t).integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  · intro t
    have hi : MemLp (id : V → V) 2 Q := IsGaussian.memLp_two_id
    have he : (fun x : V ↦ ⟪id x, t⟫) = (fun x : V ↦ ⟪t, x⟫) :=
      funext fun x ↦ real_inner_comm t x
    rw [he, ← covarianceBilin_self hi,
      covarianceBilin_multivariateGaussian (scoreCovariance_posDef hμ).posSemidef,
      ← inner_toEuclideanCLM, scoreCovariance_operator, real_inner_comm]
    have hf : Measurable (fun k : ℕ ↦ ⟪score μ k, t⟫) := Measurable.of_discrete
    change _ = Var[(fun k : ℕ ↦ ⟪score μ k, t⟫) ∘ sample.obs 0; P]
    rw [← covariance_self (hf.comp_aemeasurable (sample.law 0).aemeasurable),
      (sample.law 0).covariance_comp hf.aemeasurable hf.aemeasurable,
      covariance_self hf.aemeasurable, score_variance hμ]

/-! ## Uncensored dispersion CLT -/

/-- Exact centering correction for the uncensored dispersion statistic. -/
theorem dispersion_identity {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (_hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    dispersionStatistic sample n ω = 2 * normalizedScore sample (score μ) n ω 1 -
      Real.sqrt (n : ℝ) * (empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω - μ)^2 := by
  let S := ∑ i ∈ Finset.range n, (sample.obs i ω : ℝ)
  let T := ∑ i ∈ Finset.range n, (sample.obs i ω : ℝ)^2
  have hsum (a : ℝ) : ∑ i ∈ Finset.range n, ((sample.obs i ω : ℝ)-a)^2 =
      T - 2*a*S + (n : ℝ)*a^2 := by
    simp_rw [show ∀ x : ℝ, (x-a)^2 = x^2 - 2*a*x + a^2 by intro x; ring]
    rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum]
    simp [S,T]
  have hnorm : normalizedScore sample (score μ) n ω 1 =
      (Real.sqrt (n : ℝ))⁻¹ * ((T - 2*μ*S + (n : ℝ)*μ^2 - S)/2) := by
    simp only [normalizedScore, PiLp.smul_apply, smul_eq_mul, WithLp.ofLp_sum, Finset.sum_apply]
    congr 1
    change ∑ i ∈ Finset.range n, (((sample.obs i ω : ℝ)-μ)^2 - sample.obs i ω)/2 = _
    simp_rw [div_eq_mul_inv]
    rw [← Finset.sum_mul, Finset.sum_sub_distrib, hsum]
  rw [hnorm]
  unfold dispersionStatistic
  simp only [empiricalMean, smul_eq_mul]
  change Real.sqrt (n : ℝ) * ((n : ℝ)⁻¹ *
    (∑ i ∈ Finset.range n, ((sample.obs i ω : ℝ) - (n : ℝ)⁻¹*S)^2) -
    (n : ℝ)⁻¹*S) = _
  rw [hsum]
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs := Real.sq_sqrt hn'.le
  have hs' := Real.sqrt_pos.2 hn'
  field_simp
  rw [hs]
  change (n : ℝ) * _ = _
  change (n : ℝ) * _ = (n : ℝ)^2 * _ - (n : ℝ) * (S - (n : ℝ)*μ)^2
  ring

theorem mean_score_identity {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    Real.sqrt (n : ℝ) * (empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω - μ) =
      μ * normalizedScore sample (score μ) n ω 0 := by
  simp only [empiricalMean, normalizedScore, PiLp.smul_apply, smul_eq_mul,
    WithLp.ofLp_sum, Finset.sum_apply]
  change Real.sqrt (n : ℝ) * ((n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, (sample.obs i ω : ℝ)) - μ) =
    μ * ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, ((sample.obs i ω : ℝ)-μ)/μ)
  simp_rw [div_eq_mul_inv]
  rw [← Finset.sum_mul, Finset.sum_sub_distrib]
  simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs := Real.sq_sqrt hn'.le
  have hs' := Real.sqrt_pos.2 hn'
  field_simp
  rw [hs]

theorem dispersion_correction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (fun n ω ↦ dispersionStatistic sample n ω -
      2 * normalizedScore sample (score μ) n ω 1) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,hR,hTail⟩ := boundedInProbability_of_limit (score_clt hμ sample) η hη
  have ht : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hTail, eventually_gt_atTop (0 : ℕ),
    ht.eventually (eventually_gt_atTop ((μ*R)^2/ε))] with n hn hn' hs
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖dispersionStatistic sample n ω - 2 * normalizedScore sample (score μ) n ω 1 - 0‖ at hw
  change R < ‖normalizedScore sample (score μ) n ω‖
  by_contra! h
  have hnreal : (0 : ℝ) < n := by exact_mod_cast hn'
  have hz := Real.sqrt_pos.2 hnreal
  rw [dispersion_identity hμ sample hn', sub_zero] at hw
  rw [sub_sub_cancel_left, norm_neg, Real.norm_of_nonneg (by positivity)] at hw
  have hmean := mean_score_identity hμ sample hn' ω
  have hc : |normalizedScore sample (score μ) n ω 0| ≤ R :=
    (PiLp.norm_apply_le _ 0).trans h
  have hsq : (μ * normalizedScore sample (score μ) n ω 0)^2 ≤ (μ*R)^2 := by
    rw [← sq_abs (μ * _), abs_mul, abs_of_pos hμ]
    exact pow_le_pow_left₀ (by positivity) (mul_le_mul_of_nonneg_left hc hμ.le) 2
  rw [← hmean] at hsq
  have hlow := mul_le_mul_of_nonneg_left hw hz.le
  have hup := (div_lt_iff₀ hε).mp hs
  nlinarith

theorem dispersion_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInDistribution (dispersionStatistic sample) atTop id
      (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal (2*μ^2))) := by
  let Q := multivariateGaussian (0 : V) (scoreCovariance μ)
  have hn : normal 0 = 0 := by simp [normal]
  have hn' : normal 1 = 1 := by simp [normal]
  have hg := gaussian_information_coordinate (scoreCovariance_posDef hμ).posSemidef normal
  rw [scoreCovariance_operator, real_inner_comm, information_inner, hn, hn'] at hg
  simp only [mul_zero, zero_add, mul_one] at hg
  have hL := gaussianReal_const_mul hg 2
  have hLaw : HasLaw (fun z : V ↦ 2 * z 1) (gaussianReal 0 (Real.toNNReal (2*μ^2))) Q := by
    rw [show (fun z : V ↦ 2 * z 1) = (fun z : V ↦ 2 * ⟪normal,z⟫) by simp [normal_inner]]
    convert hL using 2
    · ring
    · apply NNReal.eq
      simp [show 0 ≤ μ^2/2 by positivity, show 0 ≤ 2*μ^2 by positivity]
      ring
  have hcont : Continuous (fun z : V ↦ 2 * z 1) := by fun_prop
  have hc := (score_clt hμ sample).continuous_comp hcont
  have hbase : TendstoInDistribution (fun n ω ↦ 2 * normalizedScore sample (score μ) n ω 1)
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal (2*μ^2))) := by
    refine ⟨hc.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have h := hc.tendsto
    have he : (⟨Q.map (fun z : V ↦ 2*z 1), inferInstance⟩ :
        ProbabilityMeasure ℝ) = ⟨(gaussianReal 0 (Real.toNNReal (2*μ^2))).map id,
        inferInstance⟩ := by
      apply Subtype.ext
      simpa using hLaw.map_eq
    change Tendsto (β := ProbabilityMeasure ℝ) _ atTop (nhds (⟨Q.map (fun z : V ↦ 2*z 1), _⟩ : ProbabilityMeasure ℝ)) at h
    rw [he] at h
    exact h
  apply limit_of_sub_tendstoInMeasure hbase _ (dispersion_correction hμ sample)
  intro n
  have hx (i : ℕ) : AEMeasurable (fun ω ↦ (sample.obs i ω : ℝ)) P :=
    Measurable.of_discrete.comp_aemeasurable (sample.law i).aemeasurable
  unfold dispersionStatistic empiricalMean
  simp only [smul_eq_mul]
  fun_prop

/-! ## One-sided Taylor bounds -/

/-- The removable log seam, via the fundamental theorem of calculus. -/
theorem log_seam_integral {a τ : ℝ} (ha : 0 ≤ a) (hτ : 0 < τ) :
    Real.log (1 + a*τ) / τ = ∫ u in (0 : ℝ)..a, (1+u*τ)⁻¹ := by
  have hd (u : ℝ) (hu : u ∈ Set.uIcc 0 a) :
      HasDerivAt (fun u : ℝ ↦ Real.log (1+u*τ)/τ) (1+u*τ)⁻¹ u := by
    have hu' : 0 ≤ u := by rw [Set.uIcc_of_le ha] at hu; exact hu.1
    have hp : 0 < 1+u*τ := by positivity
    convert ((Real.hasDerivAt_log hp.ne').comp u
      ((hasDerivAt_const u (1 : ℝ)).add ((hasDerivAt_id u).mul_const τ))).div_const τ using 1
    · ext x
      simp [div_eq_mul_inv, mul_comm]
    · field_simp; ring
  have hc : ContinuousOn (fun u : ℝ ↦ (1+u*τ)⁻¹) (Set.uIcc 0 a) := by
    apply ContinuousOn.inv₀ (by fun_prop)
    intro u hu
    rw [Set.uIcc_of_le ha] at hu
    have hu' : 0 ≤ u := hu.1
    exact (show 0 < 1+u*τ by positivity).ne'
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt hd hc.intervalIntegrable]
  simp

/-- Cubic remainder for the removable seam, valid on the entire nonnegative ray. -/
theorem log_seam_remainder {a τ : ℝ} (ha : 0 ≤ a) (hτ : 0 < τ) :
    0 ≤ a - a^2*τ/2 + a^3*τ^2/3 - Real.log (1+a*τ)/τ ∧
    a - a^2*τ/2 + a^3*τ^2/3 - Real.log (1+a*τ)/τ ≤ a^4*τ^3/4 := by
  let f : ℝ → ℝ := fun u ↦ 1-u*τ+u^2*τ^2
  let g : ℝ → ℝ := fun u ↦ (1+u*τ)⁻¹
  let h : ℝ → ℝ := fun u ↦ u^3*τ^3
  have hf : Continuous f := by dsimp [f]; fun_prop
  have hh : Continuous h := by dsimp [h]; fun_prop
  have hg : ContinuousOn g (Set.uIcc 0 a) := by
    apply ContinuousOn.inv₀ (by fun_prop)
    intro u hu
    rw [Set.uIcc_of_le ha] at hu
    have hu' : 0 ≤ u := hu.1
    exact (show 0 < 1+u*τ by positivity).ne'
  have hpt (u : ℝ) (hu : u ∈ Set.Icc 0 a) : 0 ≤ f u - g u ∧ f u - g u ≤ h u := by
    have hu' : 0 ≤ u := hu.1
    have hp : 0 < 1+u*τ := by positivity
    have he : f u - g u = (u*τ)^3/(1+u*τ) := by
      dsimp [f,g]; field_simp; ring
    rw [he]
    refine ⟨by positivity, ?_⟩
    apply (div_le_iff₀ hp).2
    dsimp [h]
    have hnon : 0 ≤ (u*τ)^4 := by positivity
    nlinarith
  have hi : (∫ u in (0 : ℝ)..a, f u) = a-a^2*τ/2+a^3*τ^2/3 := by
    have hd (u : ℝ) (_ : u ∈ Set.uIcc 0 a) :
        HasDerivAt (fun u : ℝ ↦ u-u^2*τ/2+u^3*τ^2/3) (f u) u := by
      dsimp [f]
      convert (((hasDerivAt_id u).sub (((hasDerivAt_id u).pow 2).mul_const τ |>.div_const 2)).add
        (((hasDerivAt_id u).pow 3).mul_const (τ^2) |>.div_const 3)) using 1
      · ext x; simp [id]
      · simp only [id_eq]; ring
    rw [intervalIntegral.integral_eq_sub_of_hasDerivAt hd (hf.intervalIntegrable 0 a)]
    ring
  have hj : (∫ u in (0 : ℝ)..a, h u) = a^4*τ^3/4 := by
    simp [h, intervalIntegral.integral_mul_const, integral_pow]
    ring
  have hfg : IntervalIntegrable (fun u ↦ f u - g u) volume 0 a := (hf.intervalIntegrable 0 a).sub hg.intervalIntegrable
  have hlo := intervalIntegral.integral_mono_on ha (intervalIntegrable_const (μ := volume) (c := (0 : ℝ))) hfg
    (fun u hu ↦ (hpt u hu).1)
  have hup := intervalIntegral.integral_mono_on ha hfg (hh.intervalIntegrable 0 a)
    (fun u hu ↦ (hpt u hu).2)
  change (∫ u in (0 : ℝ)..a, (0 : ℝ)) ≤ ∫ u in (0 : ℝ)..a, f u - g u at hlo
  change (∫ u in (0 : ℝ)..a, f u - g u) ≤ ∫ u in (0 : ℝ)..a, h u at hup
  rw [intervalIntegral.integral_sub (hf.intervalIntegrable 0 a) hg.intervalIntegrable, hi,
    ← log_seam_integral ha hτ] at hlo hup
  rw [hj] at hup
  exact ⟨by simpa using hlo, hup⟩

theorem log_quadratic_remainder {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ Real.log (1+x) - x + x^2/2 ∧
    Real.log (1+x) - x + x^2/2 ≤ x^3/3 := by
  rcases hx.eq_or_lt with he | hp
  · simp [← he]
  have hu := log_seam_remainder (a := 1) (τ := x) zero_le_one hp
  simp only [one_pow, one_mul] at hu
  have hupper := (div_le_iff₀ hp).mp (show Real.log (1+x)/x ≤
      1-x/2+x^2/3 by linarith [hu.1])
  have hd (t : ℝ) (ht : 0 ≤ t) : HasDerivAt (fun t : ℝ ↦ Real.log (1+t)-t+t^2/2)
      ((1+t)⁻¹-1+t) t := by
    have hp : 0 < 1+t := by positivity
    convert (((Real.hasDerivAt_log hp.ne').comp t
      ((hasDerivAt_const t (1 : ℝ)).add (hasDerivAt_id t))).sub
      (hasDerivAt_id t)).add (((hasDerivAt_id t).pow 2).div_const 2) using 1
    · ext y; simp [Function.comp_def]
    · simp
  have hmono : MonotoneOn (fun t : ℝ ↦ Real.log (1+t)-t+t^2/2) (Set.Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
    · exact fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt
    · intro t ht
      rw [interior_Ici] at ht
      exact (hd t (le_of_lt ht)).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [interior_Ici] at ht
      have ht' : 0 < t := ht
      rw [(hd t ht'.le).deriv]
      have he : (1+t)⁻¹-1+t = t^2/(1+t) := by field_simp; ring
      rw [he]; positivity
  have hlo := hmono (show (0 : ℝ) ∈ Set.Ici 0 from le_rfl) hx hx
  simp at hlo
  exact ⟨hlo, by linarith⟩

/-- Fixed-mean quadratic approximation; this is the dispersion slice of
the desired joint one-sided Taylor expansion. -/
@[expose] noncomputable def dispersionQuadratic (k : ℕ) (μ τ : ℝ) : ℝ :=
  τ * ((∑ j ∈ Finset.range k, (j : ℝ)) - k*μ + μ^2/2) +
    τ^2 * (-(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3)

theorem fixed_mean_remainder (k : ℕ) {μ τ : ℝ} (hμ : 0 < μ) (hτ : 0 ≤ τ) :
    |logDensity k (WithLp.toLp 2 ![μ,τ]) - logDensity k (truth μ) -
      dispersionQuadratic k μ τ| ≤
      τ^3 * ((k : ℝ)^4/3 + k*μ^3/3 + μ^4/4) := by
  rcases hτ.eq_or_lt with ht | ht
  · simp [← ht, truth, dispersionQuadratic]
  let e (j : ℕ) := Real.log (1+(j : ℝ)*τ) - (j : ℝ)*τ + ((j : ℝ)*τ)^2/2
  let b := Real.log (1+μ*τ) - μ*τ + (μ*τ)^2/2
  let c := μ - μ^2*τ/2 + μ^3*τ^2/3 - Real.log (1+μ*τ)/τ
  have he (j : ℕ) := log_quadratic_remainder (show 0 ≤ (j : ℝ)*τ by positivity)
  have hb := log_quadratic_remainder (show 0 ≤ μ*τ by positivity)
  have hc := log_seam_remainder hμ.le ht
  have hsum0 : 0 ≤ ∑ j ∈ Finset.range k, e j :=
    Finset.sum_nonneg (fun j _ ↦ (he j).1)
  have hsum : ∑ j ∈ Finset.range k, e j ≤ τ^3*(k : ℝ)^4/3 := by
    calc
      _ ≤ ∑ j ∈ Finset.range k, ((k : ℝ)*τ)^3/3 := by
        apply Finset.sum_le_sum
        intro j hj
        apply (he j).2.trans
        gcongr
        exact_mod_cast (Finset.mem_range.mp hj).le
      _ = _ := by simp; ring
  have hidentity :
      logDensity k (WithLp.toLp 2 ![μ,τ]) - logDensity k (truth μ) -
        dispersionQuadratic k μ τ =
      (∑ j ∈ Finset.range k, e j) - k*b + c := by
    unfold logDensity dispersionQuadratic truth
    change ((if τ = 0 then _ else _) - (if (0 : ℝ) = 0 then _ else _) - _) = _
    rw [ite_eq_right ht.ne', ite_eq_left rfl]
    dsimp [e,b,c]
    simp_rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, mul_pow, div_eq_mul_inv,
      ← Finset.sum_mul]
    simp only [mul_comm τ]
    ring
  rw [hidentity, abs_le]
  have hb0 : 0 ≤ b := hb.1
  have hb1 : b ≤ (μ*τ)^3/3 := hb.2
  have hc0 : 0 ≤ c := hc.1
  have hc1 : c ≤ μ^4*τ^3/4 := hc.2
  have hkb0 := mul_nonneg (Nat.cast_nonneg k) hb0
  have hkb1 := mul_le_mul_of_nonneg_left hb1 (Nat.cast_nonneg k)
  have hk : 0 ≤ (k : ℝ)^4/3 := by positivity
  have hμ3 : 0 ≤ μ^4/4 := by positivity
  constructor <;> nlinarith [mul_nonneg (pow_nonneg ht.le 3) hk,
    mul_nonneg (pow_nonneg ht.le 3) hμ3]

/-- Two-sided Taylor bound for the positive-mean coordinate. -/
theorem mean_log_remainder {μ d : ℝ} (hμ : 0 < μ) (hd : |d| ≤ μ/2) :
    |Real.log (μ+d) - Real.log μ - d/μ + d^2/(2*μ^2)| ≤
      2*|d|^3/μ^3 := by
  have hp : 0 < μ+d := by linarith [(abs_le.mp hd).1]
  have hx : |-(d/μ)| ≤ 1/2 := by
    rw [abs_neg, abs_div, abs_of_pos hμ]
    apply (div_le_iff₀ hμ).2
    linarith
  have h := Real.abs_log_sub_add_sum_range_le (lt_of_le_of_lt hx (by norm_num)) 2
  have hlog : Real.log (1 - -(d/μ)) = Real.log (μ+d) - Real.log μ := by
    rw [show 1 - -(d/μ) = (μ+d)/μ by field_simp; ring,
      Real.log_div hp.ne' hμ.ne']
  rw [hlog] at h
  norm_num [Finset.sum_range_succ] at h
  have he : -(d/μ) + (d/μ)^2/2 + (Real.log (μ+d) - Real.log μ) =
      Real.log (μ+d) - Real.log μ - d/μ + d^2/(2*μ^2) := by ring
  rw [he] at h
  apply h.trans
  rw [abs_div, abs_of_pos hμ, div_pow]
  have hden : 0 < 1 - |d|/μ := by
    rw [abs_neg, abs_div, abs_of_pos hμ] at hx
    linarith
  apply (div_le_iff₀ hden).2
  have hx' : |d|/μ ≤ 1/2 := by
    simpa [abs_div, abs_of_pos hμ] using hx
  have hp' : 0 ≤ |d|^3/μ^3 := by positivity
  have hh := mul_le_mul_of_nonneg_left (show (1 : ℝ)/2 ≤ 1-|d|/μ by linarith) hp'
  rw [mul_div_assoc, div_mul_eq_mul_div] at *
  nlinarith

private theorem atlas_logDensity (k : ℕ) {μ τ : ℝ} (hm : 0 < μ) (ht : 0 < τ) :
    logDensity k (WithLp.toLp 2 ![μ,τ]) =
      (∑ j ∈ Finset.range k, Real.log (τ⁻¹+(j : ℝ))) +
      τ⁻¹ * Real.log (1+τ*μ)⁻¹ +
      k * Real.log (1-(1+τ*μ)⁻¹) - Real.log (k.factorial : ℝ) := by
  have hp : 0 < 1+τ*μ := by positivity
  have h1 : 1-(1+τ*μ)⁻¹ = (τ*μ)/(1+τ*μ) := by field_simp; ring
  have h2 (j : ℕ) : Real.log (τ⁻¹+(j : ℝ)) =
      -Real.log τ + Real.log (1+(j : ℝ)*τ) := by
    have he : τ⁻¹+(j : ℝ) = τ⁻¹*(1+(j : ℝ)*τ) := by field_simp
    rw [he, Real.log_mul (by positivity) (by positivity), Real.log_inv]
  unfold logDensity
  change (if τ = 0 then _ else _) = _
  rw [ite_eq_right ht.ne', h1, Real.log_div (by positivity) hp.ne', Real.log_mul ht.ne' hm.ne',
    Real.log_inv]
  simp_rw [h2, Finset.sum_add_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  simp only [Matrix.cons_val_zero, Matrix.cons_val_one]
  ring

theorem atlas_likelihood {n : ℕ} (x : Fin n → ℕ) {μ τ : ℝ} (hm : 0 < μ) (ht : 0 < τ) :
    finLogLikelihood logDensity x (WithLp.toLp 2 ![μ,τ]) =
      UnivariateML.NegBinomial.logLik x τ⁻¹ (1+τ*μ)⁻¹ := by
  unfold finLogLikelihood UnivariateML.NegBinomial.logLik UnivariateML.NegBinomial.total
    UnivariateML.NegBinomial.constant
  simp_rw [atlas_logDensity _ hm ht, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
  ring

private theorem sum_counts (k : ℕ) :
    (∑ j ∈ Finset.range k, (j : ℝ)) = (k : ℝ)*((k : ℝ)-1)/2 := by
  induction k with
  | zero => simp
  | succ k ih => rw [Finset.sum_range_succ, ih, Nat.cast_succ]; ring

private theorem linear_dispersion (k : ℕ) (μ : ℝ) :
    (∑ j ∈ Finset.range k, (j : ℝ)) - k*μ + μ^2/2 =
      (((k : ℝ)-μ)^2-k)/2 := by
  rw [sum_counts]; ring

@[expose] noncomputable def jointQuadratic (k : ℕ) (μ d τ : ℝ) : ℝ :=
  ((k : ℝ)-μ)/μ*d + (((k : ℝ)-μ)^2-k)/2*τ -
    (k : ℝ)/μ^2*d^2/2 + (μ-k)*d*τ +
    (-(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3)*τ^2

@[expose] noncomputable def remainderEnvelope (μ : ℝ) (k : ℕ) : ℝ :=
  (k : ℝ)^4/3 + k*(μ+1)^3/3 + (μ+1)^4/4 + 2*k/μ^3 +
    1/2 + k*μ + μ^2 + k/2 + μ + 1/3

/-- Joint cubic Taylor bound on feasible displacements, including the face.
Using a coordinatewise radius avoids differentiating across the boundary. -/
theorem joint_remainder (k : ℕ) {μ d τ R : ℝ} (hμ : 0 < μ)
    (hR : 0 ≤ R) (hR1 : R ≤ 1) (hRμ : R ≤ μ/2)
    (hd : |d| ≤ R) (ht : 0 ≤ τ) (htR : τ ≤ R) :
    |logDensity k (WithLp.toLp 2 ![μ+d,τ]) - logDensity k (truth μ) -
      jointQuadratic k μ d τ| ≤ R^3 * remainderEnvelope μ k := by
  have hpos : 0 < μ+d := by linarith [(abs_le.mp hd).1]
  have hpos' : μ+d ≤ μ+1 := by linarith [(abs_le.mp hd).2]
  have hpow (j : ℕ) : |d|^j ≤ R^j := pow_le_pow_left₀ (abs_nonneg _) hd _
  have ht2 : τ^2 ≤ R^2 := pow_le_pow_left₀ ht htR _
  have ht3 : τ^3 ≤ R^3 := pow_le_pow_left₀ ht htR _
  have hD2 : |d|^2 ≤ |d| := by
    calc
      |d|^2 = |d| * |d| := by ring
      _ ≤ 1 * |d| := mul_le_mul_of_nonneg_right (hd.trans hR1) (abs_nonneg _)
      _ = _ := one_mul _
  have hD3 : |d|^3 ≤ |d| := by
    rw [pow_succ]
    exact (mul_le_mul_of_nonneg_right hD2 (abs_nonneg _)).trans (by rwa [← pow_two])
  let A := logDensity k (WithLp.toLp 2 ![μ+d,τ]) - logDensity k (truth (μ+d)) -
    dispersionQuadratic k (μ+d) τ
  let B := (k : ℝ)*(Real.log (μ+d)-Real.log μ-d/μ+d^2/(2*μ^2))
  let C := τ*d^2/2
  let D := τ^2*((k*μ-μ^2)*d+(k/2-μ)*d^2-d^3/3)
  have hident :
      logDensity k (WithLp.toLp 2 ![μ+d,τ]) - logDensity k (truth μ) -
        jointQuadratic k μ d τ = A+B+C+D := by
    dsimp [A,B,C,D,jointQuadratic,dispersionQuadratic]
    rw [linear_dispersion]
    have hf (a : ℝ) : logDensity k (truth a) =
        (k : ℝ)*Real.log a - Real.log (k.factorial : ℝ) - a := by
      simp [truth,logDensity]
    rw [hf,hf]
    field_simp
    ring
  have hA : |A| ≤ R^3*((k : ℝ)^4/3+k*(μ+1)^3/3+(μ+1)^4/4) := by
    refine (fixed_mean_remainder k hpos ht).trans ?_
    gcongr
  have hB : |B| ≤ R^3*(2*k/μ^3) := by
    dsimp [B]
    rw [abs_mul, abs_of_nonneg (Nat.cast_nonneg k)]
    calc
      _ ≤ (k : ℝ)*(2*|d|^3/μ^3) :=
        mul_le_mul_of_nonneg_left (mean_log_remainder hμ (hd.trans hRμ)) (Nat.cast_nonneg k)
      _ ≤ (k : ℝ)*(2*R^3/μ^3) := by gcongr
      _ = _ := by ring
  have hC : |C| ≤ R^3*(1/2) := by
    dsimp [C]
    rw [abs_of_nonneg (by positivity)]
    calc
      τ*d^2/2 ≤ R*R^2/2 := by rw [← sq_abs d]; gcongr
      _ = _ := by ring
  have hD : |D| ≤ R^3*(k*μ+μ^2+k/2+μ+1/3) := by
    dsimp [D]
    rw [abs_mul, abs_of_nonneg (sq_nonneg τ)]
    have hcoef1 : |(k : ℝ)*μ-μ^2| ≤ k*μ+μ^2 := by
      exact (abs_sub _ _).trans (by rw [abs_of_nonneg (by positivity), abs_of_nonneg (by positivity)])
    have hcoef2 : |(k : ℝ)/2-μ| ≤ k/2+μ := by
      exact (abs_sub _ _).trans (by rw [abs_of_nonneg (by positivity), abs_of_nonneg hμ.le])
    calc
      _ ≤ τ^2*(|(k*μ-μ^2)*d|+|(k/2-μ)*d^2|+|d^3/3|) := by
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg τ)
        exact (abs_sub _ _).trans (by gcongr; exact abs_add_le _ _)
      _ ≤ R^2*((k*μ+μ^2)*R+(k/2+μ)*R+R/3) := by
        simp only [abs_mul, abs_pow, abs_div, abs_of_nonneg (by norm_num : (0 : ℝ) ≤ 3)]
        gcongr
        · exact hD2.trans hd
        · exact hD3.trans hd
      _ = _ := by ring
  rw [hident]
  calc
    _ ≤ |A|+|B|+|C|+|D| :=
      (abs_add_le (A+B+C) D).trans (add_le_add_left
        ((abs_add_le (A+B) C).trans (add_le_add_left (abs_add_le A B) _)) _)
    _ ≤ _ := by unfold remainderEnvelope; linarith

/-! ## Expected Hessian, sample remainder, and uniform expansions -/

private theorem sum_squares (k : ℕ) :
    (∑ j ∈ Finset.range k, (j : ℝ)^2) = (k : ℝ)*((k : ℝ)-1)*(2*k-1)/6 := by
  induction k with
  | zero => simp
  | succ k ih => rw [Finset.sum_range_succ, ih, Nat.cast_succ]; ring

@[expose] noncomputable def meanQuadratic (μ : ℝ) (k : ℕ) : ℝ := -(k : ℝ)/(2*μ^2)
@[expose] noncomputable def crossQuadratic (μ : ℝ) (k : ℕ) : ℝ := μ-k
@[expose] noncomputable def tauQuadratic (μ : ℝ) (k : ℕ) : ℝ :=
  -(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3

private theorem tauQuadratic_poly (μ : ℝ) (k : ℕ) :
    tauQuadratic μ k = -(1/6)*(k : ℝ)^3 + (1/4)*(k : ℝ)^2 +
      (μ^2/2-1/12)*k - μ^3/3 := by
  rw [tauQuadratic,sum_squares]
  ring

theorem quadratic_moments {μ : ℝ} (hμ : 0 < μ) :
    let ν := poissonMeasure (Real.toNNReal μ)
    Integrable (meanQuadratic μ) ν ∧ Integrable (crossQuadratic μ) ν ∧
      Integrable (tauQuadratic μ) ν ∧ Integrable (remainderEnvelope μ) ν ∧
      (∫ k, meanQuadratic μ k ∂ν) = -μ⁻¹/2 ∧
      (∫ k, crossQuadratic μ k ∂ν) = 0 ∧
      (∫ k, tauQuadratic μ k ∂ν) = -μ^2/4 := by
  let r := Real.toNNReal μ
  have hm : meanQuadratic μ = fun k : ℕ ↦ 0*(k : ℝ)^4+0*(k : ℝ)^3+0*(k : ℝ)^2+
      (-(2*μ^2)⁻¹)*k+0 := by
    ext k; simp [meanQuadratic,div_eq_mul_inv]; ring
  have hc : crossQuadratic μ = fun k : ℕ ↦ 0*(k : ℝ)^4+0*(k : ℝ)^3+0*(k : ℝ)^2+
      (-1)*k+μ := by
    ext k; simp [crossQuadratic]; ring
  have ht : tauQuadratic μ = fun k : ℕ ↦ 0*(k : ℝ)^4+ (-(1/6))*(k : ℝ)^3+
      (1/4)*(k : ℝ)^2+(μ^2/2-1/12)*k+(-μ^3/3) := by
    ext k; rw [tauQuadratic_poly]; ring
  have he : remainderEnvelope μ = fun k : ℕ ↦ (1/3)*(k : ℝ)^4+0*(k : ℝ)^3+0*(k : ℝ)^2+
      ((μ+1)^3/3+2/μ^3+μ+1/2)*k+((μ+1)^4/4+1/2+μ^2+μ+1/3) := by
    ext k; unfold remainderEnvelope; ring
  dsimp
  rw [hm,hc,ht,he]
  refine ⟨poly_integrable _ _ _ _ _ _, poly_integrable _ _ _ _ _ _,
    poly_integrable _ _ _ _ _ _, poly_integrable _ _ _ _ _ _, ?_, ?_, ?_⟩ <;>
    rw [poly_integral, Real.coe_toNNReal _ hμ.le] <;> field_simp <;> ring

@[expose] noncomputable def hessianError {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) (n : ℕ) (ω : Ω) : ℝ :=
  |empiricalMean sample (meanQuadratic μ) n ω + μ⁻¹/2| +
    |empiricalMean sample (crossQuadratic μ) n ω| +
    |empiricalMean sample (tauQuadratic μ) n ω + μ^2/4|

theorem sample_remainder {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) (h : V)
    (hh : h ∈ localDomain domain (truth μ) n)
    (hsmall : ‖h‖ / scale n ≤ min 1 (μ/2)) :
    |contrast sample logDensity (truth μ) n ω h -
      criterion (information μ) (normalizedScore sample (score μ) n ω) h| ≤
      ‖h‖^2 * (hessianError sample n ω +
        ‖h‖ / scale n * empiricalMean sample (remainderEnvelope μ) n ω) := by
  let s := scale n
  let d := s⁻¹*h 0
  let τ := s⁻¹*h 1
  let R := ‖h‖/s
  have hs : 0 < s := scale_pos n
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs2 : s^2 = (n : ℝ) := by dsimp [s]; rw [scale_eq hn,Real.sq_sqrt hn'.le]
  have hloc : localMap (truth μ) n h = WithLp.toLp 2 ![μ+d,τ] := by
    rw [localMap_apply]
    ext i; fin_cases i
    · rfl
    · change 0 + τ = τ; simp
  have ht : 0 ≤ τ := by
    change localMap (truth μ) n h ∈ domain at hh
    rw [hloc] at hh
    exact hh.2
  have hd : |d| ≤ R := by
    dsimp [d,R]
    rw [abs_mul, abs_of_nonneg (inv_nonneg.mpr hs.le), div_eq_inv_mul]
    exact mul_le_mul_of_nonneg_left (PiLp.norm_apply_le h 0) (inv_nonneg.mpr hs.le)
  have htR : τ ≤ R := by
    dsimp [τ,R]
    rw [div_eq_inv_mul]
    exact mul_le_mul_of_nonneg_left ((le_abs_self _).trans (PiLp.norm_apply_le h 1))
      (inv_nonneg.mpr hs.le)
  have hR : 0 ≤ R := by dsimp [R]; positivity
  have hrem (i : ℕ) := joint_remainder (sample.obs i ω) hμ hR
    (hsmall.trans (min_le_left _ _)) (hsmall.trans (min_le_right _ _)) hd ht htR
  let L := sampleLogLikelihood sample logDensity n ω (localMap (truth μ) n h) -
    sampleLogLikelihood sample logDensity n ω (truth μ)
  let Q := ∑ i ∈ Finset.range n, jointQuadratic (sample.obs i ω) μ d τ
  have hsum : |L-Q| ≤ R^3 * ∑ i ∈ Finset.range n, remainderEnvelope μ (sample.obs i ω) := by
    dsimp [L,Q,sampleLogLikelihood]
    rw [localMap_apply] at hloc
    rw [← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib, hloc]
    calc
      _ ≤ ∑ i ∈ Finset.range n, |logDensity (sample.obs i ω) (WithLp.toLp 2 ![μ+d,τ]) -
          logDensity (sample.obs i ω) (truth μ) - jointQuadratic (sample.obs i ω) μ d τ| :=
        Finset.abs_sum_le_sum_abs _ _
      _ ≤ _ := by rw [Finset.mul_sum]; exact Finset.sum_le_sum (fun i _ ↦ hrem i)
  have hin (k : ℕ) : jointQuadratic k μ d τ =
      s⁻¹*⟪score μ k,h⟫ + d^2*meanQuadratic μ k+d*τ*crossQuadratic μ k+τ^2*tauQuadratic μ k := by
    rw [PiLp.inner_apply, Fin.sum_univ_two]
    simp only [RCLike.inner_apply, conj_trivial]
    change jointQuadratic k μ d τ =
      s⁻¹*(h 0*((k-μ)/μ)+ h 1*(((k-μ)^2-k)/2)) +
        d^2*meanQuadratic μ k+d*τ*crossQuadratic μ k+τ^2*tauQuadratic μ k
    unfold jointQuadratic meanQuadratic crossQuadratic tauQuadratic
    dsimp [d,τ]
    ring
  have hquad : Q = ⟪normalizedScore sample (score μ) n ω,h⟫ +
      (h 0)^2*empiricalMean sample (meanQuadratic μ) n ω +
      h 0*h 1*empiricalMean sample (crossQuadratic μ) n ω +
      (h 1)^2*empiricalMean sample (tauQuadratic μ) n ω := by
    dsimp [Q]
    simp_rw [hin, Finset.sum_add_distrib, ← Finset.mul_sum, normalizedScore,
      real_inner_smul_left, sum_inner, empiricalMean, smul_eq_mul, ← scale_eq hn]
    dsimp [d,τ]
    rw [show scale n = s from rfl]
    field_simp
    rw [← hs2]
    ring
  let a := empiricalMean sample (meanQuadratic μ) n ω + μ⁻¹/2
  let b := empiricalMean sample (crossQuadratic μ) n ω
  let c := empiricalMean sample (tauQuadratic μ) n ω + μ^2/4
  have hdiff : Q + criterion (information μ) (normalizedScore sample (score μ) n ω) h =
      (h 0)^2*a+h 0*h 1*b+(h 1)^2*c := by
    rw [hquad,criterion,information_inner]
    dsimp [a,b,c]
    ring
  have hcoord (j : Fin 2) : |h j| ≤ ‖h‖ := PiLp.norm_apply_le h j
  have hquadbound : |Q + criterion (information μ) (normalizedScore sample (score μ) n ω) h| ≤
      ‖h‖^2*hessianError sample n ω := by
    rw [hdiff]
    have heq : hessianError sample n ω = |a|+|b|+|c| := rfl
    rw [heq]
    calc
      _ ≤ |(h 0)^2*a|+|h 0*h 1*b|+|(h 1)^2*c| :=
        (abs_add_le _ _).trans (add_le_add_left (abs_add_le _ _) _)
      _ ≤ ‖h‖^2*|a|+‖h‖^2*|b|+‖h‖^2*|c| := by
        simp only [abs_mul, abs_pow]
        simp only [pow_two]
        gcongr <;> exact hcoord _
      _ = _ := by ring
  have hid : contrast sample logDensity (truth μ) n ω h -
      criterion (information μ) (normalizedScore sample (score μ) n ω) h =
      -((L-Q)+(Q+criterion (information μ) (normalizedScore sample (score μ) n ω) h)) := by
    unfold contrast L; ring
  rw [hid,abs_neg]
  refine (abs_add_le _ _).trans ((add_le_add hsum hquadbound).trans ?_)
  dsimp [R,empiricalMean]
  rw [show scale n = s from rfl]
  field_simp
  rw [← hs2]
  ring_nf
  exact le_rfl

private theorem remainderEnvelope_nonneg {μ : ℝ} (hμ : 0 < μ) (k : ℕ) :
    0 ≤ remainderEnvelope μ k := by unfold remainderEnvelope; positivity

private theorem empirical_aemeasurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (f : ℕ → ℝ) (n : ℕ) :
    AEMeasurable (empiricalMean sample f n) P := by
  unfold empiricalMean
  have hf : Measurable f := Measurable.of_discrete
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹

theorem hessian_error_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (hessianError sample) atTop (fun _ ↦ 0) := by
  obtain ⟨hm,hc,ht,he,im,ic,it⟩ := quadratic_moments hμ
  have h1 := sample.empiricalMean_tendsto_ae Measurable.of_discrete hm
  have h2 := sample.empiricalMean_tendsto_ae Measurable.of_discrete hc
  have h3 := sample.empiricalMean_tendsto_ae Measurable.of_discrete ht
  rw [im] at h1
  rw [ic] at h2
  rw [it] at h3
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    unfold hessianError
    have h1 := (empirical_aemeasurable sample (meanQuadratic μ) n).add_const (μ⁻¹/2)
    have h2 := empirical_aemeasurable sample (crossQuadratic μ) n
    have h3 := (empirical_aemeasurable sample (tauQuadratic μ) n).add_const (μ^2/4)
    exact (((continuous_abs.measurable.comp_aemeasurable h1).add
      (continuous_abs.measurable.comp_aemeasurable h2)).add
      (continuous_abs.measurable.comp_aemeasurable h3)).aestronglyMeasurable
  filter_upwards [h1,h2,h3] with ω h1 h2 h3
  have h := (((h1.add_const (μ⁻¹/2)).abs).add h2.abs).add ((h3.add_const (μ^2/4)).abs)
  have hz : |-μ⁻¹/2+μ⁻¹/2| + |(0 : ℝ)| + |-μ^2/4+μ^2/4| = 0 := by
    ring_nf; simp
  rw [hz] at h
  exact h

theorem envelope_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (empiricalMean sample (remainderEnvelope μ)) atTop
      (fun _ ↦ ∫ k, remainderEnvelope μ k ∂poissonMeasure (Real.toNNReal μ)) := by
  apply tendstoInMeasure_of_tendsto_ae
  · intro n; exact (empirical_aemeasurable sample _ n).aestronglyMeasurable
  exact sample.empiricalMean_tendsto_ae Measurable.of_discrete (quadratic_moments hμ).2.2.2.1

private theorem empiricalEnvelope_nonneg {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (n : ℕ) (ω : Ω) : 0 ≤ empiricalMean sample (remainderEnvelope μ) n ω := by
  unfold empiricalMean
  exact mul_nonneg (by positivity) (Finset.sum_nonneg fun _ _ ↦ remainderEnvelope_nonneg hμ _)

theorem expansions {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    UniformExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)) ∧
    RelativeExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)) (positiveInformation hμ).curvature := by
  let M := ∫ k, remainderEnvelope μ k ∂poissonMeasure (Real.toNNReal μ)
  let R := min 1 (μ/2)
  have hM : 0 ≤ M := integral_nonneg (remainderEnvelope_nonneg hμ)
  have hR : 0 < R := lt_min one_pos (half_pos hμ)
  have hE := tendstoInMeasure_iff_norm.mp (envelope_lln hμ sample) 1 one_pos
  have hH := tendstoInMeasure_iff_norm.mp (hessian_error_lln hμ sample)
  have hscale : Tendsto scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact (scale_eq hn).symm
  constructor
  · intro S ε hε
    let S' := max 1 (|S|)
    let δ := ε/(4*S'^2)
    have hS' : 0 < S' := zero_lt_one.trans_le (le_max_left _ _)
    have hS : S ≤ S' := (le_abs_self _).trans (le_max_right _ _)
    have hδ : 0 < δ := by positivity
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hH δ hδ).add hE) (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ),
      hscale.eventually (eventually_gt_atTop (S'/R)),
      hscale.eventually (eventually_gt_atTop (S'*(M+1)/δ))] with n hn hs ht
    refine (measure_mono (t := {ω | δ ≤ ‖hessianError sample n ω - 0‖} ∪
      {ω | 1 ≤ ‖empiricalMean sample (remainderEnvelope μ) n ω - M‖}) ?_).trans
        (measure_union_le _ _)
    rintro ω ⟨h,hh,hS0,hbad⟩
    by_contra hgood
    simp only [Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,sub_zero] at hgood
    have hsmall : ‖h‖/scale n ≤ R := by
      apply (div_le_iff₀ (scale_pos n)).2
      have hb := (div_lt_iff₀ hR).mp hs
      nlinarith [hS0.trans hS]
    have hbound := sample_remainder hμ sample hn ω h hh hsmall
    have hm : empiricalMean sample (remainderEnvelope μ) n ω < M+1 := by
      have h := (abs_lt.mp hgood.2).2; linarith
    have hH0 : hessianError sample n ω < δ := lt_of_le_of_lt (le_abs_self _) hgood.1
    have htail : ‖h‖/scale n * empiricalMean sample (remainderEnvelope μ) n ω ≤ δ := by
      have h' := (div_lt_iff₀ hδ).mp ht
      apply le_of_lt
      rw [div_mul_eq_mul_div, div_lt_iff₀ (scale_pos n)]
      have hmul := mul_le_mul (hS0.trans hS) hm.le (empiricalEnvelope_nonneg hμ sample n ω) hS'.le
      linarith
    have hsq : ‖h‖^2 ≤ S'^2 := pow_le_pow_left₀ (norm_nonneg _) (hS0.trans hS) _
    have hlt : ‖h‖^2*(hessianError sample n ω +
        ‖h‖/scale n*empiricalMean sample (remainderEnvelope μ) n ω) ≤ S'^2*(2*δ) := by
      apply mul_le_mul hsq (by linarith) _ (by positivity)
      exact add_nonneg (by unfold hessianError; positivity)
        (mul_nonneg (div_nonneg (norm_nonneg _) (scale_pos n).le) (empiricalEnvelope_nonneg hμ sample n ω))
    have heq : S'^2*(2*δ) = ε/2 := by dsimp [δ]; field_simp; ring
    linarith [hbad.trans (hbound.trans hlt)]
  · let κ := (positiveInformation hμ).curvature
    have hk : 0 < κ := (positiveInformation hμ).positive
    let δ := κ/16
    have hδ : 0 < δ := by positivity
    let r := min R (δ/(M+1))
    have hr : 0 < r := lt_min hR (div_pos hδ (by positivity))
    refine ⟨r,hr,?_⟩
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hH δ hδ).add hE) (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine (measure_mono (t := {ω | δ ≤ ‖hessianError sample n ω - 0‖} ∪
      {ω | 1 ≤ ‖empiricalMean sample (remainderEnvelope μ) n ω - M‖}) ?_).trans
        (measure_union_le _ _)
    rintro ω ⟨h,hh,hpos,hradius,hbad⟩
    by_contra hgood
    simp only [Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,sub_zero] at hgood
    have hsmall : ‖h‖/scale n ≤ r := (div_le_iff₀ (scale_pos n)).2 (by linarith)
    have hbound := sample_remainder hμ sample hn ω h hh (hsmall.trans (min_le_left _ _))
    have hm : empiricalMean sample (remainderEnvelope μ) n ω < M+1 := by
      have h := (abs_lt.mp hgood.2).2; linarith
    have hH0 : hessianError sample n ω < δ := lt_of_le_of_lt (le_abs_self _) hgood.1
    have htail : ‖h‖/scale n * empiricalMean sample (remainderEnvelope μ) n ω ≤ δ := by
      calc
        _ ≤ r*(M+1) := mul_le_mul hsmall hm.le (empiricalEnvelope_nonneg hμ sample n ω) hr.le
        _ ≤ δ := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    have hlt : hessianError sample n ω + ‖h‖/scale n *
        empiricalMean sample (remainderEnvelope μ) n ω < κ/4 := by dsimp [δ] at hH0 htail; linarith
    have := mul_lt_mul_of_pos_left hlt (sq_pos_of_pos hpos)
    nlinarith [hbad.trans hbound]

/-! ## Exact escape classification and probability -/

private theorem atlas_face_likelihood {n : ℕ} (x : Fin n → ℕ) (μ : ℝ) :
    finLogLikelihood logDensity x (truth μ) =
      UnivariateML.NegBinomial.total x * Real.log μ - (n : ℝ)*μ -
        UnivariateML.NegBinomial.constant x := by
  unfold finLogLikelihood UnivariateML.NegBinomial.total UnivariateML.NegBinomial.constant
  simp only [truth, logDensity, WithLp.ofLp_toLp, Matrix.cons_val_zero, Matrix.cons_val_one,
    ite_true, Finset.sum_sub_distrib, ← Finset.sum_mul, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  ring

private theorem face_le_mean {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x) {μ : ℝ} (hμ : 0 < μ) :
    finLogLikelihood logDensity x (truth μ) ≤
      finLogLikelihood logDensity x (truth (UnivariateML.NegBinomial.mean x)) := by
  let m := UnivariateML.NegBinomial.mean x
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hS : UnivariateML.NegBinomial.total x = n*m := by
    unfold m UnivariateML.NegBinomial.mean
    field_simp
  have hlog := Real.log_le_sub_one_of_pos (div_pos hμ hm)
  rw [Real.log_div hμ.ne' hm.ne'] at hlog
  have h := mul_le_mul_of_nonneg_left hlog (show 0 ≤ (n : ℝ)*m by positivity)
  have hdiv : (n : ℝ)*m*(μ/m-1) = n*μ-n*m := by
    have hm' : m ≠ 0 := hm.ne'
    field_simp
  rw [hdiv] at h
  rw [atlas_face_likelihood, atlas_face_likelihood, hS]
  change (n : ℝ)*m*Real.log μ - n*μ - _ ≤ (n : ℝ)*m*Real.log m - n*m - _
  linarith

theorem overdispersion_improves_face {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x)
    (hv : UnivariateML.NegBinomial.mean x < UnivariateML.NegBinomial.variance x) :
    ∃ τ > 0, finLogLikelihood logDensity x (truth (UnivariateML.NegBinomial.mean x)) <
      finLogLikelihood logDensity x (WithLp.toLp 2 ![UnivariateML.NegBinomial.mean x,τ]) := by
  let μ := UnivariateML.NegBinomial.mean x
  let A := ∑ i, (((x i : ℝ)-μ)^2-x i)/2
  let B := ∑ i, (-(∑ j ∈ Finset.range (x i), (j : ℝ)^2)/2 + (x i : ℝ)*μ^2/2 - μ^3/3)
  let C := ∑ i, ((x i : ℝ)^4/3 + (x i : ℝ)*μ^3/3 + μ^4/4)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hA : 0 < A := by
    have hS : UnivariateML.NegBinomial.total x = n*μ := by
      unfold μ UnivariateML.NegBinomial.mean
      field_simp
    have hV : ∑ i, ((x i : ℝ)-μ)^2 = n*UnivariateML.NegBinomial.variance x := by
      unfold UnivariateML.NegBinomial.variance μ
      field_simp
    dsimp [A]
    simp_rw [div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_sub_distrib]
    rw [hV, ← UnivariateML.NegBinomial.total, hS]
    have h := mul_lt_mul_of_pos_left hv hn'
    linarith
  have hC : 0 ≤ C := Finset.sum_nonneg (fun _ _ ↦ by positivity)
  let τ := min 1 (A/(2*(|B|+C+1)))
  have ht : 0 < τ := lt_min one_pos (div_pos hA (by positivity))
  have ht1 : τ ≤ 1 := min_le_left _ _
  have ht2 : τ*(2*(|B|+C+1)) ≤ A :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hq : ∑ i, dispersionQuadratic (x i) μ τ = τ*A+τ^2*B := by
    simp only [dispersionQuadratic, linear_dispersion, Finset.sum_add_distrib, ← Finset.mul_sum, A,B]
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦
    (abs_le.mp (fixed_mean_remainder (x i) hm ht.le)).1)
  simp only [Finset.sum_neg_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum] at hsum
  have hsmall : τ^2*C ≤ τ*C := by
    have h := mul_le_mul_of_nonneg_right ht1 ht.le
    exact mul_le_mul_of_nonneg_right (by simpa [pow_two] using h) hC
  have hB := mul_le_mul_of_nonneg_left (neg_abs_le B) ht.le
  have hpos : 0 < A + τ*B - τ^2*C := by
    nlinarith
  refine ⟨τ,ht,?_⟩
  unfold finLogLikelihood
  have hp := mul_pos ht hpos
  change -(τ^3*C) ≤ _ at hsum
  nlinarith

/-- Exact escape classification on every positive-mean sample for a
maximizer of the Poisson-extended likelihood. -/
theorem fin_escape_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x) {p : V}
    (hp : p ∈ domain) (hmax : IsMaxOn (finLogLikelihood logDensity x) domain p) :
    p 1 = 0 ↔ UnivariateML.NegBinomial.variance x ≤ UnivariateML.NegBinomial.mean x := by
  have hp0 : 0 < p 0 := hp.1
  have hp1 : 0 ≤ p 1 := hp.2
  have hp_eq : p = WithLp.toLp 2 ![p 0,p 1] := by
    ext i; fin_cases i <;> rfl
  constructor
  · intro hz
    by_contra! hv
    obtain ⟨τ,ht,hbetter⟩ := overdispersion_improves_face hn x hm hv
    have he : p = truth (p 0) := by
      conv_lhs => rw [hp_eq]
      rw [hz]
      rfl
    have hmem : WithLp.toLp 2 ![UnivariateML.NegBinomial.mean x,τ] ∈ domain :=
      ⟨hm,ht.le⟩
    have hle := hmax hmem
    rw [he] at hle
    exact hbetter.not_ge (hle.trans (face_le_mean hn x hm hp0))
  · intro hv
    by_contra! hz
    have ht : 0 < p 1 := lt_of_le_of_ne hp1 (Ne.symm hz)
    have hq : ( (p 1)⁻¹, (1+p 1*p 0)⁻¹) ∈ UnivariateML.NegBinomial.domain := by
      change 0 < (p 1)⁻¹ ∧ 0 < (1+p 1*p 0)⁻¹ ∧ (1+p 1*p 0)⁻¹ < 1
      refine ⟨by positivity, by positivity, ?_⟩
      apply inv_lt_one_of_one_lt₀
      linarith [mul_pos ht hp0]
    have hlt := (UnivariateML.NegBinomial.poisson_supremum hn hm hv).1 _ hq
    rw [← atlas_likelihood x hp0 ht, ← hp_eq] at hlt
    have he : UnivariateML.NegBinomial.poisson x =
        finLogLikelihood logDensity x (truth (UnivariateML.NegBinomial.mean x)) := by
      rw [atlas_face_likelihood]
      rfl
    rw [he] at hlt
    exact hlt.not_ge (hmax (truth_mem hm))

private theorem empirical_atlas_mean {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (n : ℕ) (ω : Ω) :
    empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω =
      UnivariateML.NegBinomial.mean (fun i : Fin n ↦ sample.obs i ω) := by
  unfold empiricalMean UnivariateML.NegBinomial.mean UnivariateML.NegBinomial.total
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sample.obs i ω : ℝ)) n]
  simp [div_eq_mul_inv,mul_comm]

private theorem empirical_atlas_dispersion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (n : ℕ) (ω : Ω) :
    dispersionStatistic sample n ω = Real.sqrt (n : ℝ) *
      (UnivariateML.NegBinomial.variance (fun i : Fin n ↦ sample.obs i ω) -
      UnivariateML.NegBinomial.mean (fun i : Fin n ↦ sample.obs i ω)) := by
  unfold dispersionStatistic
  rw [empirical_atlas_mean]
  unfold empiricalMean UnivariateML.NegBinomial.variance
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ ((sample.obs i ω : ℝ) - UnivariateML.NegBinomial.mean (fun j : Fin n ↦ sample.obs j ω))^2) n]
  simp [div_eq_mul_inv,mul_comm]

theorem positive_mean_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    Tendsto (fun n ↦ P {ω | empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω ≤ 0})
      atTop (nhds 0) := by
  apply tendsto_order.2
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,hR,hTail⟩ := boundedInProbability_of_limit (score_clt hμ sample) η hη
  have ht : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hTail, eventually_gt_atTop (0 : ℕ),
    ht.eventually (eventually_gt_atTop R)] with n hn hn' hs
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω ≤ 0 at hw
  change R < ‖normalizedScore sample (score μ) n ω‖
  have he := mean_score_identity hμ sample hn' ω
  have h := mul_le_mul_of_nonneg_left (show empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω - μ ≤ -μ by linarith)
    (Real.sqrt_nonneg (n : ℝ))
  rw [he] at h
  have hcoord : Real.sqrt (n : ℝ) ≤ |normalizedScore sample (score μ) n ω 0| := by
    have := neg_le_abs (normalizedScore sample (score μ) n ω 0)
    nlinarith [mul_le_mul_of_nonneg_left this hμ.le]
  exact hs.trans_le (hcoord.trans (PiLp.norm_apply_le (normalizedScore sample (score μ) n ω) (0 : Fin 2)))

theorem escape_bridge {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω 1 = 0 ↔ dispersionStatistic sample n ω ≤ 0)})
      atTop (nhds 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (positive_mean_probability hμ sample).add hmax)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono (t := {ω | empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω ≤ 0} ∪
    {ω | ¬ (m.estimate n ω ∈ domain ∧ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      domain (m.estimate n ω))}) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra hh
  simp only [Set.mem_union, Set.mem_ofPred_eq, not_or, not_le, not_not] at hh
  rw [empirical_atlas_mean] at hh
  have he : IsMaxOn (finLogLikelihood logDensity (fun i : Fin n ↦ sample.obs i ω)) domain
      (m.estimate n ω) := by
    intro q hq
    have hhq := hh.2.2 hq
    simpa only [sampleLogLikelihood_eq_fin] using hhq
  have hfin := fin_escape_iff hn _ hh.1 hh.2.1 he
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 (by exact_mod_cast hn)
  apply hw
  rw [empirical_atlas_dispersion]
  exact hfin.trans ⟨fun h ↦ mul_nonpos_of_nonneg_of_nonpos hs.le (sub_nonpos.mpr h),
    fun h ↦ sub_nonpos.mp (nonpos_of_mul_nonpos_right h hs)⟩

theorem exact_escape_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (nhds (1 / 2)) := by
  apply escape_probability sample m _ (dispersion_clt hμ sample) (escape_bridge hμ sample m hmax)
  exact ne_of_gt (Real.toNNReal_pos.mpr (by positivity))

/-! ## Normalization and finite-prefix Wald consistency -/

private theorem multichoose_prod (r : ℝ) (k : ℕ) :
    Ring.multichoose r k = (∏ j ∈ Finset.range k, (r+(j : ℝ)))/(k.factorial : ℝ) := by
  have h (k : ℕ) : ((ascPochhammer ℝ k).eval r) = ∏ j ∈ Finset.range k,(r+(j : ℝ)) := by
    induction k with
    | zero => simp
    | succ k ih => rw [ascPochhammer_succ_eval, Finset.prod_range_succ, ih]
  have he := Ring.factorial_nsmul_multichoose_eq_ascPochhammer r k
  rw [nsmul_eq_mul, Polynomial.ascPochhammer_smeval_eq_eval, h] at he
  apply (eq_div_iff (by positivity : (k.factorial : ℝ) ≠ 0)).2
  linarith

private theorem exp_atlas_mass (k : ℕ) {μ τ : ℝ} (hm : 0 < μ) (ht : 0 < τ) :
    Real.exp (logDensity k (WithLp.toLp 2 ![μ,τ])) =
      ((1+τ*μ)⁻¹) ^ τ⁻¹ * Ring.multichoose τ⁻¹ k * (1-(1+τ*μ)⁻¹)^k := by
  have hp : 0 < (1+τ*μ)⁻¹ := by positivity
  have hp1 : (1+τ*μ)⁻¹ < 1 := inv_lt_one_of_one_lt₀ (by linarith [mul_pos ht hm])
  rw [atlas_logDensity k hm ht]
  rw [Real.exp_sub,Real.exp_add,Real.exp_add,Real.exp_sum,Real.exp_log (by positivity : (k.factorial : ℝ)>0)]
  have he (j : ℕ) : Real.exp (Real.log (τ⁻¹+(j : ℝ))) = τ⁻¹+j := Real.exp_log (by positivity)
  simp_rw [he]
  rw [mul_comm τ⁻¹ (Real.log (1+τ*μ)⁻¹), Real.exp_mul, Real.exp_log hp, Real.exp_nat_mul, Real.exp_log (sub_pos.mpr hp1),
    multichoose_prod]
  ring

theorem mass_normalized {p : V} (hp : p ∈ domain) :
    HasSum (fun k : ℕ ↦ Real.exp (logDensity k p)) 1 := by
  have hm : 0 < p 0 := hp.1
  have ht : 0 ≤ p 1 := hp.2
  have hvec : p = WithLp.toLp 2 ![p 0,p 1] := by ext i; fin_cases i <;> rfl
  rcases ht.eq_or_lt with hzero | hpos
  · have he : p = truth (p 0) := by
      conv_lhs => rw [hvec]
      rw [← hzero]
      rfl
    rw [he]
    convert hasSum_one_poissonMeasure (Real.toNNReal (p 0)) using 1
    ext k
    simp only [logDensity,truth,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,ite_true,
      Real.exp_sub,Real.exp_nat_mul,Real.exp_log hm,
      Real.exp_log (by positivity : (k.factorial : ℝ)>0), Real.coe_toNNReal _ hm.le, Real.exp_neg]
    ring
  · let q := (1+p 1*p 0)⁻¹
    have hq : 0 < q := by dsimp [q]; positivity
    have hq1 : q < 1 := by dsimp [q]; apply inv_lt_one_of_one_lt₀; linarith [mul_pos hpos hm]
    have hball : (1-q : ℝ) ∈ Metric.eball 0 1 := by
      simp only [Metric.mem_eball, edist_dist, Real.dist_eq, sub_zero, abs_of_pos (sub_pos.mpr hq1)]
      exact ENNReal.ofReal_lt_one.mpr (by linarith)
    have hsum := (Real.one_div_one_sub_rpow_hasFPowerSeriesOnBall_zero (p 1)⁻¹).hasSum hball
    simp only [FormalMultilinearSeries.ofScalars_apply_eq, smul_eq_mul,
      zero_add, sub_sub_cancel] at hsum
    have hsum' := hsum.mul_left (q ^ ((p 1)⁻¹))
    have hval : q ^ ((p 1)⁻¹) * (1/q^((p 1)⁻¹)) = 1 := by
      field_simp [Real.rpow_pos_of_pos hq]
    rw [hval] at hsum'
    convert hsum' using 1
    ext k
    rw [show logDensity k p = logDensity k (WithLp.toLp 2 ![p 0,p 1]) from congrArg (logDensity k) hvec,
      exp_atlas_mass k hm hpos, ← Ring.multichoose_eq]
    ring

@[expose] noncomputable def mass (p : V) (k : ℕ) : ℝ := Real.exp (logDensity k p)

theorem mass_le_one {p : V} (hp : p ∈ domain) (k : ℕ) : mass p k ≤ 1 := by
  have h := mass_normalized hp
  rw [← h.tsum_eq]
  simpa [mass] using h.summable.sum_le_tsum ({k} : Finset ℕ) (fun j _ ↦ (Real.exp_pos _).le)

theorem logDensity_nonpos {p : V} (hp : p ∈ domain) (k : ℕ) : logDensity k p ≤ 0 :=
  Real.exp_le_one_iff.mp (mass_le_one hp k)

private theorem log_factorial_bound (k : ℕ) :
    0 ≤ Real.log (k.factorial : ℝ) ∧ Real.log (k.factorial : ℝ) ≤ (k : ℝ)^2 := by
  have hk : (1 : ℝ) ≤ k.factorial := by exact_mod_cast Nat.factorial_pos k
  refine ⟨Real.log_nonneg hk,?_⟩
  clear hk
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Nat.factorial_succ, Nat.cast_mul, Real.log_mul (by positivity) (by positivity), Nat.cast_succ]
    have h := Real.log_le_sub_one_of_pos (show 0 < (k : ℝ)+1 by positivity)
    nlinarith [Nat.cast_nonneg (α := ℝ) k]

private theorem truth_log_eq (μ : ℝ) (k : ℕ) :
    logDensity k (truth μ) = (k : ℝ)*Real.log μ - Real.log (k.factorial : ℝ) - μ := by
  simp [truth,logDensity]

theorem truth_log_integrable {μ : ℝ} (_hμ : 0 < μ) :
    Integrable (fun k ↦ logDensity k (truth μ)) (poissonMeasure (Real.toNNReal μ)) := by
  have hfac : Integrable (fun k : ℕ ↦ Real.log (k.factorial : ℝ))
      (poissonMeasure (Real.toNNReal μ)) :=
    (integrable_power _ 2).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ by
        rw [Real.norm_of_nonneg (log_factorial_bound k).1]
        exact (log_factorial_bound k).2)
  have h1 : Integrable (fun k : ℕ ↦ (k : ℝ)) (poissonMeasure (Real.toNNReal μ)) := by
    simpa using integrable_power (Real.toNNReal μ) 1
  simp_rw [truth_log_eq]
  exact ((h1.mul_const (Real.log μ)).sub hfac).sub (integrable_const μ)

private theorem truth_mass_eq {μ : ℝ} (hμ : 0 < μ) (k : ℕ) :
    mass (truth μ) k = Real.exp (-μ) * μ^k / (k.factorial : ℝ) := by
  rw [mass,truth_log_eq,Real.exp_sub,Real.exp_sub,Real.exp_nat_mul,
    Real.exp_log hμ,Real.exp_log (by positivity),Real.exp_neg]
  ring

private theorem freq_integral {μ : ℝ} (hμ : 0 < μ) (k : ℕ) :
    (∫ j : ℕ, (if j = k then (1 : ℝ) else 0) ∂poissonMeasure (Real.toNNReal μ)) =
      mass (truth μ) k := by
  rw [show (fun j : ℕ ↦ if j = k then (1 : ℝ) else 0) =
    Set.indicator {k} (fun _ ↦ (1 : ℝ)) by ext j; simp [Set.indicator]]
  rw [integral_indicator (MeasurableSet.singleton k), integral_const,
    measureReal_def, Measure.restrict_apply_univ, poissonMeasure_singleton,
    ENNReal.toReal_ofReal (by positivity), Real.coe_toNNReal _ hμ.le, truth_mass_eq hμ]
  simp

private theorem log_sqrt_bound {t : ℝ} (ht : 0 < t) :
    Real.log t ≤ t - 1 - (Real.sqrt t - 1)^2 := by
  have hs := Real.sqrt_pos.2 ht
  have h := Real.log_le_sub_one_of_pos hs
  have hlog : Real.log t = 2*Real.log (Real.sqrt t) := by
    calc
      _ = Real.log ((Real.sqrt t)^2) := by rw [Real.sq_sqrt ht.le]
      _ = _ := by rw [Real.log_pow]; norm_num
  rw [hlog]
  nlinarith [Real.sq_sqrt ht.le]

/-- An explicit, uniform finite-prefix KL loss if any designated mass differs
from its true value. The missing true tail mass is the only slack. -/
theorem prefix_gap {μ ε : ℝ} (_hμ : 0 < μ) (hε : 0 < ε) (j N : ℕ) (hj : j < N)
    {p : V} (hp : p ∈ domain) (hbad : ε ≤ |mass p j - mass (truth μ) j|) :
    let w := mass (truth μ)
    let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
    (∑ k ∈ Finset.range N, w k * logDensity k p) ≤
      (∑ k ∈ Finset.range N, w k * logDensity k (truth μ)) +
        (1-∑ k ∈ Finset.range N, w k) - gap := by
  let w := mass (truth μ)
  let t := fun k ↦ mass p k / w k
  let g := fun k ↦ w k*(Real.sqrt (t k)-1)^2
  let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
  have hw (k : ℕ) : 0 < w k := Real.exp_pos _
  have ht (k : ℕ) : 0 < t k := div_pos (Real.exp_pos _) (hw k)
  have hg (k : ℕ) : 0 ≤ g k := mul_nonneg (hw k).le (sq_nonneg _)
  have hlog (k : ℕ) : Real.log (t k) = logDensity k p - logDensity k (truth μ) := by
    dsimp [t,w,mass]
    rw [Real.log_div (Real.exp_pos _).ne' (Real.exp_pos _).ne', Real.log_exp, Real.log_exp]
  have hpoint (k : ℕ) : w k * logDensity k p ≤
      w k*logDensity k (truth μ) + (mass p k - w k) - g k := by
    have h := mul_le_mul_of_nonneg_left (log_sqrt_bound (ht k)) (hw k).le
    rw [hlog] at h
    have he : w k*t k = mass p k := by dsimp [t]; field_simp [(hw k).ne']
    dsimp [g] at *
    nlinarith only [h,he]
  have hgj : gap ≤ g j := by
    have hupper : Real.sqrt (t j)+1 ≤ Real.sqrt (1/w j)+1 := by
      gcongr
      exact div_le_div_of_nonneg_right (mass_le_one hp _) (hw _).le
    have hpos : 0 < w j*(Real.sqrt (1/w j)+1) := mul_pos (hw j) (by positivity)
    have he : mass p j - w j = w j*(Real.sqrt (t j)-1)*(Real.sqrt (t j)+1) := by
      have h : w j*t j = mass p j := by dsimp [t]; field_simp [(hw j).ne']
      rw [← h]
      nth_rw 1 [← Real.sq_sqrt (ht j).le]
      ring
    rw [he,abs_mul,abs_mul,abs_of_pos (hw j),abs_of_nonneg (by positivity : 0 ≤ Real.sqrt (t j)+1)] at hbad
    have h := hbad.trans (mul_le_mul_of_nonneg_left hupper (mul_nonneg (hw j).le (abs_nonneg _)))
    have hh : ε/(w j*(Real.sqrt (1/w j)+1)) ≤ |Real.sqrt (t j)-1| := by
      apply (div_le_iff₀ hpos).2
      linarith
    dsimp [gap,g]
    rw [← sq_abs (Real.sqrt (t j)-1)]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hh 2) (hw j).le
  have htotal : ∑ k ∈ Finset.range N, mass p k ≤ 1 := by
    rw [← (mass_normalized hp).tsum_eq]
    exact (mass_normalized hp).summable.sum_le_tsum _ (fun _ _ ↦ (Real.exp_pos _).le)
  have hgsum : gap ≤ ∑ k ∈ Finset.range N, g k :=
    hgj.trans (Finset.single_le_sum (fun k _ ↦ hg k) (Finset.mem_range.mpr hj))
  have hsum := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ hpoint k)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib] at hsum
  linarith

@[expose] noncomputable def frequency {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (k n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample (fun x ↦ if x=k then (1 : ℝ) else 0) n ω

private theorem frequency_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) (k : ℕ) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ frequency sample k n ω) atTop (nhds (mass (truth μ) k)) := by
  have hi : Integrable (fun x : ℕ ↦ if x=k then (1 : ℝ) else 0)
      (poissonMeasure (Real.toNNReal μ)) :=
    (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun x ↦ by split_ifs <;> norm_num)
  have h := sample.empiricalMean_tendsto_ae Measurable.of_discrete hi
  rw [freq_integral hμ] at h
  exact h

private theorem empirical_prefix_le {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (N n : ℕ) (ω : Ω)
    {p : V} (hp : p ∈ domain) :
    empiricalMean sample (fun k ↦ logDensity k p) n ω ≤
      ∑ k ∈ Finset.range N, frequency sample k n ω * logDensity k p := by
  have hpt (x : ℕ) : logDensity x p ≤
      ∑ k ∈ Finset.range N, (if x=k then (1 : ℝ) else 0) * logDensity k p := by
    simp only [ite_mul,one_mul,zero_mul]
    rw [Finset.sum_ite_eq]
    split_ifs
    · exact le_rfl
    · exact logDensity_nonpos hp x
  unfold frequency empiricalMean
  simp only [smul_eq_mul]
  calc
    _ ≤ (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, ∑ k ∈ Finset.range N,
        (if sample.obs i ω=k then (1 : ℝ) else 0)*logDensity k p) :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hpt _) (by positivity)
    _ = _ := by
      rw [Finset.sum_comm,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro k hk
      rw [← Finset.sum_mul]
      ring

private theorem prefix_error_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) (N : ℕ) :
    TendstoInMeasure P (fun n ω ↦ (∑ k ∈ Finset.range N,
      |frequency sample k n ω - mass (truth μ) k|) +
      |empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω -
        ∫ k, logDensity k (truth μ) ∂poissonMeasure (Real.toNNReal μ)|)
      atTop (fun _ ↦ 0) := by
  let w := mass (truth μ)
  let L := ∫ k, logDensity k (truth μ) ∂poissonMeasure (Real.toNNReal μ)
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    have hfreq (k : ℕ) : AEMeasurable (fun ω ↦ |frequency sample k n ω-w k|) P :=
      continuous_abs.measurable.comp_aemeasurable
        ((empirical_aemeasurable sample _ n).sub_const _)
    have hL : AEMeasurable (fun ω ↦ |empiricalMean sample
        (fun k ↦ logDensity k (truth μ)) n ω-L|) P :=
      continuous_abs.measurable.comp_aemeasurable ((empirical_aemeasurable sample _ n).sub_const _)
    exact ((Finset.aemeasurable_fun_sum _ (fun k _ ↦ hfreq k)).add hL).aestronglyMeasurable
  have he : ∀ᵐ ω ∂P, ∀ k : ℕ, Tendsto (fun n ↦ frequency sample k n ω) atTop (nhds (w k)) :=
    ae_all_iff.mpr (frequency_ae hμ sample)
  have hL := sample.empiricalMean_tendsto_ae Measurable.of_discrete (truth_log_integrable hμ)
  filter_upwards [he,hL] with ω hω hL
  have hfreq (k : ℕ) : Tendsto (fun n ↦ |frequency sample k n ω-w k|) atTop (nhds 0) := by
    simpa using ((hω k).sub_const (w k)).abs
  have hsum : Tendsto (fun n ↦ ∑ k ∈ Finset.range N, |frequency sample k n ω-w k|) atTop (nhds 0) := by
    induction N with
    | zero => simp
    | succ N ih =>
      simp only [Finset.sum_range_succ]
      simpa using ih.add (hfreq N)
  change Tendsto _ atTop (nhds L) at hL
  have hL' : Tendsto (fun n ↦ |empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω-L|)
      atTop (nhds 0) := by simpa using (hL.sub_const L).abs
  simpa using hsum.add hL'

/-- Finite-prefix Wald argument: the likelihood competitor's mass at any
fixed count converges to the true mass, without a compactness assumption. -/
theorem fitted_mass_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (j : ℕ) :
    TendstoInMeasure P (fun n ω ↦ mass (m.estimate n ω) j) atTop (fun _ ↦ mass (truth μ) j) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let w := mass (truth μ)
  let L := ∫ k, logDensity k (truth μ) ∂poissonMeasure (Real.toNNReal μ)
  let G := w j * (ε / (w j*(Real.sqrt (1/w j)+1)))^2
  have hw (k : ℕ) : 0 < w k := Real.exp_pos _
  have hG : 0 < G := mul_pos (hw j) (sq_pos_of_pos (div_pos hε (mul_pos (hw j) (by positivity))))
  have hL : L ≤ 0 := integral_nonpos (logDensity_nonpos (truth_mem hμ))
  have hsumL : HasSum (fun k ↦ w k*logDensity k (truth μ)) L := by
    have h := hasSum_integral_poissonMeasure (truth_log_integrable hμ)
    convert h using 1
    ext k
    rw [show w k = Real.exp (-μ)*μ^k/(k.factorial : ℝ) from truth_mass_eq hμ k]
    simp [Real.coe_toNNReal _ hμ.le]
  have hsumW := (mass_normalized (truth_mem hμ)).tendsto_sum_nat
  have hsumLT := hsumL.tendsto_sum_nat
  obtain ⟨N,hNj,hNL,hNW⟩ := ((eventually_gt_atTop j).and
    ((hsumLT.eventually (Iio_mem_nhds (show L < L+G/4 by linarith))).and
      (hsumW.eventually (Ioi_mem_nhds (show 1-G/4 < (1 : ℝ) by linarith))))).exists
  let α := G/(8*(|L|+G+1))
  have hα : 0 < α := div_pos hG (by positivity)
  have hα1 : α ≤ 1 := by
    dsimp [α]; apply (div_le_one (by positivity)).2; linarith [abs_nonneg L]
  have hαG : α*(|L|+G+1) = G/8 := by
    dsimp [α]; field_simp
  have hpop {p : V} (hp : p ∈ domain) (hbad : ε ≤ |mass p j-w j|) :
      (∑ k ∈ Finset.range N, w k*logDensity k p) ≤ L-G/2 := by
    have h := prefix_gap hμ hε j N hNj hp hbad
    change _ ≤ _ + (1-∑ k ∈ Finset.range N, w k)-G at h
    have hNW' : 1-G/4 < ∑ k ∈ Finset.range N, w k := hNW
    have hNL' : ∑ k ∈ Finset.range N, w k*logDensity k (truth μ) < L+G/4 := hNL
    linarith
  obtain ⟨k₀,hk₀,hmin⟩ := (Finset.range N).exists_min_image w ⟨j,Finset.mem_range.mpr hNj⟩
  let δ := min (α*w k₀) (G/8)
  have hδ : 0 < δ := lt_min (mul_pos hα (hw _)) (by positivity)
  let E (n : ℕ) (ω : Ω) := (∑ k ∈ Finset.range N, |frequency sample k n ω-w k|) +
    |empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω-L|
  have hE := tendstoInMeasure_iff_norm.mp (prefix_error_lln hμ sample N) δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hmax) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono (t := {ω | δ ≤ ‖E n ω - 0‖} ∪
    {ω | ¬ (m.estimate n ω ∈ domain ∧ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      domain (m.estimate n ω))}) ?_).trans (measure_union_le _ _)
  intro ω hwbad
  by_contra hgood
  simp only [Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not,sub_zero] at hgood
  let p := m.estimate n ω
  have hp : p ∈ domain := hgood.2.1
  have hbad : ε ≤ |mass p j-w j| := hwbad
  have hEsmall : E n ω < δ := lt_of_le_of_lt (le_abs_self _) hgood.1
  have hfreq (k : ℕ) (hk : k ∈ Finset.range N) : (1-α)*w k ≤ frequency sample k n ω := by
    have hsum := Finset.single_le_sum (f := fun k ↦ |frequency sample k n ω-w k|)
      (fun k _ ↦ abs_nonneg _) hk
    have hlt : |frequency sample k n ω-w k| < δ := by
      apply lt_of_le_of_lt hsum
      exact lt_of_le_of_lt (le_add_of_nonneg_right (abs_nonneg _)) hEsmall
    have hδk : δ ≤ α*w k := (min_le_left _ _).trans
      (mul_le_mul_of_nonneg_left (hmin k hk) hα.le)
    have hneg := (abs_lt.mp (hlt.trans_le hδk)).1
    linarith
  have htruth : L-G/8 < empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω := by
    have hlt : |empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω-L| < G/8 :=
      (lt_of_le_of_lt (le_add_of_nonneg_left (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _)) hEsmall).trans_le
        (min_le_right _ _)
    linarith [(abs_lt.mp hlt).1]
  have hfit := empirical_prefix_le sample N n ω hp
  have hbound : (∑ k ∈ Finset.range N, frequency sample k n ω*logDensity k p) ≤
      (1-α)*(∑ k ∈ Finset.range N, w k*logDensity k p) := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro k hk
    rw [← mul_assoc]
    exact mul_le_mul_of_nonpos_right (hfreq k hk) (logDensity_nonpos hp k)
  have hwin := mul_le_mul_of_nonneg_left (hpop hp hbad) (sub_nonneg.mpr hα1)
  have hfactor : (1-α)*(L-G/2) ≤ L-G/4 := by
    have h := mul_le_mul_of_nonneg_left (show -L+G/2 ≤ |L|+G+1 by linarith [neg_le_abs L]) hα.le
    rw [hαG] at h
    nlinarith
  have hdom := hgood.2.2 (truth_mem hμ)
  have hdom' : empiricalMean sample (fun k ↦ logDensity k (truth μ)) n ω ≤
      empiricalMean sample (fun k ↦ logDensity k p) n ω := by
    unfold empiricalMean
    exact mul_le_mul_of_nonneg_left hdom (by positivity)
  linarith [hdom'.trans (hfit.trans (hbound.trans (hwin.trans hfactor)))]

theorem mass_ratio_one {p : V} (hp : p ∈ domain) :
    mass p 1 / mass p 0 = p 0/(1+p 1*p 0) := by
  have hm : 0 < p 0 := hp.1
  have ht : 0 ≤ p 1 := hp.2
  have hu : 0 < 1+p 1*p 0 := by positivity
  rw [mass,mass,← Real.exp_sub,← Real.exp_log (div_pos hm hu)]
  congr 1
  unfold logDensity
  rw [Real.log_div hm.ne' hu.ne']
  by_cases hz : p 1 = 0
  · simp [hz]
  · simp [hz]
    ring

theorem mass_ratio_two {p : V} (hp : p ∈ domain) :
    mass p 2 / mass p 1 = p 0*(1+p 1)/(2*(1+p 1*p 0)) := by
  have hm : 0 < p 0 := hp.1
  have ht : 0 ≤ p 1 := hp.2
  have hu : 0 < 1+p 1*p 0 := by positivity
  have ht' : 0 < 1+p 1 := by positivity
  rw [mass,mass,← Real.exp_sub,← Real.exp_log (div_pos (mul_pos hm ht') (by positivity))]
  congr 1
  unfold logDensity
  rw [Real.log_div (mul_pos hm ht').ne' (by positivity),
    Real.log_mul hm.ne' ht'.ne', Real.log_mul (by norm_num) hu.ne']
  by_cases hz : p 1 = 0
  · norm_num [hz, Finset.sum_range_succ]
    ring
  · norm_num [hz, Finset.sum_range_succ]
    ring

@[expose] noncomputable def recover (q : ℝ × ℝ × ℝ) : V :=
  let τ := 2*q.1*q.2.2/q.2.1^2-1
  WithLp.toLp 2 ![q.2.1/(q.1-τ*q.2.1), τ]

theorem recover_mass {p : V} (hp : p ∈ domain) :
    recover (mass p 0,mass p 1,mass p 2) = p := by
  have hm : 0 < p 0 := hp.1
  have ht : 0 ≤ p 1 := hp.2
  have h0 : 0 < mass p 0 := Real.exp_pos _
  have h1 : 0 < mass p 1 := Real.exp_pos _
  have h2 : 0 < mass p 2 := Real.exp_pos _
  have hu : 0 < 1+p 1*p 0 := by positivity
  have hA := (div_eq_div_iff h0.ne' hu.ne').mp (mass_ratio_one hp)
  have hB := (div_eq_div_iff h1.ne' (mul_pos (by norm_num) hu).ne').mp (mass_ratio_two hp)
  have hτ : 2*mass p 0*mass p 2/(mass p 1)^2-1 = p 1 := by
    have he : mass p 1 = p 0*mass p 0/(1+p 1*p 0) := (eq_div_iff hu.ne').2 hA
    have he' : mass p 2 = p 0*(1+p 1)*mass p 1/(2*(1+p 1*p 0)) :=
      (eq_div_iff (mul_pos (by norm_num) hu).ne').2 hB
    rw [he',he]
    field_simp
    ring
  have hd : mass p 0 - p 1*mass p 1 = mass p 1/p 0 := by
    apply (eq_div_iff hm.ne').2
    nlinarith [hA]
  have hmu : mass p 1/(mass p 0-p 1*mass p 1) = p 0 := by
    rw [hd]; field_simp
  ext i; fin_cases i
  · change mass p 1/(mass p 0-(2*mass p 0*mass p 2/(mass p 1)^2-1)*mass p 1) = p 0
    rw [hτ,hmu]
  · exact hτ

theorem recover_continuousAt_truth {μ : ℝ} (hμ : 0 < μ) :
    ContinuousAt recover (mass (truth μ) 0,mass (truth μ) 1,mass (truth μ) 2) := by
  let q := (mass (truth μ) 0,mass (truth μ) 1,mass (truth μ) 2)
  let t : ℝ × ℝ × ℝ → ℝ := fun x ↦ 2*x.1*x.2.2/x.2.1^2-1
  have h1 : 0 < q.2.1 := Real.exp_pos _
  have h0 : 0 < q.1 := Real.exp_pos _
  have ht : ContinuousAt t q := by
    dsimp [t]
    apply ContinuousAt.sub _ continuousAt_const
    apply ContinuousAt.div (by fun_prop) (by fun_prop)
    positivity
  have ht0 : t q = 0 := by
    have he := congrArg (fun p : V ↦ p 1) (recover_mass (truth_mem hμ))
    exact he
  have hd : q.1-t q*q.2.1 ≠ 0 := by rw [ht0,zero_mul,sub_zero]; exact h0.ne'
  have hm : ContinuousAt (fun x : ℝ × ℝ × ℝ ↦ x.2.1/(x.1-t x*x.2.1)) q :=
    continuousAt_snd.fst.div (continuousAt_fst.sub (ht.mul continuousAt_snd.fst)) hd
  change ContinuousAt (fun x ↦ WithLp.toLp 2 ![x.2.1/(x.1-t x*x.2.1),t x]) q
  fun_prop

/-- Global consistency on the Poisson-extended model. The finite-prefix
Wald argument controls masses at 0, 1 and 2, and their ratios recover both
parameters continuously at a positive Poisson truth. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate (truth μ) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let w := mass (truth μ)
  obtain ⟨δ,hδ,hcont⟩ := Metric.continuousAt_iff.mp (recover_continuousAt_truth hμ) ε hε
  have h0 := tendstoInMeasure_iff_dist.mp (fitted_mass_consistent hμ sample m hmax 0) δ hδ
  have h1 := tendstoInMeasure_iff_dist.mp (fitted_mass_consistent hμ sample m hmax 1) δ hδ
  have h2 := tendstoInMeasure_iff_dist.mp (fitted_mass_consistent hμ sample m hmax 2) δ hδ
  let B (j n : ℕ) := {ω | δ ≤ dist (mass (m.estimate n ω) j) (w j)}
  let F (n : ℕ) := {ω | ¬ (m.estimate n ω ∈ domain ∧ IsMaxOn
    (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ((h0.add h1).add h2).add hmax)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono (t := B 0 n ∪ B 1 n ∪ B 2 n ∪ F n) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
  intro ω hw
  by_contra hgood
  simp only [Set.mem_union,not_or,B,F,Set.mem_ofPred_eq,not_le,not_not] at hgood
  have hp := hgood.2.1
  have hdist : dist (mass (m.estimate n ω) 0,mass (m.estimate n ω) 1,mass (m.estimate n ω) 2)
      (w 0,w 1,w 2) < δ := by
    simp only [Prod.dist_eq,max_lt_iff]
    exact ⟨hgood.1.1.1,hgood.1.1.2,hgood.1.2⟩
  have h := hcont hdist
  rw [recover_mass hp,recover_mass (truth_mem hμ)] at h
  exact (not_lt_of_ge hw) h

/-! ## Unconditional joint cone limit -/

theorem logDensity_measurable : Measurable (fun q : ℕ × V ↦ logDensity q.1 q.2) := by
  apply measurable_from_prod_countable_right
  intro k
  change Measurable (logDensity k)
  unfold logDensity
  apply Measurable.ite
  · exact measurableSet_eq_fun (by fun_prop) measurable_const
  · fun_prop
  · have hsum : Measurable (fun p : V ↦ ∑ j ∈ Finset.range k, Real.log (1+(j : ℝ)*p 1)) := by
      apply Finset.measurable_fun_sum
      intro j hj; fun_prop
    fun_prop

theorem likelihood_increment_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (truth μ)) P := by
  unfold sampleLogLikelihood
  apply AEMeasurable.sub
  · apply Finset.aemeasurable_fun_sum
    intro i hi
    exact logDensity_measurable.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)
  · apply Finset.aemeasurable_fun_sum
    intro i hi
    exact logDensity_measurable.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk aemeasurable_const)

@[expose] noncomputable def coneProjection (μ : ℝ) (z : V) : V :=
  WithLp.toLp 2 ![μ*z 0, max 0 ((2/μ^2)*z 1)]

theorem coneProjection_argmax {μ : ℝ} (hμ : 0 < μ) (z : V) :
    argmax (C := tangent domain (truth μ)) isClosed_closure
      (zero_mem_tangent domain (truth μ) (truth_mem hμ)) (positiveInformation hμ) z =
      coneProjection μ z := by
  let b := coneProjection μ z
  have hb : b ∈ tangent domain (truth μ) := by
    rw [tangent_eq hμ]
    change 0 ≤ ⟪normal,b⟫
    rw [normal_inner]
    exact le_max_left _ _
  have hcrit (x : V) : criterion (information μ) z x =
      μ⁻¹*(x 0)^2/2 + μ^2*(x 1)^2/4 - z 0*x 0 - z 1*x 1 := by
    rw [criterion,information_inner,PiLp.inner_apply,Fin.sum_univ_two]
    simp only [RCLike.inner_apply,conj_trivial]
    ring
  have hmin : IsMinOn (criterion (information μ) z) (tangent domain (truth μ)) b := by
    intro x hx
    rw [tangent_eq hμ] at hx
    have hx' : 0 ≤ x 1 := by simpa [normal_inner] using hx
    change criterion (information μ) z b ≤ criterion (information μ) z x
    rw [hcrit,hcrit]
    change μ⁻¹*(μ*z 0)^2/2 + μ^2*(max 0 ((2/μ^2)*z 1))^2/4 -
      z 0*(μ*z 0) - z 1*max 0 ((2/μ^2)*z 1) ≤ _
    have hfirst : μ⁻¹*(μ*z 0)^2/2-z 0*(μ*z 0) ≤ μ⁻¹*(x 0)^2/2-z 0*x 0 := by
      have h := mul_nonneg (inv_nonneg.mpr hμ.le) (sq_nonneg (x 0-μ*z 0))
      field_simp at h ⊢
      nlinarith
    have hsecond : μ^2*(max 0 ((2/μ^2)*z 1))^2/4-z 1*max 0 ((2/μ^2)*z 1) ≤
        μ^2*(x 1)^2/4-z 1*x 1 := by
      by_cases hz : 0 ≤ z 1
      · rw [max_eq_right (mul_nonneg (by positivity) hz)]
        have h := sq_nonneg (μ^2*x 1-2*z 1)
        field_simp at *
        nlinarith
      · rw [max_eq_left (mul_nonpos_of_nonneg_of_nonpos (by positivity) (le_of_not_ge hz))]
        have h := mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hz) hx'
        nlinarith [mul_nonneg (sq_nonneg μ) (sq_nonneg (x 1))]
    linarith
  have hspec := argmax_spec isClosed_closure
    (zero_mem_tangent domain (truth μ) (truth_mem hμ)) (positiveInformation hμ) z
  exact argmax_unique (tangent_convex domain (truth μ) domain_convex (truth_mem hμ))
    (positiveInformation hμ) hspec.1 hb hspec.2 hmin

/-- Unconditional joint limit and exact face probability for sequences that
maximize on the Poisson-extended model with probability tending to one. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate (truth μ) ∧
    TendstoInDistribution (rootNError m.estimate (truth μ)) atTop (coneProjection μ)
      (fun _ ↦ P) (multivariateGaussian 0 (scoreCovariance μ)) ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (nhds (1 / 2)) := by
  have hcons := consistent hμ sample m hmax
  have hexp := expansions hμ sample
  have hlim := (local_mle_limit domain_convex (truth_mem hμ) (positiveInformation hμ)
    (score_clt hμ sample) hexp.1 hexp.2 m hmax hcons
    (likelihood_increment_measurable sample m)).1
  refine ⟨hcons,?_,exact_escape_limit hμ sample m hmax⟩
  exact hlim.congr (fun n ↦ ae_of_all _ (fun _ ↦ rfl))
    (ae_of_all _ (fun z ↦ coneProjection_argmax hμ z))

/-! ## Operational escape test and localization -/

/-- Integer form of the escape test: no rounding or variance subtraction. -/
theorem dispersion_count_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    UnivariateML.NegBinomial.variance x ≤ UnivariateML.NegBinomial.mean x ↔
      2*n*(∑ i, (x i).choose 2) ≤ (∑ i, x i)^2 := by
  let S := ∑ i, (x i : ℝ)
  let Q := ∑ i, ((x i).choose 2 : ℝ)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hQ (k : ℕ) : 2*(k.choose 2 : ℝ) = (k : ℝ)^2-k := by
    have he : 2*k.choose 2 = k*(k-1) := by
      rw [mul_comm 2, Nat.choose_two_right, Nat.div_two_mul_two_of_even (Nat.even_mul_pred_self k)]
    by_cases hk : k = 0
    · simp [hk]
    · have hc : (2 : ℝ)*(k.choose 2 : ℝ) = (k : ℝ)*(k-1 : ℕ) := by exact_mod_cast he
      rw [Nat.cast_sub (Nat.one_le_iff_ne_zero.mpr hk)] at hc
      push_cast at hc
      linarith
  have hsum : (∑ i, (x i : ℝ)^2) = 2*Q+S := by
    dsimp [Q,S]
    rw [Finset.mul_sum, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    linarith [hQ (x i)]
  have hv : UnivariateML.NegBinomial.variance x = (2*Q+S)/n - (S/n)^2 := by
    unfold UnivariateML.NegBinomial.variance UnivariateML.NegBinomial.mean UnivariateML.NegBinomial.total
    change (∑ i, ((x i : ℝ)-S/n)^2)/(n : ℝ) = _
    simp_rw [show ∀ y : ℝ, (y-S/n)^2 = y^2 - 2*(S/n)*y+(S/n)^2 by intro y; ring]
    rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,hsum]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    change ((2*Q+S)-2*(S/n)*S+n*(S/n)^2)/(n : ℝ) = _
    field_simp
    ring
  rw [hv]
  change (2*Q+S)/(n : ℝ)-(S/n)^2 ≤ S/n ↔ _
  have he : (2*Q+S)/(n : ℝ)-(S/n)^2 ≤ S/n ↔ 2*(n : ℝ)*Q ≤ S^2 := by
    field_simp
    constructor <;> intro h <;> nlinarith
  rw [he]
  dsimp [S,Q]
  exact_mod_cast Iff.rfl

theorem fin_escape_count_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x) {p : V}
    (hp : p ∈ domain) (hmax : IsMaxOn (finLogLikelihood logDensity x) domain p) :
    p 1 = 0 ↔ 2*n*(∑ i, (x i).choose 2) ≤ (∑ i, x i)^2 :=
  (fin_escape_iff hn x hm hp hmax).trans (dispersion_count_iff hn x)

/-- The frequency of ones excludes arbitrarily large inverse size:
a competitive empirical log likelihood bounded below by `-C` and a
frequency of ones at least `c > 0` force this deterministic bound. -/
theorem frequency_one_localizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (n : ℕ) (ω : Ω)
    {p : V} (hp : p ∈ domain) {c C : ℝ} (hc : 0 < c) (hC : 0 ≤ C)
    (hfreq : c ≤ frequency sample 1 n ω)
    (hcomp : -C ≤ empiricalMean sample (fun k ↦ logDensity k p) n ω) :
    p 1 ≤ Real.exp (C/c) := by
  have hm : 0 < p 0 := hp.1
  have ht : 0 ≤ p 1 := hp.2
  by_contra! hbad
  have ht' : 0 < p 1 := (Real.exp_pos _).trans hbad
  have hu : 0 < 1+p 1*p 0 := by positivity
  have h0 : 0 < mass p 0 := Real.exp_pos _
  have h1 : 0 < mass p 1 := Real.exp_pos _
  have he := (div_eq_div_iff h0.ne' hu.ne').mp (mass_ratio_one hp)
  have hupper : mass p 1 ≤ 1/p 1 := by
    have he' : mass p 1 = mass p 0 * (p 0/(1+p 1*p 0)) := by
      field_simp
      linarith [he]
    rw [he']
    calc
      _ ≤ 1*(p 0/(1+p 1*p 0)) := mul_le_mul_of_nonneg_right (mass_le_one hp 0) (by positivity)
      _ ≤ _ := by rw [one_mul]; apply (div_le_div_iff₀ hu ht').2; ring_nf; linarith
  have hlog := Real.log_le_log h1 hupper
  rw [mass,Real.log_exp,one_div,Real.log_inv] at hlog
  have hτlog : C/c < Real.log (p 1) := (Real.lt_log_iff_exp_lt ht').2 hbad
  have hτpos : 0 ≤ Real.log (p 1) := (div_nonneg hC hc.le).trans hτlog.le
  have hprefix := empirical_prefix_le sample 2 n ω hp
  norm_num [Finset.sum_range_succ] at hprefix
  have hfn : 0 ≤ frequency sample 0 n ω := by
    unfold frequency empiricalMean
    exact mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ by dsimp; split_ifs <;> norm_num)
  have hdrop := mul_nonpos_of_nonneg_of_nonpos hfn (logDensity_nonpos hp 0)
  have hfreq' := mul_le_mul_of_nonpos_right hfreq (neg_nonpos.mpr hτpos)
  have hlog' := mul_le_mul_of_nonneg_left hlog (hc.le.trans hfreq)
  have hlt := (div_lt_iff₀ hc).mp hτlog
  linarith

end Asymptotics.Face.NBinom

end
