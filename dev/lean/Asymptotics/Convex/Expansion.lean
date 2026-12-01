module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Moments.Variance

set_option linter.style.header false

/-! # From one-observation moments to a local expansion

Chebyshev's inequality applies row by row to the sum of the likelihood
remainders. The mean of the sum supplies the quadratic term, and the summed
variance controls the fluctuation about that mean.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- The independent-sum step of Hjort–Pollard Theorem 2.1. For a fixed local
direction, use the one-observation remainder at that direction divided by
the square root of the sample size as `R n`. -/
theorem iid_sum_tendstoInMeasure_of_moments (sample : IIDSample P ν)
    {R : ℕ → X → ℝ} (hR : ∀ n, Measurable (R n)) (h₂ : ∀ n, MemLp (R n) 2 ν)
    {q : ℝ}
    (hmean : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, R n x ∂ν) atTop (𝓝 q))
    (hvar : Tendsto (fun n : ℕ ↦ (n : ℝ) * Var[R n; ν]) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ ∑ i ∈ Finset.range n, R n (sample.obs i ω))
      atTop (fun _ ↦ q) := by
  let Y (n i : ℕ) (ω : Ω) := R n (sample.obs i ω)
  let S (n : ℕ) : Ω → ℝ := ∑ i ∈ Finset.range n, Y n i
  have hY (n i : ℕ) : MemLp (Y n i) 2 P := (sample.law i).memLp_comp (h₂ n)
  have hS (n : ℕ) : MemLp (S n) 2 P := by
    change MemLp (∑ i ∈ Finset.range n, Y n i) 2 P
    exact memLp_finsetSum' _ (fun i _ ↦ hY n i)
  have hE (n : ℕ) : (∫ ω, S n ω ∂P) = (n : ℝ) * ∫ x, R n x ∂ν := by
    change (∫ ω, (∑ i ∈ Finset.range n, Y n i) ω ∂P) = _
    simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hY n i).integrable (by norm_num))]
    have h (i : ℕ) : (∫ ω, Y n i ω ∂P) = ∫ x, R n x ∂ν :=
      (sample.law i).integral_comp (h₂ n).aestronglyMeasurable
    simp [h]
  have hV (n : ℕ) : Var[S n; P] = (n : ℝ) * Var[R n; ν] := by
    change Var[∑ i ∈ Finset.range n, Y n i; P] = _
    rw [IndepFun.variance_sum (fun i _ ↦ hY n i)]
    · have h (i : ℕ) : Var[Y n i; P] = Var[R n; ν] := by
        rw [← covariance_self (hY n i).aemeasurable, ← covariance_self (hR n).aemeasurable]
        exact (sample.law i).covariance_fun_comp (hR n).aemeasurable (hR n).aemeasurable
      simp [h]
    · intro i _ j _ hij
      exact (sample.independent.indepFun hij).comp (hR n) (hR n)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hSeq (n : ℕ) (ω : Ω) : S n ω = ∑ i ∈ Finset.range n, R n (sample.obs i ω) :=
    Finset.sum_apply _ _ _
  simp_rw [← hSeq]
  have hmean' : Tendsto (fun n ↦ (∫ ω, S n ω ∂P)) atTop (𝓝 q) := by
    simpa only [hE] using hmean
  have hvar' : Tendsto (fun n ↦ Var[S n; P]) atTop (𝓝 0) := by
    simpa only [hV] using hvar
  have hlim := ENNReal.tendsto_ofReal (hvar'.div_const ((ε / 2) ^ 2))
  have hclose := (Metric.tendsto_nhds.mp hmean') (ε / 2) (by positivity)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hlim) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hclose] with n hn
  refine (measure_mono ?_).trans (meas_ge_le_variance_div_sq (hS n) (by positivity : 0 < ε / 2))
  intro ω hw
  change ε ≤ ‖S n ω - q‖ at hw
  change ε / 2 ≤ |S n ω - ∫ ω, S n ω ∂P|
  rw [Real.dist_eq] at hn
  rw [Real.norm_eq_abs] at hw
  have htri := abs_sub_le (S n ω) (∫ ω, S n ω ∂P) q
  linarith

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- The one-observation remainder for the negative log-likelihood increment,
after subtracting its linear term. -/
@[expose] def likelihoodRemainder (logDensity : X → E → ℝ) (score : X → E)
    (truth h : E) (x : X) : ℝ :=
  logDensity x truth - logDensity x (truth + h) + ⟪score x, h⟫

/-- The expected quadratic expansion and negligible remainder variance,
evaluated along a root-sample-size direction, imply the pointwise hypothesis
in the concave MLE theorem. -/
theorem likelihood_pointwise_of_moments (sample : IIDSample P ν)
    (logDensity : X → E → ℝ) (score : X → E) (truth h : E) {q : ℝ}
    (hR : ∀ n : ℕ, Measurable
      (likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h)))
    (h₂ : ∀ n : ℕ, MemLp
      (likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h)) 2 ν)
    (hmean : Tendsto (fun n : ℕ ↦ (n : ℝ) *
      ∫ x, likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h) x ∂ν)
      atTop (𝓝 q))
    (hvar : Tendsto (fun n : ℕ ↦ (n : ℝ) *
      Var[likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h); ν])
      atTop (𝓝 0)) :
    TendstoInMeasure P
      (fun n ω ↦ (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) truth -
        logDensity (sample.obs i ω) (truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
        ⟪(Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω), h⟫)
      atTop (fun _ ↦ q) := by
  have ht := iid_sum_tendstoInMeasure_of_moments sample hR h₂ hmean hvar
  refine ht.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) Filter.EventuallyEq.rfl
  simp [likelihoodRemainder, real_inner_smul_left, real_inner_smul_right, sum_inner,
    Finset.sum_add_distrib, Finset.mul_sum]

end Asymptotics

end
