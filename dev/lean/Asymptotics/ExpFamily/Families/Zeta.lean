module

public import Asymptotics.ExpFamily.Basic
import Mathlib.Analysis.PSeries

set_option linter.style.header false

/-! # Zeta maximum likelihood for exponent greater than one -/

public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.ExpFamily.Zeta

local notation "V" => EuclideanSpace ℝ (Fin 1)

/-- Observation index zero represents count one. -/
private noncomputable def logCount (n : ℕ) : ℝ := -Real.log ((n + 1 : ℕ) : ℝ)

private noncomputable def embed (x : ℝ) : V := WithLp.toLp 2 (fun _ ↦ x)

private noncomputable def statistic (n : ℕ) : V := embed (logCount n)

private theorem statistic_inner (n : ℕ) (s : V) : ⟪statistic n, s⟫ = s 0 * logCount n := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed]

@[expose] def domain : Set V := {s | 1 < s 0}

noncomputable def normalizer (s : ℝ) : ℝ := ∑' n : ℕ, ((n + 1 : ℕ) : ℝ) ^ (-s)

private theorem summable_terms {s : ℝ} (hs : 1 < s) :
    Summable (fun n : ℕ ↦ ((n + 1 : ℕ) : ℝ) ^ (-s)) :=
  (summable_nat_add_iff 1).mpr (Real.summable_nat_rpow.mpr (by linarith))

private theorem normalizer_pos {s : ℝ} (hs : 1 < s) : 0 < normalizer s :=
  (summable_terms hs).tsum_pos (fun n ↦ by positivity) 0 (by positivity)

@[expose] noncomputable def logDensity (n : ℕ) (s : V) : ℝ :=
  -(s 0 * Real.log ((n + 1 : ℕ) : ℝ)) - Real.log (normalizer (s 0))

private theorem exp_logDensity (s : V) (hs : s ∈ domain) (n : ℕ) :
    Real.exp (logDensity n s) = ((n + 1 : ℕ) : ℝ) ^ (-(s 0)) / normalizer (s 0) := by
  rw [logDensity, Real.exp_sub, Real.exp_log (normalizer_pos hs),
    Real.rpow_def_of_pos (by positivity)]
  congr 2
  ring

noncomputable def model : Model ℕ 1 where
  base := Measure.count
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 1 < x 0 at hx
    change 1 < y 0 at hy
    change 1 < a * x 0 + b * y 0
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using hy
    · nlinarith [mul_pos ha (sub_pos.mpr hx),
        mul_nonneg hb (sub_nonneg.mpr hy.le)]
  partition s := Real.log (normalizer (s 0))
  normalized s hs := by
    simp_rw [lintegral_count, statistic_inner, logCount, mul_neg]
    change (∑' n : ℕ, ENNReal.ofReal (Real.exp (logDensity n s))) = 1
    simp_rw [exp_logDensity s hs]
    have hsum := (summable_terms hs).div_const (normalizer (s 0))
    rw [← ENNReal.ofReal_tsum_of_nonneg (fun n ↦ by
      exact div_nonneg (by positivity) (normalizer_pos hs).le) hsum, tsum_div_const]
    change ENNReal.ofReal (normalizer (s 0) / normalizer (s 0)) = 1
    rw [div_self (normalizer_pos hs).ne', ENNReal.ofReal_one]

/-- The mass of the shifted observation index. -/
theorem singleton_mass (s : V) (hs : s ∈ domain) (n : ℕ) :
    model.law s {n} =
      ENNReal.ofReal (((n + 1 : ℕ) : ℝ) ^ (-(s 0)) / normalizer (s 0)) := by
  rw [Model.law, withDensity_apply _ (measurableSet_singleton n), lintegral_singleton,
    show model.base {n} = 1 from Measure.count_singleton n, mul_one]
  change ENNReal.ofReal (Real.exp (⟪statistic n, s⟫ - Real.log (normalizer (s 0)))) = _
  rw [statistic_inner, logCount, mul_neg]
  exact congrArg ENNReal.ofReal (exp_logDensity s hs n)

/-- The second derivative of log zeta in the exponent coordinate. -/
noncomputable def information (s : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal (fun _ ↦ iteratedDeriv 2 (fun t : ℝ ↦ Real.log (normalizer (s 0 + t))) 0)

private theorem projection_eq (h : V) :
    model.projection h = fun n ↦ h 0 * logCount n := funext fun n ↦ statistic_inner n h

private theorem coefficient_eq {s : V} (hs : s ∈ domain) :
    iteratedDeriv 2 (fun t : ℝ ↦ Real.log (normalizer (s 0 + t))) 0 =
      Var[logCount; model.law s] := by
  have h := (model.directional_partition_moments (p := s) hs (embed 1)).2.2
  rw [projection_eq] at h
  have he (t : ℝ) : model.partition (s + t • embed 1) =
      Real.log (normalizer (s 0 + t)) := by
    simp [model, embed, PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
  rw [show (fun t : ℝ ↦ model.partition (s + t • embed 1)) = _ from funext he] at h
  simpa [embed] using h

private theorem variance_pos {s : V} (hs : s ∈ domain) :
    0 < Var[logCount; model.law s] := by
  let _ := model.isProbabilityMeasure_law hs
  have hm := (model.directional_partition_moments (p := s) hs (embed 1)).1
  have hm' : MemLp logCount 2 (model.law s) := by simpa [projection_eq, embed] using hm
  apply lt_of_le_of_ne (variance_nonneg _ _)
  intro hz
  have ha := ae_eq_integral_of_variance_eq_zero hm' hz.symm
  have he (n : ℕ) : logCount n = ∫ x, logCount x ∂model.law s := by
    by_contra hn
    rw [ae_iff] at ha
    have hz' : model.law s {n} = 0 :=
      measure_mono_null (singleton_subset_iff.mpr hn) ha
    rw [singleton_mass s hs, ENNReal.ofReal_eq_zero] at hz'
    exact hz'.not_gt (div_pos (by positivity) (normalizer_pos hs))
  have hne : logCount 0 ≠ logCount 1 := by
    have hlog : 0 < Real.log 2 := Real.log_pos (by norm_num)
    simp [logCount]
    linarith
  exact hne ((he 0).trans (he 1).symm)

theorem information_eq {s : V} (hs : s ∈ domain) : model.information s = information s := by
  have hpos : (information s).PosDef := by
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    rw [coefficient_eq hs]
    exact variance_pos hs
  apply model.information_eq_of_variance hs hpos.isHermitian
  intro h
  rw [projection_eq, variance_const_mul, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [information, Matrix.mulVec, dotProduct, coefficient_eq hs]
  ring

/-- The exponent is free on the domain s > 1. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : V} (hs : s ∈ domain) (sample : IIDSample P (model.law s))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s (information s) := by
  rw [← information_eq hs]
  apply model.mle_limit hs ?_ sample m ?_
  · change (model.information s).PosDef
    rw [information_eq hs]
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    rw [coefficient_eq hs]
    exact variance_pos hs
  · change MaximizesInProbability sample model.logDensity domain m
    convert hmax using 2
    ext n q
    change ⟪statistic n, q⟫ - Real.log (normalizer (q 0)) = logDensity n q
    rw [statistic_inner, logCount, mul_neg, logDensity]

end Asymptotics.ExpFamily.Zeta

end
