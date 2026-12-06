module

public import Asymptotics.ExpFamily.Basic
public import Mathlib.Probability.Distributions.Exponential

set_option linter.style.header false

/-! # Exponential likelihood at a positive rate -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.ExpFamily.Exp

local notation "V" => EuclideanSpace ℝ (Fin 1)

private noncomputable def statistic (x : ℝ) : V := WithLp.toLp 2 (fun _ ↦ -x)

private theorem statistic_inner (x : ℝ) (p : V) : ⟪statistic x, p⟫ = -(p 0 * x) := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic]

@[expose] def domain : Set V := {p | 0 < p 0}

@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ :=
  Real.log (p 0) - p 0 * x

private theorem exp_logDensity (p : V) (hp : p ∈ domain) (x : ℝ) (hx : 0 ≤ x) :
    ENNReal.ofReal (Real.exp (logDensity x p)) = exponentialPDF (p 0) x := by
  rw [logDensity, Real.exp_sub, Real.exp_log hp, div_eq_mul_inv, ← Real.exp_neg,
    exponentialPDF_of_nonneg hx]

private theorem withDensity_eq (p : V) (hp : p ∈ domain) :
    (volume.restrict (Ici 0)).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p))) =
      expMeasure (p 0) := by
  rw [← withDensity_indicator measurableSet_Ici, expMeasure, gammaMeasure]
  apply withDensity_congr_ae
  apply ae_of_all
  intro x
  change (Ici (0 : ℝ)).indicator _ x = exponentialPDF (p 0) x
  by_cases hx : 0 ≤ x
  · rw [indicator_of_mem hx, exp_logDensity p hp x hx]
  · rw [indicator_of_notMem hx, exponentialPDF_of_neg (lt_of_not_ge hx)]

noncomputable def model : Model ℝ 1 where
  base := volume.restrict (Ici 0)
  statistic := statistic
  measurable_statistic := (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
    (Measurable.of_eval fun _ ↦ measurable_id.neg)
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 0 < x 0 at hx
    change 0 < y 0 at hy
    change 0 < a * x 0 + b * y 0
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using hy
    · positivity
  partition p := -Real.log (p 0)
  normalized p hp := by
    simp_rw [statistic_inner, sub_neg_eq_add, ← sub_eq_neg_add]
    change (∫⁻ x, ENNReal.ofReal (Real.exp (logDensity x p)) ∂volume.restrict (Ici 0)) = 1
    rw [← Measure.restrict_univ (μ := volume.restrict (Ici 0)),
      ← withDensity_apply _ MeasurableSet.univ, withDensity_eq p hp]
    exact isProbabilityMeasure_expMeasure hp |>.measure_univ

theorem law_eq {p : V} (hp : p ∈ domain) : model.law p = expMeasure (p 0) := by
  unfold Model.law
  change (volume.restrict (Ici 0)).withDensity
    (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - -Real.log (p 0)))) = _
  simp_rw [statistic_inner, sub_neg_eq_add, ← sub_eq_neg_add]
  exact withDensity_eq p hp

theorem information_eq {p : V} (hp : p ∈ domain) :
    model.information p = Matrix.diagonal (fun _ ↦ ((p 0)^2)⁻¹) := by
  have hp0 : 0 < p 0 := hp
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ ((p 0)^2)⁻¹)).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  apply model.information_eq_of_variance hp hpos.isHermitian
  intro h
  rw [← (model.directional_partition_moments (p := p) hp h).2.2]
  change iteratedDeriv 2 (fun t : ℝ ↦ -Real.log (p 0 + t * h 0)) 0 = _
  have hd (t : ℝ) (ht : p 0 + t * h 0 ≠ 0) :
      HasDerivAt (fun s : ℝ ↦ -Real.log (p 0 + s * h 0)) (-(h 0 / (p 0 + t * h 0))) t := by
    simpa only [Pi.neg_def, id_eq, one_mul] using
      ((((hasDerivAt_id t).mul_const (h 0)).const_add (p 0)).log ht).neg
  have hc : ∀ᶠ t : ℝ in 𝓝 0, p 0 + t * h 0 ≠ 0 :=
    (show ContinuousAt (fun t : ℝ ↦ p 0 + t * h 0) 0 by fun_prop).eventually_ne
      (by simpa using hp0.ne')
  have he : deriv (fun t : ℝ ↦ -Real.log (p 0 + t * h 0)) =ᶠ[𝓝 0]
      fun t ↦ -(h 0 / (p 0 + t * h 0)) :=
    hc.mono fun t ht ↦ (hd t ht).deriv
  have hs := ((hasDerivAt_const (0 : ℝ) (h 0)).div
    (((hasDerivAt_id (0 : ℝ)).mul_const (h 0)).const_add (p 0))
    (by simpa using hp0.ne')).neg
  simp only [Pi.neg_def, Pi.div_def, id_eq, one_mul] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq, hs.deriv,
    real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct, div_eq_mul_inv]
  ring

/-- Rate is the only free parameter. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (sample : IIDSample P (expMeasure (p 0)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Matrix.diagonal (fun _ ↦ ((p 0)^2)⁻¹)) := by
  revert hmax sample
  rw [← law_eq hp, ← information_eq hp]
  intro sample hmax
  apply model.mle_limit hp ?_ sample m ?_
  · change (model.information p).PosDef
    rw [information_eq hp]
    have hp0 : 0 < p 0 := hp
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  · change MaximizesInProbability sample model.logDensity domain m
    convert hmax using 2
    ext x q
    change ⟪statistic x, q⟫ - -Real.log (q 0) = logDensity x q
    rw [statistic_inner, logDensity]
    ring

end Asymptotics.ExpFamily.Exp

end
