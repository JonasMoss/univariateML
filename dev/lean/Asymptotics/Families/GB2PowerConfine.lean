module

public import Asymptotics.Families.GB2LogLaw
public import Asymptotics.Families.BetaPrimeChart

set_option linter.style.header false

@[expose] public section

open Set MeasureTheory Filter Topology Real ProbabilityTheory

namespace Asymptotics.GB2

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 4)

/-- Internal coordinates: power, lower beta shape, upper beta shape, scale. -/
def domain : Set Parameter := {q | 0 < q 0 ∧ 0 < q 1 ∧ 0 < q 2 ∧ 0 < q 3}

def logDensity (y : ℝ) (q : Parameter) : ℝ :=
  GB2LogLaw.logDensity (log (q 3)) (q 0) (q 1) (q 2) y

def law (q : Parameter) : Measure ℝ :=
  GB2LogLaw.law (log (q 3)) (q 0) (q 1) (q 2)

theorem law_isProbabilityMeasure {q : Parameter} (hq : q ∈ domain) :
    IsProbabilityMeasure (law q) :=
  GB2LogLaw.law_isProbabilityMeasure _ hq.1 hq.2.1 hq.2.2.1

theorem logDensity_le_tail_rates {q : Parameter} (hq : q ∈ domain) (y : ℝ) :
    logDensity y q ≤ log (q 0*q 1) ∧ logDensity y q ≤ log (q 0*q 2) := by
  have h := UnivariateML.GBTGB2.peak_rate_bound (log (q 3)) y hq.1 hq.2.1 hq.2.2.1
  change exp (logDensity y q)*((q 0*q 1)⁻¹+(q 0*q 2)⁻¹) ≤ 1 at h
  rw [mul_add] at h
  have h1 : 0 < q 0*q 1 := mul_pos hq.1 hq.2.1
  have h2 : 0 < q 0*q 2 := mul_pos hq.1 hq.2.2.1
  have hA : exp (logDensity y q)*(q 0*q 1)⁻¹ ≤ 1 := by
    linarith [mul_pos (exp_pos (logDensity y q)) (inv_pos.mpr h2)]
  have hB : exp (logDensity y q)*(q 0*q 2)⁻¹ ≤ 1 := by
    linarith [mul_pos (exp_pos (logDensity y q)) (inv_pos.mpr h1)]
  constructor
  · rw [← exp_le_exp,exp_log h1,← mul_one (q 0*q 1)]
    have hh := (div_le_iff₀ h1).mp (show exp (logDensity y q)/(q 0*q 1) ≤ 1 by simpa only [div_eq_mul_inv] using hA)
    linarith
  · rw [← exp_le_exp,exp_log h2,← mul_one (q 0*q 2)]
    have hh := (div_le_iff₀ h2).mp (show exp (logDensity y q)/(q 0*q 2) ≤ 1 by simpa only [div_eq_mul_inv] using hB)
    linarith

theorem integrable_logDensity {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun y ↦ logDensity y q) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : Integrable (fun y : ℝ ↦ y) (law p) :=
    integrable_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior _ hp.1 hp.2.1 hp.2.2.1)
  have hz := (hy.sub (integrable_const (log (q 3)))).const_mul (q 0)
  have hs : Integrable (fun y ↦ log (1+exp (q 0*(y-log (q 3))))) (law p) := by
    apply ((integrable_const (log 2)).add hz.abs).mono'
      ((show Measurable (fun y ↦ log (1+exp (q 0*(y-log (q 3))))) from by fun_prop).aestronglyMeasurable)
    exact ae_of_all _ fun y ↦ by
      rw [Real.norm_eq_abs,abs_of_nonneg (BetaPrime.softplus_bounds _).1]
      exact (BetaPrime.softplus_bounds _).2
  simp_rw [logDensity,GB2LogLaw.logDensity_eq]
  exact ((integrable_const (log (q 0)-UnivariateML.Beta.logBeta (q 1,q 2))).add
    (hz.const_mul (q 1))).sub (hs.const_mul (q 1+q 2))

/-- Both tail rates stay away from zero on every asymptotically competitive
sequence, with an explicit deterministic positive exclusion margin. -/
theorem excludes_small_tail_rates {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ c > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | q 0*q 1 ≤ c ∨ q 0*q 2 ≤ c} δ := by
  let := law_isProbabilityMeasure hp
  let l := ∫ y, logDensity y p ∂law p
  let c := exp (l-1)
  refine ⟨c,exp_pos _,?_⟩
  apply excludes_of_envelope sample (GB2LogLaw.measurable_logDensity _ _ _ _)
    (integrable_logDensity hp hp) (g := fun _ ↦ l-1) measurable_const (integrable_const _)
    (ae_of_all _ fun y q hq ↦ ?_) (by simp [l])
  have h := logDensity_le_tail_rates hq.1 y
  rcases hq.2 with h1 | h2
  · have he := log_le_log (mul_pos hq.1.1 hq.1.2.1) h1
    change _ ≤ log c at he
    rw [show log c = l-1 from log_exp _] at he
    exact h.1.trans he
  · have he := log_le_log (mul_pos hq.1.1 hq.1.2.2.1) h2
    change _ ≤ log c at he
    rw [show log c = l-1 from log_exp _] at he
    exact h.2.trans he

/-- In every slice holding either beta shape fixed, the small-power escape
is uniformly excluded, even when scale and the other beta shape move. -/
theorem excludes_small_power_held_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ a > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | q 0 ≤ a ∧ (q 1 = p 1 ∨ q 2 = p 2)} δ := by
  obtain ⟨c,hc,δ,hδ,hE⟩ := excludes_small_tail_rates hp sample
  let a := c / max (p 1) (p 2)
  have hM : 0 < max (p 1) (p 2) := hp.2.1.trans_le (le_max_left _ _)
  refine ⟨a,div_pos hc hM,δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hA := (le_div_iff₀ hM).mp hq.2.1
  refine ⟨hq.1,?_⟩
  rcases hq.2.2 with he | he
  · left
    rw [he]
    exact (mul_le_mul_of_nonneg_left (le_max_left _ _) hq.1.1.le).trans hA
  · right
    rw [he]
    exact (mul_le_mul_of_nonneg_left (le_max_right _ _) hq.1.1.le).trans hA

end
end Asymptotics.GB2
