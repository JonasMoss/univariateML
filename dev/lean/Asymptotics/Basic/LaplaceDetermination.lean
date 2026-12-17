module

public import TauCeti.Probability.Moments.Determinacy
import TauCeti.Probability.Moments.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Determination of a measure by a Laplace transform on an open interval

Weight both measures by the exponential at an interior point of the
interval. Their transforms now agree near zero, where moment-generating
function determinacy applies. The reciprocal weight recovers the laws.

## Deviations

The transforms must be nonzero on a neighborhood of the chosen point.
This rules out equality from the convention of a zero Bochner integral
for nonintegrable functions. No moments at the origin are required.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.LaplaceDetermination

private noncomputable def weight (t x : ℝ) := ENNReal.ofReal (exp (t * x))

private theorem weight_measurable (t : ℝ) : Measurable (weight t) := by
  unfold weight
  fun_prop

private theorem undo (μ : Measure ℝ) (t : ℝ) :
    (μ.withDensity (weight t)).withDensity (weight (-t)) = μ := by
  have h : weight t * weight (-t) = 1 := by
    funext x
    rw [Pi.mul_apply, weight, weight, ← ENNReal.ofReal_mul (exp_pos _).le, ← exp_add]
    simp
  rw [← withDensity_mul μ (weight_measurable _) (weight_measurable _), h, withDensity_one]

private theorem shift (μ : Measure ℝ) (t s : ℝ) :
    mgf id (μ.withDensity (weight t)) s = mgf id μ (t + s) := by
  rw [mgf, mgf, integral_withDensity_eq_integral_toReal_smul (weight_measurable _)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [smul_eq_mul, weight, ENNReal.toReal_ofReal (exp_pos _).le, id_eq, add_mul, exp_add]

/-- Equality of the real transforms in a neighborhood of any point
where both transforms are nonzero throughout that neighborhood. -/
theorem ext_of_mgf {μ ν : Measure ℝ} {t : ℝ}
    (he : mgf id μ =ᶠ[𝓝 t] mgf id ν) (hn : ∀ᶠ u in 𝓝 t, mgf id μ u ≠ 0) :
    μ = ν := by
  have ht : Tendsto (fun s ↦ t + s) (𝓝 0) (𝓝 t) := by
    simpa using (tendsto_id (α := ℝ) (x := 𝓝 0)).const_add t
  have hm : (0 : ℝ) ∈ interior (integrableExpSet id (μ.withDensity (weight t))) := by
    rw [mem_interior_iff_mem_nhds]
    filter_upwards [ht.eventually hn] with s hs
    exact Integrable.of_integral_ne_zero ((shift μ t s).trans_ne hs)
  have hv : (0 : ℝ) ∈ integrableExpSet id (ν.withDensity (weight t)) := by
    apply Integrable.of_integral_ne_zero
    change mgf id _ _ ≠ 0
    rw [shift, add_zero, ← he.self_of_nhds]
    exact hn.self_of_nhds
  have := TauCeti.isFiniteMeasure_of_zero_mem_integrableExpSet hv
  have hw : μ.withDensity (weight t) = ν.withDensity (weight t) := by
    apply TauCeti.Measure.ext_of_mgf hm
    filter_upwards [ht.eventually he] with s hs
    rw [shift, shift]
    exact hs
  exact (undo μ t).symm.trans ((congrArg (fun ρ : Measure ℝ ↦ ρ.withDensity (weight (-t))) hw).trans
    (undo ν t))

end Asymptotics.LaplaceDetermination
