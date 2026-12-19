module

public import Asymptotics.Basic.OrthantUpper
public import Asymptotics.Basic.GaussianOrder
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.MeasureTheory.Measure.Continuity

set_option linter.style.header false

/-! # Finite Gaussian comparison at coordinate thresholds

Equal variances and ordered cross moments of centered Gaussian vectors
give the lower orthant order. The limit through larger thresholds uses
continuity from above, which also allows degenerate coordinates.

## Deviations

The index set is finite. Strict exceedance is the complement of the
closed lower orthant. No path regularity is assumed.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace

variable {J : Type*} {μ ν : Measure (J → ℝ)}

private theorem cdf_measurable [Countable J] (b : J → ℝ) :
    MeasurableSet {x : J → ℝ | ∀ j, x j ≤ b j} := by
  rw [ofPred_forall]
  exact MeasurableSet.iInter fun j ↦ measurableSet_le (measurable_pi_apply j) measurable_const

private theorem cdf_limit [Countable J] [IsProbabilityMeasure ν] (b : J → ℝ) :
    Tendsto (fun h : ℝ ↦ ν.real {x | ∀ j, x j ≤ b j + h}) (𝓝[>] 0)
      (𝓝 (ν.real {x | ∀ j, x j ≤ b j})) := by
  let s (h : ℝ) := {x : J → ℝ | ∀ j, x j ≤ b j + h}
  have ht := tendsto_measure_biInter_gt (μ := ν) (s := s) (a := (0 : ℝ))
    (fun h _ ↦ (cdf_measurable (fun j ↦ b j + h)).nullMeasurableSet)
    (fun i j _ hij x hx k ↦ (hx k).trans (add_le_add le_rfl hij))
    ⟨1, one_pos, measure_ne_top _ _⟩
  have he : (⋂ h > 0, s h) = {x | ∀ j, x j ≤ b j} := by
    ext x
    simp only [mem_iInter, s, mem_ofPred_eq]
    constructor
    · intro hx j
      by_contra! h
      linarith [hx ((x j - b j) / 2) (by linarith) j]
    intro hx h hh j
    exact (hx j).trans (le_add_of_nonneg_right hh.le)
  rw [he] at ht
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp ht

theorem orthant_order [Fintype J] [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (F : (J → ℝ) → ℝ) (M C : ℝ), PositiveTest F M C →
      (∫ x, F x ∂μ) ≤ ∫ x, F x ∂ν) (b : J → ℝ) :
    μ.real {x | ∀ j, x j ≤ b j} ≤ ν.real {x | ∀ j, x j ≤ b j} := by
  obtain ⟨D,_,ho⟩ := orthant_upper
  apply ge_of_tendsto (cdf_limit (ν := ν) b)
  filter_upwards [self_mem_nhdsWithin] with r hr
  have hstep := ho (P := μ.prod ν) measurable_fst measurable_snd b r hr 0 (by
    intro F hF
    rw [integral_fun_fst, integral_fun_snd, probReal_univ, probReal_univ, one_smul, one_smul]
    exact sub_nonpos.mpr (h F _ _ hF))
  change (μ.prod ν).real (Prod.fst ⁻¹' {x | ∀ j, x j ≤ b j}) ≤
    (μ.prod ν).real (Prod.snd ⁻¹' {x | ∀ j, x j ≤ b j + r}) + 0 at hstep
  rw [add_zero, measureReal_def, measureReal_def, ← Measure.map_apply measurable_fst
    (cdf_measurable b), ← Measure.map_apply measurable_snd (cdf_measurable (fun j ↦ b j + r)),
    Measure.map_fst_prod, Measure.map_snd_prod, measure_univ, measure_univ,
    one_smul, one_smul] at hstep
  exact hstep

variable [Finite J] [IsGaussian μ] [IsGaussian ν]

/-- Slepian's inequality for centered Gaussian vectors at arbitrary thresholds. -/
theorem slepian
    (hx : ∀ j, (∫ x, x j ∂μ) = 0) (hy : ∀ j, (∫ x, x j ∂ν) = 0)
    (hd : ∀ j, (∫ x, x j * x j ∂μ) = ∫ x, x j * x j ∂ν)
    (hc : ∀ j k, (∫ x, x j * x k ∂μ) ≤ ∫ x, x j * x k ∂ν) (b : J → ℝ) :
    μ.real {x | ∀ j, x j ≤ b j} ≤ ν.real {x | ∀ j, x j ≤ b j} := by
  let _ := Fintype.ofFinite J
  exact orthant_order (fun _ _ _ hF ↦ hF.gaussian_le hx hy hd hc) b

/-- More positive correlations decrease the probability of a strict exceedance. -/
theorem slepian_max
    (hx : ∀ j, (∫ x, x j ∂μ) = 0) (hy : ∀ j, (∫ x, x j ∂ν) = 0)
    (hd : ∀ j, (∫ x, x j * x j ∂μ) = ∫ x, x j * x j ∂ν)
    (hc : ∀ j k, (∫ x, x j * x k ∂μ) ≤ ∫ x, x j * x k ∂ν) (b : J → ℝ) :
    ν.real {x | ∃ j, b j < x j} ≤ μ.real {x | ∃ j, b j < x j} := by
  have he : {x : J → ℝ | ∃ j, b j < x j} = {x : J → ℝ | ∀ j, x j ≤ b j}ᶜ := by
    ext x
    simp
  rw [he, measureReal_compl (cdf_measurable b), measureReal_compl (cdf_measurable b),
    probReal_univ, probReal_univ]
  exact sub_le_sub_left (slepian hx hy hd hc b) _

end Asymptotics.LindebergReplace
end
