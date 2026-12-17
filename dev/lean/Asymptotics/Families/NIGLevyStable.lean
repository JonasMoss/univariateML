module

public import Asymptotics.Basic.LaplaceDetermination
public import Asymptotics.Families.NIGLevyLaw
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact stability of the Lévy observation sum

The n² normalization of the sum gives the original positive Lévy law
at every positive sample size. Equality of transforms on the negative
half-line suffices even though positive exponential moments diverge.

## Deviations

This is the marginal law in distances from the true threshold.
Asymptotic independence from the Gaussian scores is a separate claim.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevyStable
open NIGContinuationIGLaw NIGSecondLevyLaplace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {n : ℕ}

theorem normalized_sum_law (hh : 0 < h) (sample : IIDSample P (law h 0)) (hn : 0 < n) :
    HasLaw (fun ω ↦ ((n : ℝ)^2)⁻¹ * (∑ i ∈ Finset.range n, sample.obs i ω)) (law h 0) P := by
  have hm := ((Finset.range n).aemeasurable_fun_sum
    (f := sample.obs) (fun i _ ↦ (sample.law i).aemeasurable)).const_mul (((n : ℝ)^2)⁻¹)
  refine ⟨hm, LaplaceDetermination.ext_of_mgf (t := -1) ?_ ?_⟩
  · rw [mgf_id_map hm]
    filter_upwards [gt_mem_nhds (neg_one_lt_zero (R := ℝ))] with s hs
    rw [normalized_sum_mgf hh hs sample hn, levy_mgf hh hs]
  · rw [mgf_id_map hm]
    filter_upwards [gt_mem_nhds (neg_one_lt_zero (R := ℝ))] with s hs
    rw [normalized_sum_mgf hh hs sample hn]
    exact (exp_pos _).ne'

end Asymptotics.NIGLevyStable
