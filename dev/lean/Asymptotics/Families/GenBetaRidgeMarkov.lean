module

public import Asymptotics.Families.GenBetaRidgeTilt
import Asymptotics.Basic.AffinityTest

set_option linter.style.header false

/-! # Exponential likelihood tail for a single ridge trial

The exponential of the pointwise gain is a likelihood ratio with mean
one. The product test and Markov's inequality give a finite sample
bound under the standard exponential law.

## Deviations

The trial parameters must be fixed independently of the observed
sample. This bound does not maximize over parameters.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {a l q : ℝ}

theorem point_unit (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) :
    Integrable (fun y ↦ exp (point a l q y + y)) (expMeasure 1) ∧
      (∫ y, exp (point a l q y + y) ∂expMeasure 1) = 1 := by
  obtain ⟨hi, hm⟩ := tilt_eq ha (u := l - 1) (v := q - 1) (by simpa) (by simpa)
  have he (y : ℝ) : exp (point a l q y + y) =
      exp ((l - 1) * (1 - y) + (q - 1) * compactScore a y) / exp (cost a (l - 1) (q - 1)) := by
    have h := point_cost ha (l - 1) (q - 1) y
    rw [add_sub_cancel, add_sub_cancel] at h
    rw [h, exp_sub]
  simp_rw [he]
  refine ⟨hi.div_const _, ?_⟩
  rw [integral_div, hm, div_self (exp_ne_zero _)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem gain_tail {n : ℕ} (s : IIDSample P (expMeasure 1))
    (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) (B : ℝ) :
    P {w | B ≤ gain (fun j : Fin n ↦ s.obs j w) a l q} ≤ ENNReal.ofReal (exp (-B)) := by
  obtain ⟨hi, hm⟩ := point_unit ha hl hq
  have h := affinity_test_slack s (by unfold point kernel; fun_prop) hi
    (fun _ ↦ (exp_pos _).le) n (-2 * B)
  rw [hm, one_pow, mul_one, show -2 * B / 2 = -B by ring,
    show -(-2 * B) / 2 = B by ring] at h
  refine (measure_mono ?_).trans h
  intro w hw
  change exp B ≤ ∏ j ∈ Finset.range n, exp (point a l q (s.obs j w) + s.obs j w)
  rw [← exp_sum, exp_le_exp, ← Fin.sum_univ_eq_sum_range]
  exact hw

end Asymptotics.GenBetaRidge
end
