module

public import Asymptotics.Families.GenBetaRidgeLift
public import Asymptotics.Families.GenBetaRidgePair

set_option linter.style.header false

/-! # Joint exponential bound for two powers of the iid scan

The iid product identity raises the one-observation bound to the
sample size. Only a raw kernel cross moment couples the two powers.

## Deviations

Both powers are positive. The common weight is nonnegative and each
one-observation centering contribution must be at most one half.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem scan_pair (s : IIDSample P (expMeasure 1)) {n : ℕ} {a b w : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hw : 0 ≤ w)
    (hu : stepSize n a w * center (1 / a) ≤ 1 / 2)
    (hv : stepSize n b w * center (1 / b) ≤ 1 / 2) :
    Integrable (fun ω ↦ exp (w * scanVar s n a ω) * exp (w * scanVar s n b ω)) P ∧
      (∫ ω, exp (w * scanVar s n a ω) * exp (w * scanVar s n b ω) ∂P) ≤
        exp (n * (cost a 0 (stepSize n a w) + cost b 0 (stepSize n b w) +
          4 * stepSize n a w * stepSize n b w *
            (∫ y, kernel (a*y) * kernel (b*y) ∂expMeasure 1))) := by
  have hu' : 0 ≤ stepSize n a w := div_nonneg hw (sqrt_nonneg _)
  have hv' : 0 ≤ stepSize n b w := div_nonneg hw (sqrt_nonneg _)
  obtain ⟨hi, he⟩ := iid_product s n (by unfold kernel; fun_prop) (pair_integrable ha hb hu' hv')
  simp_rw [scan_exp_prod, ← Finset.prod_mul_distrib]
  refine ⟨hi, ?_⟩
  rw [he, exp_nat_mul]
  exact pow_le_pow_left₀ (integral_nonneg (fun _ ↦ by positivity)) (pair_one ha hb hu' hv' hu hv) n

end Asymptotics.GenBetaRidge
end
