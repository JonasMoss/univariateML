module

public import Asymptotics.Families.GenBetaRidgeCompact
public import Asymptotics.Families.GenBetaRidgeLikelihood
public import Asymptotics.Families.GenBetaRidgeScore

set_option linter.style.header false

/-! # Joint exponential tilt at a positive ridge power

The two centered scores form a canonical statistic at any fixed
positive power. Normalizing the tilted density identifies the cost
in the sample log likelihood with the joint cumulant function.

## Deviations

The two parameter increments must leave the rate and upper shape
positive for normalization. The gain identity is purely algebraic.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge
open GenBetaSuperunitShape GenBetaPowerLocal
noncomputable section

variable {a u v : ℝ}

def cost (a u v : ℝ) :=
  -(log (1 + u) - u + partition ((1 + u) / a) (1 + v) - v * center (1 / a))

theorem point_cost (ha : 0 < a) (u v y : ℝ) :
    point a (1 + u) (1 + v) y + y =
      u * (1 - y) + v * compactScore a y - cost a u v := by
  rw [point, compactScore_eq ha, cost]
  ring

theorem tilt_eq (ha : 0 < a) (hu : 0 < 1 + u) (hv : 0 < 1 + v) :
    Integrable (fun y ↦ exp (u * (1 - y) + v * compactScore a y)) (expMeasure 1) ∧
    (∫ y, exp (u * (1 - y) + v * compactScore a y) ∂expMeasure 1) = exp (cost a u v) := by
  let p : V := WithLp.toLp 2 ![a, (1 + u) / a, 1 + v]
  have hp : p ∈ positiveDomain := ⟨ha, div_pos hu ha, hv⟩
  obtain ⟨hi, hm⟩ := physical_integrable hp
  have he : (fun y ↦ exp (cost a u v) * exp (physicalLog p y)) =ᵐ[
      volume.restrict (Ioi (0 : ℝ))]
      (fun y ↦ exp (-y) * exp (u * (1 - y) + v * compactScore a y)) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    rw [← exp_add, ← exp_add, ← point_physical ha hu hv hy]
    congr 1
    linarith only [point_cost ha u v y]
  rw [integrable_expMeasure_iff_integrableOn_Ioi one_pos,
    integral_expMeasure_eq_integral_Ioi one_pos]
  simp only [one_mul, smul_eq_mul]
  refine ⟨(hi.const_mul _).congr he, ?_⟩
  rw [integral_congr_ae he.symm, integral_const_mul, hm, mul_one]

theorem gain_cost {n : ℕ} (x : Fin n → ℝ) (ha : 0 < a) :
    gain x a (1 + u) (1 + v) =
      u * rateSum x + v * shapeSum x a - n * cost a u v := by
  simp only [gain, point_cost ha, compactScore_eq ha, Finset.sum_sub_distrib,
    Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, rateSum, shapeSum]

end
end Asymptotics.GenBetaRidge
end
