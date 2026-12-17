module

public import Asymptotics.Families.NIGCauchyRace
public import Mathlib.Probability.Distributions.Cauchy
public import Mathlib.Probability.HasLaw
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-! # Arcsine law for the fitted tilt fraction at Cauchy truth

Dividing the optimizing tilt by the strictly positive shape cancels
the radial solution. Thus no independence between the signed sum and
the absolute point process is required.

## Deviations

The theorem takes the standard Cauchy law of the signed sum as input.
It gives the distribution function on the open interval of support.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)

theorem tilt_fraction {a : Input} (ha : a.1 ∈ good) :
    (winner false a).2 / (winner false a).1 = sin (arctan a.2) := by
  have hp := (shape_spec false ha).1
  simp only [winner,fit,height,signal,Bool.false_eq_true,↓reduceIte,one_pow,sin_arctan]
  field_simp

private theorem cauchy_cdf (a : ℝ) :
    cauchyMeasure 0 1 (Iic a) = ENNReal.ofReal (1/2 + arctan a / π) := by
  rw [cauchyMeasure_of_scale_ne_zero _ one_ne_zero,withDensity_apply _ measurableSet_Iic]
  simp_rw [cauchyPDF_def]
  rw [← ofReal_integral_eq_lintegral_ofReal (integrable_cauchyPDFReal 0).integrableOn
    (.of_forall (fun x ↦ (cauchyPDF_pos 0 one_ne_zero x).le))]
  congr 1
  simp only [cauchyPDFReal_def,NNReal.coe_one,mul_one,sub_zero,one_pow]
  rw [integral_const_mul, show (fun x : ℝ ↦ (x ^ 2 + 1)⁻¹) = (fun x ↦ (1 + x ^ 2)⁻¹) by
    funext x; rw [add_comm], integral_Iic_inv_one_add_sq]
  field_simp
  ring

theorem arcsine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {X : Ω → ℕ → ℝ} {S : Ω → ℝ}
    (hx : ∀ᵐ ω ∂P, X ω ∈ good) (hs : HasLaw S (cauchyMeasure 0 1) P)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    P {ω | (winner false (X ω,S ω)).2 / (winner false (X ω,S ω)).1 ≤ z} =
      ENNReal.ofReal (1/2 + arcsin z / π) := by
  have ha := arctan_tan (neg_pi_div_two_lt_arcsin.mpr hz.1) (arcsin_lt_pi_div_two.mpr hz.2)
  calc
    _ = P (S ⁻¹' Iic (tan (arcsin z))) := by
      apply measure_congr
      filter_upwards [hx] with ω h
      rw [tilt_fraction (a := (X ω,S ω)) h]
      simpa only [ha,sin_arcsin hz.1.le hz.2.le] using!
        sin_arctan_strictMono.le_iff_le (a := S ω) (b := tan (arcsin z))
    _ = _ := by
      rw [← Measure.map_apply_of_aemeasurable hs.aemeasurable measurableSet_Iic,
        hs.map_eq,cauchy_cdf,ha]

end Asymptotics.NIGCauchy
