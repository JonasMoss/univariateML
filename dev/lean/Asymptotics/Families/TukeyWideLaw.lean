module

public import Asymptotics.Families.TukeyWideMoments
import all Asymptotics.Families.TukeyBoundedCap
import all UnivariateML.Family.TLHeldScale
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-!
# Uniform coordinates for the Tukey law below the uniform face

Pushing Lebesgue measure on the unit interval through the physical quantile
gives the fitted law. The mass strictly to the left of the observation
recovers its quantile coordinate, including for bounded supports.

## Deviations

The change of variables assumes positive scale and shape strictly below one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.TukeyLambdaRegular

theorem measurable_physical (p : V) : Measurable (physical p) := by
  unfold physical UnivariateML.TLHeldScale.Q UnivariateML.LocScaleTukeyLambda.quantile
  by_cases h : p 2 = 0 <;> simp only [h, ite_true, ite_false] <;> fun_prop

theorem quantile_law {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) :
    (volume.restrict (Ioo (0 : ℝ) 1)).map (physical p) = law p := by
  ext s hs
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1
  have hcap : p ∈ boundedCap (p 2) := ⟨hp, le_rfl⟩
  let g := fun x ↦ ENNReal.ofReal (density x p)
  have heq : A.indicator g = g := by
    funext x
    by_cases hx : x ∈ A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx]
      simp only [g, boundedCap_density_off_image hl hcap hx, ENNReal.ofReal_zero]
  let B := physical p ⁻¹' s ∩ Ioo 0 1
  have hB : MeasurableSet B := (hs.preimage (measurable_physical p)).inter measurableSet_Ioo
  have hd (u : ℝ) (hu : u ∈ B) :
      HasDerivWithinAt (physical p) (p 1 * (u ^ (p 2 - 1) + (1 - u) ^ (p 2 - 1))) B u :=
    (physical_deriv hu.2).hasDerivWithinAt
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul hB hd
    ((physical_inj hp.1).mono inter_subset_right) g
  have him : physical p '' B = A ∩ s := (image_preimage_inter _ _ _).trans (inter_comm _ _)
  rw [him, ← setLIntegral_indicator hA, heq] at hj
  rw [Measure.map_apply (measurable_physical p) hs,
    Measure.restrict_apply (hs.preimage (measurable_physical p)), law, withDensity_apply _ hs]
  change volume B = ∫⁻ x in s, g x
  rw [hj, ← one_mul (volume B), ← setLIntegral_const]
  apply lintegral_congr_ae
  filter_upwards [ae_restrict_mem hB] with u hu
  have hpos : 0 < p 1 * (u ^ (p 2 - 1) + (1 - u) ^ (p 2 - 1)) := by
    positivity [hp.1, hu.2.1, sub_pos.mpr hu.2.2]
  simp only [g, abs_of_pos hpos, ← ENNReal.ofReal_mul hpos.le, density_mul_jac hp hu.2,
    ENNReal.ofReal_one]

/-- The strictly lower tail probability of an observation under the Tukey law. -/
noncomputable def rankCoord (p : V) (x : ℝ) : ℝ := (law p (Iio x)).toReal

theorem measurable_rankCoord (p : V) : Measurable (rankCoord p) := by
  have h : Monotone (fun x ↦ law p (Iio x)) :=
    fun _ _ hxy ↦ measure_mono (Iio_subset_Iio hxy)
  exact h.measurable.ennreal_toReal

theorem rankCoord_physical {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1)
    {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) : rankCoord p (physical p u) = u := by
  have hcap : p ∈ boundedCap (p 2) := ⟨hp, le_rfl⟩
  have hi := (boundedCap_density_integrable hl hcap).1.integrableOn
    (s := Iio (physical p u))
  rw [rankCoord, law, withDensity_apply _ measurableSet_Iio,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (density_nonneg_wide hp)),
    boundedCap_quantile_integral hl hcap hu, ENNReal.toReal_ofReal hu.1.le]

theorem rankCoord_law {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) :
    (law p).map (rankCoord p) = volume.restrict (Ioo (0 : ℝ) 1) := by
  have he : rankCoord p ∘ physical p =ᵐ[volume.restrict (Ioo (0 : ℝ) 1)] id := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact rankCoord_physical hp hl hu
  rw [← quantile_law hp hl, Measure.map_map (measurable_rankCoord p) (measurable_physical p),
    Measure.map_congr he, Measure.map_id]

theorem physical_rankCoord_ae {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) :
    ∀ᵐ x ∂law p, physical p (rankCoord p x) = x := by
  rw [← quantile_law hp hl]
  apply (ae_map_iff (measurable_physical p).aemeasurable
    (measurableSet_eq_fun ((measurable_physical p).comp (measurable_rankCoord p))
      measurable_id)).mpr
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact congrArg (physical p) (rankCoord_physical hp hl hu)

/-- Transfer pointwise interior properties without a measurability
assumption on the predicate, for example a derivative identity. -/
theorem ae_of_physical {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) {P : ℝ → Prop}
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, P (physical p u)) : ∀ᵐ x ∂law p, P x := by
  have hmem : ∀ᵐ x ∂law p, rankCoord p x ∈ Ioo (0 : ℝ) 1 := by
    apply (ae_map_iff (p := fun u ↦ u ∈ Ioo (0 : ℝ) 1)
      (measurable_rankCoord p).aemeasurable measurableSet_Ioo).mp
    rw [rankCoord_law hp hl]
    exact ae_restrict_mem measurableSet_Ioo
  filter_upwards [hmem, physical_rankCoord_ae hp hl] with x hx he
  simpa only [he] using h _ hx

end Asymptotics.TukeyLambdaRegular

end
