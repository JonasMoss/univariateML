module

public import Asymptotics.Families.FKMLGlobalMass
import all Asymptotics.Families.FKMLGlobalMass
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict affinity for every incorrect global FKML parameter

The true gap law has its Lebesgue density in the global chart.
Multiplication by this density turns the root ratio into the product
of the two square roots, including on the zero set of either density.
Full Hellinger separation now follows from identification.

## Deviations
The bound is pointwise in the candidate. No uniform deficit is claimed.
-/

public section
open Real Set MeasureTheory Filter Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {q : Chart} {t r : ℝ}

theorem gapLaw_eq (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    gapLaw t r = volume.withDensity (fun x ↦ ENNReal.ofReal (density x (trueParam t r))) := by
  let z := trueParam t r
  have hz := true_mem ht hr
  have hg : physical z = gap t r := funext (true_gap (by linarith [ht.1]) r)
  ext s hs
  let A := gap t r ⁻¹' s ∩ Ioo 0 1
  have ha : MeasurableSet A := ((measurable_gap t r) hs).inter measurableSet_Ioo
  have he : physical z '' A = physical z '' Ioo 0 1 ∩ s := by
    rw [hg]
    ext x
    constructor
    · rintro ⟨v,⟨hv,hv'⟩,rfl⟩
      exact ⟨⟨v,hv',rfl⟩,hv⟩
    · rintro ⟨⟨v,hv,rfl⟩,hx⟩
      exact ⟨v,⟨hx,hv⟩,rfl⟩
  have hi : Integrable (fun x ↦ density x z) (volume.restrict s) :=
    (density_integrable hz).restrict
  have hfin : volume A ≠ ⊤ :=
    ((measure_mono (show A ⊆ Ioo (0:ℝ) 1 from inter_subset_right)).trans_lt measure_Ioo_lt_top).ne
  rw [gapLaw, Measure.map_apply (measurable_gap t r) hs, Measure.restrict_apply
    ((measurable_gap t r) hs), withDensity_apply _ hs,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (density_nonneg hz)),
    ← setIntegral_eq_integral_of_ae_compl_eq_zero (ae_restrict_of_ae (off_image z)),
    Measure.restrict_restrict' hs, ← he, (image_mass hz ha inter_subset_right).2,
    Measure.real, ENNReal.ofReal_toReal hfin]

theorem density_ae_identifiable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : q ∈ domain)
    (he : (fun x ↦ density x q) =ᵐ[volume] fun x ↦ density x (trueParam t r)) :
    q = trueParam t r :=
  density_identifiable hq (true_mem ht hr) he

private theorem sqrt_mem {z : Chart} (hz : z ∈ domain) :
    MemLp (fun x ↦ √(density x z)) 2 volume := by
  have hi := density_integrable hz
  exact (memLp_two_iff_integrable_sq
    (Real.continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable)).mpr
    (hi.congr (ae_of_all _ fun x ↦ (Real.sq_sqrt (density_nonneg hz x)).symm))

private theorem product_identity {z : Chart} (hz : z ∈ domain) (hq : q ∈ domain) (x : ℝ) :
    (ENNReal.ofReal (density x z)).toReal • √(density x q / density x z) =
      √(density x z) * √(density x q) := by
  rw [ENNReal.toReal_ofReal (density_nonneg hz x), smul_eq_mul]
  by_cases h : density x z = 0
  · simp [h]
  have hp := lt_of_le_of_ne' (density_nonneg hz x) h
  have hs := (Real.sqrt_pos.mpr hp).ne'
  rw [Real.sqrt_div (density_nonneg hq x)]
  field_simp
  rw [Real.sq_sqrt hp.le]
  ring

namespace Strong

variable {p : Chart}

/-- FKML sampling law in physical coordinates. -/
@[expose] noncomputable def law (p : Chart) :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem sqrtRatio_integrable (hp₀ : p ∈ domain)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ √(density x q / density x p)) (law p) := by
  rw [law, integrable_withDensity_iff_integrable_smul₀'
    (density_integrable hp₀).aemeasurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  exact ((sqrt_mem hp₀).integrable_mul (sqrt_mem hq)).congr
    (ae_of_all _ fun x ↦ (product_identity hp₀ hq x).symm)

theorem hellinger_identity (hp₀ : p ∈ domain)
    (hq : q ∈ domain) :
    (∫ x, (√(density x p) - √(density x q))^2) =
      2 * (1 - ∫ x, √(density x q / density x p) ∂law p) := by
  let z := p
  have he : (fun x ↦ (√(density x z) - √(density x q))^2) =
      fun x ↦ density x z + density x q - 2 * (√(density x z) * √(density x q)) := by
    funext x
    rw [sub_sq, Real.sq_sqrt (density_nonneg hp₀ x), Real.sq_sqrt (density_nonneg hq x)]
    ring
  have hp : Integrable (fun x ↦ √(density x z) * √(density x q)) :=
    (sqrt_mem hp₀).integrable_mul (sqrt_mem hq)
  have hg : Integrable (fun x ↦ density x z + density x q) :=
    (density_integrable hp₀).add (density_integrable hq)
  rw [law, integral_withDensity_eq_integral_toReal_smul₀
    (density_integrable hp₀).aemeasurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
    show (fun x ↦ (ENNReal.ofReal (density x z)).toReal • √(density x q / density x z)) =
      (fun x ↦ √(density x z) * √(density x q)) from funext (product_identity hp₀ hq),
    he, integral_sub hg (hp.const_mul _),
    integral_add (density_integrable hp₀) (density_integrable hq), integral_const_mul,
    density_integral hp₀, density_integral hq]
  ring

theorem strict_affinity (hp₀ : p ∈ domain)
    (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x, √(density x q / density x p) ∂law p) < 1 := by
  have hp : 0 < ∫ x, (√(density x p) - √(density x q))^2 := by
    apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
    intro hp₀ero
    have hi := ((sqrt_mem hp₀).sub (sqrt_mem hq)).integrable_sq
    have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _) hi).mp hp₀ero
    apply hne
    apply density_identifiable hq hp₀
    filter_upwards [he] with x hx
    change (√(density x p) - √(density x q))^2 = 0 at hx
    have h : √(density x q) = √(density x p) := by nlinarith only [hx]
    rw [← Real.sq_sqrt (density_nonneg hp₀ x), ← Real.sq_sqrt (density_nonneg hq x), h]
  rw [hellinger_identity hp₀ hq] at hp
  linarith

end Strong

theorem sqrtRatio_integrable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ √(density x q / density x (trueParam t r))) (gapLaw t r) := by
  rw [gapLaw_eq ht hr]
  exact Strong.sqrtRatio_integrable (true_mem ht hr) hq

theorem hellinger_identity (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : q ∈ domain) :
    (∫ x, (√(density x (trueParam t r)) - √(density x q))^2) =
      2 * (1 - ∫ x, √(density x q / density x (trueParam t r)) ∂gapLaw t r) := by
  rw [gapLaw_eq ht hr]
  exact Strong.hellinger_identity (true_mem ht hr) hq

theorem strict_affinity (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : q ∈ domain) (hne : q ≠ trueParam t r) :
    (∫ x, √(density x q / density x (trueParam t r)) ∂gapLaw t r) < 1 := by
  rw [gapLaw_eq ht hr]
  exact Strong.strict_affinity (true_mem ht hr) hq hne

end Asymptotics.FKMLGlobal
