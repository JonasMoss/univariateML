module

public import Mathlib.Probability.Distributions.Gaussian.Real
public import Mathlib.Analysis.SpecialFunctions.PolarCoord
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Gaussian probability of an angular sector

The two coordinates are independent standard real Gaussian variables.
A sector's angular width factors from its radial upper tail.

## Deviations

Angles use the branch from minus pi to pi. The arc is open and may
have its endpoints at the branch cut.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GaussianPolar
noncomputable section

def law := (gaussianReal 0 1).prod (gaussianReal 0 1)

instance : IsProbabilityMeasure law := by unfold law; infer_instance

def sector (u a b : ℝ) := polarCoord.source ∩ polarCoord ⁻¹' (Ioi u ×ˢ Ioo a b)

theorem measurableSet_sector (u a b : ℝ) : MeasurableSet (sector u a b) :=
  (polarCoord.isOpen_inter_preimage (isOpen_Ioi.prod isOpen_Ioo)).measurableSet

private def density (p : ℝ × ℝ) := gaussianPDFReal 0 1 p.1 * gaussianPDFReal 0 1 p.2

private theorem law_density : law = volume.withDensity (fun p ↦ ENNReal.ofReal (density p)) := by
  rw [law, gaussianReal_of_var_ne_zero 0 one_ne_zero,
    prod_withDensity (measurable_gaussianPDF _ _) (measurable_gaussianPDF _ _)]
  simp only [density, ENNReal.ofReal_mul (gaussianPDFReal_nonneg _ _ _), gaussianPDF]
  rfl

theorem source_ae : ∀ᵐ p ∂law, p ∈ polarCoord.source := by
  rw [law_density]
  apply (withDensity_absolutelyContinuous _ _).ae_le
  exact ae_eq_univ.mp polarCoord_source_ae_eq_univ

private theorem law_real (s : Set (ℝ × ℝ)) : law.real s = ∫ p in s, density p := by
  have hm : Measurable density :=
    ((measurable_gaussianPDFReal 0 1).comp measurable_fst).mul
      ((measurable_gaussianPDFReal 0 1).comp measurable_snd)
  have hp : ∀ p, 0 ≤ density p := fun p ↦
    mul_nonneg (gaussianPDFReal_nonneg _ _ _) (gaussianPDFReal_nonneg _ _ _)
  rw [measureReal_def, law_density, withDensity_apply',
    integral_eq_lintegral_of_nonneg_ae (ae_of_all _ hp) hm.aestronglyMeasurable]

private theorem density_polar (p : ℝ × ℝ) :
    density (polarCoord.symm p) = (1 / (2 * π)) * exp (-(p.1^2) / 2) := by
  change gaussianPDFReal 0 1 (p.1 * cos p.2) * gaussianPDFReal 0 1 (p.1 * sin p.2) = _
  simp only [gaussianPDFReal, NNReal.coe_one, sub_zero, mul_one]
  rw [mul_mul_mul_comm, ← exp_add, ← sq, inv_pow, sq_sqrt (by positivity), one_div]
  congr 2
  linarith only [congrArg (fun z ↦ p.1 ^ 2 * z) (sin_sq_add_cos_sq p.2)]

private theorem radial_tail (u : ℝ) :
    (∫ x in Ioi u, x * exp (-(x^2) / 2)) = exp (-(u ^ 2) / 2) := by
  let f (x : ℝ) := -exp (-(x^2) / 2)
  have hd (x : ℝ) (_ : x ∈ Ici u) : HasDerivAt f (x * exp (-(x^2) / 2)) x := by
    convert (((((hasDerivAt_id' x).pow 2).neg).div_const 2).exp.neg) using 1
    simp only [Pi.neg_apply, Pi.pow_apply]
    ring
  have ht : Tendsto f atTop (𝓝 0) := by
    have h := ((tendsto_pow_atTop (by decide : 2 ≠ 0) (α := ℝ)).atTop_div_const
      (show (0:ℝ) < 2 by norm_num))
    have h' := (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp h)).neg
    simpa only [Function.comp_def, f, neg_div, neg_zero] using h'
  have hi : Integrable (fun x : ℝ ↦ x * exp (-(x^2) / 2)) := by
    convert integrable_mul_exp_neg_mul_sq (show (0 : ℝ) < 1 / 2 by norm_num) using 1
    ext x
    ring_nf
  simpa only [f, zero_sub, neg_neg] using
    integral_Ioi_of_hasDerivAt_of_tendsto' hd hi.integrableOn ht

theorem sector_probability {u a b : ℝ} (hu : 0 ≤ u) (ha : -π ≤ a) (hb : b ≤ π)
    (hab : a ≤ b) :
    law.real (sector u a b) = (b - a) / (2 * π) * exp (-(u ^ 2) / 2) := by
  let S := Ioi u ×ˢ Ioo a b
  have hS : S ⊆ polarCoord.target :=
    Set.prod_mono (Ioi_subset_Ioi hu) (Ioo_subset_Ioo ha hb)
  let F (p : ℝ × ℝ) := (p.1 * exp (-(p.1^2) / 2)) * (1 / (2 * π))
  have he : EqOn (fun p ↦ p.1 • (sector u a b).indicator density (polarCoord.symm p))
      (S.indicator F) polarCoord.target := by
    intro p hp
    have hh : polarCoord.symm p ∈ sector u a b ↔ p ∈ S := by
      rw [sector, mem_inter_iff, mem_preimage, polarCoord.right_inv hp]
      exact and_iff_right (polarCoord.map_target hp)
    dsimp only
    by_cases h : p ∈ S
    · rw [indicator_of_mem (hh.mpr h), indicator_of_mem h, density_polar, smul_eq_mul]
      unfold F
      ring
    rw [indicator_of_notMem (mt hh.mp h), indicator_of_notMem h, smul_zero]
  rw [law_real, ← integral_indicator (measurableSet_sector u a b),
    ← integral_comp_polarCoord_symm, setIntegral_congr_fun polarCoord.open_target.measurableSet he,
    setIntegral_indicator (show MeasurableSet S from measurableSet_Ioi.prod measurableSet_Ioo),
    inter_eq_self_of_subset_right hS]
  change (∫ p in Ioi u ×ˢ Ioo a b, (p.1 * exp (-(p.1^2) / 2)) * (1 / (2 * π))
    ∂(volume.prod volume)) = _
  rw [setIntegral_prod_mul (fun x ↦ x * exp (-(x^2) / 2)) (fun _ ↦ 1 / (2 * π)),
    radial_tail, setIntegral_const, volume_real_Ioo, max_eq_left (sub_nonneg.mpr hab), smul_eq_mul]
  ring

theorem radius_probability {u : ℝ} (hu : 0 ≤ u) :
    law.real {p | u < (polarCoord p).1} = exp (-(u ^ 2) / 2) := by
  have he : {p | u < (polarCoord p).1} =ᵐ[law] sector u (-π) π := by
    filter_upwards [source_ae] with p hp
    exact ⟨fun h ↦ ⟨hp, h, (polarCoord.map_source hp).2⟩, fun h ↦ h.2.1⟩
  rw [measureReal_def, measure_congr he, ← measureReal_def,
    sector_probability hu le_rfl le_rfl (by linarith [Real.pi_pos])]
  field_simp
  norm_num


end
end Asymptotics.GaussianPolar
end
