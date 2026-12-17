module

public import Asymptotics.Families.NIGCauchyDraw
public import Asymptotics.Families.NIGCauchyArcsine
import all Asymptotics.Families.NIGCauchyArcsine
import all Asymptotics.Threshold.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact sample law on the signed Cauchy race

The arctangent transports the standard Cauchy law to the centered
uniform distribution. Applying the inverse transform to the marked
uniform race gives Cauchy rows ordered by decreasing magnitude.

## Deviations

The coupling preserves the law of every measurable permutation-invariant
statistic for each positive row size. It need not preserve laws across
different row sizes.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGCauchy
open Threshold

private noncomputable def level (x : ℝ) := arctan x / (π / 2)

private theorem level_measurable : Measurable level := by
  unfold level
  exact continuous_arctan.measurable.div_const _

private theorem level_law :
    HasLaw level (uniformLaw (0 - 1) (0 + 1)) (cauchyMeasure 0 1) := by
  refine ⟨level_measurable.aemeasurable, ?_⟩
  rw [zero_sub, zero_add]
  let := uniformLaw_probability (by norm_num : (-1 : ℝ) < 1)
  let : IsProbabilityMeasure ((cauchyMeasure 0 1).map level) :=
    (Measure.isProbabilityMeasure_map_iff level_measurable.aemeasurable).mpr inferInstance
  apply Measure.ext_of_Iic
  intro u
  rw [Measure.map_apply level_measurable measurableSet_Iic, uniformLaw, smul_apply,
    Measure.restrict_apply measurableSet_Iic]
  by_cases hl : u ≤ -1
  · have he : level ⁻¹' Iic u = ∅ := by
      ext x
      simp only [mem_preimage, mem_Iic, mem_empty_iff_false, iff_false, level,
        div_le_iff₀ (half_pos pi_pos)]
      linarith [neg_pi_div_two_lt_arctan x, mul_le_mul_of_nonneg_right hl (half_pos pi_pos).le]
    have ht : Iic u ∩ Ioo (-1 : ℝ) 1 = ∅ := by
      ext x
      simp only [mem_inter_iff, mem_Iic, mem_Ioo, mem_empty_iff_false, iff_false]
      exact fun h ↦ h.2.1.not_ge (h.1.trans hl)
    rw [he, ht, measure_empty, measure_empty, smul_zero]
  by_cases hu : 1 ≤ u
  · have he : level ⁻¹' Iic u = univ := by
      ext x
      simp only [mem_preimage, mem_Iic, mem_univ, iff_true, level,
        div_le_iff₀ (half_pos pi_pos)]
      linarith [arctan_lt_pi_div_two x, mul_le_mul_of_nonneg_right hu (half_pos pi_pos).le]
    rw [he, measure_univ, inter_eq_right.mpr (show Ioo (-1 : ℝ) 1 ⊆ Iic u from
      fun _ hx ↦ hx.2.le.trans hu), volume_Ioo, smul_eq_mul, ENNReal.inv_mul_cancel
      (by norm_num) ENNReal.ofReal_ne_top]
  have ha : -(π / 2) < u * (π / 2) := by
    linarith [mul_lt_mul_of_pos_right (not_le.mp hl) (half_pos pi_pos)]
  have hb : u * (π / 2) < π / 2 := by
    linarith [mul_lt_mul_of_pos_right (not_le.mp hu) (half_pos pi_pos)]
  have he : level ⁻¹' Iic u = Iic (tan (u * (π / 2))) := by
    ext x
    change arctan x / (π / 2) ≤ u ↔ x ≤ tan (u * (π / 2))
    rw [div_le_iff₀ (half_pos pi_pos), ← arctan_strictMono.le_iff_le
      (a := x) (b := tan (u * (π / 2))), arctan_tan ha hb]
  have ht : Iic u ∩ Ioo (-1 : ℝ) 1 = Ioc (-1 : ℝ) u := by
    ext x
    exact ⟨fun h ↦ ⟨h.2.1, h.1⟩, fun h ↦ ⟨h.2, h.1, h.2.trans_lt (not_le.mp hu)⟩⟩
  rw [he, ht, cauchy_cdf, arctan_tan ha hb, volume_Ioc, smul_eq_mul,
    ← ENNReal.ofReal_inv_of_pos (by norm_num), ← ENNReal.ofReal_mul (by positivity)]
  congr 1
  field_simp
  ring

private noncomputable def decode (x : ℝ) := tan (π / 2 * x)

private theorem decode_measurable : Measurable decode := by
  unfold decode
  simp only [tan_eq_sin_div_cos]
  fun_prop

private theorem decode_level (x : ℝ) : decode (level x) = x := by
  rw [decode, level, mul_div_cancel₀ _ (half_pos pi_pos).ne', tan_arctan]

private theorem decode_race (n : ℕ) (p : BhattRace.Path) (i : Fin n) :
    decode (BhattRace.obs 0 1 n p i) = obs n p i := by
  cases h : p.1 i.val <;> simp [decode, BhattRace.obs, h, obs, sign, mag, tan_neg]

variable {n : ℕ} {E : Type*} [MeasurableSpace E]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem iid_law (s : IIDSample P (cauchyMeasure 0 1)) (hn : 0 < n)
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    P.map (fun w ↦ f (fun i ↦ s.obs i.val w)) = BhattRace.law.map (f ∘ obs n) := by
  let t : IIDSample P (uniformLaw (0 - 1) (0 + 1)) := {
    obs := fun i ω ↦ level (s.obs i ω)
    independent := s.independent.comp (fun _ ↦ level) (fun _ ↦ level_measurable)
    law := fun i ↦ level_law.comp (s.law i) }
  let T := fun y : Fin n → ℝ ↦ fun i ↦ decode (y i)
  have hT : Measurable T :=
    Measurable.of_eval fun i ↦ decode_measurable.comp (measurable_pi_apply i)
  have h := BhattRace.iid_law one_pos t hn (hf.comp hT) (fun σ y ↦ hs σ (T y))
  simpa only [t, T, Function.comp_def, decode_level, decode_race] using h

end Asymptotics.NIGCauchy
