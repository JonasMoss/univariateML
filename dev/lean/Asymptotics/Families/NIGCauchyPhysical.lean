module

public import Asymptotics.Families.NIGCauchyFinite
public import Asymptotics.Families.NIGNormalPhysical
public import Asymptotics.Families.NIGCauchyReport
public import Asymptotics.Families.NIGCauchyContrast
import Asymptotics.ExpFamily.DataTransform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The Cauchy apex in physical coordinates

Subtract the true location and divide by the true scale. All trials
receive the same additive log-likelihood shift, including the fitted
Cauchy subfamily. The whole argmax set and all log gains transport
exactly. Location and scale errors multiply by the physical scale,
and shape and tilt divide by it.

## Deviations

The physical scale is strictly positive. The linear subspace acts
on location and scale errors relative to the physical truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGCauchy
open NIGDistinctEscape (nigLog observationDensity density_scale)
open NIGNormalFit (standardize restore standardize_restore restore_standardize)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {μ : ℝ} {δ : ℝ≥0}

noncomputable abbrev raw (μ : ℝ) (δ : ℝ≥0) (q : Param) : Param := restore μ δ q

theorem raw_truth (μ : ℝ) (δ : ℝ≥0) : raw μ δ truth = (0,0,(δ : ℝ),μ) := by
  simp [raw,restore,truth]

private theorem scale_positive (hδ : δ ≠ 0) : 0 < (δ : ℝ) :=
  NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hδ)

theorem raw_hasLaw (hδ : δ ≠ 0) (μ : ℝ) :
    HasLaw (fun x : ℝ ↦ (x - μ) / δ) (cauchyMeasure 0 1) (cauchyMeasure μ δ) := by
  have hd := scale_positive hδ
  let e : ℝ ≃ᵐ ℝ := {
    toFun := fun x ↦ (x - μ) / δ
    invFun := fun y ↦ μ + δ * y
    left_inv := by intro x; dsimp; rw [mul_div_cancel₀ _ hd.ne']; ring
    right_inv := by intro y; dsimp; rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hd.ne']
    measurable_toFun := show Measurable (fun x : ℝ ↦ (x - μ) / δ) by fun_prop
    measurable_invFun := show Measurable (fun y : ℝ ↦ μ + δ * y) by fun_prop }
  have hv : (volume : Measure ℝ).map e = ENNReal.ofReal δ • volume := by
    change (volume : Measure ℝ).map
      ((fun x : ℝ ↦ x / δ) ∘ (fun x ↦ x - μ)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop),
      (measurePreserving_sub_right volume μ).map_eq]
    simp_rw [div_eq_mul_inv]
    rw [Real.map_volume_mul_right (inv_ne_zero hd.ne'), inv_inv, abs_of_pos hd]
  refine ⟨e.measurable.aemeasurable, ?_⟩
  change (cauchyMeasure μ δ).map e = _
  rw [cauchyMeasure_of_scale_ne_zero _ hδ, cauchyMeasure_of_scale_ne_zero _ one_ne_zero,
    IIDSample.map_withDensity_equiv e (measurable_cauchyPDF μ δ), hv,
    withDensity_smul_measure, ← withDensity_smul' _ _ ENNReal.ofReal_ne_top]
  apply withDensity_congr_ae
  apply ae_of_all
  intro x
  change ENNReal.ofReal δ * cauchyPDF μ δ (μ + δ * x) = cauchyPDF 0 1 x
  rw [cauchyPDF_def,cauchyPDF_def,← ENNReal.ofReal_mul hd.le]
  congr 1
  simp only [cauchyPDFReal_def', add_sub_cancel_left, mul_div_cancel_left₀ _ hd.ne',
    NNReal.coe_one, NNReal.coe_inv, sub_zero, div_one, inv_one, mul_one]
  field_simp

noncomputable def sample (hδ : δ ≠ 0) (s : IIDSample P (cauchyMeasure μ δ)) :
    IIDSample P (cauchyMeasure 0 1) where
  obs i ω := (s.obs i ω - μ) / δ
  independent := s.independent.comp (fun _ x ↦ (x - μ) / δ) (fun _ ↦ by fun_prop)
  law i := (raw_hasLaw hδ μ).comp (s.law i)

theorem raw_base (μ : ℝ) (δ : ℝ≥0) (q : Param) :
    base (raw μ δ q) - base (raw μ δ truth) = (δ : ℝ) • (base q - center) := by
  ext i
  fin_cases i
  · change μ + δ * q.2.2.2 - (μ + δ * 0) = (δ : ℝ) * (q.2.2.2 - 0)
    ring
  · change δ * q.2.2.1 - δ * 1 = (δ : ℝ) * (q.2.2.1 - 1)
    ring

theorem raw_regular (μ : ℝ) (δ : ℝ≥0) (n : ℕ) (q : Param) :
    √(n : ℝ) • (base (raw μ δ q) - base (raw μ δ truth)) = (δ : ℝ) • regular n q := by
  rw [raw_base, regular, smul_comm]

theorem raw_scaled (μ : ℝ) (δ : ℝ≥0) (n : ℕ) (q : Param) :
    scaled n (raw μ δ q) = (δ : ℝ)⁻¹ • scaled n q := by
  simp only [scaled,raw,restore,Prod.smul_mk,smul_eq_mul]
  congr 1 <;> ring

theorem raw_mem_iff (hδ : δ ≠ 0) (μ : ℝ) (U : Submodule ℝ V) (held apex : Bool)
    (q : Param) :
    q ∈ raw μ δ '' feasibleSet U held apex ↔
      0 < q.2.2.1 ∧ |q.2.1| ≤ q.1 ∧ base q - base (raw μ δ truth) ∈ U ∧
        (held = true → q.2.1 = 0) ∧ (apex = true → q.1 = 0) := by
  have hd := scale_positive hδ
  have h : q ∈ raw μ δ '' feasibleSet U held apex ↔
      standardize μ δ q ∈ feasibleSet U held apex := by
    constructor
    · rintro ⟨r, hr, rfl⟩
      rwa [raw, standardize_restore hd]
    · exact fun hq ↦ ⟨_, hq, restore_standardize hd μ _⟩
  have hu : base q - base (raw μ δ truth) ∈ U ↔ base (standardize μ δ q) - center ∈ U := by
    have he := raw_base μ δ (standardize μ δ q)
    rw [raw,restore_standardize hd] at he
    rw [he]
    constructor
    · intro ht
      simpa only [inv_smul_smul₀ hd.ne'] using U.smul_mem (δ : ℝ)⁻¹ ht
    · exact U.smul_mem _
  rw [h,hu]
  simp only [feasibleSet, mem_ofPred_eq, standardize, abs_mul, abs_of_pos hd,
    mul_le_mul_iff_right₀ hd, lt_div_iff₀ hd, zero_mul, mul_eq_zero, hd.ne', false_or]

theorem raw_density (hδ : δ ≠ 0) (μ x : ℝ) (q : Param) :
    observationDensity (raw μ δ q) x = observationDensity q ((x - μ) / δ) / δ := by
  have hd := scale_positive hδ
  have hx : x - (μ + δ * q.2.2.2) = δ * ((x - μ) / δ - q.2.2.2) := by
    rw [mul_sub, mul_div_cancel₀ _ hd.ne']
    ring
  simp only [observationDensity,raw,restore,hx,density_scale hd,
    mul_div_cancel₀ _ hd.ne',mul_div_cancel_left₀ _ hd.ne']

theorem raw_truth_log (hδ : δ ≠ 0) (μ x : ℝ) :
    nigLog x (raw μ δ truth) = log (cauchyPDFReal μ δ x) := by
  have hd := scale_positive hδ
  rw [raw_truth, nigLog, observationDensity, zero_density hd, cauchyPDFReal_def]
  congr 1
  unfold UnivariateML.NIGFaces.cauchyDensity
  rw [add_comm ((δ : ℝ)^2),div_eq_mul_inv,mul_inv_rev]
  ring

def RawWins (s : IIDSample P (cauchyMeasure μ δ))
    (U : Submodule ℝ V) (held apex : Bool) (n : ℕ) (ω : Ω) (q : Param) : Prop :=
  q ∈ raw μ δ '' feasibleSet U held apex ∧
    IsMaxOn (sampleLogLikelihood s nigLog n ω) (raw μ δ '' feasibleSet U held apex) q

variable (hδ : δ ≠ 0) (s : IIDSample P (cauchyMeasure μ δ))

theorem raw_likelihood_eq (n : ℕ) (ω : Ω) {q : Param} (hq : q ∈ NIGSide.cone) :
    sampleLogLikelihood s nigLog n ω (raw μ δ q) =
      sampleLogLikelihood (sample hδ s) nigLog n ω q - n * log δ := by
  have hd := scale_positive hδ
  simp only [sampleLogLikelihood, sample, nigLog, raw_density hδ,
    log_div (NIGSide.positive hq _).ne' hd.ne', Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul]

theorem raw_gain_eq (n : ℕ) (ω : Ω) {q r : Param} (hq : q ∈ NIGSide.cone)
    (hr : r ∈ NIGSide.cone) :
    sampleLogLikelihood s nigLog n ω (raw μ δ q) -
      sampleLogLikelihood s nigLog n ω (raw μ δ r) =
    sampleLogLikelihood (sample hδ s) nigLog n ω q -
      sampleLogLikelihood (sample hδ s) nigLog n ω r := by
  rw [raw_likelihood_eq hδ s n ω hq,raw_likelihood_eq hδ s n ω hr,sub_sub_sub_cancel_right]

theorem raw_wins_iff (U : Submodule ℝ V) (held apex : Bool) (n : ℕ) (ω : Ω) (q : Param) :
    RawWins s U held apex n ω (raw μ δ q) ↔ Wins (sample hδ s) U held apex n ω q := by
  have hi : Function.Injective (raw μ δ) :=
    Function.LeftInverse.injective (standardize_restore (scale_positive hδ) μ)
  have hmem : raw μ δ q ∈ raw μ δ '' feasibleSet U held apex ↔ q ∈ feasibleSet U held apex :=
    ⟨fun ⟨_, hv, he⟩ ↦ hi he ▸ hv, fun hv ↦ ⟨_, hv, rfl⟩⟩
  rw [RawWins, Wins, hmem, isMaxOn_iff, isMaxOn_iff]
  apply and_congr_right
  intro hq
  rw [Set.forall_mem_image]
  have hs : feasibleSet U held apex ⊆ NIGSide.cone := fun _ h ↦ ⟨h.1,h.2.1⟩
  apply forall_congr'
  intro r
  apply forall_congr'
  intro hr
  rw [raw_likelihood_eq hδ s n ω (hs hr), raw_likelihood_eq hδ s n ω (hs hq),
    sub_le_sub_iff_right]

theorem wins_standardize_iff (U : Submodule ℝ V) (held apex : Bool) (n : ℕ) (ω : Ω) (q : Param) :
    Wins (sample hδ s) U held apex n ω (standardize μ δ q) ↔ RawWins s U held apex n ω q := by
  rw [← raw_wins_iff hδ s,raw,restore_standardize (scale_positive hδ)]

/-- Standardized statistics in the original coefficients, with both
likelihood differences evaluated on the untransformed observations. -/
theorem raw_report (n : ℕ) (ω : Ω) {q b : Param} (hq : q ∈ NIGSide.cone)
    (hb : b ∈ NIGSide.cone) :
    report (data (sample hδ s) n ω) (q,b) =
      (mean (fun j : Fin n ↦ (s.obs j ω - μ) / δ),
       (δ : ℝ)⁻¹ • (√(n : ℝ) • (base (raw μ δ q) - base (raw μ δ truth))),
       (δ : ℝ)⁻¹ • (√(n : ℝ) • (base (raw μ δ b) - base (raw μ δ truth))),
       (δ : ℝ) • scaled n (raw μ δ q),
       sampleLogLikelihood s nigLog n ω (raw μ δ q) -
         sampleLogLikelihood s nigLog n ω (raw μ δ b),
       2 * (sampleLogLikelihood s nigLog n ω (raw μ δ q) -
         sampleLogLikelihood s nigLog n ω (raw μ δ truth))) := by
  have hd := scale_positive hδ
  have ht : truth ∈ NIGSide.cone := by simp [NIGSide.cone, truth]
  rw [raw_regular,raw_regular,raw_scaled,inv_smul_smul₀ hd.ne',inv_smul_smul₀ hd.ne',
    smul_inv_smul₀ hd.ne',raw_gain_eq hδ s n ω hq hb,raw_gain_eq hδ s n ω hq ht]
  simp only [report, gain, sub_sub_sub_cancel_right, sampleLogLikelihood_eq_fin]
  rfl

include hδ in
theorem raw_selection [IsProbabilityMeasure P] (U : Submodule ℝ V) (held apex : Bool) :
    ∃ f : ℕ → Ω → Param, (∀ n, Measurable (f n)) ∧
      ∀ᶠ i in Face.highProbability P, RawWins s U held apex i.1 i.2 (f i.1 i.2) := by
  obtain ⟨a,ha,h⟩ := selection (sample hδ s) U held apex
  have hm : Measurable (raw μ δ) := by unfold raw restore; fun_prop
  exact ⟨fun n ω ↦ raw μ δ (a n ω),fun n ↦ hm.comp (ha n),
    h.mono fun _ hi ↦ (raw_wins_iff hδ s U held apex _ _ _).mpr hi⟩

end Asymptotics.NIGCauchy
