module

public import Asymptotics.Families.HalfTMinGlobal
public import Asymptotics.Equivariance.Affine
public import Asymptotics.Face.StudentTClosure
import Asymptotics.ExpFamily.DataTransform
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction
import Mathlib.Analysis.Analytic.IsolatedZeros
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Half-t at arbitrary half-normal truth

The affine transformation is exact for the entire feasible argmax set.
In physical scale the limit follows by a continuous divided difference.

## Deviations

The last parameter is reciprocal degrees of freedom, including zero at
the half-normal closure. The result concerns exact global choices.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.HalfTMin
open HalfTNormalInformation Face.StudentT Threshold Equivariance

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ : ℝ}

theorem half_affine (μ : ℝ) (hσ : 0 < σ) :
    affineLaw Q μ σ = jumpLaw μ (hnormDensity μ σ) := by
  let e : ℝ ≃ᵐ ℝ :=
    { toFun := affine μ σ
      invFun := normalize μ σ
      left_inv := normalize_affine μ hσ
      right_inv := affine_normalize μ hσ
      measurable_toFun := by change Measurable (fun x : ℝ ↦ μ + σ * x); fun_prop
      measurable_invFun := by change Measurable (fun x : ℝ ↦ (x - μ) / σ); fun_prop }
  have hv : (volume : Measure ℝ).map e = ENNReal.ofReal σ⁻¹ • volume := by
    change (volume : Measure ℝ).map ((μ + ·) ∘ (σ * ·)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop), Real.map_volume_mul_left hσ.ne',
      abs_of_pos (inv_pos.mpr hσ), Measure.map_smul,
      Measure.IsAddLeftInvariant.map_add_left_eq_self (μ := volume) μ]
    fun_prop
  let f := fun x ↦ ENNReal.ofReal (hnormDensity 0 1 x)
  have hf : Measurable f := by unfold f hnormDensity; fun_prop
  unfold affineLaw Q jumpLaw
  rw [← withDensity_indicator measurableSet_Ioi, ← withDensity_indicator measurableSet_Ioi]
  change (volume.withDensity ((Ioi 0).indicator f)).map e = _
  rw [IIDSample.map_withDensity_equiv e (hf.indicator measurableSet_Ioi), hv,
    withDensity_smul_measure, ← withDensity_smul' _ _ ENNReal.ofReal_ne_top]
  apply withDensity_congr_ae
  apply ae_of_all
  intro x
  change ENNReal.ofReal σ⁻¹ * (Ioi (0:ℝ)).indicator f ((x-μ)/σ) = _
  by_cases h : μ < x
  · rw [indicator_of_mem (show (x-μ)/σ ∈ Ioi (0:ℝ) from div_pos (sub_pos.mpr h) hσ),
      indicator_of_mem (show x ∈ Ioi μ from h)]
    unfold f
    rw [← ENNReal.ofReal_mul (by positivity)]
    congr 1
    simp only [hnormDensity, sub_zero, div_one, one_pow, mul_one, div_pow,
      show -((x - μ)^2 / σ^2) / 2 = -(x-μ)^2 / (2*σ^2) by ring]
    ring
  · rw [indicator_of_notMem (show (x-μ)/σ ∉ Ioi (0:ℝ) from
        not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (not_lt.mp h)) hσ.le)),
      indicator_of_notMem (show x ∉ Ioi μ from h), mul_zero]

private theorem onto (μ : ℝ) (hσ : 0 < σ) :
    Function.Surjective (standardizeParameter μ (log σ)) := by
  intro p
  refine ⟨WithLp.toLp 2 ![μ+σ*p 0, p 1+log σ, p 2], ?_⟩
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> simp [standardizeParameter,exp_neg,exp_log hσ]
  field_simp

theorem wins_normalize (μ : ℝ) (hσ : 0 < σ) (n : ℕ) (x : ℕ → ℝ) (p : V) :
    wins n (normalize μ σ ∘ x) (standardizeParameter μ (log σ) p) ↔ wins n x p := by
  have hf (q : V) : standardizeParameter μ (log σ) q ∈ feasible n (normalize μ σ ∘ x)
      ↔ q ∈ feasible n x := by
    simp only [feasible, mem_ofPred_eq, standardize_domain, Function.comp_apply]
    change (_ ∧ ∀ i < n, (q 0-μ)*exp (-(log σ)) ≤ (x i-μ)/σ) ↔ _
    simp [exp_neg, exp_log hσ, ← div_eq_mul_inv, div_le_div_iff_of_pos_right hσ]
  have ho (q : V) : objective n x q = objective n (normalize μ σ ∘ x)
      (standardizeParameter μ (log σ) q) - n * log σ := by
    have he : standardizeObservation μ (log σ) = normalize μ σ := by
      funext t
      simp [standardizeObservation, Equivariance.normalize, exp_neg, exp_log hσ, div_eq_mul_inv]
    unfold objective
    simp_rw [logDensity_standardize μ (log σ) _ q, he]
    simp [Finset.sum_sub_distrib]
  unfold wins
  rw [hf]
  apply and_congr_right
  intro _
  constructor
  · intro h q hq
    change objective n x q ≤ objective n x p
    rw [ho, ho p]
    exact sub_le_sub_right (h ((hf q).mpr hq)) _
  · intro h q hq
    obtain ⟨r, rfl⟩ := onto μ hσ q
    have ht : objective n x r ≤ objective n x p := h ((hf r).mp hq)
    rwa [ho, ho p, sub_le_sub_iff_right] at ht


private noncomputable def rescale (hσ : 0 < σ)
    (s : IIDSample P (jumpLaw μ (hnormDensity μ σ))) : IIDSample P Q where
  obs i ω := normalize μ σ (s.obs i ω)
  independent := s.independent.comp (fun _ ↦ normalize μ σ)
    (fun _ ↦ by unfold Equivariance.normalize; fun_prop)
  law i := by
    have ht : HasLaw (normalize μ σ) Q (jumpLaw μ (hnormDensity μ σ)) := by
      rw [← half_affine μ hσ]
      refine ⟨by unfold Equivariance.normalize; fun_prop, ?_⟩
      unfold affineLaw
      rw [Measure.map_map (by unfold Equivariance.normalize; fun_prop) (by unfold affine; fun_prop),
        show normalize μ σ ∘ affine μ σ = id from funext (normalize_affine μ hσ), Measure.map_id]
    exact ht.comp (s.law i)

private noncomputable def standardFit (μ σ : ℝ) (m : EstimatorSequence Ω V) :
    EstimatorSequence Ω V where
  estimate n ω := standardizeParameter μ (log σ) (m.estimate n ω)
  measurable_estimate n :=
    (continuous_iff_continuousAt.mpr
      (fun x ↦ (standardizeParameter_hasFDeriv μ (log σ) x).continuousAt)).measurable.comp
      (m.measurable_estimate n)

theorem physical_attainment (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ p, wins n (fun i ↦ s.obs i ω) p}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (global_attainment (rescale hσ s)) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro ω h ⟨q,hq⟩
  obtain ⟨p, rfl⟩ := onto μ hσ q
  exact h ⟨p, (wins_normalize μ hσ n (fun i ↦ s.obs i ω) p).mp hq⟩

theorem physical_exists (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    ∃ m : EstimatorSequence Ω V, globalChoice s m :=
  exists_of_attainment s (physical_attainment hσ s)

omit [IsProbabilityMeasure P] in
private theorem standard_choice (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (m : EstimatorSequence Ω V) (hm : globalChoice s m) :
    globalChoice (rescale hσ s) (standardFit μ σ m) := by
  unfold globalChoice at *
  apply hm.congr
  intro n
  apply congrArg (fun A : Set Ω ↦ P A)
  ext ω
  exact not_congr (wins_normalize μ hσ n (fun i ↦ s.obs i ω) (m.estimate n ω)).symm

omit [IsProbabilityMeasure P] in
private theorem sign_rescale (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (n : ℕ) (ω : Ω) :
    quartic n (fun i ↦ (rescale hσ s).obs i ω - sampleMin (rescale hσ s) n ω) ≤ 0 ↔
    quartic n (fun i ↦ s.obs i ω - sampleMin s n ω) ≤ 0 := by
  have hmin : sampleMin (rescale hσ s) n ω = (sampleMin s n ω - μ)/σ := by
    rcases n.eq_zero_or_pos with rfl|hn
    · simp [sampleMin, rescale, Equivariance.normalize]
    refine eq_of_forall_lt_iff fun t ↦ ?_
    rw [lt_sampleMin_iff _ hn, lt_div_iff₀ hσ, lt_sub_iff_add_lt, lt_sampleMin_iff _ hn]
    simp only [rescale, Equivariance.normalize, lt_div_iff₀ hσ, lt_sub_iff_add_lt]
  have hr : (fun i ↦ (rescale hσ s).obs i ω - sampleMin (rescale hσ s) n ω) =
      fun i ↦ (s.obs i ω - sampleMin s n ω)/σ := by
    funext i
    rw [hmin]
    change (s.obs i ω - μ)/σ - _ = _
    ring
  have hq (y : ℕ → ℝ) : quartic n (fun i ↦ y i/σ) = quartic n y / σ^4 := by
    simp only [quartic, div_pow, ← Finset.sum_div]
    ring
  rw [hr, hq, div_le_iff₀ (pow_pos hσ 4), zero_mul]

/-- Report location, scale itself, and reciprocal degrees of freedom. -/
noncomputable def scaledPhysical (μ σ : ℝ) (n : ℕ) (p : V) : ℝ × ℝ × ℝ :=
  (n * (p 0 - μ), sqrt n * (exp (p 1) - σ), sqrt n * p 2)

private noncomputable def convertFit (σ : ℝ) (w : (ℝ × ℝ × ℝ) × ℝ) : ℝ × ℝ × ℝ :=
  (σ * w.1.1, σ * (w.1.2.1 * dslope exp 0 (w.1.2.1 * w.2)), w.1.2.2)

private theorem convert_continuous (σ : ℝ) : Continuous (convertFit σ) := by
  have hd : Continuous (dslope exp 0) := continuous_iff_continuousAt.mpr
    (fun x ↦ ((analyticAt_rexp (x:=x)).dslope 0).continuousAt)
  unfold convertFit
  fun_prop

private theorem convert_equal (μ : ℝ) (hσ : 0 < σ) (n : ℕ) (p : V) :
    convertFit σ (scaled n (standardizeParameter μ (log σ) p), (sqrt n)⁻¹) =
      scaledPhysical μ σ n p := by
  have hid (x : ℝ) : x * dslope exp 0 x = exp x - 1 := by
    by_cases hx : x = 0
    · simp [hx]
    rw [dslope_of_ne _ hx, slope_def_field, exp_zero, sub_zero]
    field_simp
  simp only [convertFit, scaled, scaledPhysical, standardizeParameter,
    Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_two, Matrix.head_cons,
    Matrix.tail_cons, exp_neg, exp_log hσ, Prod.mk.injEq, and_true]
  constructor
  · field_simp
  rcases n.eq_zero_or_pos with rfl | hn
  · simp
  have hn' : 0 < sqrt n := by positivity
  rw [show sqrt n * (p 1 - log σ) * (sqrt n)⁻¹ = p 1 - log σ by field_simp,
    mul_assoc (sqrt n), hid, exp_sub, exp_log hσ]
  field_simp

/-- The location limit is an exponential variable times the true scale,
independent of the projected scale and reciprocal-df pair. The exact RMS
sign test uses the original observations and their minimum. -/
theorem physical_limit (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (m : EstimatorSequence Ω V) (hm : globalChoice s m) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (fun n ω ↦ scaledPhysical μ σ n (m.estimate n ω)) atTop
      (fun p : ℝ × E ↦
        let v := projectedPair (p.2 0) (p.2 1 - p.2 0)
        (σ * p.1, σ * v.1, v.2)) (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) ∧
    Tendsto (fun n ↦ P {ω |
      let y := fun i ↦ s.obs i ω - sampleMin s n ω
      ¬ ((m.estimate n ω) 2 = 0 ↔
        (∑ i ∈ Finset.range n, (y i / sqrt ((∑ j ∈ Finset.range n, (y j)^2) / n))^4)
          ≤ 3 * n)}) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 (1 / 2)) := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  obtain ⟨ht, hd, hp⟩ := global_limit _ _ (standard_choice hσ s m hm)
  refine ⟨?_, ?_, hp⟩
  · have hc : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt n)⁻¹) atTop (fun _ ↦ (0 : ℝ)) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦
          (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
    have hh := ht.continuous_comp_prodMk_of_tendstoInMeasure_const
      (convert_continuous σ) hc (fun _ ↦ aemeasurable_const)
    refine hh.congr (fun n ↦ ae_of_all P fun ω ↦ convert_equal μ hσ n (m.estimate n ω))
      (ae_of_all _ fun p ↦ ?_)
    simp [convertFit, dslope_same, Real.deriv_exp]
  · simpa only [← quartic_rms_iff, sign_rescale] using! hd

#print axioms physical_exists
#print axioms physical_limit

end Asymptotics.HalfTMin
