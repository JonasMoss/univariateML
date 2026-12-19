module

public import Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Families.CauchyLocScale
import Mathlib.MeasureTheory.Measure.Lebesgue.Integral
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
public import Asymptotics.Threshold.JumpScaleLimits
import all Asymptotics.Threshold.JumpScaleLimits

set_option linter.style.header false

/-! # Half-Cauchy, half-t and Pareto II instances of the monotone scale-root limits -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Threshold

private theorem halfCauchy_integral_even {μ σ : ℝ} (hσ : 0 < σ)
    (g : ℝ → ℝ) (hg : Measurable g) (heven : ∀ y, g (-y) = g y) :
    (∫ x, g (x-μ) ∂jumpLaw μ (hcauchyDensity μ σ)) =
      ∫ x, g (x-μ) ∂CauchyLocScale.law (WithLp.toLp 2 ![μ,σ]) := by
  let p : CauchyLocScale.Parameter := WithLp.toLp 2 ![μ,σ]
  have hp : p ∈ CauchyLocScale.domain := hσ
  rw [CauchyLocScale.law_integral hp]
  have hden (x : ℝ) : hcauchyDensity μ σ x =
      2 * cauchyPDFReal μ σ.toNNReal x := by
    rw [hcauchyDensity, cauchyPDFReal_def, Real.coe_toNNReal _ hσ.le]
    have hD : 0 < (x-μ)^2+σ^2 := by positivity
    field_simp [Real.pi_ne_zero, hσ.ne', hD.ne']
    ring
  have hm : Measurable (hcauchyDensity μ σ) := by unfold hcauchyDensity; fun_prop
  rw [jumpLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top) _]
  have hnonneg (x : ℝ) : 0 ≤ hcauchyDensity μ σ x := by unfold hcauchyDensity; positivity
  simp_rw [ENNReal.toReal_ofReal (hnonneg _), smul_eq_mul, hden]
  let f (y : ℝ) := cauchyPDFReal 0 σ.toNNReal y * g y
  have hf : Measurable f := by
    dsimp [f]
    exact (measurable_cauchyPDFReal _ _).mul hg
  have hf_even (y : ℝ) : f (-y) = f y := by
    simp [f, heven, cauchyPDFReal_def]
  have hf_abs (y : ℝ) : f |y| = f y := by
    by_cases hy : 0 ≤ y
    · rw [abs_of_nonneg hy]
    · rw [abs_of_nonpos (le_of_not_ge hy), hf_even]
  have hshift (x : ℝ) : cauchyPDFReal μ σ.toNNReal x * g (x-μ) = f (x-μ) := by
    simp [f, cauchyPDFReal_def]
  have he : (volume.restrict (Ioi μ)).map (fun x : ℝ ↦ x-μ) =
      volume.restrict (Ioi 0) := by
    ext u hu
    rw [Measure.map_apply (by fun_prop) hu, Measure.restrict_apply (hu.preimage (by fun_prop)),
      Measure.restrict_apply hu]
    calc
      _ = volume ((fun x : ℝ ↦ x + -μ) ⁻¹' (u ∩ Ioi 0)) := by
        congr 1
        ext x
        change ((x-μ ∈ u) ∧ μ < x) ↔ ((x + -μ ∈ u) ∧ 0 < x + -μ)
        rw [sub_eq_add_neg]
        constructor <;> intro h <;> exact ⟨h.1, by linarith [h.2]⟩
      _ = _ := by
        rw [← Measure.map_apply (by fun_prop) (hu.inter measurableSet_Ioi),
          (measurePreserving_add_right volume (-μ)).map_eq]
  have hmap : (∫ y, f y ∂volume.restrict (Ioi 0)) =
      ∫ x, f (x-μ) ∂volume.restrict (Ioi μ) := by
    rw [← he, integral_map (by fun_prop) hf.aestronglyMeasurable]
  change (∫ x in Ioi μ, 2 * cauchyPDFReal μ σ.toNNReal x * g (x-μ)) =
    ∫ x, cauchyPDFReal μ σ.toNNReal x * g (x-μ)
  simp_rw [mul_assoc, hshift]
  rw [integral_const_mul, ← hmap, integral_sub_right_eq_self]
  simpa only [hf_abs] using (integral_comp_abs (f := f)).symm

/-- First two scale-score moments on the half-Cauchy law, by even reflection
of the full-Cauchy moments. -/
theorem hcauchy_fraction_moments {μ σ : ℝ} (hσ : 0 < σ)
    [IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ))] :
    let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/2 ∧
    (∫ x, U x * (1-U x) ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/8 ∧
    Var[U; jumpLaw μ (hcauchyDensity μ σ)] = 1/8 := by
  let Q := jumpLaw μ (hcauchyDensity μ σ)
  let p : CauchyLocScale.Parameter := WithLp.toLp 2 ![μ,σ]
  have hp : p ∈ CauchyLocScale.domain := hσ
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let S := fun y : ℝ ↦ σ⁻¹ - 2*σ*((y^2+σ^2)⁻¹)
  have hS (x : ℝ) : S (x-μ) = CauchyLocScale.score x p 1 := by rfl
  have hSm : Measurable S := by dsimp [S]; fun_prop
  have hSe (y : ℝ) : S (-y) = S y := by simp [S]
  have h0 : (∫ x, S (x-μ) ∂Q) = 0 := by
    rw [halfCauchy_integral_even hσ S hSm hSe]
    simp_rw [hS]
    exact CauchyLocScale.scale_score_mean hp
  have h2 : (∫ x, (S (x-μ))^2 ∂Q) = (2*σ^2)⁻¹ := by
    rw [halfCauchy_integral_even hσ (fun y ↦ (S y)^2) (hSm.pow_const 2) (fun y ↦ by rw [hSe])]
    simp_rw [hS]
    exact CauchyLocScale.scale_score_second hp
  have hU (x : ℝ) : S (x-μ) = (2*U x-1)/σ := by
    dsimp [S,U,scaleFraction]
    have hD : 0 < (x-μ)^2+σ^2 := by positivity
    have hD' : 0 < 1*σ^2+(x-μ)^2 := by positivity
    field_simp [hσ.ne',hD.ne',hD'.ne']
    ring
  have hu_m : Measurable U := by dsimp [U,scaleFraction]; fun_prop
  have hu_b (x : ℝ) := scaleFraction_bounds one_pos (sq_nonneg (x-μ)) (sq_pos_of_pos hσ)
  have hu_lp : MemLp U 2 Q := memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun x ↦ hu_b x) hu_m.aestronglyMeasurable 2
  have hu_i := hu_lp.integrable (by norm_num)
  have hu2_i := hu_lp.integrable_sq
  have hmean : (∫ x, U x ∂Q) = 1/2 := by
    simp_rw [hU] at h0
    rw [integral_div, integral_sub (hu_i.const_mul _) (integrable_const _), integral_const_mul,
      integral_const, probReal_univ, one_smul] at h0
    exact (by have := (div_eq_zero_iff.mp h0).resolve_right hσ.ne'; linarith)
  have hsecond : (∫ x, U x ^ 2 ∂Q) = 3/8 := by
    simp_rw [hU, div_pow] at h2
    have he (x : ℝ) : (2*U x-1)^2 = 4*U x^2-4*U x+1 := by ring
    simp_rw [he] at h2
    rw [integral_div, integral_add ((show Integrable (fun x ↦ 4*U x^2-4*U x) Q from (hu2_i.const_mul 4).sub (hu_i.const_mul 4))) (integrable_const _),
      integral_sub (hu2_i.const_mul _) (hu_i.const_mul _), integral_const_mul,
      integral_const_mul, integral_const, probReal_univ, one_smul, hmean] at h2
    field_simp at h2
    linarith
  refine ⟨hmean, ?_, ?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = 1/8
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub hu_i hu2_i, hmean, hsecond]
    norm_num
  · change Var[U; Q] = 1/8
    rw [variance_eq_sub hu_lp]
    simp only [Pi.pow_apply]
    rw [hmean, hsecond]
    norm_num

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ}

/-- Half-Cauchy scale consistency and influence expansion at either a fixed
endpoint or a rate-n tight plug-in endpoint. -/
theorem hcauchy_scale_linearization {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        Real.log (1+(sample.obs i ω-b n ω)^2/s^2))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω)
      atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : NullSingletonClass (jumpLaw μ (hcauchyDensity μ σ)) := by unfold jumpLaw; infer_instance
  obtain ⟨hmean,hmom,_⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hroot := squared_scale_root_of_max (a:=1) (k:=1) one_pos one_pos sample b m
    (by simpa using hmax)
  have h := squared_scale_root_linearization sample one_pos hσ (d:=1/8) (by norm_num)
    b hbm hb m ((jumpLaw μ (hcauchyDensity μ σ)).ae_ne μ) hmean hmom
    (by norm_num at hroot ⊢; exact hroot)
  have he : σ/(2*(1/8:ℝ)) = 4*σ := by ring
  simpa only [he] using h

/-- Half-Cauchy joint limit, in the location and reported scale chart. -/
theorem hcauchy_joint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - Real.log (1+y^2/s^2)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (2/(Real.pi*σ))).prod (gaussianReal 0 (2*σ^2).toNNReal)) := by
  let : IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
  obtain ⟨_,hexp⟩ := hcauchy_scale_linearization hσ sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (hcauchy_endpoint_limit hσ sample)) m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let g := fun x ↦ 4*σ*(U x-1/2)
  let law := jumpLaw μ (hcauchyDensity μ σ)
  obtain ⟨hmean,_,hvar⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hLp := fraction_Lp (Q:=law) 1 (σ^2) μ one_pos (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = 2*σ^2 := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    ring
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 (2/(Real.pi*σ))) := by
    have hc : Continuous (hcauchyDensity μ σ) := by
      unfold hcauchyDensity
      apply continuous_const.div (by fun_prop)
      intro x
      positivity
    have h := jump_density_slope hc (by intro x; unfold hcauchyDensity; positivity) (θ:=μ)
    simpa [hcauchyDensity] using h
  have h := jump_scalar_influence_joint sample (by positivity) hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

/-- The held-shape half-t rational fraction moments, obtained by
integrating derivatives of residual times density and residual times
density times the fraction. No tail moment of the residual is needed. -/
theorem ht_fraction_moments {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    [IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν))] :
    let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (htDensity μ σ ν)) = 1/(ν+1) ∧
    (∫ x, U x*(1-U x) ∂jumpLaw μ (htDensity μ σ ν)) = ν/((ν+1)*(ν+3)) ∧
    Var[U; jumpLaw μ (htDensity μ σ ν)] = 2*ν/((ν+1)^2*(ν+3)) := by
  let Q := jumpLaw μ (htDensity μ σ ν)
  let A := ν*σ^2
  have hA : 0 < A := by positivity
  let C := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
  have hC : 0 < C := by dsimp [C]; positivity
  let p := -(ν+1)/2
  have hp : p < 0 := by dsimp [p]; linarith
  let Y := fun x : ℝ ↦ x-μ
  let B := fun x : ℝ ↦ 1+(Y x)^2/A
  let D := htDensity μ σ ν
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  have hB (x : ℝ) : 0 < B x := by dsimp [B]; positivity
  have hden (x : ℝ) : D x = C*(B x)^p := rfl
  have hD (x : ℝ) : 0 ≤ D x := by rw [hden]; positivity
  have hDm : Measurable D := by
    have hh : Continuous (fun x ↦ C*(B x)^p) := by
      apply continuous_const.mul
      exact Continuous.rpow_const (by dsimp [B,Y]; fun_prop) (fun x ↦ Or.inl (hB x).ne')
    exact hh.measurable
  have hU (x : ℝ) : U x = (Y x)^2/(A+(Y x)^2) := rfl
  have hY (x : ℝ) : HasDerivAt Y 1 x := (hasDerivAt_id x).sub_const μ
  have hdD (x : ℝ) : HasDerivAt D (D x * (-(ν+1)*Y x/(A+(Y x)^2))) x := by
    have hb := (((hY x).pow 2).div_const A).const_add 1
    have h := (hb.rpow_const (p:=p) (Or.inl (hB x).ne')).const_mul C
    convert h using 1
    · rfl
    change C*B x^p * (-(ν+1)*Y x/(A+Y x^2)) =
      C*(2*Y x^(2-1)*1/A*p*B x^(p-1))
    rw [show p-1 = p+(-1) by ring, Real.rpow_add (hB x),Real.rpow_neg_one]
    have hb' : B x = (A+Y x^2)/A := by dsimp [B]; field_simp
    rw [hb']
    dsimp [p]
    have hn : 0 < A+Y x^2 := by positivity
    norm_num
    field_simp [hA.ne',hn.ne']
  have hdU (x : ℝ) : HasDerivAt U (2*Y x*A/(A+Y x^2)^2) x := by
    have hn : 0 < A+Y x^2 := by positivity
    have h := ((hY x).pow 2).div (((hY x).pow 2).const_add A) hn.ne'
    convert h using 1
    · rfl
    norm_num
    ring
  have htail : Tendsto (fun x ↦ Y x*D x) atTop (𝓝 0) := by
    have hy : Tendsto Y atTop atTop := by
      simpa [Y,sub_eq_add_neg] using tendsto_atTop_add_const_right atTop (-μ) tendsto_id
    have hlim : Tendsto (fun x ↦ (C/(A^p))*(Y x)^(-ν)) atTop (𝓝 0) := by
      simpa using ((tendsto_rpow_neg_atTop hν).comp hy).const_mul (C/(A^p))
    apply squeeze_zero' _ _ hlim
    · filter_upwards [hy.eventually (eventually_ge_atTop (0:ℝ))] with x hx
      exact mul_nonneg hx (hD x)
    · filter_upwards [hy.eventually (eventually_gt_atTop (0:ℝ))] with x hx
      have hz : 0 < (Y x)^2/A := by positivity
      have he : (Y x)^2/A ≤ B x := by dsimp [B]; linarith
      rw [hden]
      calc
        _ ≤ Y x*(C*((Y x)^2/A)^p) := by
          exact mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left
            (Real.rpow_le_rpow_of_nonpos hz he hp.le) hC.le) hx.le
        _ = _ := by
          rw [Real.div_rpow (sq_nonneg _) hA.le, ← Real.rpow_natCast (Y x) 2, ← Real.rpow_mul hx.le]
          norm_num only [Nat.cast_ofNat]
          have hpow : (Y x)*Y x^((2:ℝ)*p) = Y x^(-ν) := by
            calc
              _ = Y x^(1:ℝ)*Y x^((2:ℝ)*p) := by rw [Real.rpow_one]
              _ = _ := by rw [← Real.rpow_add hx]; congr 1; dsimp [p]; ring
          rw [show Y x*(C*(Y x^((2:ℝ)*p)/A^p)) = (C/A^p)*(Y x*Y x^((2:ℝ)*p)) by ring,hpow]
  have htail2 : Tendsto (fun x ↦ Y x*D x*U x) atTop (𝓝 0) := by
    apply squeeze_zero' _ _ htail
    · filter_upwards [eventually_ge_atTop μ] with x hx
      have hh : 0 ≤ Y x := sub_nonneg.mpr hx
      exact mul_nonneg (mul_nonneg hh (hD x)) (scaleFraction_bounds hν (sq_nonneg _) (sq_pos_of_pos hσ)).1
    · filter_upwards [eventually_ge_atTop μ] with x hx
      exact mul_le_of_le_one_right (mul_nonneg (sub_nonneg.mpr hx) (hD x))
        (scaleFraction_bounds hν (sq_nonneg _) (sq_pos_of_pos hσ)).2
  have hF1 (x : ℝ) : HasDerivAt (fun x ↦ Y x*D x)
      (D x*(1-(ν+1)*U x)) x := by
    convert (hY x).mul (hdD x) using 1
    rw [hU]
    have hn : 0 < A+Y x^2 := by positivity
    field_simp
    ring
  have hF2 (x : ℝ) : HasDerivAt (fun x ↦ Y x*D x*U x)
      (D x*(3*U x-(ν+3)*U x^2)) x := by
    convert (hF1 x).mul (hdU x) using 1
    rw [hU]
    have hn : 0 < A+Y x^2 := by positivity
    field_simp
    ring
  have hLp := fraction_Lp (Q:=Q) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hi := hLp.integrable (by norm_num)
  have hi2 := hLp.integrable_sq
  have hint1 : Integrable (fun x ↦ 1-(ν+1)*U x) Q :=
    (integrable_const _).sub (hi.const_mul _)
  have hint2 : Integrable (fun x ↦ 3*U x-(ν+3)*U x^2) Q :=
    (hi.const_mul _).sub (hi2.const_mul _)
  have hweighted (f : ℝ → ℝ) (hf : Integrable f Q) :
      IntegrableOn (fun x ↦ D x*f x) (Ioi μ) := by
    change Integrable f ((volume.restrict (Ioi μ)).withDensity (fun x ↦ ENNReal.ofReal (D x))) at hf
    have h := (integrable_withDensity_iff_integrable_smul' hDm.ennreal_ofReal
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)).mp hf
    change Integrable (fun x ↦ D x*f x) (volume.restrict (Ioi μ))
    simpa only [ENNReal.toReal_ofReal (hD _),smul_eq_mul] using h
  have hint (f : ℝ → ℝ) : (∫ x, f x ∂Q) = ∫ x in Ioi μ, D x*f x := by
    change (∫ x, f x ∂(volume.restrict (Ioi μ)).withDensity (fun x ↦ ENNReal.ofReal (D x))) = _
    rw [integral_withDensity_eq_integral_toReal_smul hDm.ennreal_ofReal
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hD _),smul_eq_mul]
  have he1 : (∫ x, 1-(ν+1)*U x ∂Q) = 0 := by
    rw [hint,integral_Ioi_of_hasDerivAt_of_tendsto' (fun x _ ↦ hF1 x) (hweighted _ hint1) htail]
    simp [Y]
  have he2 : (∫ x, 3*U x-(ν+3)*U x^2 ∂Q) = 0 := by
    rw [hint,integral_Ioi_of_hasDerivAt_of_tendsto' (fun x _ ↦ hF2 x) (hweighted _ hint2) htail2]
    simp [Y]
  rw [integral_sub (integrable_const _) (hi.const_mul _),integral_const_mul,
    integral_const,probReal_univ,one_smul] at he1
  have hm : (∫ x, U x ∂Q) = 1/(ν+1) := by
    apply (eq_div_iff (by linarith : ν+1 ≠ 0)).2
    linarith
  rw [integral_sub (hi.const_mul _) (hi2.const_mul _),integral_const_mul,integral_const_mul,hm] at he2
  have hs : (∫ x, U x^2 ∂Q) = 3/((ν+1)*(ν+3)) := by
    apply (eq_div_iff (by positivity : (ν+1)*(ν+3) ≠ 0)).2
    field_simp at he2
    nlinarith
  refine ⟨hm,?_,?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = _
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub hi hi2,hm,hs]
    field_simp
    ring
  · change Var[U;Q] = _
    rw [variance_eq_sub hLp]
    simp only [Pi.pow_apply]
    rw [hm,hs]
    field_simp
    ring

/-- Known-endpoint or plug-in held-shape half-t scale expansion. -/
theorem ht_scale_linearization {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (ν+1)/2*Real.log (1+(sample.obs i ω-b n ω)^2/(ν*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*
        (scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : NullSingletonClass (jumpLaw μ (htDensity μ σ ν)) := by unfold jumpLaw; infer_instance
  obtain ⟨hmean,hmom,_⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hroot := squared_scale_root_of_max hν (k:=(ν+1)/2) (by positivity) sample b m hmax
  have he : 1/(2*((ν+1)/2)) = 1/(ν+1) := by ring
  rw [he] at hroot
  have h := squared_scale_root_linearization sample hν hσ
    (d:=ν/((ν+1)*(ν+3))) (by positivity) b hbm hb m
    ((jumpLaw μ (htDensity μ σ ν)).ae_ne μ) hmean hmom hroot
  have he' : σ/(2*(ν/((ν+1)*(ν+3)))) = σ*(ν+1)*(ν+3)/(2*ν) := by
    field_simp
  simpa only [he'] using h

/-- Joint scale and endpoint limit of held-shape half-t. -/
theorem ht_held_shape_joint_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (ν+1)/2 * Real.log (1+y^2/(ν*s^2))) (Ioi 0) m) :
    let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
    let := isProbabilityMeasure_expMeasure (show 0 < f by dsimp [f]; positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal)) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
  have hf : 0 < f := by dsimp [f]; positivity
  let := isProbabilityMeasure_expMeasure hf
  obtain ⟨_,hexp⟩ := ht_scale_linearization hσ hν sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (ht_endpoint_limit hσ hν sample)) m hmax
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  let K := σ*(ν+1)*(ν+3)/(2*ν)
  let g := fun x ↦ K*(U x-1/(ν+1))
  let law := jumpLaw μ (htDensity μ σ ν)
  obtain ⟨hmean,_,hvar⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hLp := fraction_Lp (Q:=law) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(ν+3)/(2*ν) := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 f) := by
    have hc : Continuous (htDensity μ σ ν) := by
      unfold htDensity
      apply continuous_const.mul
      apply Continuous.rpow_const (by fun_prop)
      intro x
      left
      positivity
    have h := jump_density_slope hc (by intro x; unfold htDensity; positivity) (θ:=μ)
    simpa [htDensity,f] using h
  have h := jump_scalar_influence_joint sample hf hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

private theorem pareto2_positive_ae {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    ∀ᵐ x ∂pareto2Law μ σ α, μ < x := by
  unfold pareto2Law
  apply (ae_map_iff (show AEMeasurable (fun y : ℝ ↦ μ+σ*(Real.exp y-1)) (expMeasure α) by fun_prop)
    measurableSet_Ioi).mpr
  filter_upwards [exp_positive_ae hα] with y hy
  have h := Real.one_lt_exp_iff.mpr hy
  linarith [mul_pos hσ (sub_pos.mpr h)]

/-- Pareto II scale fraction moments from the exponential log-excess
representation: U=1-exp(-Y), Y exponential of rate alpha. -/
theorem pareto2_fraction_moments {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
    (∫ x, U x ∂pareto2Law μ σ α) = 1/(α+1) ∧
    (∫ x, U x*(1-U x) ∂pareto2Law μ σ α) = α/((α+1)*(α+2)) ∧
    Var[U;pareto2Law μ σ α] = α/((α+1)^2*(α+2)) := by
  let := isProbabilityMeasure_expMeasure hα
  let Q := pareto2Law μ σ α
  let : IsProbabilityMeasure Q := by unfold Q pareto2Law; infer_instance
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let E := fun y : ℝ ↦ Real.exp (-y)
  let T := fun y : ℝ ↦ μ+σ*(Real.exp y-1)
  have hU : Measurable U := by dsimp [U,scaleFraction]; fun_prop
  have hT : Measurable T := by dsimp [T]; fun_prop
  have hLp := general_fraction_Lp (Q:=Q) (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have he : ∀ᵐ y ∂expMeasure α, U (T y) = 1-E y := by
    filter_upwards [exp_positive_ae hα] with y hy
    have h : 0 < Real.exp y-1 := sub_pos.mpr (Real.one_lt_exp_iff.mpr hy)
    dsimp [U,T,E,scaleFraction]
    rw [add_sub_cancel_left,max_eq_right (mul_nonneg hσ.le h.le),Real.exp_neg]
    have hne : Real.exp y ≠ 0 := Real.exp_ne_zero _
    have hpos : 0 < σ*Real.exp y := by positivity
    field_simp [hσ.ne',hne]
    ring
  have hE : (∫ y, E y ∂expMeasure α) = α/(α+1) := by
    simpa [E] using exp_laplace_moment hα (k:=1) one_pos
  have hE2 : (∫ y, E y^2 ∂expMeasure α) = α/(α+2) := by
    have h := exp_laplace_moment hα (k:=2) (by norm_num)
    simp_rw [show ∀ y, E y^2 = Real.exp (-2*y) from fun y ↦ by dsimp [E]; rw [← Real.exp_nat_mul]; norm_num]
    exact h
  have hiE : Integrable E (expMeasure α) := Integrable.of_integral_ne_zero (by rw [hE]; positivity)
  have hiE2 : Integrable (fun y ↦ E y^2) (expMeasure α) :=
    Integrable.of_integral_ne_zero (by rw [hE2]; positivity)
  have hm : (∫ x, U x ∂Q) = 1/(α+1) := by
    change (∫ x, U x ∂(expMeasure α).map T) = _
    rw [integral_map hT.aemeasurable hU.aestronglyMeasurable]
    rw [integral_congr_ae he,integral_sub (integrable_const _) hiE,integral_const,probReal_univ,one_smul,hE]
    field_simp
    ring
  have hs : (∫ x, U x^2 ∂Q) = 2/((α+1)*(α+2)) := by
    change (∫ x, U x^2 ∂(expMeasure α).map T) = _
    rw [integral_map hT.aemeasurable (hU.pow_const 2).aestronglyMeasurable]
    have he' : (fun y ↦ U (T y)^2) =ᵐ[expMeasure α] (fun y ↦ 1-2*E y+E y^2) := by
      filter_upwards [he] with y hy
      rw [hy]
      ring
    rw [integral_congr_ae he',
      integral_add (show Integrable (fun y ↦ 1-2*E y) (expMeasure α) from (integrable_const _).sub (hiE.const_mul _)) hiE2,
      integral_sub (integrable_const _) (hiE.const_mul _),integral_const_mul,integral_const,probReal_univ,one_smul,hE,hE2]
    field_simp
    ring
  refine ⟨hm,?_,?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = _
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub (hLp.integrable (by norm_num)) hLp.integrable_sq,hm,hs]
    field_simp
    ring
  · change Var[U;Q] = _
    rw [variance_eq_sub hLp]
    simp only [Pi.pow_apply]
    rw [hm,hs]
    field_simp
    ring

omit [IsProbabilityMeasure P] in
/-- Finite held-shape Pareto II maximizers solve the linear-scale root
equation, at endpoints below every observation with high probability. -/
theorem pareto2_scale_root_of_max {α : ℝ} (hα : 0 < α)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction 1 (max 0 (sample.obs i ω-b n ω))
        (max 0 (m.estimate n ω))) = (n:ℝ)*(1/(α+1)))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hsupport] with n hn
  let A := {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))}
  let B := {ω | ¬ ∀ i < n, b n ω ≤ sample.obs i ω}
  have hB : P B = 0 := ae_iff.mp hn
  have hsub : {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction 1 (max 0 (sample.obs i ω-b n ω))
        (max 0 (m.estimate n ω))) = (n:ℝ)*(1/(α+1)))} ⊆ A ∪ B := by
    intro ω hw
    by_contra h
    have hm : m.estimate n ω ∈ Ioi 0 ∧ IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n,
        (-Real.log s-(α+1)*Real.log (1+(sample.obs i ω-b n ω)/s)))
        (Ioi 0) (m.estimate n ω) :=
      not_not.mp (fun ha ↦ h (Or.inl ha))
    have hs : ∀ i < n, b n ω ≤ sample.obs i ω :=
      not_not.mp (fun hb ↦ h (Or.inr hb))
    have hM : IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+max 0 (sample.obs i ω-b n ω)/(1*s^1))))
        (Ioi 0) (m.estimate n ω) := by
      convert hm.2 using 1
      ext s
      apply Finset.sum_congr rfl
      intro i hi
      rw [max_eq_right (sub_nonneg.mpr (hs i (Finset.mem_range.mp hi)))]
      simp
    have hroot := scaleFraction_max_root (Finset.range n)
      (fun i ↦ max 0 (sample.obs i ω-b n ω)) (a:=1) (k:=α+1)
      (s:=m.estimate n ω) 1 one_pos hm.1 (fun _ _ ↦ le_max_left _ _) hM
    simp only [Nat.cast_one,mul_one,pow_one,Finset.card_range] at hroot
    apply hw
    refine ⟨hm.1,?_⟩
    rw [max_eq_right (show 0 ≤ m.estimate n ω from hm.1.le),mul_one_div]
    apply (eq_div_iff (by linarith : α+1 ≠ 0)).2
    linarith
  calc
    _ ≤ P (A ∪ B) := measure_mono hsub
    _ ≤ P A + P B := measure_union_le _ _
    _ = P A := by rw [hB,add_zero]

/-- Known-endpoint or plug-in held-shape Pareto II scale expansion. -/
theorem pareto2_scale_linearization {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*
        (scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0) := by
  obtain ⟨hmean,hmom,_⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hroot := pareto2_scale_root_of_max hα sample b m hsupport hmax
  have hpos : ∀ᵐ x ∂pareto2Law μ σ α, 0 < max 0 (x-μ) :=
    (pareto2_positive_ae hσ hα).mono fun x hx ↦ (sub_pos.mpr hx).trans_le (le_max_right _ _)
  have he : max 0 σ = σ := max_eq_right hσ.le
  have h := scale_chart_root_linearization sample (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) (fun s ↦ max 0 s) id (fun _ ↦ 1)
    (by fun_prop) continuous_id continuous_const (fun _ ↦ le_max_left _ _)
    (fun s hs ↦ hs.trans_le (le_max_right _ _)) (fun s hs ↦ max_eq_right hs.le)
    (a:=1) (σ:=σ) (d:=α/((α+1)*(α+2))) one_pos hσ (by positivity) one_pos
    (fun s hs ↦ by rw [max_eq_right hs.le,he]; ring)
    (fun t ht ↦ ⟨t⁻¹,by positivity,fun e x ↦ by
      have hh := scaleFraction_residual_lipschitz (a:=1) (t:=t) one_pos ht
        (le_max_left (0:ℝ) (x-e)) (le_max_left (0:ℝ) (x-μ))
      rw [one_mul] at hh
      apply hh.trans
      rw [mul_comm,← div_eq_mul_inv]
      apply div_le_div_of_nonneg_right _ ht.le
      rw [max_comm 0 (x-e),max_comm 0 (x-μ)]
      have hh' := abs_max_sub_max_le_abs (x-e) (x-μ) 0
      rwa [show x-e-(x-μ) = -(e-μ) by ring,abs_neg] at hh'⟩)
    b hbm hb m hpos (by rw [he]; exact hmean) (by rw [he]; exact hmom) hroot
  rw [he] at h
  have he' : (α/((α+1)*(α+2))/σ*1)⁻¹ = σ*(α+1)*(α+2)/α := by
    field_simp
  simpa only [he'] using h

/-- Joint scale and endpoint limit of held-shape Pareto II. -/
theorem pareto2_held_shape_joint_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (α+1)*Real.log (1+y/s)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (σ^2*(α+2)/α).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure hα
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  let law := pareto2Law μ σ α
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, sampleMin sample n ω ≤ sample.obs i ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact ae_of_all _ fun ω i hi ↦ jump_min_le_obs sample hn ω hi
  obtain ⟨_,hexp⟩ := pareto2_scale_linearization hσ hα sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample))
    hsupport m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let K := σ*(α+1)*(α+2)/α
  let g := fun x ↦ K*(U x-1/(α+1))
  obtain ⟨hmean,_,hvar⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hLp := general_fraction_Lp (Q:=law) (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(α+2)/α := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 (α/σ)) := by
    let f := fun s : ℝ ↦ Real.log (1+s/σ)
    have hf : f 0 = 0 := by simp [f]
    have hd : HasDerivAt f σ⁻¹ 0 := by
      have h := (((hasDerivAt_id (0:ℝ)).div_const σ).const_add 1).log (by simp)
      simpa [f,div_eq_mul_inv] using h
    have hpos : ∀ᶠ s in 𝓝[>] (0:ℝ), 0 ≤ f s := by
      filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with s hs
      exact Real.log_nonneg (by have hh := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)
    have h := exp_cdf_slope hα hf hd hpos
    rw [← div_eq_mul_inv] at h
    apply h.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with s hs
    congr 1
    dsimp only [law]
    rw [cdf_eq_real,cdf_eq_real,pareto2Law,measureReal_def,measureReal_def,
      Measure.map_apply (by fun_prop) measurableSet_Iic]
    congr 2
    ext y
    change y ≤ Real.log (1+s/σ) ↔ μ+σ*(Real.exp y-1) ≤ μ+s
    rw [Real.le_log_iff_exp_le (by have hh := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)]
    constructor
    · intro h
      have hh := (le_div_iff₀ hσ).mp (show Real.exp y-1 ≤ s/σ by linarith)
      linarith
    · intro h
      have hh := (le_div_iff₀ hσ).mpr (show (Real.exp y-1)*σ ≤ s by linarith [mul_comm σ (Real.exp y-1)])
      linarith
  have h := jump_scalar_influence_joint sample (div_pos hα hσ) hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem hcauchy_known_scale_expansion {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  exact hcauchy_scale_linearization hσ sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem hcauchy_scale_plugin_stability {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-Real.log (1+y^2/s^2)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
  obtain ⟨_,he₀⟩ := hcauchy_known_scale_expansion hσ sample m₀ h₀
  obtain ⟨_,he₁⟩ := hcauchy_scale_linearization hσ sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (hcauchy_endpoint_limit hσ sample)) m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem ht_known_scale_expansion {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*(scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  exact ht_scale_linearization hσ hν sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem ht_scale_plugin_stability {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(ν+1)/2*Real.log (1+y^2/(ν*s^2))) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ) by positivity)
  obtain ⟨_,he₀⟩ := ht_known_scale_expansion hσ hν sample m₀ h₀
  obtain ⟨_,he₁⟩ := ht_scale_linearization hσ hν sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (ht_endpoint_limit hσ hν sample)) m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*(scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1)))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem pareto2_known_scale_expansion {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*(scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, μ ≤ sample.obs i ω := by
    filter_upwards [] with n
    filter_upwards [pareto2_support hσ hα sample] with ω hw i _
    exact (hw i).le
  exact pareto2_scale_linearization hσ hα sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb hsupport m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem pareto2_scale_plugin_stability {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(α+1)*Real.log (1+y/s)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, sampleMin sample n ω ≤ sample.obs i ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact ae_of_all _ fun ω i hi ↦ jump_min_le_obs sample hn ω hi
  obtain ⟨_,he₀⟩ := pareto2_known_scale_expansion hσ hα sample m₀ h₀
  obtain ⟨_,he₁⟩ := pareto2_scale_linearization hσ hα sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample)) hsupport m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ (σ*(α+1)*(α+2)/α)*(scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1)))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem hcauchy_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^2).toNNReal) := by
  let law := jumpLaw μ (hcauchyDensity μ σ)
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := hcauchy_known_scale_expansion hσ sample m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let K := 4*σ
  let g := fun x ↦ K*(U x-1/2)
  obtain ⟨hmean,_,hvar⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hLp := fraction_Lp (Q:=law) 1 (σ^2) μ one_pos (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = 2*σ^2 := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    ring
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem ht_known_scale_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal) := by
  let law := jumpLaw μ (htDensity μ σ ν)
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := ht_known_scale_expansion hσ hν sample m hmax
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  let K := σ*(ν+1)*(ν+3)/(2*ν)
  let g := fun x ↦ K*(U x-1/(ν+1))
  obtain ⟨hmean,_,hvar⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hLp := fraction_Lp (Q:=law) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(ν+3)/(2*ν) := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem pareto2_known_scale_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(α+2)/α).toNNReal) := by
  let law := pareto2Law μ σ α
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := pareto2_known_scale_expansion hσ hα sample m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let K := σ*(α+1)*(α+2)/α
  let g := fun x ↦ K*(U x-1/(α+1))
  obtain ⟨hmean,_,hvar⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hLp := general_fraction_Lp (Q:=law) (fun y ↦ max 0 y) (by fun_prop) (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(α+2)/α := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

end Asymptotics.Threshold
end
