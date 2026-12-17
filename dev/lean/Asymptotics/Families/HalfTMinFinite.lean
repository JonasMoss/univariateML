module

public import Asymptotics.Families.HalfTMin
public import Asymptotics.Families.StudentSmallDf
import Asymptotics.Face.Halfspace
import Mathlib.NumberTheory.Harmonic.GammaDeriv
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Finite half-t nuisance scores at the sample minimum

The chart is location, log ordinary scale and reciprocal degrees of freedom.
The last two gradient coordinates are reflection invariant. Consequently
their first and second moments are those of the ordinary Student model,
even at the active Cauchy bound.

## Deviations

This module handles the joint score experiment. The limiting decision of
the global constrained optimizer requires a separate argument.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.HalfTMin

open Threshold StudentCommon

local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {μ σ ν : ℝ}

noncomputable def finitePoint (μ σ ν : ℝ) : V :=
  WithLp.toLp 2 ![μ, log σ, ν⁻¹]

/-- Match the physical half-t density to the chart used for the full Student law. -/
theorem finite_density (hσ : 0 < σ) (hν : 0 < ν) (μ x : ℝ) :
    htDensity μ σ ν x = 2 * density (finitePoint μ σ ν) x := by
  have ht : 0 < finitePoint μ σ ν 2 := inv_pos.mpr hν
  rw [density_eq_kernel ht]
  simp only [htDensity, show finitePoint μ σ ν 0 = μ from rfl,
    show finitePoint μ σ ν 1 = log σ from rfl, show finitePoint μ σ ν 2 = ν⁻¹ from rfl, inv_inv]
  have hg := Gamma_pos_of_pos (show 0 < (ν + 1) / 2 by positivity)
  have hg' := Gamma_pos_of_pos (show 0 < ν / 2 by positivity)
  rw [← log_sqrt (by positivity : 0 ≤ 2 * π), ← log_sqrt (by positivity : 0 ≤ ν / 2),
    exp_sub, exp_sub, exp_add, exp_sub, exp_neg, exp_log hσ, exp_log (by positivity),
    exp_log hg, exp_log hg', exp_log (by positivity)]
  rw [show ν⁻¹ * σ⁻¹ ^ 2 * (x - μ) ^ 2 = (x - μ) ^ 2 / (ν * σ ^ 2) by ring,
    neg_div, show sqrt (ν * π) = sqrt (2 * π) * sqrt (ν / 2) by
      rw [← sqrt_mul (by positivity : 0 ≤ 2 * π)]
      congr 1
      ring]
  ring

theorem finite_density_symm (hσ : 0 < σ) (hν : 0 < ν) (μ x : ℝ) :
    density (finitePoint μ σ ν) (2 * μ - x) = density (finitePoint μ σ ν) x := by
  apply mul_left_cancel₀ (show (2:ℝ) ≠ 0 by norm_num)
  rw [← finite_density hσ hν, ← finite_density hσ hν]
  unfold htDensity
  rw [show 2 * μ - x - μ = -(x - μ) by ring, neg_sq]

private theorem measurable_ht (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    Measurable (htDensity μ σ ν) := by
  simp_rw [show htDensity μ σ ν = fun x ↦ 2 * density (finitePoint μ σ ν) x from
    funext (finite_density hσ hν μ)]
  exact (measurable_density _).const_mul _

theorem finite_integrable (hσ : 0 < σ) (hν : 0 < ν) {f : ℝ → ℝ}
    (hi : Integrable f (law (finitePoint μ σ ν))) :
    Integrable f (jumpLaw μ (htDensity μ σ ν)) := by
  rw [jumpLaw, integrable_withDensity_iff_integrable_smul'
    (measurable_ht hσ hν μ).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hp (x : ℝ) : 0 ≤ htDensity μ σ ν x := by unfold htDensity; positivity
  simp_rw [ENNReal.toReal_ofReal (hp _), smul_eq_mul, finite_density hσ hν, mul_assoc]
  exact (((integrable_law_iff _ _).mp hi).const_mul (2:ℝ)).restrict

/-- A symmetric integrand has the same mean on the full and folded laws. -/
theorem finite_even_integral (hσ : 0 < σ) (hν : 0 < ν) {f : ℝ → ℝ}
    (hi : Integrable f (law (finitePoint μ σ ν))) (he : ∀ x, f (2 * μ - x) = f x) :
    (∫ x, f x ∂jumpLaw μ (htDensity μ σ ν)) = ∫ x, f x ∂law (finitePoint μ σ ν) := by
  let g (x : ℝ) := density (finitePoint μ σ ν) x * f x
  have hg : Integrable g := (integrable_law_iff _ _).mp hi
  have hge (x : ℝ) : g (2 * μ - x) = g x := by
    unfold g
    rw [he, finite_density_symm hσ hν]
  have hp (x : ℝ) : 0 ≤ htDensity μ σ ν x := by unfold htDensity; positivity
  rw [jumpLaw, integral_withDensity_eq_integral_toReal_smul
    (measurable_ht hσ hν μ).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top) _,
    integral_law]
  simp_rw [ENNReal.toReal_ofReal (hp _), smul_eq_mul, finite_density hσ hν, mul_assoc]
  change (∫ x in Ioi μ, 2 * g x) = ∫ x, g x
  have hmap : (volume : Measure ℝ).map (fun x ↦ 2 * μ - x) = volume :=
    (volume.measurePreserving_sub_left (2 * μ)).map_eq
  have hs := setIntegral_map (μ := (volume : Measure ℝ)) (g := fun x ↦ 2 * μ - x)
    (f := g) (measurableSet_Ioi (a := μ))
    (by rw [hmap]; exact hg.aestronglyMeasurable) (by fun_prop)
  have hpre : (fun x ↦ 2 * μ - x) ⁻¹' Ioi μ = Iio μ := by
    ext x
    simp only [mem_preimage, mem_Ioi, mem_Iio]
    constructor <;> intro h <;> linarith
  simp only [hmap, hpre, hge] at hs
  rw [integral_const_mul, ← integral_add_compl (s := Iio μ) measurableSet_Iio hg,
    compl_Iio, integral_Ici_eq_integral_Ioi, ← hs, two_mul]


theorem finite_probability (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) := by
  let := StudentSmallDf.law_isProbabilityMeasure
    (p := finitePoint μ σ ν) (inv_pos.mpr hν).le
  have h := finite_even_integral (μ := μ) hσ hν (integrable_const (1 : ℝ)) (fun _ ↦ rfl)
  rw [integral_const, integral_const,
    show (law (finitePoint μ σ ν)).real univ = 1 from probReal_univ,
    smul_eq_mul, smul_eq_mul, mul_one, mul_one, measureReal_def, ENNReal.toReal_eq_one_iff] at h
  exact ⟨h⟩

/-- The full score experiment restricts to the even coordinates with
no loss of Fisher information or rank in those coordinates. -/
theorem finite_fold_moments (hσ : 0 < σ) (hν : 0 < ν) {d : ℕ}
    {g : ℝ → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    (hm : ScoreMoments (law (finitePoint μ σ ν)) g J) (he : ∀ x, g (2 * μ - x) = g x) :
    ScoreMoments (jumpLaw μ (htDensity μ σ ν)) g J := by
  let := StudentSmallDf.law_isProbabilityMeasure
    (p := finitePoint μ σ ν) (inv_pos.mpr hν).le
  let := finite_probability hσ hν μ
  have hsq (v : EuclideanSpace ℝ (Fin d)) :
      MemLp (fun x ↦ ⟪g x,v⟫) 2 (jumpLaw μ (htDensity μ σ ν)) := by
    apply (memLp_two_iff_integrable_sq
      (show AEStronglyMeasurable (fun x ↦ ⟪g x,v⟫) _ from
        ((continuous_id.inner continuous_const).measurable.comp
          hm.measurable_score).aestronglyMeasurable)).mpr
    exact finite_integrable hσ hν (hm.square_integrable v).integrable_sq
  have hi (v : EuclideanSpace ℝ (Fin d)) :
      (∫ x, ⟪g x,v⟫ ∂jumpLaw μ (htDensity μ σ ν)) =
        ∫ x, ⟪g x,v⟫ ∂law (finitePoint μ σ ν) :=
    finite_even_integral hσ hν ((hm.square_integrable v).integrable (by norm_num))
      (by intro x; rw [he])
  refine ⟨hm.posDef, hm.measurable_score, hsq, fun v ↦ (hi v).trans (hm.centered v), ?_⟩
  intro v
  rw [← hm.variance v, variance_eq_sub (hsq v), variance_eq_sub (hm.square_integrable v), hi v]
  congr 1
  exact finite_even_integral hσ hν (hm.square_integrable v).integrable_sq
    (by intro x; simp only [Pi.pow_apply,he])

def nuisanceEmbedding : Fin 2 ↪ Fin 3 := ⟨Fin.succ, Fin.succ_injective _⟩

noncomputable def finiteInfo (μ σ ν : ℝ) :=
  (information (finitePoint μ σ ν)).submatrix nuisanceEmbedding nuisanceEmbedding

noncomputable def weightVector (ν : ℝ) : E :=
  WithLp.toLp 2 ![ν + 1, -(ν + 1) * ν / 2]

noncomputable def logVector (ν : ℝ) : E :=
  WithLp.toLp 2 ![0, ν ^ 2 / 2]

noncomputable def constantVector (ν : ℝ) : E :=
  WithLp.toLp 2 ![-1, deriv normalizer ν⁻¹ - ν ^ 2 / 2 * log ν]

noncomputable def nuisanceScore (ν σ t x : ℝ) : E :=
  finiteScore ν σ (weightVector ν) (logVector ν) (constantVector ν) t x

theorem nuisance_even (ν σ μ x : ℝ) : nuisanceScore ν σ μ (2 * μ - x) = nuisanceScore ν σ μ x := by
  unfold nuisanceScore finiteScore
  simp only [show 2 * μ - x - μ = -(x - μ) by ring, neg_div, neg_sq]

theorem nuisance_gradient (hσ : 0 < σ) (hν : 0 < ν) (μ x : ℝ) :
    nuisanceScore ν σ μ x =
      (Held.includeCoordinates nuisanceEmbedding).adjoint (gradient x (finitePoint μ σ ν)) := by
  let z := (x - μ) / σ
  have hz : residual x (finitePoint μ σ ν) = z := by
    change (x - μ) * exp (-log σ) = z
    rw [exp_neg, exp_log hσ]
    exact (div_eq_mul_inv _ _).symm
  have hD : denominator x (finitePoint μ σ ν) = (ν + z ^ 2) / ν := by
    unfold denominator
    rw [hz, show finitePoint μ σ ν 2 = ν⁻¹ from rfl]
    field_simp
  have hpos : 0 < ν + z ^ 2 := by positivity
  ext i
  rw [Held.includeCoordinates_adjoint_apply]
  fin_cases i
  · change (-1 : ℝ) + z ^ 2 / (ν + z ^ 2) * (ν + 1) + log (ν + z ^ 2) * 0 =
      -1 + (1 + ν⁻¹) * (residual x (finitePoint μ σ ν)) ^ 2 / denominator x (finitePoint μ σ ν)
    rw [hz, hD]
    field_simp
    ring
  · change deriv normalizer ν⁻¹ - ν ^ 2 / 2 * log ν +
        z ^ 2 / (ν + z ^ 2) * (-(ν + 1) * ν / 2) + log (ν + z ^ 2) * (ν ^ 2 / 2) =
      deriv normalizer ν⁻¹ + log (denominator x (finitePoint μ σ ν)) / (2 * (ν⁻¹) ^ 2) -
        (1 + ν⁻¹) / (2 * ν⁻¹) * (residual x (finitePoint μ σ ν)) ^ 2 /
          denominator x (finitePoint μ σ ν)
    rw [hz, hD, log_div hpos.ne' hν.ne']
    field_simp
    ring

theorem finite_moments (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    ScoreMoments (jumpLaw μ (htDensity μ σ ν)) (nuisanceScore ν σ μ) (finiteInfo μ σ ν) := by
  apply finite_fold_moments hσ hν _ (nuisance_even ν σ μ)
  have h := Held.scoreMoments_restrict
    (StudentSmallDf.scoreMoments (p := finitePoint μ σ ν) (inv_pos.mpr hν))
    (Held.includeCoordinates nuisanceEmbedding) (Held.includeCoordinates_isometry _).injective
  rw [Held.includeCoordinates_information] at h
  rw [show nuisanceScore ν σ μ = fun x ↦
    (Held.includeCoordinates nuisanceEmbedding).adjoint (gradient x (finitePoint μ σ ν)) from
      funext (nuisance_gradient hσ hν μ)]
  exact h

/-- Nonsingular even at the active Cauchy boundary. -/
theorem finite_info_pos (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    (finiteInfo μ σ ν).PosDef :=
  (finite_moments hσ hν μ).posDef

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def finiteSampleScore (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (n : ℕ) (ω : Ω) : E :=
  normalizedScore s (nuisanceScore ν σ (sampleMin s n ω)) n ω

/-- The actual nuisance scores have the independent Gaussian limit without
any centering, covariance or nonsingularity hypotheses on the scores. -/
theorem finite_nuisance_joint (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    let c := htDensity μ σ ν μ
    let := isProbabilityMeasure_expMeasure (show 0 < c by
      have : 0 < ν := by linarith
      unfold c htDensity
      positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n : ℝ) * (sampleMin s n ω - μ), finiteSampleScore s n ω))
      atTop id (fun _ ↦ P) ((expMeasure c).prod (multivariateGaussian 0 (finiteInfo μ σ ν))) :=
  finite_joint hν hσ s (weightVector ν) (logVector ν) (constantVector ν)
    (finite_moments hσ (by linarith) μ)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

/-- Includes the held-scale score and every fixed residualization on scale. -/
theorem finite_projection_limit (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (v : E) :
    TendstoInDistribution (fun n ω ↦ ⟪v, finiteSampleScore s n ω⟫)
      atTop id (fun _ ↦ P) (gaussianReal 0 ⟪v, op (finiteInfo μ σ ν) v⟫.toNNReal) := by
  let c := htDensity μ σ ν μ
  have hv : 0 < ν := by linarith
  let := isProbabilityMeasure_expMeasure (show 0 < c by unfold c htDensity; positivity)
  let M := (expMeasure c).prod (multivariateGaussian (0 : E) (finiteInfo μ σ ν))
  have hs : HasLaw Prod.snd (multivariateGaussian (0 : E) (finiteInfo μ σ ν)) M :=
    ⟨measurable_snd.aemeasurable, by
      unfold M
      rw [Measure.map_snd_prod, measure_univ, one_smul]⟩
  have hg := (Face.gaussian_information_coordinate (finite_info_pos hσ hv μ).posSemidef v).comp hs
  have ht := (finite_nuisance_joint hσ hν s).continuous_comp
    (show Continuous (fun p : ℝ × E ↦ ⟪v, p.2⟫) by fun_prop)
  refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
  convert! ht.tendsto using 2
  congr 1
  apply Subtype.ext
  exact Measure.map_id.trans hg.map_eq.symm

/-- The one-sided score sign has limiting probability one half. An exact
boundary selection rule requires a subsequent likelihood comparison. -/
theorem finite_score_sign (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) {v : E} (hv : v ≠ 0) :
    Tendsto (fun n ↦ P {ω | ⟪v, finiteSampleScore s n ω⟫ ≤ 0}) atTop (𝓝 (1 / 2)) := by
  apply Face.gaussian_sign_probability _ (finite_projection_limit hσ hν s v)
  apply ne_of_gt
  apply Real.toNNReal_pos.mpr
  rw [Matrix.inner_toEuclideanCLM]
  exact (finite_info_pos hσ (by linarith) μ).dotProduct_mulVec_pos
    (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))

/-- Gamma derivatives at one and one half cancel the Euler constant. -/
theorem normalizer_cauchy : deriv normalizer 1 = 1 / 2 - log 2 := by
  have hi : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-1) 1 := by
    simpa using (hasDerivAt_inv (show (1 : ℝ) ≠ 0 by norm_num))
  have ha := (hi.add_const 1).div_const 2
  have hb := hi.div_const 2
  have hu : HasDerivAt Gamma (-eulerMascheroniConstant) (((1:ℝ)⁻¹ + 1) / 2) := by
    norm_num
    exact Real.hasDerivAt_Gamma_one
  have hv : HasDerivAt Gamma (-√π * (eulerMascheroniConstant + 2 * log 2))
      ((1:ℝ)⁻¹ / 2) := by
    rw [inv_one]
    exact Real.hasDerivAt_Gamma_one_half
  have huC := hu.comp 1 ha
  have hvC := hv.comp 1 hb
  have hu' := huC.log (by
    simp only [Function.comp_apply]
    exact (Gamma_pos_of_pos (by norm_num)).ne')
  have hv' := hvC.log (by
    simp only [Function.comp_apply]
    exact (Gamma_pos_of_pos (by norm_num)).ne')
  have hd := (((hu'.const_add (-log (2 * π) / 2)).sub hv').sub
    ((hb.log (by norm_num)).div_const 2))
  apply hd.deriv.trans
  norm_num [Gamma_one_half_eq]
  field_simp
  ring

/-- Shape score in the physical degrees-of-freedom coordinate at one. -/
noncomputable def cauchyShape (z : ℝ) :=
  log 2 - log (1 + z^2) / 2 + z^2 / (1 + z^2) - 1 / 2

theorem cauchy_score (σ t x : ℝ) :
    ⟪(WithLp.toLp 2 ![0, -1] : E), nuisanceScore 1 σ t x⟫ =
      cauchyShape ((x - t) / σ) := by
  simp [nuisanceScore, finiteScore, constantVector, weightVector, logVector,
    PiLp.inner_apply, Fin.sum_univ_two, normalizer_cauchy, cauchyShape]
  ring

/-- The held-scale Cauchy sign statistic evaluated at the fitted minimum. -/
theorem cauchy_sign (hσ : 0 < σ) (s : IIDSample P (jumpLaw μ (htDensity μ σ 1))) :
    Tendsto (fun n ↦ P {ω | (∑ i ∈ Finset.range n,
      cauchyShape ((s.obs i ω - sampleMin s n ω) / σ)) ≤ 0}) atTop (𝓝 (1 / 2)) := by
  let v : E := WithLp.toLp 2 ![0, -1]
  have hv : v ≠ 0 := by
    intro h
    have he := congrArg (fun p : E ↦ p 1) h
    norm_num [v] at he
  apply (finite_score_sign hσ le_rfl s hv).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  congr 1
  ext ω
  have hp : 0 < (sqrt (n : ℝ))⁻¹ := by positivity
  simp only [mem_ofPred_eq, finiteSampleScore, normalizedScore, real_inner_smul_right,
    inner_sum, v, cauchy_score]
  exact ⟨fun h ↦ nonpos_of_mul_nonpos_right h hp, fun h ↦ mul_nonpos_of_nonneg_of_nonpos hp.le h⟩

end Asymptotics.HalfTMin
