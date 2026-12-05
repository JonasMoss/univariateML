module

public import Asymptotics.Families.GenGammaLocalBounds
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.ExpFamily.DataTransform
import Asymptotics.ExpFamily.Basic
import all Asymptotics.Families.GenGamma
import all Asymptotics.Families.GenGammaBlockWald
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace InnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenGamma

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem score_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ score y p) (law p) := by
  obtain ⟨r,hr,A,hA,hbox⟩ := exists_box hp
  have h := hbox p (Metric.mem_closedBall_self hr.le)
  refine ((signedUpper_integrable hp A 6).const_mul (300*(radiusConstant A)^6)).mono'
    (continuous_score p).aestronglyMeasurable (ae_of_all _ fun y ↦ ?_)
  obtain ⟨hD,hB⟩ := defect_signed_bound hA h.1 h.2 y
  exact (bounded_jets hA h.1 y hD hB).1.trans_eq (by ring)

theorem hessian_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ hessian y p) (law p) := by
  obtain ⟨H⟩ := localLikelihood_exists hp
  exact H.integrable_envelope.mono' (hessian_continuous_data hp).aestronglyMeasurable
    (ae_of_all _ fun y ↦ H.bound y p (Metric.mem_closedBall_self H.radius_pos.le))

theorem score_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ y, score y p ∂law p) = 0 := by
  let v := ∫ y, score y p ∂law p
  have h := score_mean hp v
  simp_rw [show ∀ y : ℝ, ⟪score y p,v⟫_ℝ = ⟪v,score y p⟫_ℝ from fun y ↦ real_inner_comm _ _] at h
  change (∫ y, (innerSL ℝ v) (score y p) ∂law p) = 0 at h
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable hp)] at h
  exact inner_self_eq_zero.mp h

theorem law_integral_smul {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [CompleteSpace E] (p : Parameter) (f : ℝ → E) :
    (∫ y, f y ∂law p) = ∫ y, density p y • f y := by
  change (∫ y, f y ∂volume.withDensity (fun y ↦ ENNReal.ofReal (density p y))) = _
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos p _).le]

theorem weighted_integrable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {p : Parameter} {f : ℝ → E} (hi : Integrable f (law p)) :
    Integrable (fun y ↦ density p y • f y) := by
  change Integrable f (volume.withDensity (fun y ↦ ENNReal.ofReal (density p y))) at hi
  rw [integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  simpa only [ENNReal.toReal_ofReal (density_pos p _).le] using hi

noncomputable def outerScore (y : ℝ) (q : Parameter) : Parameter →L[ℝ] Parameter :=
  InnerProductSpace.rankOne ℝ (score y q) (score y q)

theorem norm_outerScore (y : ℝ) (q : Parameter) : ‖outerScore y q‖ = ‖score y q‖^2 := by
  simp [outerScore,pow_two]

theorem continuous_outerScore (q : Parameter) :
    Continuous (fun y ↦ outerScore y q) := by
  unfold outerScore
  exact ((InnerProductSpace.rankOne ℝ).continuous.comp (continuous_score q)).clm_apply (continuous_score q)

theorem outerScore_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ outerScore y p) (law p) := by
  have h (i : Fin 3) : Integrable (fun y ↦ (score y p i)^2) (law p) :=
    (score_memLp hp i).integrable_sq
  refine (integrable_finsetSum Finset.univ (fun i _ ↦ h i)).mono'
    (continuous_outerScore p).aestronglyMeasurable (ae_of_all _ fun y ↦ ?_)
  rw [norm_outerScore,EuclideanSpace.real_norm_sq_eq]

noncomputable def weightedDerivative (q : Parameter) (y : ℝ) : Parameter →L[ℝ] Parameter :=
  density q y • (hessian y q + outerScore y q)

theorem weightedScore_deriv {q : Parameter} (hq : q ∈ domain) (y : ℝ) :
    HasFDerivAt (fun w ↦ density w y • score y w) (weightedDerivative q y) q := by
  have h := ((hasFDerivAt_logDensity hq y).exp).smul (score_deriv hq y)
  refine h.congr_fderiv ?_
  ext v
  simp [density,weightedDerivative,outerScore,InnerProductSpace.rankOne_def,
    ContinuousLinearMap.smulRight_apply,smul_smul,smul_add]

theorem weightedDerivative_bound {q : Parameter} {A C : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q)
    (hC : ∀ t : ℝ, peak t+Real.log (1+|t|) ≤ C) (y : ℝ) :
    ‖weightedDerivative q y‖ ≤ weightedEnvelope A C y := by
  rw [weightedDerivative,norm_smul,Real.norm_of_nonneg (density_pos q y).le]
  apply le_trans (mul_le_mul_of_nonneg_left (norm_add_le _ _) (density_pos q y).le)
  rw [norm_outerScore,add_comm]
  exact weighted_jets_bound hA hb hC y

theorem integral_hessian_add_outer_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p+outerScore y p ∂law p) = 0 := by
  obtain ⟨r,hr,A,hA,hbox⟩ := exists_box hp
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  let S := Metric.closedBall p r
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ hr
  have hm : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (fun y ↦ density q y • score y q) volume :=
    Eventually.of_forall fun q ↦ ((density_continuous q).smul (continuous_score q)).aestronglyMeasurable
  have hi := weighted_integrable (score_integrable hp)
  have hM : AEStronglyMeasurable (weightedDerivative p) volume :=
    ((density_continuous p).smul ((hessian_continuous_data hp).add
      (continuous_outerScore p))).aestronglyMeasurable
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := volume) (F := fun q y ↦ density q y • score y q)
    (F' := weightedDerivative) (s := S) (bound := weightedEnvelope A C)
    hS hm hi hM (ae_of_all _ fun y q hq ↦ weightedDerivative_bound hA (hbox q hq).1 hC y)
    (weightedEnvelope_integrable hA)
    (ae_of_all _ fun y q hq ↦ weightedScore_deriv (hbox q hq).1.scale_pos y)
  have he : (fun q ↦ ∫ y, density q y • score y q) =ᶠ[𝓝 p] fun _ ↦ (0:Parameter) := by
    filter_upwards [hS] with q hq
    rw [← law_integral_smul,score_integral_zero (hbox q hq).1.scale_pos]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:Parameter) p)
  change (∫ y, density p y • (hessian y p+outerScore y p)) = 0 at hz
  rwa [← law_integral_smul] at hz

theorem score_coord_mean {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    (∫ y, score y p i ∂law p) = 0 := by
  have h := congrArg (fun v : Parameter ↦ v i) (score_integral_zero hp)
  change (pr i) (∫ y,score y p ∂law p) = 0 at h
  rwa [← (pr i).integral_comp_comm (score_integrable hp)] at h

theorem information_eq_outer_integral {p : Parameter} (hp : p ∈ domain) :
    (∫ y, outerScore y p ∂law p) = op (information p) := by
  let := law_isProbabilityMeasure hp
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ y, outerScore y p ∂law p) = (op (information p) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable hp)]
  change (∫ y, outerScore y p v i ∂law p) = _
  have he (y : ℝ) : outerScore y p v i = ∑ j, (score y p i*score y p j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin 3) : Integrable (fun y ↦ score y p i*score y p j) (law p) :=
    (score_memLp hp i).integrable_mul (score_memLp hp j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin 3) : (∫ y, score y p i*score y p j ∂law p) = information p i j := by
    rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_mean hp i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information p) v) i = (information p *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p ∂law p) = -op (information p) := by
  have h := integral_hessian_add_outer_zero hp
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp),
    information_eq_outer_integral hp] at h
  exact eq_neg_of_add_eq_zero_left h

/-- All-free generalized gamma in the reported Prentice coordinates,
including normal truths (signed shape zero). -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  obtain ⟨H⟩ := localLikelihood_exists hp
  exact mle_limit_of_blockWald_local hp (by decide : 0 < 2) (blockWald hp)
    H (mean_hessian hp) sample m hm

theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨H⟩ := localLikelihood_exists hp
  have hconf : ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p H.radius) δ := by
    obtain ⟨δ,hδ,h⟩ := excludes_away hp sample H.radius H.radius_pos
    refine ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩) le_rfl⟩
  have hsep (ε : ℝ) (hε : 0 < ε) : ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p H.radius ∩ {q | ε ≤ dist q p}) δ := by
    obtain ⟨δ,hδ,h⟩ := excludes_away hp sample ε hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨H.ball_subset hq.1,hq.2⟩) le_rfl⟩
  exact Held.coordinate_mle_limit_confined H (mean_hessian hp) (scoreMoments hp) hconf hsep e m hm

/-- Positive observations; the log-Jacobian is independent of the three
reported Prentice coefficients. -/
noncomputable def physicalLaw (p : Parameter) : Measure ℝ := (law p).map Real.exp

noncomputable def physicalLogDensity (x : ℝ) (p : Parameter) : ℝ :=
  logDensity (Real.log x) p - Real.log x

noncomputable def encodeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Parameter} (sample : IIDSample P (physicalLaw p)) : IIDSample P (law p) := by
  have he : (physicalLaw p).map Real.log = law p := by
    unfold physicalLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop)]
    rw [show Real.log ∘ Real.exp = id by funext x; exact Real.log_exp x,Measure.map_id]
  let s := sample.mapObservations (e := Real.log) (by fun_prop)
  exact ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩

theorem physical_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (physicalLaw p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample physicalLogDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply mle_limit hp (encodeSample sample) m
  have h := (ExpFamily.maximizesInProbability_iff_add sample
    (L := fun x z ↦ logDensity (Real.log x) z) (c := fun x ↦ -Real.log x)
    (fun x z hz ↦ by simp [physicalLogDensity,sub_eq_add_neg]) m).mp hm
  unfold MaximizesInProbability sampleLogLikelihood at *
  have ho (i : ℕ) (ω : Ω) : (encodeSample sample).obs i ω = Real.log (sample.obs i ω) := by
    unfold encodeSample
    rfl
  simpa only [ho] using h

theorem physical_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (physicalLaw p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ physicalLogDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  apply held_mle_limit hp (encodeSample sample) e m
  have h := (ExpFamily.maximizesInProbability_iff_add sample
    (L := fun x z ↦ logDensity (Real.log x) (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
    (c := fun x ↦ -Real.log x) (fun x z hz ↦ by simp [physicalLogDensity,sub_eq_add_neg]) m).mp hm
  unfold MaximizesInProbability sampleLogLikelihood at *
  have ho (i : ℕ) (ω : Ω) : (encodeSample sample).obs i ω = Real.log (sample.obs i ω) := by
    unfold encodeSample
    rfl
  simpa only [ho] using h

end Asymptotics.GenGamma
