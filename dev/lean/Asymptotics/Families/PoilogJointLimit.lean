module

public import Asymptotics.Families.PoilogJointFace
import all Asymptotics.Families.PoilogJointFace

set_option linter.style.header false

/-! # Joint Poisson-lognormal estimator law at zero true scale

The two Gaussian coordinates are the Poisson mean and dispersion
scores. The positive part of the dispersion fluctuation contributes
to both reported coordinates. Zero selection is treated separately
by the exact sign relation.

## Deviations

This joint law is pointwise at a fixed finite log location and zero
scale. It assumes a measurable estimator that globally maximizes with
probability tending to one.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal

namespace Asymptotics.Poilog

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℕ}
  {μ : ℝ}

local notation "E" => EuclideanSpace ℝ (Fin 2)

abbrev scoreLaw (μ : ℝ) := multivariateGaussian (0 : E) (Face.NBinom.scoreCovariance (Real.exp μ))

def centeredMean (μ : ℝ) (sample : IIDSample P ν) (n : ℕ) (ω : Ω) :=
  Real.sqrt (n : ℝ)*(fittedMean sample n ω - Real.exp μ)

private theorem mean_meas (sample : IIDSample P ν) (n : ℕ) :
    AEMeasurable (fittedMean sample n) P := by
  have hx (i : ℕ) : AEMeasurable (fun ω ↦ (sample.obs i ω : ℝ)) P :=
    Measurable.of_discrete.comp_aemeasurable (sample.law i).aemeasurable
  unfold fittedMean empiricalMean
  fun_prop

variable [IsProbabilityMeasure P]

theorem joint_score_clt (sample : IIDSample P (law (μ, 0))) :
    TendstoInDistribution (fun n ω ↦ (centeredMean μ sample n ω,dispersion sample n ω))
      atTop (fun z : E ↦ (Real.exp μ * z 0,2*z 1)) (fun _ ↦ P) (scoreLaw μ) := by
  revert sample
  rw [law_zero_scale]
  intro sample
  let a := Real.exp μ
  let U := normalizedScore sample (Face.NBinom.score a)
  let Y := fun n ω ↦ dispersion sample n ω - 2 * U n ω 1
  have h := Face.NBinom.score_clt (Real.exp_pos μ) sample
  have hy : TendstoInMeasure P Y atTop (fun _ ↦ 0) :=
    Face.NBinom.dispersion_correction (Real.exp_pos μ) sample
  have hy' (n : ℕ) : AEMeasurable (Y n) P := by
    have hu : AEMeasurable (fun ω ↦ U n ω 1) P :=
      (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 2) 1).continuous.measurable.comp_aemeasurable
        (h.forall_aemeasurable n)
    apply AEMeasurable.sub _ (aemeasurable_const.mul hu)
    have hx (i : ℕ) : AEMeasurable (fun ω ↦ (sample.obs i ω : ℝ)) P :=
      Measurable.of_discrete.comp_aemeasurable (sample.law i).aemeasurable
    unfold dispersion fittedMean empiricalMean
    simp only [smul_eq_mul]
    fun_prop
  have hcont : Continuous (fun x : E × ℝ ↦ (a * x.1 0,2*x.1 1 + x.2)) := by fun_prop
  have hh := h.continuous_comp_prodMk_of_tendstoInMeasure_const hcont hy hy'
  have he (n : ℕ) (ω : Ω) : a * U n ω 0 = centeredMean μ sample n ω := by
    rcases n.eq_zero_or_pos with hn|hn
    · simp [hn,centeredMean,U,normalizedScore]
    · exact (Face.NBinom.mean_score_identity (Real.exp_pos μ) sample hn ω).symm
  change TendstoInDistribution (fun n ω ↦ (a*U n ω 0,2*U n ω 1 + Y n ω))
    atTop (fun z : E ↦ (a*z 0,2*z 1+0)) (fun _ ↦ P) (scoreLaw μ) at hh
  simpa only [he,Y,show ∀ a b : ℝ, a+(b-a)=b by intros; ring,add_zero] using hh

def projected (μ : ℝ) (z : E) := max 0 (2*z 1) / effective μ

theorem mean_half_limit (sample : IIDSample P (law (μ, 0))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun n ω ↦ (centeredMean μ sample n ω,
      scaledHalf (fun k u ↦ (m.estimate k u).2) n ω))
      atTop (fun z : E ↦ (Real.exp μ * z 0,projected μ z)) (fun _ ↦ P) (scoreLaw μ) := by
  let W := scaledHalf fun k u ↦ (m.estimate k u).2
  let Y := fun n ω ↦ W n ω - max 0 (dispersion sample n ω) / effective μ
  have hy (n : ℕ) : AEMeasurable (Y n) P := by
    have hd := (fitted_score_clt sample).forall_aemeasurable n
    have hw : AEMeasurable (W n) P := (joint_variance_limit sample m hm).forall_aemeasurable n
    unfold Y
    fun_prop
  have hcont : Continuous (fun x : (ℝ × ℝ) × ℝ ↦
      (x.1.1,max 0 x.1.2 / effective μ + x.2)) := by fun_prop
  have h := (joint_score_clt sample).continuous_comp_prodMk_of_tendstoInMeasure_const
    hcont (joint_expansion sample m hm) hy
  simpa only [projected,show ∀ a b : ℝ, a+(b-a)=b by intros; ring,add_zero] using h

def intermediate (μ : ℝ) (p : Parameter) (b : ℝ) :=
  if p.2 = 0 then -Real.exp μ else (Real.exp p.1 - b)/(p.2^2/2)

def logSlope (μ u : ℝ) := if u = μ then (Real.exp μ)⁻¹ else
  (u-μ)/(Real.exp u - Real.exp μ)

theorem logSlope_continuous (μ : ℝ) : ContinuousAt (logSlope μ) μ := by
  have he : logSlope μ = fun u ↦ (Function.update
      (fun x ↦ (Real.exp x-Real.exp μ)/(x-μ)) μ (Real.exp μ) u)⁻¹ := by
    funext u
    by_cases h : u = μ
    · simp [logSlope,h]
    · simp [logSlope,h,Function.update_of_ne,inv_div]
  rw [he]
  exact (Real.hasDerivAt_exp μ).continuousAt_div.inv₀ (by simp [(Real.exp_pos μ).ne'])

theorem logSlope_identity (μ u : ℝ) :
    logSlope μ u * (Real.exp u - Real.exp μ) = u-μ := by
  by_cases h : u = μ
  · simp [h]
  · rw [logSlope,ite_eq_right h,div_mul_cancel₀ _ (sub_ne_zero.mpr (Real.exp_injective.ne h))]

def multipliers (μ : ℝ) (sample : IIDSample P ν) (m : EstimatorSequence Ω Parameter)
    (n : ℕ) (ω : Ω) : ℝ × ℝ :=
  (intermediate μ (m.estimate n ω) (fittedMean sample n ω),logSlope μ (m.estimate n ω).1)

omit [IsProbabilityMeasure P] in
theorem multipliers_measurable (μ : ℝ) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω Parameter) (n : ℕ) : AEMeasurable (multipliers μ sample m n) P := by
  have hp := m.measurable_estimate n
  have hb := mean_meas sample n
  have hi : Measurable (fun x : Parameter × ℝ ↦ intermediate μ x.1 x.2) := by
    unfold intermediate
    exact Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
      measurable_const (by fun_prop)
  have hl : Measurable (logSlope μ) := by
    unfold logSlope
    exact Measurable.ite (measurableSet_eq_fun measurable_id measurable_const)
      measurable_const (by fun_prop)
  exact (hi.comp_aemeasurable (hp.aemeasurable.prodMk hb)).prodMk
    (hl.comp hp.fst).aemeasurable

theorem multipliers_limit (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInMeasure P (multipliers μ sample m) atTop
      (fun _ ↦ (-Real.exp μ,(Real.exp μ)⁻¹)) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε he
  let x : Parameter := (μ,0)
  obtain ⟨δ,hδ,hlog⟩ := Metric.continuousAt_iff.mp (logSlope_continuous μ) ε he
  obtain ⟨ρ,hρ,G,hG,h⟩ := empirical_pair sample (half_pos he)
  let radius := min ρ δ
  have hr : 0 < radius := lt_min hρ hδ
  let L (z : Parameter) := (z.1,z.2^2/2)
  have hL : Continuous L := by unfold L; fun_prop
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (hL.continuousAt (x := x)) radius hr
  let D (n : ℕ) := {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  let B (n : ℕ) := {ω | d ≤ dist (m.estimate n ω) x}
  have hc := consistent (D := domain) Subset.rfl (show (μ,0) ∈ domain by exact (le_refl (0:ℝ)))
    sample m hm
  have hB := (tendstoInMeasure_iff_dist.mp hc) d hd
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa only [add_zero] using hG.add (hm.add hB)) (fun _ ↦ bot_le) (fun n ↦ ?_)
  refine (measure_mono (t := (G n)ᶜ ∪ (D n ∪ B n)) ?_).trans
    ((measure_union_le _ _).trans (add_le_add le_rfl (measure_union_le _ _)))
  intro ω hw'
  by_contra hw
  simp only [D,B,Set.mem_compl_iff,Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not] at hw
  let u := (m.estimate n ω).1
  let s := (m.estimate n ω).2
  have hsmall : max (dist u μ) (dist (s ^ 2 / 2) 0) < radius := by
    simpa [Prod.dist_eq,L,x,u,s] using hnear hw.2.2
  have hsmall' := hsmall.trans_le (min_le_left ρ δ)
  obtain ⟨hu,hs⟩ := max_lt_iff.mp hsmall'
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (by positivity : 0 ≤ s ^ 2 / 2)] at hs
  have hloc := hlog (((max_lt_iff.mp hsmall).1).trans_le (min_le_right _ δ))
  rw [show logSlope μ μ = (Real.exp μ)⁻¹ by simp [logSlope]] at hloc
  apply (not_le.mpr (show dist (multipliers μ sample m n ω)
    (-Real.exp μ,(Real.exp μ)⁻¹) < ε from ?_)) hw'
  rw [multipliers,Prod.dist_eq,max_lt_iff]
  refine ⟨?_,hloc⟩
  change dist (intermediate μ (u,s) (fittedMean sample n ω)) (-Real.exp μ) < ε
  unfold intermediate
  by_cases hz : s = 0
  · simpa [hz] using he
  obtain ⟨t,ht,ht'⟩ := location_equation (u := u) (s := s) sample
    (h n ω hw.1).1 hw.2.1.1 hw.2.1.2
  have ha := ((h n ω hw.1).2 u t hu.le ht.1 (ht.2.trans hs.le)).1
  simp only [hz,ite_false,ht',mul_div_cancel_left₀ _
    (by positivity : s^2/2 ≠ 0),Real.dist_eq,sub_neg_eq_add]
  exact ha.trans_lt (half_lt_self he)

omit [IsProbabilityMeasure P] in
private theorem coeff_identity (μ : ℝ) (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {p : Parameter} (hp : p ∈ domain)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain p) :
    (centeredMean μ sample n ω + (Real.sqrt (n : ℝ) * (p.2^2/2)) *
      intermediate μ p (fittedMean sample n ω)) * logSlope μ p.1 =
      Real.sqrt (n : ℝ)*(p.1-μ) := by
  have he : (p.2^2/2)*intermediate μ p (fittedMean sample n ω) =
      Real.exp p.1 - fittedMean sample n ω := by
    by_cases hz : p.2 = 0
    · obtain ⟨t,_,ht⟩ := location_equation (u := p.1) (s := p.2) sample hn hp hmax
      rw [ht,hz]
      simp
    · rw [intermediate,ite_eq_right hz,mul_div_cancel₀ _ (by positivity)]
  rw [mul_assoc,he,centeredMean,← mul_add,show
    fittedMean sample n ω - Real.exp μ + (Real.exp p.1-fittedMean sample n ω) =
      Real.exp p.1 - Real.exp μ by ring,mul_assoc,mul_comm _ (logSlope μ p.1),logSlope_identity]

/-- The joint fit in reported coordinates. If `z` is the Poisson score
limit, the first component is the log location fluctuation corrected by
the fitted half-variance and the second is the scale limit. -/
theorem joint_limit (sample : IIDSample P (law (μ, 0))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ)*((m.estimate n ω).1 - μ),
        Real.sqrt (Real.sqrt (n : ℝ))*(m.estimate n ω).2))
      atTop (fun z : E ↦ (z 0 - projected μ z,Real.sqrt (2*projected μ z)))
      (fun _ ↦ P) (scoreLaw μ) := by
  let T (w : (ℝ × ℝ) × (ℝ × ℝ)) :=
    ((w.1.1 + w.1.2*w.2.1)*w.2.2,Real.sqrt (2*w.1.2))
  have hT : Continuous T := by unfold T; fun_prop
  have h := (mean_half_limit sample m hm).continuous_comp_prodMk_of_tendstoInMeasure_const
    hT (multipliers_limit sample m hm) (multipliers_measurable μ sample m)
  have he (z : E) : T ((Real.exp μ * z 0,projected μ z),(-Real.exp μ,(Real.exp μ)⁻¹)) =
      (z 0 - projected μ z,Real.sqrt (2*projected μ z)) := by
    unfold T
    dsimp only
    congr 1
    field_simp
    ring
  simp_rw [he] at h
  refine limit_of_sub_tendstoInMeasure h ?_ ?_
  · intro n
    have hh := m.measurable_estimate n
    exact (Measurable.prodMk (measurable_const.mul (hh.fst.sub measurable_const))
      (measurable_const.mul hh.snd)).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine measure_mono ?_
  intro ω hw hfit
  have hs : 0 ≤ (m.estimate n ω).2 := hfit.1
  have he' : Real.sqrt (2*scaledHalf (fun k u ↦ (m.estimate k u).2) n ω) =
      Real.sqrt (Real.sqrt (n : ℝ))*(m.estimate n ω).2 := by
    rw [scaledHalf,show 2*(Real.sqrt (n:ℝ)*((m.estimate n ω).2 ^ 2/2)) =
      Real.sqrt (n:ℝ)*(m.estimate n ω).2 ^ 2 by ring,
      Real.sqrt_mul (Real.sqrt_nonneg _),Real.sqrt_sq hs]
  have ha := coeff_identity μ sample hn ω hfit.1 hfit.2
  have heq : T ((centeredMean μ sample n ω,
      scaledHalf (fun k u ↦ (m.estimate k u).2) n ω),multipliers μ sample m n ω) =
      (Real.sqrt (n : ℝ)*((m.estimate n ω).1 - μ),
        Real.sqrt (Real.sqrt (n : ℝ))*(m.estimate n ω).2) := Prod.ext ha he'
  simp only [mem_ofPred_eq,heq,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

end
end Asymptotics.Poilog
end
