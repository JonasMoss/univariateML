module

public import Asymptotics.Families.Poilog
public import UnivariateML.Family.PoilogHeat
public import Asymptotics.Face.NBinomUnconditional

set_option linter.style.header false

/-! # The fitted Poisson variance score for Poisson-lognormal data

The half-variance score at the fitted Poisson face is the uncensored
dispersion statistic after division by √n. Under a Poisson truth this
implies an upper bound of one half on the limiting probability of a
zero-scale fit. The same dispersion statistic occurs on the negative
binomial face.

## Deviations

We prove the score law and an upper bound on boundary selection. A
nonpositive score alone does not establish global optimality of the face.
This is not the limit distribution of the nonnegative scale estimator.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal InnerProductSpace
open RealInnerProductSpace

namespace Asymptotics.Poilog

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℕ}

def fittedMean (sample : IIDSample P ν) := empiricalMean sample (fun k : ℕ ↦ (k:ℝ))

def dispersion (sample : IIDSample P ν) (n : ℕ) (ω : Ω) :=
  Real.sqrt (n : ℝ) * (empiricalMean sample (fun k : ℕ ↦
    ((k:ℝ) - fittedMean sample n ω)^2) n ω - fittedMean sample n ω)

theorem fitted_deriv (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) {ω : Ω}
    (hm : 0 < fittedMean sample n ω) :
    HasDerivWithinAt (fun h ↦ sampleLogLikelihood sample logDensity n ω
       (Real.log (fittedMean sample n ω),Real.sqrt (2*h)))
      (Real.sqrt (n : ℝ) * dispersion sample n ω) (Ici 0) 0 := by
  have h := fitted_poisson_score (fun i ↦ sample.obs i ω) n hm
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold dispersion
  rw [← mul_assoc,Real.mul_self_sqrt hn'.le,mul_sub,empiricalMean,smul_eq_mul,
    mul_inv_cancel_left₀ hn'.ne']
  exact h

theorem positive_score_excludes_zero (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {ω : Ω} (hm : 0 < fittedMean sample n ω) (hd : 0 < dispersion sample n ω)
    {q : Parameter} (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain q) :
    q.2 ≠ 0 := by
  let m := fittedMean sample n ω
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have he : ∑ i ∈ Finset.range n, (sample.obs i ω:ℝ) = n*m := by
    rw [show m = (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, (sample.obs i ω:ℝ) from rfl,
      mul_inv_cancel_left₀ hn'.ne']
  have hv : n*m < ∑ i ∈ Finset.range n, ((sample.obs i ω:ℝ)-m)^2 := by
    unfold dispersion at hd
    have ht := sub_pos.mp (pos_of_mul_pos_right hd (Real.sqrt_nonneg _))
    rw [empiricalMean,smul_eq_mul,lt_inv_mul_iff₀ hn'] at ht
    exact ht
  obtain ⟨s,hs,h⟩ := overdispersion_improves (fun i ↦ sample.obs i ω) hn hm he hv
  intro hq
  have hle := hmax (show (Real.log m,s) ∈ domain from hs.le)
  rw [show q = (q.1,0) by ext <;> simp [hq]] at hle
  exact (not_le.mpr (h q.1)) hle

variable [IsProbabilityMeasure P] {μ : ℝ}

theorem fitted_score_clt (sample : IIDSample P (law (μ, 0))) :
    TendstoInDistribution (dispersion sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (Real.toNNReal (2*(Real.exp μ)^2))) := by
  revert sample
  rw [law_zero_scale]
  exact fun sample ↦ Face.NBinom.dispersion_clt (Real.exp_pos μ) sample

theorem nonpositive_score_probability (sample : IIDSample P (law (μ, 0))) :
    Tendsto (fun n ↦ P {ω | dispersion sample n ω ≤ 0}) atTop (𝓝 (1/2)) := by
  apply Face.ExactSelection.gaussian_probability
    (B := fun n ↦ {ω | dispersion sample n ω ≤ 0}) _ (fitted_score_clt sample)
  · simp
  · exact ne_of_gt (Real.toNNReal_pos.mpr (by positivity))

theorem zero_selection_upper_bound (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    limsup (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop ≤ 1/2 := by
  have hmean : Tendsto (fun n ↦ P {ω | fittedMean sample n ω ≤ 0}) atTop (𝓝 0) := by
    revert hm sample
    rw [law_zero_scale]
    exact fun sample _ ↦ Face.NBinom.positive_mean_probability (Real.exp_pos μ) sample
  have h := (nonpositive_score_probability sample).add (hmean.add hm)
  rw [add_zero,add_zero] at h
  rw [← h.limsup_eq]
  refine limsup_le_limsup ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let B := {ω | dispersion sample n ω ≤ 0}
  let C := {ω | fittedMean sample n ω ≤ 0}
  let D := {ω | ¬ (m.estimate n ω ∈ domain ∧ IsMaxOn
    (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  refine (measure_mono (t := B ∪ (C ∪ D)) ?_).trans
    ((measure_union_le _ _).trans (add_le_add le_rfl (measure_union_le _ _)))
  intro ω hω
  by_contra hh
  simp only [B,C,D,Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not] at hh
  exact positive_score_excludes_zero sample hn hh.2.1 hh.1 hh.2.2.2 hω

/-- Half-variance score when log location stays fixed at the truth. -/
def fixedScore (μ : ℝ) (sample : IIDSample P ν) (n : ℕ) (ω : Ω) :=
  (Real.sqrt (n : ℝ))⁻¹ *
    ∑ i ∈ Finset.range n, (((sample.obs i ω:ℝ) - Real.exp μ)^2 - Real.exp μ)

local notation "E" => EuclideanSpace ℝ (Fin 2)

private theorem fixed_projection {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (poissonMeasure a.toNNReal)) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, (((sample.obs i ω:ℝ)-a)^2-a))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal (a + 2*a^2))) := by
  let v : E := !₂[a,2]
  let Q := multivariateGaussian (0 : E) (Face.NBinom.scoreCovariance a)
  have hg := Face.gaussian_information_coordinate
    (Face.NBinom.scoreCovariance_posDef ha).posSemidef v
  rw [Face.NBinom.scoreCovariance_operator,real_inner_comm,Face.NBinom.information_inner] at hg
  have he : a⁻¹ * (v 0 * v 0) + (a ^ 2 / 2) * (v 1 * v 1) = a + 2*a^2 := by
    change a⁻¹ * (a*a) + (a^2/2)*(2*2) = _
    field_simp
  rw [he] at hg
  have hcont : Continuous (fun z : E ↦ ⟪v, z⟫_ℝ) := by fun_prop
  have hc := (Face.NBinom.score_clt ha sample).continuous_comp hcont
  have hs (k : ℕ) : ⟪v, Face.NBinom.score a k⟫_ℝ = ((k:ℝ)-a)^2-a := by
    simp [PiLp.inner_apply,Fin.sum_univ_two,v,Face.NBinom.score]
    field_simp
    ring
  have heq : (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ))⁻¹ *
        ∑ i ∈ Finset.range n, (((sample.obs i ω:ℝ)-a)^2-a)) =
      (fun n ω ↦ ⟪v, normalizedScore sample (Face.NBinom.score a) n ω⟫_ℝ) := by
    funext n ω
    simp only [normalizedScore,real_inner_smul_right,inner_sum,hs]
  rw [heq]
  refine ⟨hc.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have ht := hc.tendsto
  have hQ : (⟨Q.map (fun z : E ↦ ⟪v, z⟫_ℝ),inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(gaussianReal 0 (Real.toNNReal (a + 2*a^2))).map id,inferInstance⟩ := by
    apply Subtype.ext
    simpa using hg.map_eq
  change Tendsto (β := ProbabilityMeasure ℝ) _ atTop
    (𝓝 (⟨Q.map (fun z : E ↦ ⟪v, z⟫_ℝ),_⟩ : ProbabilityMeasure ℝ)) at ht
  rw [hQ] at ht
  exact ht

theorem fixed_score_clt (sample : IIDSample P (law (μ, 0))) :
    TendstoInDistribution (fixedScore μ sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (Real.toNNReal (Real.exp μ + 2*(Real.exp μ)^2))) := by
  revert sample
  rw [law_zero_scale]
  exact fun sample ↦ fixed_projection (Real.exp_pos μ) sample

omit [IsProbabilityMeasure P] in
private theorem fixed_exclusion (sample : IIDSample P ν) {n : ℕ} {ω : Ω}
    (hd : 0 < fixedScore μ sample n ω)
    (hmax : IsMaxOn (fun s ↦ sampleLogLikelihood sample logDensity n ω (μ, s)) (Ici 0) 0) :
    False := by
  have hp := pos_of_mul_pos_right hd (inv_nonneg.mpr (Real.sqrt_nonneg _))
  have h := (fixed_location_score (fun i ↦ sample.obs i ω) n μ).Ioi_of_Ici
  have ht := (hasDerivWithinAt_iff_tendsto_slope' (lt_irrefl (0:ℝ))).mp h
  have hn : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
  obtain ⟨t,ht',hs⟩ := (hn.and (ht.eventually (lt_mem_nhds hp))).exists
  rw [slope_def_field,sub_zero,mul_zero,Real.sqrt_zero,lt_div_iff₀ ht',zero_mul,sub_pos] at hs
  exact (not_le.mpr hs) (hmax (show Real.sqrt (2*t) ∈ Ici 0 from Real.sqrt_nonneg _))

theorem held_location_selection_upper_bound (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    limsup (fun n ↦ P {ω | m.estimate n ω = 0}) atTop ≤ 1/2 := by
  have h0 : Tendsto (fun n ↦ P {ω | fixedScore μ sample n ω ≤ 0}) atTop (𝓝 (1/2)) := by
    apply Face.ExactSelection.gaussian_probability
      (B := fun n ↦ {ω | fixedScore μ sample n ω ≤ 0}) _ (fixed_score_clt sample)
    · simp
    · exact ne_of_gt (Real.toNNReal_pos.mpr (by positivity))
  have h := h0.add hm
  rw [add_zero] at h
  rw [← h.limsup_eq]
  refine limsup_le_limsup (Eventually.of_forall fun n ↦ ?_)
  let B := {ω | fixedScore μ sample n ω ≤ 0}
  let D := {ω | ¬ (m.estimate n ω ∈ Ici 0 ∧ IsMaxOn
    (sampleLogLikelihood sample (fun k s ↦ logDensity k (μ, s)) n ω) (Ici 0) (m.estimate n ω))}
  refine (measure_mono (t := B ∪ D) ?_).trans (measure_union_le _ _)
  intro ω hω
  by_contra hh
  simp only [B,D,Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not] at hh
  have hle := hh.2.2
  rw [show m.estimate n ω = 0 from hω] at hle
  exact fixed_exclusion sample hh.1 hle

end
end Asymptotics.Poilog
end
