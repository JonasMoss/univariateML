module

public import Asymptotics.Families.PoilogMixedCurvature
public import Asymptotics.Families.PoilogFixedFace
import all Asymptotics.Families.PoilogFixedFace
import all Asymptotics.Families.PoilogFaceScore
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Joint fit at the Poisson face of the Poisson-lognormal family

Write h for half-variance. At a joint optimum the fitted intensity
exp(meanlog) is the sample mean plus h times an intermediate mixed
derivative. Substitution into the variance equation leaves the centered
dispersion score and effective information 2 exp(2 meanlog).

## Deviations

The truth has zero scale. Both coefficients are fitted, with global
maximization required with probability tending to one. The selection
criterion is asymptotic.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal

namespace Asymptotics.Poilog

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℕ}
    {μ : ℝ}

def effective (μ : ℝ) := 2*(Real.exp μ)^2

theorem effective_pos (μ : ℝ) : 0 < effective μ := by unfold effective; positivity

private theorem mean_eq (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) :
    ∑ i ∈ Finset.range n, (sample.obs i ω:ℝ) = n * fittedMean sample n ω := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  rw [fittedMean,empiricalMean,smul_eq_mul,mul_inv_cancel_left₀ hn'.ne']

private theorem location_equation (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {ω : Ω} {u s : ℝ} (hs : 0 ≤ s)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (u, s)) :
    ∃ t ∈ Icc 0 (s^2/2), Real.exp u - fittedMean sample n ω =
      (s^2/2) * empiricalMean sample (fun k ↦ mixed u k t) n ω := by
  let h := s^2/2
  let f (x : ℝ) := ∑ i ∈ Finset.range n, Real.log (heat x (sample.obs i ω) h)
  let g (x : ℝ) := ∑ i ∈ Finset.range n, locScore u (sample.obs i ω) x
  let A (x : ℝ) := ∑ i ∈ Finset.range n, mixed u (sample.obs i ω) x
  have hm : IsMaxOn f univ u := by
    intro x _
    have he : Real.sqrt (2*h) = s := by
      rw [show 2*h = s^2 by dsimp [h]; ring,Real.sqrt_sq hs]
    unfold f heat
    rw [he]
    exact hmax (show (x,s) ∈ domain from hs)
  have hd : HasDerivAt f (g h) u :=
    HasDerivAt.fun_sum fun i _ ↦ loc_deriv u h (sample.obs i ω)
  have hz := (hm.isLocalMax univ_mem).hasDerivAt_eq_zero hd
  have hg (x : ℝ) (hx : 0 ≤ x) : HasDerivWithinAt g (A x) (Ici 0) x :=
    HasDerivWithinAt.fun_sum fun i _ ↦ mixed_deriv u (sample.obs i ω) hx
  have he : ∃ t ∈ Icc 0 h, A t * h = -g 0 := by
    rcases (show 0 ≤ h by unfold h; positivity).eq_or_lt with hh|hh
    · rw [← hh] at hz ⊢
      exact ⟨0,⟨le_rfl,le_rfl⟩,by simp [hz]⟩
    obtain ⟨t,ht,he⟩ := exists_hasDerivAt_eq_slope g A hh
      (fun x hx ↦ ((hg x hx.1).continuousWithinAt).mono Icc_subset_Ici_self)
      (fun x hx ↦ (hg x hx.1.le).hasDerivAt (Ici_mem_nhds hx.1))
    rw [hz,zero_sub,sub_zero,eq_div_iff hh.ne'] at he
    exact ⟨t,⟨ht.1.le,ht.2.le⟩,he⟩
  obtain ⟨t,ht,he⟩ := he
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have h0 : g 0 = n*fittedMean sample n ω - n*Real.exp u := by
    simp only [g,loc_zero,Finset.sum_sub_distrib,mean_eq sample hn,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  refine ⟨t,ht,?_⟩
  change _ = h*((n:ℝ)⁻¹*A t)
  rw [h0] at he
  field_simp
  linarith

private theorem dispersion_eq (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (u : ℝ) :
    dispersion sample n ω = fixedScore u sample n ω + Real.sqrt (n:ℝ) *
      ((Real.exp u - fittedMean sample n ω) * (1-(Real.exp u-fittedMean sample n ω))) := by
  let m := fittedMean sample n ω
  let T := ∑ i ∈ Finset.range n, ((sample.obs i ω:ℝ)-m)^2
  have h (x : ℝ) : (x-Real.exp u)^2 - Real.exp u =
      (x-m)^2 + 2*(m-Real.exp u)*x + ((Real.exp u)^2 - m^2 - Real.exp u) := by ring
  have hs : fixedScore u sample n ω = (Real.sqrt (n:ℝ))⁻¹ *
      (T + 2*(m-Real.exp u)*(n*m) + n*((Real.exp u)^2 - m^2 - Real.exp u)) := by
    simp only [fixedScore,h,Finset.sum_add_distrib,← Finset.mul_sum,mean_eq sample hn,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul,T,m]
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  rw [hs]
  change Real.sqrt (n:ℝ)*((n:ℝ)⁻¹*T-m) =
    _ + Real.sqrt (n:ℝ)*((Real.exp u-m)*(1-(Real.exp u-m)))
  field_simp
  rw [Real.sq_sqrt hn'.le]
  ring

private theorem selection_step (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {ω : Ω} {u s : ℝ} (hs : 0 ≤ s)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (u, s))
    {ε : ℝ} (he : ε < effective μ)
    (hb : ∀ t ∈ Icc 0 (s ^ 2 / 2), ∀ v ∈ Icc 0 (s ^ 2 / 2),
      |(-empiricalMean sample (fun k ↦ varCurvature u k v) n ω +
        empiricalMean sample (fun k ↦ mixed u k t) n ω *
          (1 - (s ^ 2 / 2) * empiricalMean sample (fun k ↦ mixed u k t) n ω)) - effective μ| ≤ ε) :
    (s = 0 ↔ dispersion sample n ω ≤ 0) ∧
      ∃ j > 0, |j-effective μ| ≤ ε ∧
        Real.sqrt (n : ℝ)*(s ^ 2 / 2) * j = max 0 (dispersion sample n ω) := by
  have hm : IsMaxOn (sampleLogLikelihood sample (fun k v ↦ logDensity k (u,v)) n ω)
      (Ici 0) s := fun v hv ↦ hmax (show (u,v) ∈ domain from hv)
  obtain ⟨t,ht,ht'⟩ := location_equation sample hn hs hmax
  have hd := dispersion_eq sample hn ω u
  rw [ht'] at hd
  rcases hs.eq_or_lt with h|h
  · subst s
    simp only [zero_pow (by norm_num : 2 ≠ 0),zero_div,zero_mul,mul_zero,add_zero] at hd
    have h0 : fixedScore u sample n ω ≤ 0 := le_of_not_gt fun hpos ↦
      fixed_exclusion sample hpos hm
    have he' : 0 ≤ ε := (abs_nonneg _).trans (hb t ht t ht)
    rw [hd]
    exact ⟨iff_of_true rfl h0,effective μ,effective_pos μ,by simpa using he',
      by simp [max_eq_left h0]⟩
  · obtain ⟨v,hv,hv'⟩ := score_equation sample hn h hm
    let A := empiricalMean sample (fun k ↦ mixed u k t) n ω
    let B := empiricalMean sample (fun k ↦ varCurvature u k v) n ω
    let j := -B+A*(1 - (s ^ 2 / 2)*A)
    have hj : |j-effective μ| ≤ ε := hb t ht v ⟨hv.1.le,hv.2.le⟩
    have hj' : 0 < j := by linarith [(abs_le.mp hj).1]
    have hx : dispersion sample n ω = Real.sqrt (n : ℝ)*(s ^ 2 / 2)*j := by
      rw [hd,hv']
      dsimp [j,A,B]
      ring
    have hpos : 0 < dispersion sample n ω := by rw [hx]; positivity
    exact ⟨iff_of_false h.ne' (not_le.mpr hpos),j,hj',hj,by rw [max_eq_right hpos.le,hx]⟩

variable [IsProbabilityMeasure P]

theorem joint_relation_probability (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m)
    {ε : ℝ} (he : 0 < ε) (hle : ε < effective μ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧ ∀ n ω, ω ∈ G n →
      ((m.estimate n ω).2 = 0 ↔ dispersion sample n ω ≤ 0) ∧
      ∃ j > 0, |j-effective μ| ≤ ε ∧ scaledHalf (fun n ω ↦ (m.estimate n ω).2) n ω * j =
        max 0 (dispersion sample n ω) := by
  let x : Parameter := (μ,0)
  let y : ℝ × ℝ × ℝ := (-Real.exp μ,-precision μ,0)
  let J (w : ℝ × ℝ × ℝ) := -w.2.1 + w.1*(1-w.2.2*w.1)
  have hJ : Continuous J := by unfold J; fun_prop
  have heq : J y = effective μ := by dsimp [J,y,precision,effective]; ring
  obtain ⟨δ,hδ,hJ'⟩ := Metric.continuousAt_iff.mp (hJ.continuousAt (x := y)) ε he
  obtain ⟨ρ,hρ,G,hG,h⟩ := empirical_pair sample (half_pos hδ)
  let radius := min ρ (δ/2)
  have hr : 0 < radius := lt_min hρ (half_pos hδ)
  let L (z : Parameter) := (z.1,z.2^2/2)
  have hL : Continuous L := by unfold L; fun_prop
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (hL.continuousAt (x := x)) radius hr
  let D (n : ℕ) := {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  let B (n : ℕ) := {ω | d ≤ dist (m.estimate n ω) x}
  have hc := consistent (D := domain) Subset.rfl (show (μ,0) ∈ domain by exact (le_refl (0:ℝ)))
    sample m hm
  have hB := (tendstoInMeasure_iff_dist.mp hc) d hd
  refine ⟨fun n ↦ ((G n)ᶜ ∪ (D n ∪ B n))ᶜ,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [add_zero] using hG.add (hm.add hB)) (fun _ ↦ bot_le) (fun n ↦ ?_)
    rw [compl_compl]
    exact (measure_union_le _ _).trans (add_le_add le_rfl (measure_union_le _ _))
  intro n ω hw
  simp only [D,B,Set.mem_compl_iff,Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not] at hw
  let u := (m.estimate n ω).1
  let s := (m.estimate n ω).2
  have hsmall : max (dist u μ) (dist (s ^ 2 / 2) 0) < radius := by
    simpa [Prod.dist_eq,L,x,u,s] using hnear hw.2.2
  have hsmall' := hsmall.trans_le (min_le_left ρ (δ/2))
  obtain ⟨hu,hs⟩ := max_lt_iff.mp hsmall'
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (by positivity : 0 ≤ s ^ 2 / 2)] at hs
  refine selection_step (u := u) (s := s) sample (h n ω hw.1).1 hw.2.1.1 hw.2.1.2 hle ?_
  intro t ht v hv
  let a := empiricalMean sample (fun k ↦ mixed u k t) n ω
  let b := empiricalMean sample (fun k ↦ varCurvature u k v) n ω
  have ha := ((h n ω hw.1).2 u t hu.le ht.1 (ht.2.trans hs.le)).1
  have hb := ((h n ω hw.1).2 u v hu.le hv.1 (hv.2.trans hs.le)).2
  have hcl : dist (a,b,s ^ 2 / 2) y < δ := by
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff]
    have ht' := (max_lt_iff.mp hsmall).2
    exact ⟨by simpa [a,y,Real.dist_eq,sub_neg_eq_add] using ha.trans_lt (half_lt_self hδ),
      by simpa [b,y,Real.dist_eq,sub_neg_eq_add] using hb.trans_lt (half_lt_self hδ),
      ht'.trans_le ((min_le_right ρ (δ/2)).trans (half_lt_self hδ).le)⟩
  have hh := hJ' hcl
  rw [heq,Real.dist_eq] at hh
  exact hh.le

theorem joint_selection (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 (1/2)) := by
  obtain ⟨G,hG,h⟩ := joint_relation_probability sample m hm (half_pos (effective_pos μ))
    (half_lt_self (effective_pos μ))
  refine Face.ExactSelection.gaussian_probability (B := fun n ↦ {ω | (m.estimate n ω).2 = 0})
    (ne_of_gt (Real.toNNReal_pos.mpr (effective_pos μ))) (fitted_score_clt sample) ?_
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hG (fun _ ↦ bot_le)
    fun n ↦ measure_mono fun ω hω hg ↦ hω (h n ω hg).1

/-- The efficient-score expansion with log location fitted. -/
theorem joint_expansion (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInMeasure P (fun n ω ↦ scaledHalf (fun k u ↦ (m.estimate k u).2) n ω -
      max 0 (dispersion sample n ω) / effective μ) atTop (fun _ ↦ 0) :=
  projected_expansion (effective_pos μ) (boundedInProbability_of_limit (fitted_score_clt sample))
    (joint_relation_probability sample m hm)

theorem joint_variance_limit (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (scaledHalf (fun k u ↦ (m.estimate k u).2)) atTop
      (fun z : ℝ ↦ max 0 z / effective μ) (fun _ ↦ P)
      (gaussianReal 0 (effective μ).toNNReal) := by
  have h := (fitted_score_clt sample).continuous_comp
    (show Continuous (fun z : ℝ ↦ max 0 z / effective μ) by fun_prop)
  refine limit_of_sub_tendstoInMeasure h ?_ (joint_expansion sample m hm)
  intro n
  exact (measurable_const.mul
    (((m.measurable_estimate n).snd.pow_const 2).div_const 2)).aemeasurable

theorem joint_scale_limit (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (Real.sqrt (n : ℝ))*(m.estimate n ω).2)
      atTop (fun z : ℝ ↦ Real.sqrt (2*(max 0 z / effective μ))) (fun _ ↦ P)
      (gaussianReal 0 (effective μ).toNNReal) := by
  have h := (joint_variance_limit sample m hm).continuous_comp
    (show Continuous (fun z : ℝ ↦ Real.sqrt (2*z)) by fun_prop)
  refine limit_of_sub_tendstoInMeasure h
    (fun n ↦ (measurable_const.mul (m.measurable_estimate n).snd).aemeasurable) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hw hfit
  have hs : 0 ≤ (m.estimate n ω).2 := hfit.1
  have he : Real.sqrt (2*scaledHalf (fun k u ↦ (m.estimate k u).2) n ω) =
      Real.sqrt (Real.sqrt (n : ℝ))*(m.estimate n ω).2 := by
    rw [scaledHalf,show 2*(Real.sqrt (n:ℝ)*((m.estimate n ω).2 ^ 2/2)) =
      Real.sqrt (n:ℝ)*(m.estimate n ω).2 ^ 2 by ring,
      Real.sqrt_mul (Real.sqrt_nonneg _),Real.sqrt_sq hs]
  simp only [mem_ofPred_eq,Function.comp_apply,he,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

end
end Asymptotics.Poilog
end
