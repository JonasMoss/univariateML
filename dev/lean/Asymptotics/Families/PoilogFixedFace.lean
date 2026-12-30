module

public import Asymptotics.Families.PoilogCurvature
import all Asymptotics.Families.PoilogFaceScore
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Free scale at a Poisson truth with log location held

The score equation at a positive maximizer uses an intermediate observed
curvature. At a zero fit the one-sided score is nonpositive. Uniform
curvature convergence controls both cases and the exact selection event.

## Deviations

Location is held at its true value. The estimator must maximize with
probability tending to one.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal

namespace Asymptotics.Poilog

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℕ}
  {μ : ℝ}

def scaledHalf (s : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  Real.sqrt (n : ℝ) * (s n ω ^ 2 / 2)

private theorem score_equation (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {ω : Ω} {s : ℝ} (hs : 0 < s)
    (hmax : IsMaxOn (sampleLogLikelihood sample (fun k t ↦ logDensity k (μ, t)) n ω) (Ici 0) s) :
    ∃ t ∈ Ioo 0 (s^2/2), fixedScore μ sample n ω = Real.sqrt (n : ℝ) *
      (s^2/2) * (-empiricalMean sample (fun k ↦ varCurvature μ k t) n ω) := by
  let h := s^2/2
  let f (x : ℝ) := ∑ i ∈ Finset.range n, Real.log (heat μ (sample.obs i ω) x)
  let g (x : ℝ) := ∑ i ∈ Finset.range n, varScore μ (sample.obs i ω) x
  let H (x : ℝ) := ∑ i ∈ Finset.range n, varCurvature μ (sample.obs i ω) x
  have hh : 0 < h := by unfold h; positivity
  have hm : IsMaxOn f (Ici 0) h := by
    intro x _
    have h1 := hmax (show Real.sqrt (2*x) ∈ Ici 0 from Real.sqrt_nonneg _)
    have he : Real.sqrt (2*h) = s := by
      rw [show 2*h = s^2 by dsimp [h]; ring,Real.sqrt_sq hs.le]
    unfold f heat
    rw [he]
    exact h1
  have hd : HasDerivAt f (g h) h :=
    (HasDerivWithinAt.fun_sum (u := Finset.range n)
      (fun i _ ↦ varScore_deriv μ (sample.obs i ω) hh.le)).hasDerivAt (Ici_mem_nhds hh)
  have hz := (hm.isLocalMax (Ici_mem_nhds hh)).hasDerivAt_eq_zero hd
  have hg (x : ℝ) (hx : 0 ≤ x) : HasDerivWithinAt g (H x) (Ici 0) x :=
    HasDerivWithinAt.fun_sum fun i _ ↦ varCurvature_deriv μ (sample.obs i ω) hx
  obtain ⟨t,ht,he⟩ := exists_hasDerivAt_eq_slope g H hh
    (fun x hx ↦ ((hg x hx.1).continuousWithinAt).mono Icc_subset_Ici_self)
    (fun x hx ↦ (hg x hx.1.le).hasDerivAt (Ici_mem_nhds hx.1))
  rw [hz,zero_sub,sub_zero,eq_div_iff hh.ne'] at he
  have ha : fixedScore μ sample n ω = (Real.sqrt (n : ℝ))⁻¹ * g 0 := by
    simp only [g,varScore_zero,fixedScore]
  refine ⟨t,ht,?_⟩
  change fixedScore μ sample n ω = Real.sqrt (n : ℝ)*h*(-((n : ℝ)⁻¹ * H t))
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [ha,show g 0 = -(H t*h) by linarith only [he]]
  field_simp
  rw [Real.sq_sqrt hn'.le,mul_comm]

theorem score_relation (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {ω : Ω} {s : ℝ} (hs : 0 ≤ s)
    (hmax : IsMaxOn (sampleLogLikelihood sample (fun k t ↦ logDensity k (μ, t)) n ω) (Ici 0) s)
    {ε ρ : ℝ} (hε : 0 ≤ ε) (he : ε < precision μ) (hr : s ^ 2 / 2 ≤ ρ)
    (hb : ∀ t ∈ Icc 0 ρ,
      |empiricalMean sample (fun k ↦ varCurvature μ k t) n ω + precision μ| ≤ ε) :
    (s = 0 ↔ fixedScore μ sample n ω ≤ 0) ∧
      ∃ j > 0, |j-precision μ| ≤ ε ∧
        Real.sqrt (n : ℝ)*(s^2/2) * j = max 0 (fixedScore μ sample n ω) := by
  rcases hs.eq_or_lt with h|h
  · subst s
    have hh : fixedScore μ sample n ω ≤ 0 := le_of_not_gt fun hd ↦ fixed_exclusion sample hd hmax
    exact ⟨iff_of_true rfl hh,precision μ,precision_pos μ,by simpa using hε,
      by simp [max_eq_left hh]⟩
  · obtain ⟨t,ht,hscore⟩ := score_equation sample hn h hmax
    let j := -empiricalMean sample (fun k ↦ varCurvature μ k t) n ω
    have hbound : |j-precision μ| ≤ ε := by
      rw [show j-precision μ = -(empiricalMean sample
        (fun k ↦ varCurvature μ k t) n ω + precision μ) by dsimp [j]; ring,abs_neg]
      exact hb _ ⟨ht.1.le,ht.2.le.trans hr⟩
    have hj : 0 < j := by linarith [(abs_le.mp hbound).1]
    have hpos : 0 < fixedScore μ sample n ω := by
      rw [hscore]
      exact mul_pos (by positivity) hj
    exact ⟨iff_of_false h.ne' (not_le.mpr hpos),j,hj,hbound,by rw [max_eq_right hpos.le,hscore]⟩

variable [IsProbabilityMeasure P]

theorem held_location_consistent (sample : IIDSample P (law (μ, 0))) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    Consistent P m.estimate 0 := by
  let S := {q : Parameter | q.1 = μ ∧ 0 ≤ q.2}
  let a : EstimatorSequence Ω Parameter :=
    ⟨fun n ω ↦ (μ,m.estimate n ω),fun n ↦ measurable_const.prodMk (m.measurable_estimate n)⟩
  have ha : MaximizesInProbability sample logDensity S a := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω h u
    apply h
    exact ⟨⟨rfl,u.1⟩,by
      rintro ⟨b,s⟩ ⟨he,hs⟩
      change b = μ at he
      subst b
      exact u.2 (show s ∈ Ici 0 from hs)⟩
  have hc := consistent (D := S) (fun _ h ↦ h.2) ⟨rfl,le_rfl⟩ sample a ha
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hc ε hε)
    (fun _ ↦ bot_le) fun n ↦ measure_mono ?_
  intro ω hw
  exact le_trans (show ε ≤ dist (m.estimate n ω) 0 from hw)
    (show dist (m.estimate n ω) 0 ≤ dist (a.estimate n ω) (μ,0) by
      rw [Prod.dist_eq]; exact le_max_right _ _)

private theorem relation_probability (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m)
    {ε : ℝ} (he : 0 < ε) (hle : ε < precision μ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧ ∀ n ω, ω ∈ G n →
      (m.estimate n ω = 0 ↔ fixedScore μ sample n ω ≤ 0) ∧
      ∃ j > 0, |j-precision μ| ≤ ε ∧ scaledHalf m.estimate n ω * j =
        max 0 (fixedScore μ sample n ω) := by
  obtain ⟨ρ,hρ,G,hG,h⟩ := empirical_curvature sample he
  let D (n : ℕ) := {ω | ¬ (m.estimate n ω ∈ Ici 0 ∧ IsMaxOn
    (sampleLogLikelihood sample (fun k s ↦ logDensity k (μ, s)) n ω) (Ici 0)
    (m.estimate n ω))}
  let B (n : ℕ) := {ω | Real.sqrt ρ ≤ dist (m.estimate n ω) 0}
  have hB := (tendstoInMeasure_iff_dist.mp (held_location_consistent sample m hm)) _
    (Real.sqrt_pos.mpr hρ)
  refine ⟨fun n ↦ ((G n)ᶜ ∪ (D n ∪ B n))ᶜ,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [add_zero] using hG.add (hm.add hB)) (fun _ ↦ bot_le) (fun n ↦ ?_)
    rw [compl_compl]
    exact (measure_union_le _ _).trans (add_le_add le_rfl (measure_union_le _ _))
  intro n ω hw
  simp only [D,B,Set.mem_compl_iff,Set.mem_union,Set.mem_ofPred_eq,not_or,not_le,not_not] at hw
  have hsmall := hw.2.2
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (show 0 ≤ m.estimate n ω from hw.2.1.1)] at hsmall
  have hr : m.estimate n ω ^ 2/2 ≤ ρ := by
    have hn : 0 ≤ m.estimate n ω := hw.2.1.1
    nlinarith [Real.sq_sqrt hρ.le]
  exact score_relation sample (h n ω hw.1).1 hw.2.1.1 hw.2.1.2 he.le hle hr (h n ω hw.1).2

/-- The exact zero-scale selection probability converges to one half. -/
theorem held_location_selection (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω = 0}) atTop (𝓝 (1/2)) := by
  obtain ⟨G,hG,h⟩ := relation_probability sample m hm (half_pos (precision_pos μ))
    (half_lt_self (precision_pos μ))
  refine Face.ExactSelection.gaussian_probability (B := fun n ↦ {ω | m.estimate n ω = 0})
    (ne_of_gt (Real.toNNReal_pos.mpr (precision_pos μ))) (fixed_score_clt sample) ?_
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hG (fun _ ↦ bot_le)
    fun n ↦ measure_mono fun ω hω hg ↦ hω (h n ω hg).1

private theorem approximate {u b i j ε R δ : ℝ} (hi : 0 < i) (hε : 0 < ε)
    (hR : 0 ≤ R) (hd : 0 < δ) (hh : δ ≤ i / 2) (hδ : δ ≤ ε * i ^ 2 / (4 * (R + 1)))
    (he : |j - i| ≤ δ) (hu : u * j = max 0 b) (hb : ‖b‖ ≤ R) :
    ‖u - max 0 b / i‖ < ε := by
  have hj : i/2 ≤ j := by linarith [(abs_le.mp he).1]
  have hu' : 0 ≤ u := nonneg_of_mul_nonneg_left
    (by rw [hu]; exact le_max_left 0 b) (by linarith : 0 < j)
  have huR : u*(i/2) ≤ R := by
    apply (mul_le_mul_of_nonneg_left hj hu').trans
    rw [hu]
    exact max_le hR ((le_abs_self _).trans hb)
  have hb' := mul_le_mul huR hδ hd.le hR
  have huδ : u*δ < ε*i := by
    rw [← mul_div_assoc R,le_div_iff₀ (by positivity)] at hb'
    apply lt_of_mul_lt_mul_right _ (show 0 ≤ 2*i*(R+1) by positivity)
    nlinarith only [hb',mul_pos hε (sq_pos_of_pos hi),
      mul_nonneg (mul_nonneg hε.le (sq_nonneg i)) hR,
      mul_nonneg (mul_nonneg hu' hd.le) (mul_nonneg hi.le (by linarith : 0 ≤ R+1))]
  rw [Real.norm_eq_abs,← hu,show u-u*j/i = -(u*(j-i))/i by field_simp; ring,
    abs_div,abs_neg,abs_mul,abs_of_pos hi,abs_of_nonneg hu',div_lt_iff₀ hi]
  exact (mul_le_mul_of_nonneg_left he hu').trans_lt huδ

omit [IsProbabilityMeasure P] in
theorem projected_expansion {s U : ℕ → Ω → ℝ} {i : ℝ} (hi : 0 < i)
    (hu : BoundedInProbability P U)
    (hrel : ∀ {ε : ℝ}, 0 < ε → ε < i →
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧ ∀ n ω, ω ∈ G n →
        (s n ω = 0 ↔ U n ω ≤ 0) ∧
        ∃ j > 0, |j - i| ≤ ε ∧ scaledHalf s n ω * j = max 0 (U n ω)) :
    TendstoInMeasure P (fun n ω ↦ scaledHalf s n ω - max 0 (U n ω) / i)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.mpr ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,ht⟩ := hu (η/2) hhalf
  let δ := min (i / 2) (ε*(i)^2/(4*(R+1)))
  have hd : 0 < δ := lt_min (half_pos hi) (by positivity)
  have hle : δ ≤ i/2 := min_le_left _ _
  obtain ⟨G,hG,h⟩ := hrel hd (hle.trans_lt (half_lt_self hi))
  filter_upwards [ht,hG.eventually (gt_mem_nhds hhalf)] with n hn hg
  let D := {ω | R < ‖U n ω‖}
  refine lt_of_le_of_lt ((measure_mono (t := D ∪ (G n)ᶜ) ?_).trans
    (measure_union_le _ _)) (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hn hg)
  intro ω hw
  by_contra he
  simp only [D,mem_union,mem_ofPred_eq,mem_compl_iff,not_or,not_lt,not_not] at he
  obtain ⟨j,_,hj,hu⟩ := (h n ω he.2).2
  simp only [mem_ofPred_eq,sub_zero] at hw
  exact (not_le.mpr (approximate hi hε hR hd hle (min_le_right _ _) hj hu he.1)) hw


/-- The projected half-variance expansion at a Poisson truth. -/
theorem held_location_expansion (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    TendstoInMeasure P (fun n ω ↦ scaledHalf m.estimate n ω -
      max 0 (fixedScore μ sample n ω) / precision μ) atTop (fun _ ↦ 0) := by
  exact projected_expansion (precision_pos μ)
    (boundedInProbability_of_limit (fixed_score_clt sample)) (relation_probability sample m hm)

theorem held_location_variance_limit (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    TendstoInDistribution (scaledHalf m.estimate) atTop
      (fun z : ℝ ↦ max 0 z / precision μ) (fun _ ↦ P)
      (gaussianReal 0 (precision μ).toNNReal) := by
  have h := (fixed_score_clt sample).continuous_comp
    (show Continuous (fun z : ℝ ↦ max 0 z / precision μ) by fun_prop)
  refine limit_of_sub_tendstoInMeasure h ?_ (held_location_expansion sample m hm)
  intro n
  exact (measurable_const.mul (((m.measurable_estimate n).pow_const 2).div_const 2)).aemeasurable

/-- The standard deviation of log intensity has fourth-root sample-size
scaling. Its limiting transform is zero on the negative Gaussian half. -/
theorem held_location_scale_limit (sample : IIDSample P (law (μ, 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun k s ↦ logDensity k (μ, s)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (Real.sqrt (n : ℝ))*m.estimate n ω)
      atTop (fun z : ℝ ↦ Real.sqrt (2*(max 0 z / precision μ))) (fun _ ↦ P)
      (gaussianReal 0 (precision μ).toNNReal) := by
  have h := (held_location_variance_limit sample m hm).continuous_comp
    (show Continuous (fun z : ℝ ↦ Real.sqrt (2*z)) by fun_prop)
  refine limit_of_sub_tendstoInMeasure h
    (fun n ↦ (measurable_const.mul (m.measurable_estimate n)).aemeasurable) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hw hfit
  have hs : 0 ≤ m.estimate n ω := hfit.1
  have he : Real.sqrt (2*scaledHalf m.estimate n ω) =
      Real.sqrt (Real.sqrt (n : ℝ))*m.estimate n ω := by
    rw [scaledHalf,show 2*(Real.sqrt (n:ℝ)*(m.estimate n ω ^ 2/2)) =
      Real.sqrt (n:ℝ)*m.estimate n ω ^ 2 by ring,
      Real.sqrt_mul (Real.sqrt_nonneg _),Real.sqrt_sq hs]
  simp only [mem_ofPred_eq,Function.comp_apply,he,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

end
end Asymptotics.Poilog
end
