module

public import Asymptotics.Families.RelativeScoreLLN
public import Asymptotics.Families.FiniteNear
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.LocalRoot

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Compact separation with a positive margin for every distance gives
consistency of restricted near maximizers. -/
theorem consistent_of_compact_exclusion (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {t : V} (ht : t ∈ K)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s L t)
      (K ∩ {q | ε ≤ dist q t}) δ)
    (m : EstimatorSequence Ω V) (hf : FiniteNear.NearMaximizes s L K m) :
    Consistent P m.estimate t := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hbG⟩ := hsep ε hε
  have hfit := hf δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hG.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono (t := (G n)ᶜ ∪ {w | ¬ (m.estimate n w ∈ K ∧
    ∀ q ∈ K, sampleLogLikelihood s L n w q ≤ sampleLogLikelihood s L n w (m.estimate n w)+δ)}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not] at h
  have hh := hbG n w h.1 (m.estimate n w) ⟨h.2.1, hw⟩
  have hcomp := h.2.2 t ht
  unfold meanGap empiricalMean at hh
  unfold sampleLogLikelihood at hcomp
  simp only [smul_eq_mul] at hh
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn
  have hnpos : 0 < (n : ℝ) := by positivity
  have hmul := (lt_div_iff₀ hnpos).mp (show δ < ((∑ i ∈ Finset.range n, L (s.obs i w) t) -
    ∑ i ∈ Finset.range n, L (s.obs i w) (m.estimate n w)) / (n : ℝ) by
      rw [sub_div, div_eq_inv_mul, div_eq_inv_mul]; exact hh)
  nlinarith only [hmul,hcomp,mul_nonneg hδ.le (sub_nonneg.mpr hn')]

/-- Compact Wald consistency for restricted, total-likelihood near maximizers.
No comparison with parameters outside the compact set is made. -/
theorem compact_consistent (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {t : V} (hK : IsCompact K) (ht : t ∈ K)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ L x q))
    (hi : ∀ q ∈ K, Integrable (fun x ↦ L x q) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    (hu : ∃ e : X → ℝ, Integrable e ν ∧ ∀ᵐ x ∂ν, ∀ q ∈ K, L x q ≤ e x)
    (hg : ∀ q ∈ K, q ≠ t → (∫ x, L x q ∂ν) < ∫ x, L x t ∂ν)
    (m : EstimatorSequence Ω V) (hf : FiniteNear.NearMaximizes s L K m) :
    Consistent P m.estimate t := by
  apply consistent_of_compact_exclusion s ht _ m hf
  intro ε hε
  obtain ⟨e, he, hb⟩ := hu
  let A := K ∩ {q | ε ≤ dist q t}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  exact compact_excludes_of_continuous s hA
    (show A ⊆ K from inter_subset_left) (by simp [not_le.mpr hε])
    (hm t ht) (hi t ht) hm hi hc
    (fun q _ ↦ ⟨univ,e,isOpen_univ,mem_univ q,he,by simpa using hb⟩) hg

/-- Consistency puts the estimate in any fixed neighbourhood of truth. -/
theorem interior_event {t : V} {K : Set V} (ht : t ∈ interior K)
    (m : EstimatorSequence Ω V) (hc : Consistent P m.estimate t) :
    Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds ht)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    ((tendstoInMeasure_iff_dist.mp hc) r hr) (Eventually.of_forall fun _ ↦ bot_le) ?_
  exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
    change r ≤ dist (m.estimate n w) t
    exact
      le_of_not_gt fun h ↦ hw (hsub h)

/-- An exact restricted maximum in the interior really is a score root. -/
theorem score_zero_of_compact_max {K : Set V} {q : V} {F : V → ℝ} {g : V}
    (hq : q ∈ interior K) (hm : IsMaxOn F K q)
    (hd : HasFDerivAt F (innerSL ℝ g) q) : g = 0 := by
  have hz := (hm.isLocalMax (mem_interior_iff_mem_nhds.mp hq)).hasFDerivAt_eq_zero hd
  exact inner_self_eq_zero.mp (congrArg (fun f : V →L[ℝ] ℝ ↦ f g) hz)

/-- Exact compact maximizers satisfy the normalized score equation on
events of asymptotically full probability. -/
theorem compact_root_event (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {p : InteriorPoint V} (ht : p.truth ∈ interior K)
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    (m : EstimatorSequence Ω V) (hc : Consistent P m.estimate p.truth)
    (hf : MaximizesInProbability s L K m) :
    Tendsto (fun n ↦ P {w | ¬ (IsLocalMax (sampleLogLikelihood s L n w) (m.estimate n w) ∧
      ∑ i ∈ Finset.range n, g (s.obs i w) (m.estimate n w) = 0)}) atTop (𝓝 0) := by
  have hi := interior_event ht m hc
  have hr := (tendstoInMeasure_iff_dist.mp hc) h.radius h.radius_pos
  have hm := hf.tendsto_failure_isMaxOn
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hi.add hr).add hm) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    ({w | m.estimate n w ∉ interior K} ∪ {w | h.radius ≤ dist (m.estimate n w) p.truth}) ∪
      {w | ¬ IsMaxOn (sampleLogLikelihood s L n w) K (m.estimate n w)}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hh
  simp only [mem_union, mem_ofPred_eq, not_or, not_le, not_not] at hh
  have hq : m.estimate n w ∈ Metric.closedBall p.truth h.radius :=
    Metric.mem_closedBall.mpr hh.1.2.le
  have hd : HasFDerivAt (sampleLogLikelihood s L n w)
      (innerSL ℝ (∑ i ∈ Finset.range n, g (s.obs i w) (m.estimate n w))) (m.estimate n w) := by
    rw [map_sum]
    exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ hq
  exact hw ⟨hh.2.isLocalMax (mem_interior_iff_mem_nhds.mp hh.1.1),
    score_zero_of_compact_max hh.1.1 hh.2 hd⟩

/-- Given consistency of a compact near maximizer, restrict the smooth
local route to the interior of that compact set. -/
theorem compact_near_limit_of_consistent (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {p : InteriorPoint V}
    (ht : p.truth ∈ interior K)
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (m : EstimatorSequence Ω V) (hf : FiniteNear.NearMaximizes s L K m)
    (hs : Consistent P m.estimate p.truth) :
    Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth J ∧
    Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0) := by
  have hint := interior_event ht m hs
  let p' : InteriorPoint V := ⟨interior K, isOpen_interior, p.truth, ht⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds ht)
  let a := min h.radius (r/2)
  have ha : 0 < a := lt_min h.radius_pos (half_pos hr)
  have haH : a ≤ h.radius := min_le_left _ _
  have haK : Metric.closedBall p.truth a ⊆ interior K := by
    intro q hq
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt
      ((min_le_right _ _).trans_lt (by linarith))))
  let h' : LocalLikelihood (ν := ν) p' L g H :=
    { radius := a
      radius_pos := ha
      ball_subset := haK
      deriv_log := fun x q hq ↦ h.deriv_log x q (Metric.closedBall_subset_closedBall haH hq)
      deriv_gradient := fun x q hq ↦ h.deriv_gradient x q (Metric.closedBall_subset_closedBall haH hq)
      continuous_hessian := fun x ↦ (h.continuous_hessian x).mono (Metric.closedBall_subset_closedBall haH)
      measurable_hessian := fun q hq ↦ h.measurable_hessian q (Metric.closedBall_subset_closedBall haH hq)
      envelope := h.envelope
      integrable_envelope := h.integrable_envelope
      bound := fun x q hq ↦ h.bound x q (Metric.closedBall_subset_closedBall haH hq) }
  have hf' : FiniteNear.NearMaximizes s L p'.domain m := by
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using hint.add (hf ε hε))
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ (measure_mono (t :=
      {w | m.estimate n w ∉ interior K} ∪ {w | ¬ (m.estimate n w ∈ K ∧
        ∀ q ∈ K, sampleLogLikelihood s L n w q ≤ sampleLogLikelihood s L n w (m.estimate n w)+ε)}) ?_).trans
      (measure_union_le _ _)
    intro w hw
    by_contra hh
    simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hh
    exact hw ⟨hh.1, fun q hq ↦ hh.2.2 q (interior_subset hq)⟩
  exact ⟨hs, (FiniteNear.efficient_near h' m mom.posDef hmean mom.measurable_score
    mom.square_integrable mom.centered mom.variance hs hf').2, hint⟩

/-- A compact near maximum has the inverse-information Gaussian limit.
The compact set need not be the closure of an open set. -/
theorem compact_near_limit (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {p : InteriorPoint V} (hK : IsCompact K)
    (ht : p.truth ∈ interior K)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ L x q))
    (hi : ∀ q ∈ K, Integrable (fun x ↦ L x q) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    (hu : ∃ e : X → ℝ, Integrable e ν ∧ ∀ᵐ x ∂ν, ∀ q ∈ K, L x q ≤ e x)
    (hg : ∀ q ∈ K, q ≠ p.truth →
      (∫ x, L x q ∂ν) < ∫ x, L x p.truth ∂ν)
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (m : EstimatorSequence Ω V) (hf : FiniteNear.NearMaximizes s L K m) :
    Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth J ∧
    Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0) := by
  have hs := compact_consistent s hK (interior_subset ht) hm hi hc hu hg m hf
  exact compact_near_limit_of_consistent s ht h mom hmean m hf hs

/-- Exact compact fits are a special case of total-likelihood
near maximizers. -/
theorem near_of_exact (s : IIDSample P ν) {L : X → V → ℝ} {K : Set V}
    (m : EstimatorSequence Ω V) (hf : MaximizesInProbability s L K m) :
    FiniteNear.NearMaximizes s L K m := by
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ ?_
  intro h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

/-- Root-n tightness, rather than a pilot CLT, is enough for consistency. -/
theorem consistent_of_tight_pilot {t : V} {m : EstimatorSequence Ω V}
    (h : BoundedInProbability P (rootNError m.estimate t)) :
    Consistent P m.estimate t := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨r, _, hr⟩ := h η hη
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr, hs.eventually (eventually_gt_atTop (r / ε))] with n hn hs
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change ε ≤ ‖m.estimate n w - t‖ at hw
  change r < ‖rootNError m.estimate t n w‖
  rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hs).trans_le (mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg _))

/-- A selected root at least as close to the pilot as a known consistent
root is itself consistent. The comparison need only hold with high probability. -/
theorem nearest_consistent {t : V} (pilot reference selected : EstimatorSequence Ω V)
    (hp : Consistent P pilot.estimate t) (hr : Consistent P reference.estimate t)
    (hn : Tendsto (fun n ↦ P {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w) ≤
      dist (reference.estimate n w) (pilot.estimate n w))}) atTop (𝓝 0)) :
    Consistent P selected.estimate t := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  have hp' := (tendstoInMeasure_iff_dist.mp hp) (ε/3) (by positivity)
  have hr' := (tendstoInMeasure_iff_dist.mp hr) (ε/3) (by positivity)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hp'.add hr').add hn) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    ({w | ε/3 ≤ dist (pilot.estimate n w) t} ∪
      {w | ε/3 ≤ dist (reference.estimate n w) t}) ∪
      {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w) ≤
        dist (reference.estimate n w) (pilot.estimate n w))}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hh
  simp only [mem_union, mem_ofPred_eq, not_or, not_le] at hh
  have h1 := dist_triangle (selected.estimate n w) (pilot.estimate n w) t
  have h2 := dist_triangle (reference.estimate n w) t (pilot.estimate n w)
  rw [dist_comm t (pilot.estimate n w)] at h2
  change ε ≤ dist (selected.estimate n w) t at hw
  linarith [hh.1.1, hh.1.2, hh.2]

/-- Cramér's score-root theorem for a measurable pilot-selected root.
Existence and measurability of the selected root are separate assertions. -/
theorem pilot_root_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x, H x p.truth ∂ν) = -(J : V →L[ℝ] V))
    (pilot reference selected : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (hr : Consistent P reference.estimate p.truth)
    (hn : Tendsto (fun n ↦ P {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w) ≤
      dist (reference.estimate n w) (pilot.estimate n w))}) atTop (𝓝 0))
    (hz : Tendsto (fun n ↦ P {w | ∑ i ∈ Finset.range n,
      g (s.obs i w) (selected.estimate n w) ≠ 0}) atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop Z (fun _ ↦ P) Q) :
    Consistent P selected.estimate p.truth ∧
    TendstoInDistribution (rootNError selected.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  have hc := nearest_consistent pilot reference selected (consistent_of_tight_pilot hp) hr hn
  have hs : TendstoInMeasure P
      (fun n w ↦ normalizedScore s (fun x ↦ g x (selected.estimate n w)) n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ ?_
    change (∑ i ∈ Finset.range n, g (s.obs i w) (selected.estimate n w)) ≠ 0
    intro he
    change ε ≤ ‖normalizedScore s (fun x ↦ g x (selected.estimate n w)) n w - 0‖ at hw
    simp [normalizedScore, he] at hw
    linarith
  exact ⟨hc, (FiniteNear.mle_limit_of_small_score h s selected J hmean hc hs hCLT).2⟩

/-- Expected-information one-step correction. Here J is the information
at truth; a feasible plug-in version additionally needs information consistency. -/
theorem oracle_one_step_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V}
    (h : RelativeScoreLLN.LocalData ν p L g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x, H x ∂ν) = -(J : V →L[ℝ] V))
    (pilot step : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError step.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore s (fun x ↦ g x p.truth) n w)
  have hc := consistent_of_tight_pilot hp
  have hlin : TendstoInMeasure P (fun n w ↦ rootNError step.estimate p.truth n w - b n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R,hR,hRt⟩ := hp (η/3) hη'
    let c := ε / (2*(‖(J.symm : V →L[ℝ] V)‖+1)*(R+1))
    have hc' : 0 < c := by dsimp [c]; positivity
    obtain ⟨r,hr,_,hu⟩ := RelativeScoreLLN.uniform_score h s (J : V →L[ℝ] V) hmean hc'
    have hn := ((tendstoInMeasure_iff_dist.mp hc) r hr).eventually (Iio_mem_nhds hη')
    filter_upwards [hRt,hn,hu.eventually (Iio_mem_nhds hη'),eventually_gt_atTop (0:ℕ)]
      with n hnR hnnear hnu hnpos
    let A := {w | R < ‖rootNError pilot.estimate p.truth n w‖}
    let B := {w | r ≤ dist (pilot.estimate n w) p.truth}
    let C := {w | ¬ ∀ q∈Metric.closedBall p.truth r,
      ‖empiricalMean s (fun x ↦ g x q) n w -
        empiricalMean s (fun x ↦ g x p.truth) n w + (J : V →L[ℝ] V) (q-p.truth)‖
        ≤ c*‖q-p.truth‖}
    have hsub : {w | ε ≤ ‖(rootNError step.estimate p.truth n w - b n w)-0‖} ⊆ (A ∪ B) ∪ C := by
      intro w hw
      by_contra hh
      have hR' : ‖rootNError pilot.estimate p.truth n w‖ ≤ R :=
        le_of_not_gt fun h ↦ hh (Or.inl (Or.inl h))
      have hq : pilot.estimate n w ∈ Metric.closedBall p.truth r :=
        Metric.mem_closedBall.mpr (le_of_lt (lt_of_not_ge fun h ↦ hh (Or.inl (Or.inr h))))
      have hU : ∀ q∈Metric.closedBall p.truth r,
          ‖empiricalMean s (fun x ↦ g x q) n w -
            empiricalMean s (fun x ↦ g x p.truth) n w + (J : V →L[ℝ] V) (q-p.truth)‖
            ≤ c*‖q-p.truth‖ := not_not.mp fun h ↦ hh (Or.inr h)
      let q := pilot.estimate n w
      let v := empiricalMean s (fun x ↦ g x q) n w -
        empiricalMean s (fun x ↦ g x p.truth) n w + J (q-p.truth)
      have hscale : Real.sqrt (n : ℝ) * (n : ℝ)⁻¹ = (Real.sqrt (n : ℝ))⁻¹ := by
        have hn' : (0 : ℝ) < n := by exact_mod_cast hnpos
        have hs := Real.sq_sqrt hn'.le
        have hpos := Real.sqrt_pos.mpr hn'
        field_simp
        nlinarith
      have heq : rootNError step.estimate p.truth n w - b n w =
          Real.sqrt (n : ℝ) • J.symm v := by
        simp only [rootNError,hstep,b,v,map_add,map_sub,J.symm_apply_apply]
        simp only [empiricalMean, normalizedScore, map_smul, smul_add, smul_sub, smul_smul,hscale]
        dsimp [q]
        abel
      have hb : ‖rootNError step.estimate p.truth n w - b n w‖ ≤
        ‖(J.symm : V →L[ℝ] V)‖ * c * R := by
        rw [heq,norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _)]
        calc
          _ ≤ Real.sqrt (n : ℝ) * (‖(J.symm : V →L[ℝ] V)‖ * (c*‖q-p.truth‖)) :=
            mul_le_mul_of_nonneg_left
              (((J.symm : V →L[ℝ] V).le_opNorm v).trans
                (mul_le_mul_of_nonneg_left (hU q hq) (norm_nonneg _))) (Real.sqrt_nonneg _)
          _ = ‖(J.symm : V →L[ℝ] V)‖ * c * ‖rootNError pilot.estimate p.truth n w‖ := by
            simp [rootNError,norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _),q]
            ring
          _ ≤ _ := mul_le_mul_of_nonneg_left hR' (by positivity)
      have hsmall : ‖(J.symm : V →L[ℝ] V)‖ * c * R < ε := by
        dsimp [c]
        rw [← mul_div_assoc,div_mul_eq_mul_div,div_lt_iff₀ (by positivity)]
        nlinarith [norm_nonneg (J.symm : V →L[ℝ] V),
          mul_nonneg (norm_nonneg (J.symm : V →L[ℝ] V)) hR,
          mul_nonneg hε.le hR,
          mul_nonneg hε.le (norm_nonneg (J.symm : V →L[ℝ] V)),
          mul_nonneg hε.le (mul_nonneg (norm_nonneg (J.symm : V →L[ℝ] V)) hR)]
      exact (not_le_of_gt (hb.trans_lt hsmall)) (by simpa using hw)
    calc
      _ ≤ P ((A ∪ B) ∪ C) := measure_mono hsub
      _ ≤ P A + P B + P C := (measure_union_le _ _).trans
        (add_le_add_left (measure_union_le _ _) _)
      _ < η := by
        have hh := ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnu
        have he : η/3 + η/3 + η/3 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η = η*3 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact hh.trans_le he.le
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((step.measurable_estimate n).sub_const p.truth).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

/-- A random linear operator converging to zero sends a tight sequence
to zero in probability; no independence is required. -/
theorem operator_error_small {A : ℕ → Ω → V →L[ℝ] V} {u : ℕ → Ω → V}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0))
    (hu : BoundedInProbability P u) :
    TendstoInMeasure P (fun n w ↦ A n w (u n w)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hη' : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hu (η/2) hη'
  let c := ε/(R+1)
  have hc : 0<c := by dsimp [c]; positivity
  have hAt := ((tendstoInMeasure_iff_norm.mp hA) c hc).eventually (Iio_mem_nhds hη')
  filter_upwards [hRt,hAt] with n hnR hnA
  have hsub : {w | ε ≤ ‖A n w (u n w)-0‖} ⊆
      {w | R < ‖u n w‖} ∪ {w | c ≤ ‖A n w-0‖} := by
    intro w hw
    by_contra hh
    have hr : ‖u n w‖ ≤ R := le_of_not_gt fun h ↦ hh (Or.inl h)
    have ha : ‖A n w‖ < c := lt_of_not_ge fun h ↦ hh (Or.inr (by simpa using h))
    have hb := (A n w).le_opNorm (u n w)
    have hlt : c*R < ε := by
      dsimp [c]
      rw [div_mul_eq_mul_div,div_lt_iff₀ (by positivity)]
      linarith
    have hstrict := hb.trans_lt ((mul_le_mul ha.le hr (norm_nonneg _) hc.le).trans_lt hlt)
    exact (not_le_of_gt hstrict) (by simpa using hw)
  exact ((measure_mono hsub).trans (measure_union_le _ _)).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hnR hnA)

/-- The scaled score at a tight pilot is tight if its oracle one-step
correction is tight. This is just the correction equation. -/
theorem pilot_score_tight {t : V} {g : X → V → V}
    (s : IIDSample P ν) (J : V ≃L[ℝ] V)
    (pilot oracle : EstimatorSequence Ω V)
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hp : BoundedInProbability P (rootNError pilot.estimate t))
    (ho : BoundedInProbability P (rootNError oracle.estimate t)) :
    BoundedInProbability P
      (fun n w ↦ Real.sqrt (n : ℝ) • empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w) := by
  intro η hη
  have hη' : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hp (η/2) hη'
  obtain ⟨S,hS,hSt⟩ := ho (η/2) hη'
  refine ⟨‖(J : V →L[ℝ] V)‖*(R+S),by positivity,?_⟩
  filter_upwards [hRt,hSt] with n hnR hnS
  have hsub : {w | ‖(J : V →L[ℝ] V)‖*(R+S) <
      ‖Real.sqrt (n : ℝ) • empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w‖} ⊆
      {w | R < ‖rootNError pilot.estimate t n w‖} ∪
      {w | S < ‖rootNError oracle.estimate t n w‖} := by
    intro w hw
    by_contra hh
    have hr : ‖rootNError pilot.estimate t n w‖≤R := le_of_not_gt fun h ↦ hh (Or.inl h)
    have hs : ‖rootNError oracle.estimate t n w‖≤S := le_of_not_gt fun h ↦ hh (Or.inr h)
    have he : Real.sqrt (n : ℝ) • empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w =
        J (rootNError oracle.estimate t n w-rootNError pilot.estimate t n w) := by
      rw [rootNError,rootNError,horacle,← smul_sub]
      rw [show pilot.estimate n w + J.symm (empiricalMean s
        (fun x ↦ g x (pilot.estimate n w)) n w)-t-(pilot.estimate n w-t) =
        J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w) by abel,
        map_smul,J.apply_symm_apply]
    change ‖(J : V →L[ℝ] V)‖*(R+S) < _ at hw
    rw [he] at hw
    exact (not_lt_of_ge (((J : V →L[ℝ] V).le_opNorm _).trans
      (mul_le_mul_of_nonneg_left ((norm_sub_le _ _).trans (by linarith)) (norm_nonneg _)))) hw
  exact ((measure_mono hsub).trans (measure_union_le _ _)).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hnR hnS)

/-- Feasible plug-in one-step transfer from the oracle correction.
The inverse information estimate need only be consistent in operator norm.
The scaled pilot score must be tight; in the smooth route this follows from
the uniform score expansion and root-n tightness of the pilot. -/
theorem plug_in_one_step_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    (s : IIDSample P ν) {t : V} {g : X → V → V}
    (J : V ≃L[ℝ] V) (A : ℕ → Ω → V →L[ℝ] V)
    (pilot oracle step : EstimatorSequence Ω V)
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      A n w (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hA : TendstoInMeasure P (fun n w ↦ A n w-(J.symm : V →L[ℝ] V))
      atTop (fun _ ↦ 0))
    (hu : BoundedInProbability P
      (fun n w ↦ Real.sqrt (n : ℝ) • empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hl : TendstoInDistribution (rootNError oracle.estimate t) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError step.estimate t) atTop Z (fun _ ↦ P) Q := by
  have he := operator_error_small hA hu
  apply limit_of_sub_tendstoInMeasure hl
    (fun n ↦ (((step.measurable_estimate n).sub_const t).const_smul (Real.sqrt (n : ℝ))).aemeasurable)
  convert he using 1
  funext n w
  change Real.sqrt (n : ℝ) • (step.estimate n w-t) -
    Real.sqrt (n : ℝ) • (oracle.estimate n w-t) = _
  rw [hstep,horacle,← smul_sub,map_smul]
  congr 1
  simp only [sub_apply]
  abel

/-- One-step efficiency with a consistent estimated inverse information,
obtained by composing the oracle expansion and the operator perturbation.
The oracle is merely an auxiliary measurable sequence. -/
theorem one_step_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V}
    (h : RelativeScoreLLN.LocalData ν p L g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x,H x ∂ν) = -(J : V →L[ℝ] V))
    (A : ℕ → Ω → V →L[ℝ] V) (pilot oracle step : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      A n w (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hA : TendstoInMeasure P (fun n w ↦ A n w-(J.symm : V →L[ℝ] V))
      atTop (fun _ ↦ 0))
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError step.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  have ho := oracle_one_step_limit s h J hmean pilot oracle hp horacle hCLT
  exact plug_in_one_step_limit s J A pilot oracle step horacle hstep hA
    (pilot_score_tight s J pilot oracle horacle hp (boundedInProbability_of_limit ho)) ho

end Asymptotics.LocalRoot

end
