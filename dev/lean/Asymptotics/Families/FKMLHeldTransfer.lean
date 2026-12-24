module

public import Asymptotics.Families.FKMLHeldResidual
import all Asymptotics.Families.FKMLJointMixed
import all Asymptotics.Families.FKMLJointAssembly
import all Asymptotics.Families.FKMLJointReportGain
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Transfer from approximate endpoint equations to the shape and gain expansions

A small aggregate score suffices to recover the canonical endpoint roots,
control inverse gaps and remove the fitted endpoints from the shape score.
Use the same approximation to compare the optimized endpoint gains.

## Deviations
Consistency in endpoint coordinates and both approximate score comparisons
are inputs. The gain here keeps shapes fixed at truth.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem report_close (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart}
    (hl : LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hu : LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)) :
    TendstoInMeasure P (fun n w ↦ report t r Q n w - roots s ht hr n w)
      atTop (fun _ ↦ 0) := by
  apply close_of_tests (roots_bound s ht hr)
  intro u v
  have hd := pair_disagreement s ht hr (report t r Q) (by
    intro ε hε
    have l := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl hε
    have a := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hu hε
    simpa only [report, Measure.real, Function.comp_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp (l.and a))) u v
  have he := (ENNReal.tendsto_ofReal hd)
  simp only [Measure.real, ENNReal.ofReal_toReal (measure_ne_top _ _), ENNReal.ofReal_zero] at he
  rw [highProbability_iff]
  refine he.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [← poleFit_tail ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ _ hn,
    ← poleFit_tail ⟨by linarith [hr.1],hr.2⟩ ⟨by linarith [ht.1],ht.2.le⟩ _ hn]
  congr 1
  ext w
  simp only [mem_union,Set.mem_sdiff,mem_inter_iff,mem_preimage,mem_prod,mem_Ioi,mem_ofPred,roots]
  tauto

theorem report_tight (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (hl : LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hu : LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)) :
    BoundedInProbability P (report t r Q) := by
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  have hm' (n : ℕ) : AEMeasurable (report t r Q n) P := by
    have hz := (measurable_toChart t r).comp_aemeasurable (hm n)
    exact (aemeasurable_const.mul hz.fst.fst).prodMk (aemeasurable_const.mul hz.fst.snd)
  apply boundedInProbability_of_limit (approximate_pair s ht hr (report t r Q) hm' ?_)
  intro ε hε
  have l := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl hε
  have u := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hu hε
  simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero] using
    (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp (l.and u))

variable {s : IIDSample P unitLaw} {Y : ℕ → Ω → ℝ}

/-- The centered inverse-clearance sum is negligible even at the edge scale. -/
theorem LooseFits.inverse_residual (hY : LooseFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Tendsto (fun i : ℕ × Ω ↦
      ((∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2) + Y i.1 i.2 / (i.1 : ℝ) ^ t)⁻¹) -
        (i.1 : ℝ) * ∫ x, x⁻¹ ∂gapLaw t r) / (i.1 : ℝ) ^ t)
      (highProbability P) (𝓝 0) := by
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have hy (j : ℕ) (w : Ω) : y.obs j w = gap t r (s.obs j w) := rfl
  have hb : 0 < 1 / t - 1 := sub_pos.mpr (exponent ht).1
  have h : Tendsto (fun i : ℕ × Ω ↦ Edge.score (gapLaw t r) (1 / t) (scale 1 (1 / t) i.1)
      i.1 (fun j ↦ y.obs j i.2) (Y i.1 i.2)) (highProbability P) (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [residual ht hr s y hy hY hε] with i hi
    rw [Real.dist_eq,sub_zero]
    exact hi.2
  have hh := h.div_const (1 / t - 1)
  rw [zero_div] at hh
  refine hh.congr' ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi
  rw [score_identity y hi i.2 (Y i.1 i.2) (fun j ↦ hy j i.2)]
  unfold poleTerm
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  rw [div_right_comm, mul_div_cancel_left₀ _ hb.ne']

/-- The empirical mean of inverse fitted clearances recovers the true inverse moment. -/
theorem LooseFits.inverse_mean (hY : LooseFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2) + Y i.1 i.2 / (i.1 : ℝ) ^ t)⁻¹) /
        (i.1 : ℝ)) (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hrate := (tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp
    ((tendsto_natCast_atTop_atTop (R := ℝ)).comp htend)
  have hl := ((hY.inverse_residual ht hr).mul hrate).add_const (∫ x, x⁻¹ ∂gapLaw t r)
  rw [zero_mul,zero_add] at hl
  refine hl.congr' ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi
  have hn : 0 < (i.1 : ℝ) := by exact_mod_cast hi
  simp only [Function.comp_apply, neg_sub, Real.rpow_sub hn, Real.rpow_one]
  rw [← mul_div_assoc, div_mul_cancel₀ _ (Real.rpow_pos_of_pos hn t).ne', sub_div,
    mul_div_cancel_left₀ _ hn.ne', sub_add_cancel]

open Mixed

private theorem sum_control (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) {H : ℕ → Ω → ℝ}
    (hf : LooseFits t r s (fun n w ↦ (n : ℝ) ^ t * H n w)) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2) ∧
      (∑ j ∈ Finset.range i.1, weight (gap t r (s.obs j i.2)) (H i.1 i.2)) ≤ K * i.1 := by
  let m := ∫ x, x⁻¹ ∂gapLaw t r
  have hm := hf.inverse_mean ht hr
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have hint := Edge.inverse_moment_integrable (gap_edge ht' hr') (gap_density ht' hr') 1
    (by simpa using (one_lt_div ht'.1).mpr ht'.2)
  simp only [pow_one] at hint
  have htrue : Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2))⁻¹) / (i.1 : ℝ))
      (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [y.empiricalMean_highProbability (by fun_prop) hint hε] with i hi
    rw [Real.dist_eq,div_eq_inv_mul]
    exact hi
  obtain ⟨_,_,_,_,_,_,_,_,_,_,hf'⟩ := hf
  refine ⟨2 * (|m|+1),by positivity,?_⟩
  have h : m < |m|+1 := by linarith [le_abs_self m]
  filter_upwards [hf' 1 one_pos, hm.eventually (gt_mem_nhds h),
    htrue.eventually (gt_mem_nhds h),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hi' hd hn
  have hn' : 0 < (i.1:ℝ) := by exact_mod_cast hn
  simp only [mul_div_cancel_left₀ _ (Real.rpow_pos_of_pos hn' t).ne'] at hi hi'
  refine ⟨hi.1,?_⟩
  unfold Mixed.weight
  rw [Finset.sum_add_distrib]
  linarith only [(div_lt_iff₀ hn').mp hi',(div_lt_iff₀ hn').mp hd]

private theorem mixed_small (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hl : LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hu : LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2))
    (hb : MixedBound t r) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ x ∈ Icc (0:ℝ) 1,
      let q := shapePath t r (toChart t r (Q i.1 i.2)) x
      ‖(√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r q (s.obs j i.2)) -
        (√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r ((0,0),q.2)
          (s.obs j i.2))‖ ≤ ε := by
  obtain ⟨C,hC,U,hU,hbound⟩ := hb
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp hU
  let Z := fun n w ↦ toChart t r (Q n w)
  obtain ⟨K,hK,hk⟩ := sum_control ht hr (orientedLeft s) (H:=fun n w ↦ (Z n w).1.1) hl
  obtain ⟨L,hL,hl'⟩ := sum_control hr ht (orientedRight s) (H:=fun n w ↦ (Z n w).1.2) hu
  apply highProbability_of_bounded (report_tight s ht hr hm hl hu)
  intro R hR
  have he := ((Mixed.rate_zero ht.1 K L).add (Mixed.rate_zero hr.1 K L)).const_mul (C*R*(1+K+L))
  rw [zero_add,mul_zero] at he
  filter_upwards [hk,hl',hc.eventually (Metric.ball_mem_nhds _ (lt_min ha zero_lt_one)),
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (he.eventually (gt_mem_nhds hε))] with i hi hj hq hn hi'
  intro hR' x hx
  let q := Z i.1 i.2
  have hq' : dist q (truth t r) < min a 1 := Metric.mem_ball.mp hq
  have hpath := hsub (Metric.mem_ball.mpr ((Mixed.path_dist t r q hx).trans_lt
    (lt_min_iff.mp hq').1))
  have hsmall := (lt_min_iff.mp hq').2.le
  rw [dist_eq_norm] at hsmall
  have h1 : |q.1.1| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  have h2 : |q.1.2| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hR'
  intro z
  refine le_trans (Mixed.estimate (p:=fun j ↦ s.obs j i.2) (f:=fun j ↦ fittedScore t r z
    (s.obs j i.2)) (g:=fun j ↦ fittedScore t r ((0,0),z.2) (s.obs j i.2))
    ht hr hK hL hC (Nat.cast_pos.mpr hn) h1 h2 hi.1 hj.1 hi.2 hj.2 hR'.1 hR'.2 ?_) hi'.le
  intro j hj'
  exact hbound _ hpath _ (hi.1 j hj').2 (hj.1 j hj').2

open Assembly

theorem expansion (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hl : LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hu : LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)) :
    ScoreExpansion s t r Q := by
  have hH := hessian_control s ht hr (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info ht hr)
  intro ε hε
  obtain ⟨δ,hδ,hcontrol⟩ := hH ε hε
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hf : (Frac ×ˢ Frac : Set Pair) ∈ 𝓝 (t,r) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨ht,hr⟩
  obtain ⟨d,hd,hsub⟩ := Metric.mem_nhds_iff.mp hf
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
      (ae_restrict_mem measurableSet_Ioo)
  filter_upwards [mixed_small s ht hr hm hc hl hu (mixed_bound ht hr) ε hε,hcontrol,hp,
    highProbability_atTop P (eventually_gt_atTop 0),
    hc.eventually (Metric.ball_mem_nhds _ (lt_min hd hδ))] with i hmixed hH' hp' hn hq
  intro x hx
  let q := toChart t r (Q i.1 i.2)
  let v := q.2 - (t,r)
  have hc' (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (line t r v y).1 ∈ Frac ∧ (line t r v y).2 ∈ Frac ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r (line t r v y).1 (line t r v y).2 i.1 i.2 u‖ ≤ ε := by
    have hh := (Mixed.path_dist t r q hy).trans_lt (Metric.mem_ball.mp hq)
    rw [Prod.dist_eq] at hh
    have he : dist (line t r v y) (t,r) < min d δ := (le_max_right _ _).trans_lt hh
    have hz := hsub (Metric.mem_ball.mpr (lt_min_iff.mp he).1)
    exact ⟨hz.1,hz.2,hH' _ _ (lt_min_iff.mp he).2⟩
  have hu := Assembly.path_bound s ht0 hr0 (Nat.cast_pos.mpr hn) hε hp' hc' hx
  rw [mul_add,mul_one]
  have hsum := add_le_add (hmixed x hx) hu
  rw [← dist_eq_norm,← dist_eq_norm] at hsum
  rw [← dist_eq_norm]
  exact (dist_triangle _ _ _).trans hsum

private theorem canonical_loss (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    {Y Z : ℕ → Ω → ℝ} (hf : LooseFits t r s Y)
    (hY : BoundedInProbability P Y) (hZ : BoundedInProbability P Z)
    (hz : ∀ n > 0, ∀ w, feasible (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) ∧
      Edge.score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) = 0) :
    Tendsto (fun i ↦ Window.sampleLog 1 (1/t) y (Y i.1 i.2) i.1 i.2 -
      Window.sampleLog 1 (1/t) y (Z i.1 i.2) i.1 i.2) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro e he
  apply highProbability_of_bounded hY
  intro a ha
  apply highProbability_of_bounded hZ
  intro b hb
  filter_upwards [residual ht hr s y hy hf (show 0 < e / (a+b+1) by positivity),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  intro h2 h1
  rw [Real.norm_eq_abs] at h1 h2
  rw [Real.dist_eq,sub_zero]
  have hpos (j : ℕ) (_ : j < i.1) : 0 < y.obs j i.2 := by
    rw [hy]
    exact Path.gap_pos' ht hr (hp j _)
  obtain ⟨hz',hs⟩ := hz i.1 hn i.2
  apply (gain_tangent ht y hn hpos hi hz' hs).trans_lt
  rw [← mul_div_assoc,div_lt_iff₀ (by positivity),mul_comm]
  exact mul_lt_mul_of_pos_left (by linarith [abs_sub (Z i.1 i.2) (Y i.1 i.2)]) he

theorem gain_oracle (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hg : LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)) :
    Tendsto (fun i ↦ fittedGain s t r (fun n w ↦ toChart t r (Q n w)) i.1 i.2 -
      oracleGain s ht hr i.1 i.2) (highProbability P) (𝓝 0) := by
  have hbound := report_tight s ht hr hm hf hg
  obtain ⟨hL,hR⟩ := split_bound hbound
  obtain ⟨hz,hv⟩ := split_bound (roots_bound s ht hr)
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := canonical_loss ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl)
    hp hf hL hz (fun _ hn w ↦ poleFit_spec ⟨by linarith [ht.1],ht.2⟩
      ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) hn w)
  have hr' := canonical_loss hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl)
    hp' hg hR hv (fun _ hn w ↦ poleFit_spec ⟨by linarith [hr.1],hr.2⟩
      ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) hn w)
  have herr : Tendsto (fun i ↦ gainError s t r i.1 i.2
      (toChart t r (Q i.1 i.2)).1.1 (toChart t r (Q i.1 i.2)).1.2)
      (highProbability P) (𝓝 0) := by
    have ha := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hf one_pos
    have hb := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hg one_pos
    rw [Metric.tendsto_nhds]
    intro e he
    apply highProbability_of_bounded hbound
    intro R hR
    filter_upwards [ha,hb,gainError_small s ht hr hR he] with i h1 h2 h3
    intro h4
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff] at h4
    rw [Real.dist_eq,sub_zero]
    exact h3 _ _ h4.1 h4.2 h1 h2
  have hh := herr.add (hl.add hr')
  simp only [zero_add] at hh
  refine hh.congr' (Eventually.of_forall fun i ↦ ?_)
  simp only [fittedGain,oracleGain,gainError,report,scaledReport]
  ring

end Asymptotics.FKMLHeld
