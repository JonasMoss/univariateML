module

public import Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.General
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Edge.Poisson
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global location MLE at a single fractional FKML endpoint

## Deviations
Issue #114. Scale and both shapes are held at truth. The opposite shape is
in [-1, 1/2). The gain refers to the compensated power criterion.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {q : Chart} {Q : ℕ → Ω → Chart}

theorem truth_tight (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (s : IIDSample P (gapLaw t r)) :
    BoundedInProbability P (fun n w ↦ residualAt s n w 0) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have he := gap_edge ht' hr
  have ha := exponent ht
  let Z := fun w ↦ poissonScoreLimit (1 / t) w 0
  have hm : Measurable Z := measurable_poissonScoreLimit _ _
  let ν := (poissonLaw (1 / t)).map Z
  let : IsProbabilityMeasure ν :=
    (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr inferInstance
  apply boundedInProbability_of_limit (Q := ν) (Z := id)
  apply Threshold.distribution_of_tails
  · intro n
    have ho (i) := (s.law i).aemeasurable
    unfold residualAt Edge.score
    fun_prop
  intro u
  have hlim := fractional_crossing he (gap_density ht' hr) ha.1 ha.2 s 0 u
  have hν : ν.real (Ioi u) = (poissonLaw (1 / t)).real (poissonThresholdCrossing (1 / t) 0 u) := by
    unfold Measure.real ν
    rw [Measure.map_apply hm measurableSet_Ioi]
    apply congrArg ENNReal.toReal
    apply measure_congr
    filter_upwards [poisson_location_support (one_div_pos.mpr ht'.1)] with w hw
    have hf : poissonFeasible (1 / t) w 0 := by
      intro j i _
      simpa using (Nat.cast_nonneg j).trans_lt (hw j i).1
    simp only [poissonThresholdCrossing, mem_ofPred_eq, hf, not_true_eq_false, false_or]; rfl
  rw [hν]
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply congrArg ENNReal.toReal
  apply measure_congr
  have hobs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff
      (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr (gap_pos_ae ht'.1 hr)
  filter_upwards [hobs] with w hw
  have hf : feasible (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) 0 :=
    fun i _ ↦ by simpa using mul_pos (scale_pos he hn) (hw i)
  simp only [hf, not_true_eq_false, false_or]; rfl

private theorem regular_measurable : Measurable (fun x : Chart × ℝ ↦ regularPart x.1 x.2) := by
  have hop : Measurable (fun x : Chart × ℝ ↦ FKMLWindows.opposite x.1.2.2 x.2) := by
    unfold FKMLWindows.opposite
    apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) <;> fun_prop
  unfold regularPart FKMLFractionalDensity.score gap
  fun_prop

omit [IsProbabilityMeasure P] in
theorem drift_null (s : IIDSample P unitLaw) (d : Bool) (q : Chart)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) (ε : ℝ) :
    NullMeasurableSet {w | Q n w ∈ domain ∧
      |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| < ε} P := by
  let K := domain ×ˢ Ioo (0 : ℝ) 1
  have hd : MeasurableSet domain := by
    simp only [domain,ofPred_and]
    apply MeasurableSet.inter (measurableSet_lt measurable_const (by fun_prop))
    exact (measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc)
  let F := fun z : Chart × ℝ ↦ (z.1,physical z.1 z.2)
  have hc : ContinuousOn F K := fun z hz ↦
    (show ContinuousAt F z from continuousAt_fst.prodMk_nhds
      (physical_continuousAt (q := z.1) hz.2)).continuousWithinAt
  have hinj : InjOn F K := by
    rintro ⟨a,u⟩ ha ⟨b,v⟩ hb h
    have he : a = b := congrArg Prod.fst h
    subst b
    exact Prod.ext rfl ((physical_strictMono ha.1).injOn ha.2 hb.2 (congrArg Prod.snd h))
  have he := hc.measurableEmbedding (hd.prod measurableSet_Ioo) hinj
  let m := Function.extend (K.domRestrict F) (fun z ↦ z.val.2) (fun _ ↦ (1 : ℝ)/2)
  have mm : Measurable m := he.measurable_extend
    (measurable_snd.comp measurable_subtype_coe) measurable_const
  have hfit (z : Chart) (hz : z ∈ domain) (x : ℝ) : fittedProb z x = m (z,x) := by
    unfold fittedProb
    split
    · rename_i h
      conv_rhs => rw [← h.choose_spec.2]
      exact (he.injective.extend_apply (fun z ↦ z.val.2) (fun _ ↦ (1 : ℝ)/2)
        ⟨(z,h.choose),hz,h.choose_spec.1⟩).symm
    rename_i h
    symm
    apply Function.extend_apply'
    rintro ⟨⟨⟨a,u⟩,ha⟩,hu⟩
    have he' : a = z := congrArg Prod.fst hu
    subst a
    exact h ⟨u,ha.2,congrArg Prod.snd hu⟩
  let D := fun w ↦ (∑ i ∈ Finset.range n, drift (orient d q) (orient d (Q n w))
    (mark d (s.obs i w)) (mark d (m (Q n w,physical q (s.obs i w))))) /
      (n : ℝ) ^ (orient d q).2.1
  have hD : AEMeasurable D P := by
    have ho (i) := (s.law i).aemeasurable
    have hp := physical_measurable q
    have hr := regular_measurable
    have hcoef : Measurable (coefficient (orient d q)) := by
      unfold coefficient unit
      fun_prop
    have mk : Measurable (mark d) := by
      unfold mark
      cases d <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    have hm' : Measurable (orient d) := by
      unfold orient
      cases d <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    unfold D drift
    apply AEMeasurable.div_const
    refine Finset.aemeasurable_fun_sum _ fun i _ ↦ ?_
    apply AEMeasurable.sub
    · apply AEMeasurable.mul
      · exact hcoef.comp_aemeasurable (hm'.comp_aemeasurable (hm n))
      have hpair := (hm n).prodMk (hp.comp_aemeasurable (ho i))
      have hu := mk.comp_aemeasurable (mm.comp_aemeasurable hpair)
      have hh := hr.comp_aemeasurable ((hm'.comp_aemeasurable (hm n)).prodMk hu)
      exact hh
    have hh := hr.comp_aemeasurable ((aemeasurable_const (b := orient d q)).prodMk
      (mk.comp_aemeasurable (ho i)))
    exact hh
  have heq : {w | Q n w ∈ domain ∧ |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| < ε} =
      (Q n ⁻¹' domain) ∩ {w | |D w| < ε} := by
    ext w
    simp only [mem_ofPred_eq, mem_inter_iff, mem_preimage]
    apply and_congr_right
    intro hz
    simp only [driftSum, hfit _ hz,D]
  rw [heq]
  exact ((hm n).nullMeasurable hd).inter (nullMeasurableSet_lt (by fun_prop) aemeasurable_const)

private theorem absorb_drift {D F B E R ε k : ℝ} (hε : 0 < ε) (hk : 0 < k)
    (hk' : k ≤ 1 / 2) (hc : k * (1 + R) ≤ ε / 4)
    (he : F + E + D = 0) (hd : |D| ≤ k * |F - B|) (hb : |B| ≤ R) (ha : |E| < 1) :
    |D| < ε := by
  have hf : |F| ≤ |E| + |D| := by
    rw [show F = -(E + D) by linarith, abs_neg]
    exact abs_add_le _ _
  have h := hd.trans (mul_le_mul_of_nonneg_left (abs_sub F B) hk.le)
  nlinarith [mul_le_mul_of_nonneg_left
    (show |F| + |B| ≤ 1 + R + |D| by linarith) hk.le, abs_nonneg D]

private theorem small_negative {D F B E R ε k : ℝ} (hk : 0 < k)
    (hk' : k ≤ 1 / 2) (hc : k * (1 + R) ≤ ε / 4)
    (he : F + E + D = 0) (hd : D ≤ k * |F - B|) (hb : |B| ≤ R) (ha : |E| < ε / 4)
    (hf : F ≤ 0) : |F| < ε := by
  have h := hd.trans (mul_le_mul_of_nonneg_left (abs_sub F B) hk.le)
  rw [abs_of_nonpos hf] at h ⊢
  nlinarith [le_abs_self E, mul_le_mul_of_nonneg_left hb hk.le]

/-- Bounding the fit above only needs an upper bound on the drift. Take the
larger of the fitted shift and the pole root. Its pole score is nonpositive,
and the fitted equation bounds that score from below. -/
private theorem upper_tight (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    BoundedInProbability P (fun n w ↦ max (scaledShift d q Q n w)
      (oracle ht hr (gaps s d q) n w)) := by
  let g := gaps s d q
  let Y := fun n w ↦ max (scaledShift d q Q n w) (oracle ht hr g n w)
  have hy (n) : AEMeasurable (Y n) P := (shift_measurable d q hm n).max
    (ae_poleFit _ _ g n)
  have hr' := (orient_domain d hq).2.2
  have hk : q ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) := by simp [holds,allowed]
  suffices hpeak : PeakLaw g Y (central s d q) by
    unfold PeakLaw at hpeak
    exact boundedInProbability_of_limit (hpeak.continuous_comp continuous_fst.fst)
  refine transfer ht hr' _ _ ?_ hy ?_
  · intro m v
    have h := moments ht hr
    exact record_score (fromSide s d) (gaps s d q) (measurable_gap (orient d q).2.1
      (orient d q).2.2) (by cases d <;> intros <;> rfl) ht hr' h.measurable_score
      h.memLp (h.clt _) v
  intro ε hε
  apply highProbability_of_bounded (truth_tight ht hr' g)
  intro R hR
  let k := min (1 / 2) (ε / 4 / (1 + R))
  have hk0 : 0 < k := by unfold k; positivity
  have hc : k * (1 + R) ≤ ε / 4 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have h := (remainder_small ht hr (fromSide s d)).abs
  rw [abs_zero] at h
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds (show 0 < ε / 4 by positivity))) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le hme aemeasurable_const).compl.union
      (accurate_null g (hy n) n ε)
  filter_upwards [global_equation s d hq ht hr hk hf,global_signed_drift s d hq ht hr hf hk0 hR]
    with w he hd
  filter_upwards [he,hd,eventually_gt_atTop 0] with n he' hd' hn ha hb
  obtain ⟨ho,hz⟩ := poleFit_spec ⟨by linarith [ht.1],ht.2⟩ hr' g hn w
  change residualAt g n w (oracle ht hr g n w) = 0 at hz
  change Accurate g n w (max (scaledShift d q Q n w) (oracle ht hr g n w)) ε
  rcases le_total (scaledShift d q Q n w) (oracle ht hr g n w) with hl|hl
  · rw [max_eq_right hl]
    exact ⟨ho, by change |residualAt g n w _| < ε; rw [hz,abs_zero]; exact hε⟩
  rw [max_eq_left hl]
  have hf' : residualAt g n w (scaledShift d q Q n w) ≤ 0 := by
    apply le_trans _ hz.le
    unfold residualAt Edge.score
    refine sub_le_sub (mul_le_mul_of_nonneg_left ?_ (sub_pos.mpr (exponent ht).1).le) le_rfl
    exact Finset.sum_le_sum fun i hi ↦ inv_anti₀ (ho i (Finset.mem_range.mp hi)) (by gcongr)
  have hd'' := hd' 1 (.inl rfl) (.inl rfl)
  rw [one_mul] at hd''
  rw [Real.norm_eq_abs] at hb
  exact ⟨he'.1,small_negative hk0 (min_le_left _ _) hc he'.2 hd'' hb ha hf'⟩

theorem location_small_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    SmallDrift s d q Q := by
  have hk : q ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) := by simp [holds,allowed]
  let g := gaps s d q
  rw [SmallDrift, Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq, sub_zero]
  apply highProbability_of_bounded (truth_tight ht (orient_domain d hq).2.2 g)
  intro R hR
  apply highProbability_of_bounded (upper_tight s d hq ht hr hm hf)
  intro L hL
  let Y := fun n w ↦ max (scaledShift d q Q n w) (oracle ht hr g n w)
  have hy (n) : AEMeasurable (Y n) P := (shift_measurable d q hm n).max
    (ae_poleFit _ _ g n)
  let k := min (1 / 2) (ε / 4 / (1 + R))
  have hk0 : 0 < k := by unfold k; positivity
  have hc : k * (1 + R) ≤ ε / 4 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have h := (remainder_small ht hr (fromSide s d)).abs
  rw [abs_zero] at h
  let C := fun i : ℕ × Ω ↦ ‖Y i.1 i.2‖ ≤ L → ‖residualAt g i.1 i.2 0‖ ≤ R →
    Q i.1 i.2 ∈ domain ∧
      |driftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1| < ε
  suffices ∀ᶠ i in highProbability P, C i from this.mono fun _ hi hl hb ↦ (hi hl hb).2
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds zero_lt_one)) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [C, imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le (hy n).norm aemeasurable_const).compl.union
    exact (nullMeasurableSet_le hme aemeasurable_const).compl.union
      (drift_null s d q hm n ε)
  filter_upwards [hf,global_equation s d hq ht hr hk hf,global_signed_drift s d hq ht hr hf hk0 hL]
    with w hw he hd
  filter_upwards [hw,he,hd] with n hn he' hd' ha hl hb
  have hL' : scaledShift d q Q n w ≤ L :=
    (le_max_left _ _).trans ((le_abs_self _).trans (by rwa [Real.norm_eq_abs] at hl))
  rw [Real.norm_eq_abs] at hb
  refine ⟨hn.1.1, absorb_drift hε hk0 (min_le_left _ _) hc he'.2 ?_ hb ha⟩
  rw [abs_le]
  constructor
  · linarith [hd' (-1) (.inr rfl) (.inr (.inr hL'))]
  · simpa only [one_mul] using hd' 1 (.inl rfl) (.inl rfl)

/-- The global location-only MLE has the fractional endpoint law without a
localization, clearance or fitted-score assumption. -/
theorem location_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) :=
  global_peak s d hq ht hr (by simp [holds,allowed]) hm hf
    (location_small_drift s d hq ht hr hm hf)

end Asymptotics.FKMLMixed
