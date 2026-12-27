module

public import Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global location MLE at a single fractional FKML endpoint

## Deviations
Issue #114. Scale and both shapes are held at truth. The opposite shape is
in [-1, 0]. The gain refers to the compensated power criterion.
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

omit [IsProbabilityMeasure P] in
private theorem held_drift_null (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) (ε : ℝ) :
    NullMeasurableSet {w | Q n w ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) ∧
      |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| < ε} P := by
  have hcont : ContinuousOn (physical q) (Ioo 0 1) := by
    intro u hu
    exact ((physical_continuousAt (q := q) hu).comp (x := u)
      (continuousAt_const.prodMk_nhds continuousAt_id)).continuousWithinAt
  have he := hcont.measurableEmbedding measurableSet_Ioo (physical_strictMono hq).injOn
  let m := Function.extend (Ioo (0:ℝ) 1 |>.domRestrict (physical q))
    (fun x ↦ x.val) (fun _ ↦ (1:ℝ)/2)
  have mm : Measurable m := he.measurable_extend measurable_subtype_coe measurable_const
  have hfit (z : Chart) (hz : z ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2)) (x : ℝ) :
      fittedProb z x = m (x - z.1.1 + q.1.1) := by
    have h (u) : physical z u = x ↔ physical q u = x - z.1.1 + q.1.1 := by
      unfold physical
      rw [show z.1.2 = q.1.2 from hz.1.2, show z.2.1 = q.2.1 from hz.2.1,
        show z.2.2 = q.2.2 from hz.2.2]
      constructor <;> intro h <;> linarith
    unfold fittedProb
    split
    · rename_i h'
      rw [← (h _).mp h'.choose_spec.2]
      exact (he.injective.extend_apply (fun x ↦ x.val) (fun _ ↦ (1:ℝ)/2)
        ⟨h'.choose,h'.choose_spec.1⟩).symm
    rename_i h'
    symm
    apply Function.extend_apply'
    rintro ⟨u,hu⟩
    exact h' ⟨u,u.property,(h _).mpr hu⟩
  let D := fun w ↦ (∑ i ∈ Finset.range n, (regularPart (orient d q)
    (mark d (m (physical q (s.obs i w) - (Q n w).1.1 + q.1.1))) -
    regularPart (orient d q) (mark d (s.obs i w)))) / (n : ℝ) ^ (orient d q).2.1
  have hD : AEMeasurable D P := by
    have ho (i) := (s.law i).aemeasurable
    have hp := physical_measurable q
    have hg := measurable_gap (orient d q).2.1 (orient d q).2.2
    have hr : Measurable (regularPart (orient d q)) := by
      unfold regularPart FKMLFractionalDensity.score
      fun_prop
    have mk : Measurable (mark d) := by
      unfold mark
      cases d <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    unfold D
    fun_prop
  have heq : {w | Q n w ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) ∧
      |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| < ε} =
      (Q n ⁻¹' holds none (some q.1.2) (some q.2.1) (some q.2.2)) ∩ {w | |D w| < ε} := by
    ext w
    simp only [mem_ofPred_eq, mem_inter_iff, mem_preimage]
    apply and_congr_right
    intro hz
    simp only [driftSum, drift, hfit _ hz, D]
    have hy : (orient d (Q n w)).1.2 = (orient d q).1.2 ∧
        (orient d (Q n w)).2 = (orient d q).2 := by
      have he : (Q n w).1.2 = q.1.2 ∧ (Q n w).2.1 = q.2.1 ∧ (Q n w).2.2 = q.2.2 :=
        ⟨hz.1.2,hz.2.1,hz.2.2⟩
      cases d <;> simp [orient,he.1,he.2.1,he.2.2,Prod.ext_iff]
    have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
    have hd : 0 < unit (orient d q) := div_pos (orient_domain d hq).1 ht0
    have hc : coefficient (orient d q) (orient d (Q n w)) = 1 := by
      have hu : unit (orient d (Q n w)) = unit (orient d q) := by rw [unit,hy.1,hy.2]; rfl
      rw [coefficient,hu,hy.2,div_self hd.ne',one_mul,div_self (sub_pos.mpr (exponent ht).1).ne']
    simp only [hc,one_mul,regularPart,hy.2]
  rw [heq]
  exact ((hm n).nullMeasurable (holds_closed _ _ _ _).measurableSet).inter
    (nullMeasurableSet_lt (by fun_prop) aemeasurable_const)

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

theorem location_small_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    SmallDrift s d q Q := by
  have hr' : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1,by linarith [hr.2]⟩
  have hk : q ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) := by simp [holds,allowed]
  let g := gaps s d q
  rw [SmallDrift, Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq, sub_zero]
  apply highProbability_of_bounded (truth_tight ht (orient_domain d hq).2.2 g)
  intro R hR
  let k := min (1 / 2) (ε / 4 / (1 + R))
  have hk0 : 0 < k := by unfold k; positivity
  have hc : k * (1 + R) ≤ ε / 4 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have h := (remainder_small ht hr' (fromSide s d)).abs
  rw [abs_zero] at h
  let C := fun i : ℕ × Ω ↦ ‖residualAt g i.1 i.2 0‖ ≤ R →
    Q i.1 i.2 ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) ∧
      |driftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1| < ε
  suffices ∀ᶠ i in highProbability P, C i from this.mono fun _ hi hb ↦ (hi hb).2
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds zero_lt_one)) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [C, imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le hme aemeasurable_const).compl.union
      (held_drift_null s d hq ht hm n ε)
  filter_upwards [hf,global_equation s d hq ht hr' hk hf,global_relative_drift s d hq ht hr hf hk0]
    with w hw he hd
  filter_upwards [hw,he,hd] with n hn he' hd' ha hb
  exact ⟨hn.1.2, absorb_drift hε hk0 (min_le_left _ _) hc he'.2 hd'
    (by rwa [Real.norm_eq_abs] at hb) ha⟩

/-- The global location-only MLE has the fractional endpoint law without a
localization, clearance or fitted-score assumption. -/
theorem location_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) :=
  global_peak s d hq ht ⟨hr.1,by linarith [hr.2]⟩ (by simp [holds,allowed]) hm hf
    (location_small_drift s d hq ht hr hm hf)

end Asymptotics.FKMLMixed
