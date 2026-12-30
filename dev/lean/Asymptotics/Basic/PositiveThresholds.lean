module

public import Asymptotics.Basic.Limit
import Mathlib.MeasureTheory.Measure.TightNormed
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Weak limits from positive thresholds for nonnegative estimators

If a tight sequence has vanishing probability of being negative,
its limiting distribution is determined by the limits of the positive
threshold probabilities. Prokhorov compactness gives existence. A
Portmanteau sandwich gives uniqueness and the positive CDF values.

## Deviations

Continuity is required only at strictly positive thresholds. A mass
at zero is allowed, without assuming convergence of the mass there.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.PositiveThresholds

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ} {G : ℝ → ℝ≥0∞}

theorem mass {Q : Measure ℝ} [IsFiniteMeasure Q] {l : Filter ℝ} [l.IsCountablyGenerated]
    (A : ℝ → Set ℝ) {B : Set ℝ} (ha : ∀ t, MeasurableSet (A t)) (hb : MeasurableSet B)
    (he : ∀ᵐ x ∂Q, ∀ᶠ t in l, x ∈ A t ↔ x ∈ B) :
    Tendsto (fun t ↦ Q (A t)) l (𝓝 (Q B)) := by
  let f (S : Set ℝ) := S.indicator (1 : ℝ → ℝ)
  have ht : Tendsto (fun t ↦ ∫ x, f (A t) x ∂Q) l (𝓝 (∫ x, f B x ∂Q)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun _ ↦ (1:ℝ))
      (.of_forall fun t ↦ (measurable_const.indicator (ha t)).aestronglyMeasurable)
      (.of_forall fun t ↦ ae_of_all _ fun x ↦ ?_) (integrable_const _) ?_
    · by_cases hx : x ∈ A t <;> simp [f,hx]
    filter_upwards [he] with x hx
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hx] with t ht
    by_cases h : x ∈ B <;> simp [f,ht,h]
  simp only [f,integral_indicator_one hb,integral_indicator_one (ha _),measureReal_def] at ht
  simpa only [ENNReal.ofReal_toReal (measure_ne_top _ _)] using ENNReal.tendsto_ofReal ht

theorem ici {Q : Measure ℝ} [IsFiniteMeasure Q] (ha : ∀ x, Q {x} = 0) :
    Continuous (fun x ↦ Q (Ici x)) := by
  refine continuous_iff_continuousAt.mpr fun y ↦ mass Ici (fun _ ↦ measurableSet_Ici)
    measurableSet_Ici ?_
  have he : ∀ᵐ x ∂Q, x ≠ y := by simpa [ae_iff] using ha y
  filter_upwards [he] with x hx
  rcases hx.lt_or_gt with h|h
  · filter_upwards [lt_mem_nhds h] with t ht
    exact iff_of_false (not_le.mpr ht) (not_le.mpr h)
  filter_upwards [gt_mem_nhds h] with t ht
  exact iff_of_true (le_of_lt ht) h.le

theorem right_zero (Q : Measure ℝ) [IsFiniteMeasure Q] :
    Tendsto (fun t ↦ Q (Iic t)) (𝓝[>] 0) (𝓝 (Q (Iic 0))) := by
  refine mass Iic (fun _ ↦ measurableSet_Iic) measurableSet_Iic (ae_of_all _ fun x ↦ ?_)
  rcases le_or_gt x 0 with h|h
  · filter_upwards [self_mem_nhdsWithin] with t ht
    exact iff_of_true (h.trans (le_of_lt ht)) h
  filter_upwards [mem_nhdsWithin_of_mem_nhds (gt_mem_nhds h)] with t ht
  exact iff_of_false (not_le.mpr ht) (not_le.mpr h)

def law (P : Measure Ω) [IsProbabilityMeasure P] (X : ℕ → Ω → ℝ)
    (hm : ∀ n, AEMeasurable (X n) P) (n : ℕ) : ProbabilityMeasure ℝ :=
  ⟨P.map (X n),(Measure.isProbabilityMeasure_map_iff (hm n)).mpr inferInstance⟩

theorem tight (hm : ∀ n, AEMeasurable (X n) P) (ht : BoundedInProbability P X) :
    IsCompact (closure (range (law P X hm))) := by
  let μ := law P X hm
  have hT : IsTightMeasureSet (range (fun n ↦ (μ n : Measure ℝ))) := by
    apply isTightMeasureSet_range_of_tendsto_limsup_measure_norm_gt
    rw [tendsto_order]
    refine ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
    intro η hη
    obtain ⟨e,he,hlt⟩ := exists_between hη
    obtain ⟨R,_,hR⟩ := ht e he
    filter_upwards [eventually_ge_atTop R] with r hr
    refine (limsup_le_of_le (a := e) (by isBoundedDefault) ?_).trans_lt hlt
    filter_upwards [hR] with n hn
    change (P.map (X n)) {x | r < ‖x‖} ≤ e
    rw [Measure.map_apply_of_aemeasurable (hm n)
      (isOpen_lt continuous_const continuous_norm).measurableSet]
    exact (measure_mono fun w hw ↦ hr.trans_lt hw).trans hn.le
  apply isCompact_closure_of_isTightMeasureSet
  convert hT using 1
  ext x
  constructor
  · rintro ⟨u,⟨n,rfl⟩,rfl⟩
    exact ⟨n,rfl⟩
  · rintro ⟨n,rfl⟩
    exact ⟨μ n,⟨n,rfl⟩,rfl⟩

def Values (G : ℝ → ℝ≥0∞) (Q : Measure ℝ) :=
  Q (Iio 0) = 0 ∧ ∀ t > (0:ℝ), Q (Iic t) = G t

theorem unique {Q R : ProbabilityMeasure ℝ}
    (hq : Values G Q) (hr : Values G R) : Q = R := by
  apply Subtype.ext
  refine Measure.ext_of_Iic (Q : Measure ℝ) (R : Measure ℝ) ?_
  intro t
  rcases lt_trichotomy t 0 with h|rfl|h
  · exact (measure_mono_null (Iic_subset_Iio.mpr h) hq.1).trans
      (measure_mono_null (Iic_subset_Iio.mpr h) hr.1).symm
  · refine tendsto_nhds_unique_of_eventuallyEq (right_zero Q) (right_zero R) ?_
    filter_upwards [self_mem_nhdsWithin] with u hu
    exact (hq.2 _ hu).trans (hr.2 _ hu).symm
  exact (hq.2 t h).trans (hr.2 t h).symm

theorem values (hm : ∀ n, AEMeasurable (X n) P)
    (hn : Tendsto (fun n ↦ P {ω | X n ω < 0}) atTop (𝓝 0))
    (hg : ContinuousOn G (Ioi 0))
    (hp : ∀ t > (0 : ℝ), Tendsto (fun n ↦ P {ω | X n ω ≤ t}) atTop (𝓝 (G t)))
    {Q : ProbabilityMeasure ℝ} (hq : MapClusterPt Q atTop (law P X hm)) : Values G Q := by
  let l := 𝓝 Q ⊓ map (law P X hm) atTop
  have : NeBot l := hq
  have h : Tendsto id l (𝓝 Q) := tendsto_id.mono_left inf_le_left
  have hu : Tendsto (fun μ : ProbabilityMeasure ℝ ↦ (μ : Measure ℝ) (Iio 0)) l (𝓝 0) := by
    apply Tendsto.mono_left _ (show l ≤ map (law P X hm) atTop from inf_le_right)
    rw [tendsto_map'_iff]
    refine hn.congr (fun n ↦ ?_)
    exact (Measure.map_apply_of_aemeasurable (hm n) measurableSet_Iio).symm
  have ht (t : ℝ) (ht : 0 < t) :
      Tendsto (fun μ : ProbabilityMeasure ℝ ↦ (μ : Measure ℝ) (Iic t)) l (𝓝 (G t)) := by
    apply Tendsto.mono_left _ (show l ≤ map (law P X hm) atTop from inf_le_right)
    rw [tendsto_map'_iff]
    refine (hp _ ht).congr (fun n ↦ ?_)
    exact (Measure.map_apply_of_aemeasurable (hm n) measurableSet_Iic).symm
  constructor
  · exact le_zero_iff.mp ((ProbabilityMeasure.le_liminf_measure_open_of_tendsto h
      (isOpen_Iio (a := (0 : ℝ)))).trans_eq hu.liminf_eq)
  intro t hpos
  apply le_antisymm
  · have hc := (hg.continuousAt (Ioi_mem_nhds hpos)).continuousWithinAt (s := Ioi t)
    apply ge_of_tendsto hc
    filter_upwards [self_mem_nhdsWithin] with u hu
    have h₁ : t < u := hu
    refine (measure_mono (Iic_subset_Iio.mpr h₁)).trans ?_
    refine (ProbabilityMeasure.le_liminf_measure_open_of_tendsto h isOpen_Iio).trans ?_
    rw [← (ht u (hpos.trans h₁)).liminf_eq]
    exact liminf_le_liminf (.of_forall fun _ ↦ measure_mono Iio_subset_Iic_self)
  · exact (ht t hpos).limsup_eq.symm.le.trans
      (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h isClosed_Iic)

theorem limit (hm : ∀ n, AEMeasurable (X n) P) (ht : BoundedInProbability P X)
    (hn : Tendsto (fun n ↦ P {ω | X n ω < 0}) atTop (𝓝 0))
    (hg : ContinuousOn G (Ioi 0))
    (hp : ∀ t > (0 : ℝ), Tendsto (fun n ↦ P {ω | X n ω ≤ t}) atTop (𝓝 (G t))) :
    ∃ Q : ProbabilityMeasure ℝ, Values G Q ∧
      TendstoInDistribution X atTop id (fun _ ↦ P) (Q : Measure ℝ) := by
  have hc := tight hm ht
  have he : ∀ᶠ n in atTop, law P X hm n ∈ closure (range (law P X hm)) :=
    Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  obtain ⟨Q,_,hq⟩ := hc.exists_mapClusterPt_of_frequently he.frequently
  have hv := values hm hn hg hp hq
  refine ⟨Q,hv,hm,aemeasurable_id,?_⟩
  have hi : (⟨(Q : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ) = Q := by
    apply Subtype.ext
    simp
  rw [hi]
  exact hc.tendsto_nhds_of_unique_mapClusterPt he
    (fun _ _ h ↦ unique (values hm hn hg hp h) hv)

end
end Asymptotics.PositiveThresholds
end
