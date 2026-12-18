module

public import Asymptotics.Families.TukeyAliasStatistic
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyAliasScore
import all Asymptotics.Families.TukeyLambdaBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint shape, likelihood ratio and exact branch law at uniform Tukey truth

## Deviations

This law concerns the two sample gaps, score, fitted shape, twice the
gain over the best uniform interval and the exact selection indicator.
Finer fitted endpoint clearances require a separate score analysis.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (he : 1 ∈ range e) (he' : 2 ∈ range e)

def profileReport (q : ℕ → Ω → V) (n : ℕ) (ω : Ω) : Input × ℝ × ℝ × ℝ :=
  (input (unitSample hσ hl X) n ω, localShape n (q n ω 2), twiceGain hσ hl X e q n ω,
    if q n ω 2 = 1 then 1 else 0)

theorem report_measurable {q : ℕ → Ω → V} (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (profileReport hσ hl X e q n) P := by
  have hs : Measurable (fun ω ↦ q n ω 2) := (PiLp.continuous_apply 2 _ 2).measurable.comp (hm n)
  have hi : Measurable (fun ω ↦ if q n ω 2 = 1 then (1:ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun hs measurable_const) measurable_const measurable_const
  exact ((joint (unitSample hσ hl X)).forall_aemeasurable n).prodMk
    (((measurable_const.mul (measurable_const.sub hs)).aemeasurable).prodMk
      ((twiceGain_measurable hσ hl X e q hm n).prodMk hi.aemeasurable))

include he he' in
theorem profile_limit {q : ℕ → Ω → V} (hm : ∀ n, Measurable (q n)) (hq : successful e X q) :
    TendstoInDistribution (profileReport hσ hl X e q) atTop
      (projected ∘ scaleGaps) (fun _ ↦ P) source := by
  let U := unitSample hσ hl X
  obtain ⟨a, ha, hc⟩ := comparisons hσ hl X e he he'
  unfold successful at hq
  have ht := hc.add hq
  rw [zero_add] at ht
  let G (n : ℕ) (ω : Ω) := Compared e μ (σ/l) (fun i ↦ X.obs i ω) (centered U ω) n
    (normalizedScore U score n ω) (a n) ∧ wins e μ (σ/l) (fun i ↦ X.obs i ω) n (q n ω)
  have hg : Tendsto (fun n ↦ P {ω | ¬ G n ω}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
      (fun _ ↦ bot_le) fun n ↦ ?_
    apply le_trans _ (measure_union_le _ _)
    exact measure_mono fun _ h ↦ not_and_or.mp h
  have hj := joint U
  apply limit_of_successful_sequences hj (report_measurable hσ hl X e hm)
    (projected_measurable.comp_aemeasurable hj.aemeasurable_limit) hg
  filter_upwards [score_ne] with z hz u ω hu hd hx
  let s (j) := q (u j) (ω j) 2
  let v (j) := localShape (u j) (s j)
  let d (j) := twiceGain hσ hl X e q (u j) (ω j)
  let Z (j) := normalizedScore U score (u j) (ω j)
  have hZ : Tendsto Z atTop (𝓝 z.2) := hx.snd_nhds
  have hn := hu.eventually (eventually_gt_atTop 0)
  have hb : ∀ᶠ j in atTop, Comparison (Z j) (a (u j)) (v j) (d j) := by
    filter_upwards [hn] with j h
    unfold d
    rw [twiceGain_eq hσ hl X e q h (hd j).2]
    exact (hd j).1.bound (hd j).2
  have he0 := ha.comp hu
  obtain ⟨hv, hD⟩ := shape_gain hZ he0 hb
  have hi : ∀ᶠ j in atTop, s j = 1 ↔ z.2 ≤ 0 := by
    rcases lt_or_gt_of_ne hz with h|h
    · have hh := hZ.add he0
      rw [add_zero] at hh
      filter_upwards [hb, hn, he0.eventually (gt_mem_nhds info_pos),
        hh.eventually (gt_mem_nhds h)] with j hj hn' he'' hl'
      have hp : 0 < √(u j : ℝ) := by positivity
      exact iff_of_true (sub_eq_zero.mp ((mul_eq_zero.mp (hj.zero he'' hl')).resolve_left
        hp.ne')).symm h.le
    · have hp : 0 < peak z.2 := div_pos (lt_max_of_lt_left h) info_pos
      filter_upwards [hv.eventually (lt_mem_nhds hp)] with j hj
      exact iff_of_false (fun h' ↦ by simp [v, localShape, h'] at hj) h.not_ge
  have hi' : Tendsto (fun j ↦ if s j = 1 then (1:ℝ) else 0) atTop
      (𝓝 (if z.2 ≤ 0 then 1 else 0)) :=
    tendsto_const_nhds.congr' (hi.mono fun j h ↦ by simp only [h])
  exact hx.prodMk_nhds (hv.prodMk_nhds (hD.prodMk_nhds hi'))

include he he' in
/-- A measurable global rule exists in the probability convention. Every
such rule has the same joint limit and exact uniform selection probability. -/
theorem global_profile :
    (∃ q : ℕ → Ω → V, (∀ n, Measurable (q n)) ∧ successful e X q) ∧
    ∀ q : ℕ → Ω → V, (∀ n, Measurable (q n)) → successful e X q →
      TendstoInDistribution (profileReport hσ hl X e q) atTop
        (projected ∘ scaleGaps) (fun _ ↦ P) source ∧
      Tendsto (fun n ↦ P {ω | q n ω 2 = 1}) atTop (𝓝 (1/2)) := by
  constructor
  · obtain ⟨m, hm⟩ := (global_fit hσ hl X e).1
    refine ⟨_, ?_, slice_success X e hm⟩
    have hc : Continuous (slice e (principal μ (σ/l))) :=
      (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).continuous
    exact fun n ↦ hc.measurable.comp (m.measurable_estimate n)
  · exact fun _ hm hq ↦ ⟨profile_limit hσ hl X e he he' hm hq,
      selected_probability hσ hl X e he he' hq⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
