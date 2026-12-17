module

public import Asymptotics.Families.NIGCauchyIndependent
public import Asymptotics.Families.NIGCauchySum
public import Asymptotics.Families.NIGCauchyRegular
public import Asymptotics.Families.NIGCauchyReport
public import Asymptotics.Families.NIGCauchyTransport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Simultaneous Cauchy row events

A countable family of events controls both maximizing choices, the signed
sample average and the relative regular likelihood remainder. The events
are indexed by accuracy, with a separate neighborhood for each tolerance.

## Deviations

The conclusions concern paths along which every fixed accuracy is
eventually achieved. They do not require convergence along the full
sequence almost surely.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy
open Face (highProbability highProbability_iff)

theorem lift_event {A : ℕ × BhattRace.Path → Prop}
    (h : ∀ᶠ i in highProbability BhattRace.law, A i) :
    ∀ᶠ i in highProbability R, A (i.1, i.2.1) := by
  rw [highProbability_iff] at h ⊢
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) fun n ↦ ?_
  have hp : MeasurePreserving Prod.fst R BhattRace.law := measurePreserving_fst
  exact (Measure.le_map_apply hp.measurable.aemeasurable {p | ¬ A (n,p)}).trans_eq
    (congrArg (fun μ : Measure BhattRace.Path ↦ μ {p | ¬ A (n,p)}) hp.map_eq)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (cauchyMeasure 0 1)} {U : Submodule ℝ V} {held : Bool}
  {f b : ℕ → Ω → Param} {W : ℕ → Z → Param × Param}

theorem Coupled.events (h : Coupled s (fun n ω ↦ (f n ω, b n ω)) W)
    (hf : ∀ᶠ i in highProbability P, Wins s U held false i.1 i.2 (f i.1 i.2))
    (hb : ∀ᶠ i in highProbability P, Wins s U held true i.1 i.2 (b i.1 i.2)) :
    ∃ D : ℕ → ℕ × Z → Prop, (∀ k, ∀ᶠ i in highProbability R, D k i) ∧
      ∀ (w : Z) (N : ℕ → ℕ), (∀ k, ∀ᶠ j in atTop, D k (N j, w)) →
        (∀ᶠ j in atTop, Win (obs (N j) w.1) U held false (W (N j) w).1 ∧
          Win (obs (N j) w.1) U held true (W (N j) w).2) ∧
        Tendsto (fun j ↦ W (N j) w) atTop (𝓝 (truth, truth)) ∧
        Tendsto (fun j ↦ mean (obs (N j) w.1)) atTop (𝓝 (signedSum w.1)) ∧
        (∀ ε : ℝ, 0 < ε → ∃ r > 0, ∀ᶠ j in atTop, ∀ v : V, ‖v - center‖ ≤ r →
          |regGain (obs (N j) w.1) v + Face.criterion J (bulk (N j) w.1)
            (√(N j : ℝ) • (v - center))| ≤ ε * ‖√(N j : ℝ) • (v - center)‖ ^ 2) := by
  let e (k : ℕ) := 1 / ((k:ℝ) + 1)
  have he (k) : 0 < e k := by unfold e; positivity
  have small {ε : ℝ} (hε : 0 < ε) : ∃ k, e k < ε :=
    ((show Tendsto e atTop (𝓝 0) from tendsto_one_div_add_atTop_nhds_zero_nat).eventually
      (gt_mem_nhds hε)).exists
  choose r hr hreg using fun k ↦ relative s (he k)
  have hm (k : ℕ) : ∀ᶠ i in highProbability BhattRace.law,
      dist (mean (obs i.1 i.2)) (signedSum i.2) < e k := by
    rw [highProbability_iff]
    simp only [not_lt]
    exact tendstoInMeasure_iff_dist.mp mean_limit _ (he k)
  let D (k : ℕ) (i : ℕ × Z) :=
    (Win (obs i.1 i.2.1) U held false (W i.1 i.2).1 ∧
      Win (obs i.1 i.2.1) U held true (W i.1 i.2).2) ∧
    dist (W i.1 i.2) (truth,truth) < e k ∧
    dist (mean (obs i.1 i.2.1)) (signedSum i.2.1) < e k ∧
    ∀ v : V, ‖v - center‖ ≤ r k →
      |regGain (obs i.1 i.2.1) v + Face.criterion J (bulk i.1 i.2.1)
        (√(i.1:ℝ) • (v - center))| ≤ e k * ‖√(i.1:ℝ) • (v - center)‖ ^ 2
  refine ⟨D, fun k ↦ ?_, fun w N hw ↦ ?_⟩
  · exact (h.win hf hb).and ((Metric.tendsto_nhds.mp (h.consistent hf hb) _ (he k)).and
      ((lift_event (hm k)).and (lift_event (hreg k))))
  refine ⟨(hw 0).mono fun _ hj ↦ hj.1, Metric.tendsto_nhds.mpr ?_,
    Metric.tendsto_nhds.mpr ?_, ?_⟩
  · intro ε hε
    obtain ⟨k,hk⟩ := small hε
    exact (hw k).mono fun _ hj ↦ hj.2.1.trans hk
  · intro ε hε
    obtain ⟨k,hk⟩ := small hε
    exact (hw k).mono fun _ hj ↦ hj.2.2.1.trans hk
  · intro ε hε
    obtain ⟨k,hk⟩ := small hε
    refine ⟨r k, hr k, ?_⟩
    filter_upwards [hw k] with j hj v hv
    exact (hj.2.2.2 v hv).trans (mul_le_mul_of_nonneg_right hk.le (sq_nonneg _))

end Asymptotics.NIGCauchy
