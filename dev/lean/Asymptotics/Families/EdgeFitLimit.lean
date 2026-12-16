module

public import Asymptotics.Families.EdgeFullSample
public import Asymptotics.Families.EdgeClockLaw
public import Asymptotics.Families.EdgeFullWindow
public import Asymptotics.Families.EdgeChoice
public import Asymptotics.Basic.WindowWinner

set_option linter.style.header false

/-! # Joint law of a globally maximizing held-shape fit

Couple the limiting fields on every compact window to one spacing sequence
and an independent normal variable. Two small errors suffice for a closed
set bound on global reports. One controls escape of a sample winner and
the other controls failure to capture the limit winner.

## Deviations

The sample rule may fail to maximize on events of vanishing probability.
The coordinates are standardized at the true half law. The fit report
records exact contact, which cannot be read continuously from small widths.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal

namespace Asymptotics.ThinEdge
open HalfPoissonFiniteLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c v I : ℝ}
  {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Trials.arrival_limit {T : Type*} [MetricSpace T] [CompactSpace T]
    (q : Trials T c) (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hφ : Continuous φ) (hb : BroadExpansion s φ f c I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I)) :
    TendstoInDistribution (q.actual h s hφ) atTop
      (fun p ↦ q.arrivalPath h (clock p.1) I p.2) (fun _ ↦ P) (limitLaw I) := by
  have hw := q.both_limit h s hφ hb hs
  have hm := clockMarks_law h.peak q.pos (augment_cont c q.R (q.mark_cont h))
    (augment_zero h.peak q.pos (q.mark_zero h))
  have hp : HasLaw (Prod.map (clockMarks c (augment c q.R (q.mark h))) id)
      (q.law h I) (limitLaw I) := by
    refine ⟨hm.aemeasurable.prodMap aemeasurable_id, ?_⟩
    unfold limitLaw law
    rw [← Measure.map_prod_map_of_aemeasurable _ _ hm.aemeasurable aemeasurable_id,
      hm.map_eq, Measure.map_id]
  have hl : HasLaw (q.limit I) ((q.law h I).map (q.limit I)) (q.law h I) :=
    ⟨hw.aemeasurable_limit, rfl⟩
  have hc := hl.comp hp
  refine ⟨hw.forall_aemeasurable, hc.aemeasurable, ?_⟩
  convert hw.tendsto using 1
  exact congrArg _ (Subtype.ext hc.map_eq)

theorem edgeResult_meas (ha : Measurable a) (I : ℝ) : Measurable (edgeResult a I) := by
  have hm : Measurable edgeWidth := measurable_trial_iff.mpr measurable_snd
  have hj : Measurable (fun i : Option (ℝ × ℝ) ↦ i.elim (0 : ℝ) Prod.fst) :=
    measurable_trial_iff.mpr measurable_fst
  have hn : MeasurableSet {i : Option (ℝ × ℝ) | i = none} := by
    change MeasurableSet {p : ℝ × ℝ | some p = none}
    simp
  have hd : Measurable (fun w ↦ edgeJoin (clock w) (a w)) := by
    have ht : Measurable (fun w ↦ clock w 0) := by unfold clock; fun_prop
    have he (w : ℕ → ℝ) : edgeJoin (clock w) (a w) =
        if a w = none then clock w 0 else (a w).elim 0 Prod.fst := by
      cases a w <;> simp [edgeJoin]
    simp_rw [he]
    exact Measurable.ite (ha hn) ht (hj.comp ha)
  have ha' := hm.comp ha
  have hi : Measurable (fun w ↦ if edgeWidth (a w) = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun ha' measurable_const) measurable_const measurable_const
  exact (hd.comp measurable_fst).prodMk ((ha'.comp measurable_fst).prodMk
    (Measurable.prodMk (by fun_prop) (hi.comp measurable_fst)))

variable {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}

theorem HeldFit.full_limit (fit : HeldFit s (L v) φ c D A r) (h : Family L c v)
    (hd : RadialLoss (L v) φ c) (hm : StrictMonoOn φ (Ici 0))
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hsel : HardSelection s (L v) φ c) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (fullSample s (L v) φ c D A r) atTop
      (fullResult (L v) a I) (fun _ ↦ P) (limitLaw I) := by
  have ht := fit.tight h hd hb hI hs
  have hmeas := edgeResult_meas ha I
  apply winner_of_windows (fit.full_meas h hd.cont) (h.fullResult_meas hmeas).aemeasurable
  intro ε he F hF
  obtain ⟨e, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp he
  obtain ⟨m, hm₀, d, hd₀, hsam⟩ := fit.capture_data h hd.cont hm ht hsel (ENNReal.ofReal_pos.mp hp)
  obtain ⟨M, hM, u, hu, hlim⟩ := h.full_window hI hw hmeas he
  let B := max m M
  let δ := min d (min u B)
  have hB : 0 < B := hm₀.trans_le (le_max_left ..)
  have hδ : 0 < δ := lt_min hd₀ (lt_min hu hB)
  have hdB : δ ≤ B := (min_le_right ..).trans (min_le_right ..)
  have hx := hsam B (le_max_left ..) δ hδ (min_le_left ..) hB hdB
  have hz := hlim (B := B) (δ := δ) (le_max_right ..) hδ
    ((min_le_right ..).trans (min_le_left ..)) hdB
  let q := boxTrials h.peak hB hδ hdB
  have hp := (q.arrival_limit h s hd.cont hb hs).continuous_comp
    (continuous_id.prodMk continuous_snd)
  exact compact_winner_bound q.fullReport_cont hp
    (hx.mono fun _ hh ↦ hh.trans hle.le) hz F hF

theorem HeldFit.limit (fit : HeldFit s (L v) φ c D A r) (h : Family L c v)
    (hd : RadialLoss (L v) φ c) (hm : StrictMonoOn φ (Ici 0))
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hsel : HardSelection s (L v) φ c) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (fitReport D A r) atTop (edgeResult a I) (fun _ ↦ P) (limitLaw I) := by
  exact (fit.full_limit h hd hm hb hI hs hsel ha hw).continuous_comp continuous_fst

end Asymptotics.ThinEdge
