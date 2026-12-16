module

public import Asymptotics.Families.EdgeClockReportCore
public import Asymptotics.Families.EdgeBox

set_option linter.style.header false

/-! # Capturing the infinite winner on compact windows

The limit report consists of the selected join, width, regular coordinate
and the indicator of the hard branch. A single bound on the first depth,
the fitted coordinates and the reciprocal width captures the report on
every sufficiently large window. The reciprocal is zero at zero width,
so the hard branch is retained without a lower bound on its width.

## Deviations

The chosen report must be measurable and the infinite winner unique
almost surely. The compact windows may have more than one maximizing
index, even on the event where all reports coincide.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal

namespace Asymptotics.ThinEdge

local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "W" => (ℕ → ℝ) × E

noncomputable def edgeResult (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (I : ℝ)
    (p : W) : ℝ × ℝ × ℝ × ℝ :=
  (edgeJoin (clock p.1) (a p.1), edgeWidth (a p.1), p.2 0 / I,
    if edgeWidth (a p.1) = 0 then 1 else 0)

noncomputable def limitLaw (I : ℝ) : Measure W :=
  spacingLaw.prod (multivariateGaussian 0 (scalarInfo I))

instance limitLaw_probability (I : ℝ) : IsProbabilityMeasure (limitLaw I) := by
  unfold limitLaw
  infer_instance

variable {L : ℝ → ℝ → ℝ} {c v I : ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

private theorem result_bound (hmeas : Measurable (edgeResult a I))
    {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ B > 0, limitLaw I {p | ¬ (clock p.1 0 ≤ B ∧ |(edgeResult a I p).1| ≤ B ∧
      (edgeResult a I p).2.1 ≤ B ∧ ((edgeResult a I p).2.1)⁻¹ ≤ B ∧
      |(edgeResult a I p).2.2.1| ≤ B)} ≤ ε := by
  let F (n : ℕ) : Set W := {p | ¬ (clock p.1 0 ≤ n ∧ |(edgeResult a I p).1| ≤ n ∧
      (edgeResult a I p).2.1 ≤ n ∧ ((edgeResult a I p).2.1)⁻¹ ≤ n ∧
      |(edgeResult a I p).2.2.1| ≤ n)}
  have hm (n : ℕ) : MeasurableSet (F n) := by
    have h₁ : Measurable (fun p : W ↦ clock p.1 0) := by
      unfold clock
      fun_prop
    exact ((measurableSet_le h₁ measurable_const).inter
      ((measurableSet_le hmeas.fst.norm measurable_const).inter
        ((measurableSet_le hmeas.snd.fst measurable_const).inter
          ((measurableSet_le hmeas.snd.fst.inv measurable_const).inter
            (measurableSet_le hmeas.snd.snd.fst.norm measurable_const))))).compl
  have hanti : Antitone F := by
    intro m n hmn p hp hw
    have hle : (m : ℝ) ≤ n := by exact_mod_cast hmn
    exact hp ⟨hw.1.trans hle, hw.2.1.trans hle, hw.2.2.1.trans hle,
      hw.2.2.2.1.trans hle, hw.2.2.2.2.trans hle⟩
  have hempty : (⋂ n, F n) = ∅ := by
    apply eq_empty_of_forall_notMem
    intro p hp
    have htop : ∀ y : ℝ, ∀ᶠ n : ℕ in atTop, y ≤ n :=
      fun y ↦ tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop y)
    obtain ⟨k, hk⟩ := ((htop (clock p.1 0)).and ((htop |(edgeResult a I p).1|).and
      ((htop (edgeResult a I p).2.1).and ((htop (edgeResult a I p).2.1⁻¹).and
        (htop |(edgeResult a I p).2.2.1|))))).exists
    exact mem_iInter.mp hp k hk
  have ht := tendsto_measure_iInter_atTop (μ := limitLaw I)
    (fun n ↦ (hm n).nullMeasurableSet) hanti ⟨0, measure_ne_top _ _⟩
  rw [hempty, measure_empty] at ht
  obtain ⟨n, hn, hn'⟩ := ((ht.eventually (gt_mem_nhds hε)).and (eventually_gt_atTop 0)).exists
  exact ⟨n, by exact_mod_cast hn', hn.le⟩

theorem Family.limit_window_data (h : Family L c v)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    (hmeas : Measurable (edgeResult a I)) {ε : ℝ≥0∞} (hε : 0 < ε)
    (G : Trials Cube c → W → Prop)
    (hg : ∀ (q : Trials Cube c) (p : W), Monotone (clock p.1) → Tendsto (clock p.1) atTop atTop →
      0 < clock p.1 0 → clock p.1 0 ≤ c * q.R → a p.1 ∈ winners (L v) (clock p.1) →
      (∀ j ∈ winners (L v) (clock p.1), j = a p.1) →
      q.Covers (edgeJoin (clock p.1) (a p.1)) (edgeWidth (a p.1)) (p.2 0 / I) → G q p) :
    ∃ (B₀ : ℝ) (h₀ : 0 < B₀), ∃ δ₀ > 0,
      ∀ {B δ : ℝ} (hB : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ δ₀) (hdB : δ ≤ B),
        let q := boxTrials h.peak (h₀.trans_le hB) hd hdB
        limitLaw I {p | ¬ G q p} ≤ ε := by
  obtain ⟨B₀, h₀, hbound⟩ := result_bound hmeas hε
  refine ⟨B₀, h₀, B₀⁻¹, inv_pos.mpr h₀, ?_⟩
  intro B δ hB hd hd' hdB q
  have hf : QuasiMeasurePreserving Prod.fst (limitLaw I) spacingLaw :=
    Measure.quasiMeasurePreserving_fst
  refine le_trans (measure_mono_ae ?_) hbound
  filter_upwards [hf.ae clock_arrivals.order, hf.ae spacings_pos, hf.ae hw] with p ho hp hwin
  intro hbad hgood
  apply hbad
  have hpos : 0 < clock p.1 0 := by simpa [clock] using hp 0
  have hcap : clock p.1 0 ≤ c * q.R := by
    unfold q
    rw [box_cap]
    exact hgood.1.trans hB
  apply hg q p ho.1 ho.2 hpos hcap hwin.1 hwin.2
  obtain ⟨_, hD, hA, hInv, hr⟩ := hgood
  refine box_covers h.peak (h₀.trans_le hB) hd hdB (hD.trans hB) ?_ (hA.trans hB) (hr.trans hB)
  rcases eq_or_ne (edgeWidth (a p.1)) 0 with hz | hz
  · exact Or.inl hz
  have hA0 : 0 < edgeWidth (a p.1) := by
    cases he : a p.1 with
    | none => exact (hz (by rw [he]; rfl)).elim
    | some x => exact hwin.1.1 x he
  exact Or.inr (hd'.trans ((inv_le_comm₀ h₀ hA0).mpr hInv))

theorem Family.limit_window (h : Family L c v) (hI : 0 < I)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    (hmeas : Measurable (edgeResult a I)) {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ (B₀ : ℝ) (h₀ : 0 < B₀), ∃ δ₀ > 0,
      ∀ {B δ : ℝ} (hB : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ δ₀) (hdB : δ ≤ B),
        let q := boxTrials h.peak (h₀.trans_le hB) hd hdB
        limitLaw I {p | ¬ ∀ t, IsMaxOn (q.arrivalPath h (clock p.1) I p.2).2 univ t →
          q.report ((q.arrivalPath h (clock p.1) I p.2).1, t) = edgeResult a I p} ≤ ε := by
  exact h.limit_window_data hw hmeas hε
    (fun q p ↦ ∀ t, IsMaxOn (q.arrivalPath h (clock p.1) I p.2).2 univ t →
      q.report ((q.arrivalPath h (clock p.1) I p.2).1, t) = edgeResult a I p)
    (fun q p hm ht hp hc hi hu ↦ q.arrival_report h hm ht hp hc hI p.2 hi hu)

end Asymptotics.ThinEdge

end
