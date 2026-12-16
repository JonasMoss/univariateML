module

public import Asymptotics.Families.EdgeMomentGraph
public import Asymptotics.Families.EdgeMomentCapture
public import Asymptotics.Families.EdgeMomentWindow

set_option linter.style.header false

/-! # Global maximization with a vanishing scale coordinate

A fit on a scale graph through truth inherits tightness from unrestricted
competitive trials. On compact windows the scale coordinate vanishes for
every edge trial. Closed comparisons then remove the Gaussian term from
both the optimizer and its gain.

## Deviations

The uniform window bound and exact exclusion of small positive widths
are hypotheses. Global maximization is required with probability tending
to one. No uniqueness is imposed on sample maximizers.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c H v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {b : ℕ → ℝ → ℝ → ℝ} {e : ℕ → ℝ}

theorem MomentFit.tight (fit : MomentFit s (L v) φ c b D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hz : ∀ n, b n 0 0 = 1) : FitTight P D A r := by
  refine h.held_rate s (hd.consistent s) hb hI hs fit.meas ?_
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds fit.exact
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [sample_pos s] with ω hx
  intro hno he
  apply hno
  refine ⟨he.1, ?_⟩
  have had : Admissible (depths s c n ω) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg _)) (hx i).le⟩
  have hm (i : Fin n) : max (s.obs i ω) 0 = s.obs i ω := max_eq_left (hx i).le
  simpa [heldGain, sampleGain, broadGain, hm, h.zero _ h.shape] using
    he.2.2 0 0 0 had (by simp [hz])

omit [IsProbabilityMeasure P] in
theorem MomentFit.full_meas (fit : MomentFit s (L v) φ c b D A r)
    (h : Family L c v) (hφ : Continuous φ) (n : ℕ) :
    AEMeasurable (fullSample s (L v) φ c D A r n) P := by
  have hD := (fit.meas n).fst
  have hA := (fit.meas n).snd.fst
  have hr := (fit.meas n).snd.snd
  have hx (i : Fin n) := (s.law i).aemeasurable
  have hm := h.cont.measurable
  have hp := hφ.measurable
  have hi : Measurable (fun x : ℝ ↦ if x = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_singleton 0) measurable_const measurable_const
  refine (hD.prodMk (hA.prodMk (hr.prodMk (hi.comp_aemeasurable hA)))).prodMk
    (AEMeasurable.prodMk ?_ ?_)
  · exact AEMeasurable.iInf (fun i : Fin n ↦ aemeasurable_const.mul (hx i))
  unfold heldGain sampleGain broadGain
  fun_prop

theorem MomentFit.full_limit (fit : MomentFit s (L v) φ c b D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hz : ∀ n, b n 0 0 = 1) (hsel : MomentSelection s (L v) φ c b)
    (he : Tendsto e atTop (𝓝 0)) (hb' : SmallScale b e)
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)} (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (fullSample s (L v) φ c D A r) atTop
      (momentResult (L v) a) (fun _ ↦ P) (limitLaw I) := by
  have ht := fit.tight h hd hb hI hs hz
  have hmeas := edgeResult_meas ha I
  apply winner_of_windows (fit.full_meas h hd.cont) (h.momentResult_meas hmeas).aemeasurable
  intro ε hε F hF
  obtain ⟨p, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp hε
  obtain ⟨m, hm₀, d, hd₀, hsam⟩ := fit.capture_data h hd.cont ht hsel hb' (ENNReal.ofReal_pos.mp hp)
  obtain ⟨M, hM, u, hu, hlim⟩ := h.moment_window hw hmeas hε
  let B := max m M
  let δ := min d (min u B)
  have hB : 0 < B := hm₀.trans_le (le_max_left ..)
  have hδ : 0 < δ := lt_min hd₀ (lt_min hu hB)
  have hdB : δ ≤ B := (min_le_right ..).trans (min_le_right ..)
  have hx := hsam B (le_max_left ..) δ hδ (min_le_left ..) hB hdB
  have hz' := hlim (B := B) (δ := δ) (le_max_right ..) hδ
    ((min_le_right ..).trans (min_le_left ..)) hdB
  let q := boxTrials h.peak hB hδ hdB
  have hsmall : TendstoInMeasure P (fun n _ ↦ e n) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ he)
  have hp' := (q.arrival_limit h s hd.cont hb hs).prodMk_of_tendstoInMeasure_const _ _ _
    hsmall (fun _ ↦ aemeasurable_const)
  exact closed_window_bound q.momentWin_closed
    (q.fullReport_cont.comp (continuous_fst.fst.prodMk continuous_snd)) hp'
    (hx.mono fun _ hh ↦ hh.trans hle.le) hz' F hF

end Asymptotics.ThinEdge
