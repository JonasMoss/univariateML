module

public import Asymptotics.Families.EdgeSampleWindow

set_option linter.style.header false

/-! # First depth and gain at the fitted coordinates

Include the first rescaled observation and the objective itself in the
sample report. Tightness of the first depth removes the cap used to make
the hard branch continuous on every window.

## Deviations

The gain is interpreted as a log likelihood ratio on feasible trials only.
The arbitrary value on failure events is immaterial to the weak limit.
-/

@[expose] public section

open MeasureTheory Filter Topology Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}
  {D A r : ℕ → Ω → ℝ} {s : IIDSample P (halfLaw (L v) c)}

noncomputable def fullSample {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ)
    (D A r : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  (fitReport D A r n ω, ⨅ i, depths s c n ω i,
    heldGain l φ c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))

theorem HeldFit.full_meas (fit : HeldFit s (L v) φ c D A r)
    (h : Family L c v) (hφ : Continuous φ) (n : ℕ) :
    AEMeasurable (fullSample s (L v) φ c D A r n) P := by
  have hD := (fit.meas n).fst
  have hA := (fit.meas n).snd.fst
  have hr := (fit.meas n).snd.snd
  have hx (i : Fin n) := (s.law i).aemeasurable
  have hm := h.cont.measurable
  have hp := hφ.measurable
  refine (fit.report_meas n).prodMk (AEMeasurable.prodMk ?_ ?_)
  · exact AEMeasurable.iInf (fun i : Fin n ↦ aemeasurable_const.mul (hx i))
  unfold heldGain sampleGain broadGain
  fun_prop

variable [IsProbabilityMeasure P]

theorem HeldFit.capture_data (fit : HeldFit s (L v) φ c D A r)
    (h : Family L c v) (hφ : Continuous φ) (hm : StrictMonoOn φ (Ici 0))
    (ht : FitTight P D A r) (hsel : HardSelection s (L v) φ c)
    {ε : ℝ} (he : 0 < ε) :
    ∃ B₀ > 0, ∃ δ₀ > 0, ∀ B : ℝ, B₀ ≤ B → ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ →
      ∀ hB : 0 < B, ∀ hdB : δ ≤ B,
      let q := boxTrials h.peak hB hd hdB
      ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t, IsMaxOn (q.actual h s hφ n ω).2 univ t ∧
        (q.report ((q.actual h s hφ n ω).1,t), (q.actual h s hφ n ω).1,
          (q.actual h s hφ n ω).2 t) = fullSample s (L v) φ c D A r n ω} ≤
            ENNReal.ofReal ε := by
  have he' := half_pos he
  obtain ⟨m, hm₀, d, hd₀, hsam⟩ := fit.capture h hφ hm ht hsel he'
  obtain ⟨M, _, hfirst⟩ := h.first_tight s he'
  refine ⟨max m M, hm₀.trans_le (le_max_left ..), d, hd₀, ?_⟩
  intro B hMB δ hd hδ hB hdB q
  obtain ⟨hb,hM⟩ := max_le_iff.mp hMB
  filter_upwards [hsam B hb δ hd hδ hB hdB, hfirst, eventually_gt_atTop 0] with n hn hf hn'
  have hall := (measure_union_le _ _).trans (add_le_add hn hf)
  rw [← ENNReal.ofReal_add he'.le he'.le, add_halves] at hall
  refine le_trans (measure_mono_ae ?_) hall
  filter_upwards [sample_pos s] with ω hx
  intro hno
  apply or_iff_not_imp_right.mpr
  intro hcap
  apply not_exists.mpr
  intro t hwin
  obtain ⟨Y,hY⟩ := (finite_range (depths s c n ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn'⟩⟩)
  have hm' : Y ≤ M := (not_not.mp hcap) Y hY
  have heq : (q.actual h s hφ n ω).1 = ⨅ i, depths s c n ω i := by
    have hy := (capDepth_least s h.peak q.pos n hx).unique (hY.insert (c * q.R))
    rw [min_eq_right (show Y ≤ c * q.R by rw [box_cap]; exact hm'.trans hM)] at hy
    exact hy.trans hY.csInf_eq.symm
  apply hno
  refine ⟨t, hwin.1, Prod.ext hwin.2 (Prod.ext heq ?_)⟩
  change (q.actual h s hφ n ω).2 t = _
  rw [q.actual_report h s hφ n ω t, hwin.2]
  rfl

end Asymptotics.ThinEdge
