module

public import Asymptotics.Families.EdgeBoundCapture
public import Asymptotics.Families.EdgeBoundResult
public import Asymptotics.Families.EdgeInteriorLimit

set_option linter.style.header false

/-! # Global estimator law at the shape bound

A closed relation records maximization on the feasible halfspace and
the extra comparison for the shape flag. Passing the whole relation
to the limit retains the exact contact decision even at the atom of
the projected shape distribution.

## Deviations

Maximization is in the inclusive chart with both moments free. The
sample rule may fail to maximize on events of vanishing probability.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

private theorem boundReport_cont {B δ : ℝ} :
    Continuous (fun z : BoundField B δ × (BoundTrial B δ × unitInterval) ↦
      (freeReport (z.1, z.2.1), z.2.2.val)) :=
  (freeReport_cont.comp (continuous_fst.prodMk continuous_snd.fst)).prodMk
    (continuous_subtype_val.comp continuous_snd.snd)

theorem FreeFit.bound_limit (fit : FreeFit s L N φ v c v D A r) (h : Family L c v)
    (hc : FreeConsistent s L N φ v c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : FreeSelection s L φ v c)
    (hcurve : BoundCurve s L N φ v c) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (boundSample s L N φ v c D A r) atTop
      (boundResult (L v) a J) (fun _ ↦ P) (freeLaw J) := by
  have ht := fit.tight h le_rfl hc hb hs
  have hm : Measurable (φ v) := hmeas.2.2.comp (measurable_const.prodMk measurable_id)
  have hsm (n : ℕ) : AEMeasurable (boundSample s L N φ v c D A r n) P := by
    have hi : Measurable (fun t : JointParam ↦ if t 1 = 0 then (1 : ℝ) else 0) :=
      Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
        measurable_const measurable_const
    exact (fit.sample_meas hmeas.1 hmeas.2.1 hmeas.2.2 n).prodMk
      (hi.comp_aemeasurable (fit.meas n).snd.snd)
  apply winner_of_windows hsm (h.boundResult_meas ha).aemeasurable
  intro ε he F hF
  obtain ⟨e, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp he
  obtain ⟨b, h₀, d, hd, hsam⟩ := fit.bound_capture h hN hφ ht hsel hcurve (ENNReal.ofReal_pos.mp hp)
  obtain ⟨M, hM, hlim⟩ := h.bound_result_window hs.posDef ha hw (bound_sign_law hs s).1 he
  let B := max b M
  let δ := min d M⁻¹
  have hB : 0 < B := h₀.trans_le (le_max_left ..)
  have hδ : 0 < δ := lt_min hd (inv_pos.mpr hM)
  obtain ⟨C, _, hx⟩ := hsam B (le_max_left ..) δ hδ (min_le_left ..) hB
  have hz := hlim (le_max_right ..) hδ (min_le_right ..) hB C
  let _ : MetricSpace (BoundTrial B δ) := Metric.metricSpaceSum
  have hx' := h.free_arrival_limit s hN hφ hm hb hs hB hδ
  exact closed_window_bound (boundGood_closed (B := B) (δ := δ) C) boundReport_cont hx'
    (hx.mono fun _ hh ↦ hh.trans hle.le) hz F hF

end Asymptotics.ThinEdge
