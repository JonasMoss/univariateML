module

public import Asymptotics.Families.EdgeLineTight
public import Asymptotics.Families.EdgeLineClosed
public import Asymptotics.Families.EdgeLineResult
public import Asymptotics.Families.EdgeLineCapture

set_option linter.style.header false

/-! # Global constrained fit with at most one regular direction

Pass a compact family of likelihood comparisons and a vanishing approximation
error to the joint Poisson and Gaussian limit.

## Deviations

Requires local lifts, exact small-width selection and a quadratic loss bound
at interior winners when the true shape is on its bound.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

open scoped ENNReal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}
    {S : ℝ → ℝ → JointParam → Prop} {q : JointParam} {e : ℕ → ℝ}

private theorem lineReport_cont {B δ : ℝ} :
    Continuous (fun z : (BoundField B δ × ℝ) × (BoundTrial B δ × unitInterval) ↦
      (freeReport (z.1.1, z.2.1), z.2.2.val)) :=
  (freeReport_cont.comp (continuous_fst.fst.prodMk continuous_snd.fst)).prodMk
    (continuous_subtype_val.comp continuous_snd.snd)

theorem LineFit.window_limit (fit : LineFit s L N φ v c m S D A r) (h : Family L c v)
    (hv : m ≤ v) (hz : S 0 0 (jointPoint v).truth) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : LineSelection s L N φ v c m S)
    (hq : q 1 = 1 ∨ (q = 0 ∧ v ≠ m))
    (hlift : WindowLifts v c m S q e) (he₀ : Tendsto e atTop (𝓝 0))
    (hcurve : LineCurve s L N φ v c m S) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (lineSample s L N φ v c m D A r) atTop
      (lineResult (L v) v m q a J) (fun _ ↦ P) (freeLaw J) := by
  have ht := fit.tight h hv hz hc hb hs
  have hm : Measurable (φ v) := hmeas.2.2.comp (measurable_const.prodMk measurable_id)
  have hsm (n : ℕ) : AEMeasurable (lineSample s L N φ v c m D A r n) P := by
    have hi : Measurable (fun t : JointParam ↦ if v = m ∧ t 1 = 0 then (1 : ℝ) else 0) :=
      Measurable.ite (by
        by_cases hv : v = m
        · simpa [hv] using (measurableSet_eq_fun (f := fun t : JointParam ↦ t 1)
            (g := fun _ ↦ (0 : ℝ)) (by fun_prop) measurable_const)
        · simp [hv])
        measurable_const measurable_const
    exact (fit.sample_meas hmeas.1 hmeas.2.1 hmeas.2.2 n).prodMk
      (hi.comp_aemeasurable (fit.meas n).snd.snd)
  apply winner_of_windows hsm (h.lineResult_meas ha m q).aemeasurable
  intro ε he F hF
  obtain ⟨ε₀, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp he
  obtain ⟨b, h₀, d, hd, hsam⟩ :=
    fit.capture_data h hN hφ hv ht hsel hlift he₀ hcurve (ENNReal.ofReal_pos.mp hp)
  obtain ⟨M, hM, hlim⟩ := h.line_result_window (m := m) hs.posDef hq ha hw he
  let R := max b M
  let B := R * (‖q‖ + 1)
  let δ := min d M⁻¹
  have hR : 0 < R := h₀.trans_le (le_max_left ..)
  have hB : 0 < B := by unfold B; positivity
  have hδ : 0 < δ := lt_min hd (inv_pos.mpr hM)
  obtain ⟨C, _, hx⟩ := hsam R (le_max_left ..) B le_rfl δ hδ (min_le_left ..) hB
  have hz' := hlim (R := R) (le_max_right ..) le_rfl hδ (min_le_right ..) hB C
  let _ : MetricSpace (BoundTrial B δ) := Metric.metricSpaceSum
  have hsmall : TendstoInMeasure P (fun n _ ↦ e n) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ he₀)
  have hx' := (h.free_arrival_limit s hN hφ hm hb hs hB hδ).prodMk_of_tendstoInMeasure_const _ _ _
    hsmall (fun _ ↦ aemeasurable_const)
  exact closed_window_bound (lineGood_closed (B := B) (δ := δ) v m q R C) lineReport_cont hx'
    (hx.mono fun _ hh ↦ hh.trans hle.le) hz' F hF

theorem LineFit.full_limit (fit : LineFit s L N φ v c m S D A r) (h : Family L c v)
    (hv : m ≤ v) (hz : S 0 0 (jointPoint v).truth) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : LineSelection s L N φ v c m S)
    (hq : q 1 = 1) (hlift : LineLifts v c S q e) (he₀ : Tendsto e atTop (𝓝 0))
    (hcurve : LineCurve s L N φ v c m S) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (lineSample s L N φ v c m D A r) atTop
      (lineResult (L v) v m q a J) (fun _ ↦ P) (freeLaw J) :=
  fit.window_limit h hv hz hc hN hφ hmeas hb hs hsel (Or.inl hq) (hlift.window m)
    he₀ hcurve ha hw
end Asymptotics.ThinEdge
