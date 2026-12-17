module

public import Asymptotics.Families.EdgeLineTrial
import all Asymptotics.Families.EdgeInteriorSample

set_option linter.style.header false

/-! # Capturing a fit with moment constraints

The shape radius covers both the fitted increment and every tested
step up to one. The regular radius additionally includes the tangent
scale and its approximation error. Only a true shape at its lower
bound requires the quadratic comparison for the exact shape decision.

## Deviations

The theorem assumes tightness, selection at small widths, a uniform
lift on bounded windows and a curvature bound at the shape boundary.
The capture error is an outer probability.
-/

public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v m : ℝ}
  {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
  {s : IIDSample P (halfLaw (L v) c)} {B δ M C R : ℝ}
  {S : ℝ → ℝ → JointParam → Prop} {q : JointParam} {e : ℕ → ℝ}

variable [IsProbabilityMeasure P]

private theorem line_event (fit : LineFit s L N φ v c m S D A r)
    (h : Family L c v) (ht : FreeTight P D A r) (hsel : LineSelection s L N φ v c m S)
    {ε : ℝ} (he : 0 < ε) :
    ∃ M > 0, ∃ d > 0, ∀ᶠ n : ℕ in atTop, P {ω | ¬ (
      LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω) ∧
      |D n ω| ≤ M ∧ A n ω ≤ M ∧ ‖r n ω‖ ≤ M ∧
      ∃ Y, IsLeast (range (depths s c n ω)) Y ∧ |Y| ≤ M ∧
        (d ≤ A n ω ∨ (A n ω = 0 ∧ D n ω = Y)))} ≤ ENNReal.ofReal ε := by
  let e := ε / 4
  have hp : 0 < e := by unfold e; positivity
  obtain ⟨M, hM, hbound⟩ := ht e hp
  obtain ⟨M', _, hfirst⟩ := h.first_tight s hp
  obtain ⟨d, hd, hgap⟩ := hsel (max M M') (hM.trans_le (le_max_left ..)) e hp
  refine ⟨max M M', hM.trans_le (le_max_left ..), d, hd, ?_⟩
  have he' := fit.exact.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hp))
  filter_upwards [hbound, hgap, he', hfirst,
    eventually_gt_atTop 0] with n hn hg hf hfirst' hn'
  have hall := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hn hg))
    ((measure_union_le _ _).trans (add_le_add hf.le hfirst')))
  rw [← ENNReal.ofReal_add hp.le hp.le, ← ENNReal.ofReal_add (by positivity) (by positivity),
    show e + e + (e + e) = ε by unfold e; ring] at hall
  refine le_trans (measure_mono_ae ?_) hall
  filter_upwards [sample_pos s] with ω hx
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  intro hno
  by_contra! hgood
  obtain ⟨⟨⟨hD, hA, hr⟩, hmargin⟩, hex, hlo⟩ := hgood
  obtain ⟨Y, hY⟩ := (finite_range (depths s c n ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn'⟩⟩)
  have hy : 0 ≤ Y := by
    obtain ⟨i, hi⟩ := hY.1
    rw [← hi, depths]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  have hle := le_max_left M M'
  have hy' : |Y| ≤ max M M' := by
    rw [abs_of_nonneg hy]
    exact (hlo Y hY).trans (le_max_right ..)
  refine hno ⟨hex, hD.trans hle, hA.trans hle, hr.trans hle, Y, hY, hy', ?_⟩
  apply or_iff_not_imp_left.mpr
  exact fun hlt ↦ hmargin _ _ _ _ hex hY (hD.trans hle) (hr.trans hle) hy' (le_of_not_ge hlt)

omit [IsProbabilityMeasure P] in
private theorem line_curve_event (hcurve : LineCurve s L N φ v c m S)
    (hB : 0 < B) (hd : 0 < δ) :
    ∃ C > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ (v = m → ∀ d a t,
      LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω) d a t →
      |d| ≤ B → (a = 0 ∨ δ ≤ a) → a ≤ B → ‖t‖ ≤ B → 0 < t 1 →
      ∀ u ∈ Icc (0 : ℝ) 1, ∀ w : JointParam, ‖w‖ ≤ B → w 1 = t 1 + u →
        S (d / (n * c)) (a / n) (jointTrial v n w) →
        let F := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) d a
        F t - C * u^2 ≤ F w)}) atTop (𝓝 0) := by
  by_cases hv : v = m
  · simpa only [hv, true_implies] using hcurve hv B hB δ hd
  · refine ⟨1, one_pos, ?_⟩
    simp [hv]

theorem LineFit.capture_data (fit : LineFit s L N φ v c m S D A r) (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hv : m ≤ v) (ht : FreeTight P D A r) (hsel : LineSelection s L N φ v c m S)
    (hlift : WindowLifts v c m S q e) (he : Tendsto e atTop (𝓝 0))
    (hcurve : LineCurve s L N φ v c m S) {ε : ℝ} (hε : 0 < ε) :
    ∃ R₀ > 0, ∃ δ₀ > 0, ∀ R : ℝ, R₀ ≤ R → ∀ B : ℝ, R * (‖q‖ + 1) ≤ B →
      ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ → ∀ hB : 0 < B, ∃ C > (0 : ℝ),
        ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t : BoundTrial B δ × unitInterval,
          let p := freeActual h s hN hφ hB hd n ω
          LineGood v m q R C (e n) p t.1 t.2 ∧ (freeReport (p, t.1), t.2.val) =
            lineSample s L N φ v c m D A r n ω} ≤ ENNReal.ofReal ε := by
  have he' := half_pos hε
  obtain ⟨M, hM, d, hd', hall⟩ := line_event fit h ht hsel he'
  refine ⟨M + 1, by positivity, d, hd', ?_⟩
  intro R hR B hRB δ hd hδ hB
  have hMR := (lt_add_one M).le.trans hR
  have hp := hM.trans_le hMR
  have hMB := hMR.trans ((le_mul_of_one_le_right hp.le
    (le_add_of_nonneg_left (norm_nonneg q))).trans hRB)
  obtain ⟨C, hC, hcur⟩ := line_curve_event hcurve hB hd
  refine ⟨C, hC, ?_⟩
  have hfeas : ∀ᶠ n : ℕ in atTop, ∀ t : RegBox B,
      (v = m → 0 ≤ t.val 1) → m ≤ jointTrial v n t.val 1 := by
    rcases hv.eq_or_lt with hvm | hvm
    · filter_upwards with n t hx
      rw [hvm, jointTrial_one]
      exact le_add_of_nonneg_right (div_nonneg (hx hvm.symm) (sqrt_nonneg _))
    filter_upwards [near_shape (v := v) (B := B) (sub_pos.mpr hvm)] with n hs t _
    have hb : ‖t.val‖ ≤ B := by
      simpa only [Metric.mem_closedBall, dist_zero_right] using t.property
    linarith only [(abs_lt.mp (hs _ hb).1).1]
  filter_upwards [hall, hcur.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr he')),
    near_shape (v := v) (B := B) h.shape, eventually_gt_atTop 0, hfeas,
    he.eventually (gt_mem_nhds hp), hlift B hB] with n hn hc hs hn' hf heR hl
  have hreg (t : RegBox B) : 0 < jointTrial v n t.val 1 := by
    have hb : ‖t.val‖ ≤ B := by
      simpa only [Metric.mem_closedBall, dist_zero_right] using t.property
    linarith only [(abs_lt.mp (hs _ hb).1).1]
  have hu := (measure_union_le _ _).trans (add_le_add hn hc.le)
  rw [← ENNReal.ofReal_add he'.le he'.le, add_halves] at hu
  refine le_trans (measure_mono_ae ?_) hu
  filter_upwards [sample_pos s] with ω hx hno
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  by_contra! hgood
  obtain ⟨⟨hex, hD, hA, hr, Y, hY, hy, hcase⟩, htest⟩ := hgood
  apply hno
  have hcase' := hcase.imp_left (hδ.trans ·)
  apply LineExact.captured h hN hφ hB hd hR hRB hn' hreg hf heR.le hl hx hex hD hA hr hY hy hcase'
  intro hv'
  exact htest hv' _ _ _ hex (hD.trans hMB) (hcase'.elim Or.inr (fun hz ↦ Or.inl hz.1))
    (hA.trans hMB) (hr.trans hMB)

end Asymptotics.ThinEdge
