module

public import Asymptotics.Families.EdgeMomentGraph

set_option linter.style.header false

/-! # Capturing a constrained half-law maximizer in the sample window

Every join and narrow width in the window admits the prescribed broad
scale. Replacing each trial's scale by that value gives a competitor for
the constrained maximum. At zero width the exact selection result puts
the join at the first depth, so the same representation works there.

## Deviations

The comparison requires tightness, exact exclusion of small positive
winning widths and a uniform bound on prescribed log scales. The window
may miss the fit on a set of small outer probability.
-/

public section

open MeasureTheory Filter Topology Set Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}
  {b : ℕ → ℝ → ℝ → ℝ} {e : ℕ → ℝ} {s : IIDSample P (halfLaw (L v) c)}

private theorem Trials.report_at {T : Type*} [MetricSpace T] (q : Trials T c)
    {y d a r : ℝ} (hc : q.Covers d a r) (hy : a = 0 → d = y) :
    ∃ t, q.report (y,t) = (d, a, r, if a = 0 then 1 else 0) := by
  rcases hc with ⟨t, rfl, rfl, rfl⟩ | ⟨_, rfl, t, rfl⟩
  · exact ⟨.inl t, by simp [(q.widths t).ne']⟩
  exact ⟨.inr t, by simp [hy rfl]⟩

private theorem MomentExact.window (h : Family L c v) (hφ : Continuous φ)
    {B δ : ℝ} (hB : 0 < B) (hd : 0 < δ) (hdB : δ ≤ B)
    {n : ℕ} (hn : 0 < n) {ω : Ω} (hx : ∀ i, 0 < s.obs i ω)
    {D A r η : ℝ} (hf : MomentExact (L v) φ c b (fun i : Fin n ↦ s.obs i ω) D A r)
    (hs : ∀ d a : ℝ, |d| ≤ B → 0 ≤ a → a ≤ B →
      ∃ u : ℝ, |u| ≤ η ∧ |u| ≤ B ∧ exp (u / sqrt n) = b n d a)
    (hD : |D| ≤ B) (hA : A ≤ B) :
    let q := boxTrials h.peak hB hd hdB
    let z := q.actual h s hφ n ω
    z.1 ∈ Icc 0 B → (A ≤ δ → A = 0 ∧ D = z.1) →
    ∃ t, q.momentWin η z t ∧ q.report (z.1,t) = (D, A, r, if A = 0 then 1 else 0) := by
  intro q z hy hg
  obtain ⟨u, hu, hu', he⟩ := hs D A hD hf.1.1 hA
  have eur : u = r := by
    have hn' : 0 < sqrt n := by positivity
    exact (div_left_inj₀ hn'.ne').mp (exp_injective (he.trans hf.2.1.symm))
  subst u
  have ha : A = 0 ∨ δ ≤ A := (le_total δ A).symm.imp_left (fun hle ↦ (hg hle).1)
  obtain ⟨t, ht⟩ := q.report_at (box_covers h.peak hB hd hdB hD ha hA hu')
    (fun hz ↦ (hg (hz.trans_le hd.le)).2)
  refine ⟨t, ⟨by rw [ht]; exact hu, ?_⟩, ht⟩
  intro i
  let p := q.report (z.1,i)
  obtain ⟨hd', ha', haB, _⟩ := box_report h.peak hB hd hdB hy i
  have had := (q.report_feasible h s hφ n hx i).1
  obtain ⟨w, hw, hw', heq⟩ := hs p.1 p.2.1 hd' had.1 haB
  have hy' : p.2.1 = 0 → p.1 = z.1 := by
    cases i with
    | inl j => exact fun hz ↦ ((q.widths j).ne' hz).elim
    | inr j => exact fun _ ↦ rfl
  obtain ⟨j, hj⟩ := q.report_at (box_covers h.peak hB hd hdB hd' ha' haB hw') hy'
  refine ⟨j, ?_⟩
  rw [hj]
  refine ⟨rfl, rfl, hw, ?_⟩
  change (q.actual h s hφ n ω).2 j ≤ (q.actual h s hφ n ω).2 t
  rw [q.actual_report h s hφ n ω j, q.actual_report h s hφ n ω t, hj, ht]
  exact hf.2.2 _ _ _ had heq

variable [IsProbabilityMeasure P] {D A r : ℕ → Ω → ℝ}

theorem MomentFit.capture_data (fit : MomentFit s (L v) φ c b D A r)
    (h : Family L c v) (hφ : Continuous φ) (ht : FitTight P D A r)
    (hsel : MomentSelection s (L v) φ c b) (hb : SmallScale b e)
    {ε : ℝ} (he : 0 < ε) :
    ∃ B₀ > 0, ∃ δ₀ > 0, ∀ B : ℝ, B₀ ≤ B → ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ →
      ∀ hB : 0 < B, ∀ hdB : δ ≤ B,
      let q := boxTrials h.peak hB hd hdB
      ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t, q.momentWin (e n) (q.actual h s hφ n ω) t ∧
        (q.report ((q.actual h s hφ n ω).1,t), (q.actual h s hφ n ω).1,
          (q.actual h s hφ n ω).2 t) = fullSample s (L v) φ c D A r n ω} ≤
            ENNReal.ofReal ε := by
  let α := ε / 4
  have hp : 0 < α := by unfold α; positivity
  obtain ⟨m, hm, hbound⟩ := ht α hp
  obtain ⟨M, _, hfirst⟩ := h.first_tight s hp
  have hmax := hm.trans_le (le_max_left m M)
  obtain ⟨d, hd', hgap⟩ := hsel _ hmax α hp
  refine ⟨max m M, hmax, d, hd', ?_⟩
  intro B hMB δ hd hδ hB hdB q
  have he' := fit.exact.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hp))
  filter_upwards [hbound, hfirst, hgap, he', hb B hB, eventually_gt_atTop 0]
    with n hn hf hg hex hs hn'
  have hall := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hn hf))
    ((measure_union_le _ _).trans (add_le_add hg hex.le)))
  rw [← ENNReal.ofReal_add hp.le hp.le, ← ENNReal.ofReal_add (by positivity) (by positivity),
    show α + α + (α + α) = ε by unfold α; ring] at hall
  refine le_trans (measure_mono_ae ?_) hall
  filter_upwards [sample_pos s] with ω hx
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  intro hno
  by_contra! hgood
  obtain ⟨⟨⟨hD, hA, hr⟩, hcap⟩, hmargin, hfit⟩ := hgood
  obtain ⟨Y,hY⟩ := (finite_range (depths s c n ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn'⟩⟩)
  have hy : 0 ≤ Y := by
    obtain ⟨i,hi⟩ := hY.1
    rw [← hi, depths]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  have hYM : Y ≤ max m M := (hcap Y hY).trans (le_max_right ..)
  have hYB := hYM.trans hMB
  have heq : (q.actual h s hφ n ω).1 = Y := by
    have hy' := (capDepth_least s h.peak q.pos n hx).unique (hY.insert (c * q.R))
    rw [min_eq_right (show Y ≤ c * q.R by rw [box_cap]; exact hYB)] at hy'
    exact hy'
  have hmB := (le_max_left m M).trans hMB
  obtain ⟨t, hwin, hreport⟩ := MomentExact.window h hφ hB hd hdB hn' hx hfit hs
    (hD.trans hmB) (hA.trans hmB) (by rw [heq]; exact ⟨hy, hYB⟩) (by
      intro ha
      rw [heq]
      exact hmargin _ _ _ _ hfit hY (hD.trans (le_max_left ..)) (hr.trans (le_max_left ..))
        (by rw [abs_of_nonneg hy]; exact hYM) (ha.trans hδ))
  apply hno
  refine ⟨t, hwin, Prod.ext hreport (Prod.ext (heq.trans hY.csInf_eq.symm) ?_)⟩
  change (q.actual h s hφ n ω).2 t = _
  rw [q.actual_report h s hφ n ω t, hreport]
  rfl

end Asymptotics.ThinEdge
