module

public import Asymptotics.Families.EdgeInteriorWindow
import all Asymptotics.Families.EdgeSampleWindow

set_option linter.style.header false

/-! # Capturing an exact free-shape fit on a compact trial window

Tightness gives a deterministic bound on the join, width and joint
regular parameter. The same-shape hard comparison then forces every
winning small width to be exactly zero with join at the first depth.
At interior shape every regular trial on the fixed window is eventually
feasible.

## Deviations

This argument uses a free join and both widths free. The hard competitor
must be available at unchanged shape and broad scale. The lower shape
bound must be strictly below truth.
-/

public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v m : ℝ}
  {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
  {s : IIDSample P (halfLaw (L v) c)}

private theorem near_shape {B d : ℝ} (hd : 0 < d) :
    ∀ᶠ n : ℕ in atTop, ∀ t : JointParam, ‖t‖ ≤ B →
      |jointTrial v n t 1 - v| < d ∧
      1 / 2 ≤ exp (t 0 / sqrt n) ∧ exp (t 0 / sqrt n) ≤ 1 + d := by
  have ht : Tendsto (fun n : ℕ ↦ B / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ht.eventually (gt_mem_nhds hd), scale_near (M := B) hd] with n hn hs t hb
  refine ⟨?_, hs (t 0) ((PiLp.norm_apply_le t 0).trans hb)⟩
  rw [jointTrial_one, add_sub_cancel_left, abs_div, abs_of_nonneg (sqrt_nonneg _)]
  exact (div_le_div_of_nonneg_right ((PiLp.norm_apply_le t 1).trans hb)
    (sqrt_nonneg _)).trans_lt hn

private theorem capture_event (fit : FreeFit s L N φ v c m D A r)
    (h : Family L c v) (ht : FreeTight P D A r) (hsel : FreeSelection s L φ v c)
    {ε : ℝ} (he : 0 < ε) :
    ∃ M > 0, ∃ d > 0, ∀ᶠ n : ℕ in atTop, P {ω | ¬ (
      FreeExact L N φ v c m (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω) ∧
      |D n ω| ≤ M ∧ A n ω ≤ M ∧ ‖r n ω‖ ≤ M ∧
      ∃ Y, IsLeast (range (depths s c n ω)) Y ∧ Y ≤ M ∧
        (d ≤ A n ω ∨ (A n ω = 0 ∧ D n ω = Y)))} ≤ ENNReal.ofReal ε := by
  let e := ε / 4
  have hp : 0 < e := by unfold e; positivity
  obtain ⟨M, hM, hbound⟩ := ht e hp
  obtain ⟨d, hd, hgap⟩ := hsel M e hp
  obtain ⟨M', _, hfirst⟩ := h.first_tight s hp
  refine ⟨max M M', hM.trans_le (le_max_left ..), d, hd, ?_⟩
  have he' := fit.exact.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hp))
  filter_upwards [hbound, hgap, he', hfirst, near_shape (B := M) (v := v) hd,
    eventually_gt_atTop 0] with n hn hg hf hfirst' hs hn'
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
  have hle := le_max_left M M'
  refine hno ⟨hex, hD.trans hle, hA.trans hle, hr.trans hle, Y, hY,
    (hlo Y hY).trans (le_max_right ..), ?_⟩
  apply or_iff_not_imp_left.mpr
  intro ha
  have hy : 0 ≤ Y := by
    obtain ⟨i, hi⟩ := hY.1
    rw [← hi, depths]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  have had : Admissible (depths s c n ω) Y 0 :=
    ⟨le_rfl, fun _ i ↦ hY.2 (mem_range_self i)⟩
  obtain ⟨hu, hb, hb'⟩ := hs _ hr
  have hj : D n ω - Y ≤ M := (sub_le_self _ hy).trans ((le_abs_self _).trans hD)
  exact hmargin.winner h.peak hY hex.1 hu hb hb' hj (le_of_not_ge ha)
    (hex.2.2 Y 0 _ had hex.2.1)

theorem FreeFit.capture_data (fit : FreeFit s L N φ v c m D A r) (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hv : m < v) (ht : FreeTight P D A r) (hsel : FreeSelection s L φ v c)
    {ε : ℝ} (he : 0 < ε) :
    ∃ B₀ > 0, ∃ δ₀ > 0, ∀ B : ℝ, B₀ ≤ B → ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ →
      ∀ hB : 0 < B, ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t,
        IsMaxOn (freeActual h s hN hφ hB hd n ω).2 univ t ∧
        freeReport (freeActual h s hN hφ hB hd n ω, t) =
          freeSample s L N φ v c D A r n ω} ≤ ENNReal.ofReal ε := by
  obtain ⟨M, hM, d, hd', hall⟩ := capture_event fit h ht hsel he
  refine ⟨M, hM, d, hd', ?_⟩
  intro B hMB δ hd hδ hB
  let q := freeBox h.peak hB hd
  have hp := lt_min (sub_pos.mpr hv) h.shape
  filter_upwards [hall, near_shape (v := v) (B := B) hp] with n hn hs
  have hreg (t : RegBox B) : m < jointTrial v n t.val 1 ∧ 0 < jointTrial v n t.val 1 := by
    have hb : ‖t.val‖ ≤ B := by
      simpa only [Metric.mem_closedBall, dist_zero_right] using t.property
    have hlt := (hs _ hb).1
    obtain ⟨hm, hu⟩ := lt_min_iff.mp hlt
    constructor <;> linarith only [(abs_lt.mp hm).1, (abs_lt.mp hu).1]
  refine le_trans (measure_mono_ae ?_) hn
  filter_upwards [sample_pos s] with ω hx hno hgood
  obtain ⟨hex, hD, hA, hr, Y, hY, hy, hcase⟩ := hgood
  apply hno
  have hcap : capDepth s c q.R n ω = Y := by
    have heq := (capDepth_least s h.peak q.pos n hx).unique (hY.insert (c * q.R))
    have hq : c * q.R = B := mul_div_cancel₀ _ h.peak.ne'
    rwa [hq, min_eq_right (hy.trans hMB)] at heq
  let p := freeActual h s hN hφ hB hd n ω
  let g := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω)
  have hsoft (t : SoftBox B δ) :
      p.2 (.inl t) = g t.1.val t.2.1.val t.2.2.val :=
    freePath_apply s h hN hφ (softReg B δ) q.D.continuous q.A.continuous q.widths
      (fun u ↦ (hreg u.2.2).2) ω t
  have hhard (t : RegBox B) : p.2 (.inr t) = g Y 0 t.val := by
    rw [← hcap]
    exact freeHardPath_apply s h hN hφ q.R (hardReg B) (fun u ↦ (hreg u).2) ω t
  have hmax (t) (heq : p.2 t = g (D n ω) (A n ω) (r n ω)) : IsMaxOn p.2 univ t := by
    intro i _
    change p.2 i ≤ p.2 t
    rcases i with u | u
    · rw [heq, hsoft]
      have ha := hd.trans_le u.2.1.property.1
      exact hex.2.2 _ _ _ ⟨ha.le, fun e ↦ (ha.ne' e).elim⟩ (hreg u.2.2).1.le
    · rw [heq, hhard]
      exact hex.2.2 _ _ _ ⟨le_rfl, fun _ i ↦ hY.2 (mem_range_self i)⟩ (hreg u).1.le
  let u : RegBox B := ⟨r n ω, by simpa using hr.trans hMB⟩
  have hfirst : p.1 = ⨅ i, depths s c n ω i := hcap.trans hY.csInf_eq.symm
  rcases hcase with ha | ⟨ha, hej⟩
  · let t : SoftBox B δ := (⟨D n ω, abs_le.mp (hD.trans hMB)⟩,
      ⟨A n ω, hδ.trans ha, hA.trans hMB⟩, u)
    refine ⟨.inl t, hmax _ (hsoft t), Prod.ext ?_ (Prod.ext hfirst (hsoft t))⟩
    simp only [freeSample, ite_eq_right ((hd.trans_le hδ).trans_le ha).ne']
    rfl
  · have heq : p.2 (.inr u) = g (D n ω) (A n ω) (r n ω) := by
      rw [hej, ha, hhard]
    refine ⟨.inr u, hmax _ heq, Prod.ext ?_ (Prod.ext hfirst heq)⟩
    change (capDepth s c q.R n ω, 0, r n ω, (1 : ℝ)) =
      (D n ω, A n ω, r n ω, if A n ω = 0 then 1 else 0)
    rw [hcap, hej, ha, ite_eq_left rfl]

end Asymptotics.ThinEdge
