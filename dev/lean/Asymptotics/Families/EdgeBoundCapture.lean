module

public import Asymptotics.Families.EdgeBoundFit
public import Asymptotics.Families.EdgeBoundWindow
import all Asymptotics.Families.EdgeInteriorSample

set_option linter.style.header false

/-! # Capturing the shape decision on a compact likelihood window

The hard-contact comparison separates positive widths from zero.
Enlarging the regular ball by one includes every tested shape increment
of an interior optimizer. Its quadratic comparison supplies the zero
flag, while an optimizer on the bound supplies the unit flag directly.

## Deviations

The shape bound equals the true shape. Both widths and the join are
free. The curvature bound and the uniform contact comparison are inputs.
-/

public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v : ℝ}
  {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
  {s : IIDSample P (halfLaw (L v) c)} {B δ M C : ℝ}

private theorem mark_trial (p : BoundField B δ) (T : RegBox B → BoundTrial B δ)
    (g : JointParam → ℝ) (u : RegBox B)
    (hreg : ∀ a, boundReg (T a) = a.val)
    (hedge : ∀ a, boundEdge (T a) = boundEdge (T u))
    (he : ∀ a, p.2 (T a) = g a.val)
    (hmax : ∀ j, 0 ≤ boundReg j 1 → p.2 j ≤ g u.val)
    (hu : 0 ≤ u.val 1) (hr : ‖u.val‖ ≤ M) (hB : M + 1 ≤ B)
    (hc : 0 < u.val 1 → ∀ x ∈ Icc (0 : ℝ) 1,
      g u.val - C * x ^ 2 ≤ g (u.val + x • shapeAxis)) :
    ∃ k : unitInterval, BoundGood C p (T u) k ∧
      k.val = if u.val 1 = 0 then 1 else 0 := by
  have hw : ∀ j, 0 ≤ boundReg j 1 → p.2 j ≤ p.2 (T u) := by
    rw [he]
    exact hmax
  have hpos : 0 ≤ boundReg (T u) 1 := by rw [hreg]; exact hu
  rcases hu.eq_or_lt with hz | hp
  · refine ⟨1, ⟨hpos, hw, Or.inl ⟨rfl, ?_⟩⟩, ?_⟩
    · rw [hreg, hz]
    · rw [ite_eq_left hz.symm]; rfl
  refine ⟨0, ⟨hpos, hw, Or.inr ⟨rfl, ?_⟩⟩, by rw [ite_eq_right hp.ne']; rfl⟩
  intro x hx
  have hb : ‖u.val + x • shapeAxis‖ ≤ B := by
    apply (norm_add_le _ _).trans
    have hx' : ‖x • shapeAxis‖ ≤ 1 := by
      simpa [norm_smul, shapeAxis, abs_of_nonneg hx.1] using hx.2
    exact (add_le_add hr hx').trans hB
  let a : RegBox B := ⟨u.val + x • shapeAxis, by simpa using hb⟩
  refine ⟨T a, hedge a, ?_, ?_⟩
  · rw [hreg, hreg]
  · rw [he, he]
    exact hc hp x hx

private theorem captured (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hB : 0 < B) (hd : 0 < δ) (hMB : M + 1 ≤ B)
    {n : ℕ} (hn : 0 < n) (hreg : ∀ t : RegBox B, 0 < jointTrial v n t.val 1)
    {ω : Ω} (hx : ∀ i, 0 < s.obs i ω)
    (hex : FreeExact L N φ v c v (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))
    (hD : |D n ω| ≤ M) (hA : A n ω ≤ M) (hr : ‖r n ω‖ ≤ M)
    {Y : ℝ} (hY : IsLeast (range (depths s c n ω)) Y) (hy : Y ≤ M)
    (hcase : δ ≤ A n ω ∨ (A n ω = 0 ∧ D n ω = Y))
    (hc : 0 < r n ω 1 → ∀ u ∈ Icc (0 : ℝ) 1,
      let F := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω)
      F (r n ω) - C * u ^ 2 ≤ F (r n ω + u • shapeAxis)) :
    ∃ t : BoundTrial B δ × unitInterval,
      let p := freeActual h s hN hφ hB hd n ω
      BoundGood C p t.1 t.2 ∧ (freeReport (p, t.1), t.2.val) =
        boundSample s L N φ v c D A r n ω := by
  have hb : M ≤ B := (lt_add_one _).le.trans hMB
  let q := freeBox h.peak hB hd
  have hcap : capDepth s c q.R n ω = Y := by
    have heq := (capDepth_least s h.peak q.pos n hx).unique (hY.insert (c * q.R))
    have hq : c * q.R = B := mul_div_cancel₀ _ h.peak.ne'
    rwa [hq, min_eq_right (hy.trans hb)] at heq
  let p := freeActual h s hN hφ hB hd n ω
  let g := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω)
  have hsoft (t : SoftBox B δ) :
      p.2 (.inl t) = g t.1.val t.2.1.val t.2.2.val :=
    freePath_apply s h hN hφ (softReg B δ) q.D.continuous q.A.continuous q.widths
      (fun u ↦ hreg u.2.2) ω t
  have hhard (t : RegBox B) : p.2 (.inr t) = g Y 0 t.val := by
    rw [← hcap]
    exact freeHardPath_apply s h hN hφ q.R (hardReg B) hreg ω t
  have hfeas (a : JointParam) : v ≤ jointTrial v n a 1 ↔ 0 ≤ a 1 := by
    rw [jointTrial_one, le_add_iff_nonneg_right, le_div_iff₀ (by positivity), zero_mul]
  have hmax (i) (hi : 0 ≤ boundReg i 1) :
      p.2 i ≤ g (D n ω) (A n ω) (r n ω) := by
    rcases i with t | t
    · rw [hsoft]
      have ha := hd.trans_le t.2.1.property.1
      exact hex.2.2 _ _ _ ⟨ha.le, fun e ↦ (ha.ne' e).elim⟩ ((hfeas _).mpr hi)
    · rw [hhard]
      exact hex.2.2 _ _ _ ⟨le_rfl, fun _ j ↦ hY.2 (mem_range_self j)⟩ ((hfeas _).mpr hi)
  let u : RegBox B := ⟨r n ω, by simpa using hr.trans hb⟩
  have hu := (hfeas _).mp hex.2.1
  have hfirst : p.1 = ⨅ i, depths s c n ω i := hcap.trans hY.csInf_eq.symm
  rcases hcase with ha | ⟨ha, hej⟩
  · let T : RegBox B → BoundTrial B δ := fun a ↦
      .inl (⟨D n ω, abs_le.mp (hD.trans hb)⟩, ⟨A n ω, ha, hA.trans hb⟩, a)
    obtain ⟨k, hk, he⟩ := mark_trial p T (g (D n ω) (A n ω)) u (fun _ ↦ rfl)
      (fun _ ↦ rfl) (fun a ↦ hsoft (⟨_, abs_le.mp (hD.trans hb)⟩, ⟨_, ha, hA.trans hb⟩, a))
      hmax hu hr hMB hc
    refine ⟨(T u, k), hk, Prod.ext (Prod.ext ?_ (Prod.ext hfirst ?_)) he⟩
    · simp only [boundSample, freeSample, ite_eq_right (hd.trans_le ha).ne']
      rfl
    · exact hsoft (⟨_, abs_le.mp (hD.trans hb)⟩, ⟨_, ha, hA.trans hb⟩, u)
  · have heq (a : RegBox B) : p.2 (.inr a) = g (D n ω) (A n ω) a.val := by
      rw [hej, ha, hhard]
    obtain ⟨k, hk, he⟩ := mark_trial p Sum.inr (g (D n ω) (A n ω)) u (fun _ ↦ rfl)
      (fun _ ↦ rfl) heq hmax hu hr hMB hc
    refine ⟨(.inr u, k), hk, Prod.ext (Prod.ext ?_ (Prod.ext hfirst (heq u))) he⟩
    change (capDepth s c q.R n ω, 0, r n ω, (1 : ℝ)) =
      (D n ω, A n ω, r n ω, if A n ω = 0 then 1 else 0)
    rw [hcap, hej, ha, ite_eq_left rfl]

variable [IsProbabilityMeasure P]

theorem FreeFit.bound_capture (fit : FreeFit s L N φ v c v D A r) (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (ht : FreeTight P D A r) (hsel : FreeSelection s L φ v c)
    (hcurve : BoundCurve s L N φ v c) {ε : ℝ} (he : 0 < ε) :
    ∃ B₀ > 0, ∃ δ₀ > 0, ∀ B : ℝ, B₀ ≤ B → ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ →
      ∀ hB : 0 < B, ∃ C > (0 : ℝ), ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t : BoundTrial B δ × unitInterval,
        let p := freeActual h s hN hφ hB hd n ω
        BoundGood C p t.1 t.2 ∧ (freeReport (p, t.1), t.2.val) =
          boundSample s L N φ v c D A r n ω} ≤ ENNReal.ofReal ε := by
  have he' := half_pos he
  obtain ⟨M, hM, d, hd', hall⟩ := capture_event fit h ht hsel he'
  obtain ⟨C, hC, hcur⟩ := hcurve M hM d hd'
  refine ⟨M + 1, by positivity, d, hd', ?_⟩
  intro B hMB δ hd hδ hB
  refine ⟨C, hC, ?_⟩
  filter_upwards [hall, hcur.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr he')),
    near_shape (v := v) (B := B) h.shape, eventually_gt_atTop 0] with n hn hc hs hn'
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
  apply captured h hN hφ hB hd hMB hn' hreg hx hex hD hA hr hY hy
    (hcase.imp_left (hδ.trans ·))
  exact htest _ _ _ hex hD (hcase.elim Or.inr (fun hz ↦ Or.inl hz.1)) hr

end Asymptotics.ThinEdge
