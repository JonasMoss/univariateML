module

public import Asymptotics.Families.EdgeLineFit

set_option linter.style.header false

/-! # Feasible comparisons on a compact window with a held moment

Every edge trial admits a lift near the regular tangent. The zero
tangent handles two held moments at interior shape. The regular window is large enough
to contain both these lifts and the forward comparisons used to report
exact shape contact.

## Deviations

This deterministic step assumes that the first depth and the exact
optimizer lie inside the window and that every small winning width
has already been reduced to hard contact.
-/

public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v m : ℝ}
  {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
  {s : IIDSample P (halfLaw (L v) c)} {B δ M C R : ℝ}
  {S : ℝ → ℝ → JointParam → Prop} {q : JointParam} {e : ℕ → ℝ}

/-- In the interior we can also use the zero tangent space. Only a shape
boundary requires a lift at a prescribed shape increment. -/
@[expose] def WindowLifts (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop)
    (q : JointParam) (e : ℕ → ℝ) : Prop :=
  ∀ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B →
    ∀ u : ℝ, |u| ≤ B →
      (∃ w : JointParam, S (D / (n * c)) (A / n) (jointTrial v n w) ∧
        (v = m → w 1 = u) ∧
        dist w (u • q) ≤ e n) ∧
      ∀ w : JointParam, ‖w‖ ≤ B → S (D / (n * c)) (A / n) (jointTrial v n w) →
        w 1 = u → dist w (u • q) ≤ e n

theorem LineLifts.window (h : LineLifts v c S q e) (m : ℝ) : WindowLifts v c m S q e := by
  intro b hb
  filter_upwards [h b hb] with n hn d a hd ha ha' u hu
  obtain ⟨⟨w, hw, he, ht⟩, hr⟩ := hn d a hd ha ha' u hu
  exact ⟨⟨w, hw, fun _ ↦ he, ht⟩, hr⟩

private theorem mark_line {η : ℝ} (p : BoundField B δ) (T : RegBox B → BoundTrial B δ)
    (g : JointParam → ℝ) (u : RegBox B)
    (hreg : ∀ a, boundReg (T a) = a.val)
    (hedge : ∀ a, boundEdge (T a) = boundEdge (T u))
    (he : ∀ a, p.2 (T a) = g a.val)
    (htan : dist u.val (u.val 1 • q) ≤ η)
    (hu : v = m → 0 ≤ u.val 1)
    (hmax : ∀ x : ℝ, |x| ≤ R → (v = m → 0 ≤ x) → ∀ j : BoundTrial B δ, ∃ w,
      boundEdge w = boundEdge j ∧ dist (boundReg w) (x • q) ≤ η ∧ p.2 w ≤ g u.val)
    (hc : v = m → 0 < u.val 1 → ∀ x ∈ Icc (0 : ℝ) 1, ∃ a : RegBox B,
      dist a.val ((u.val 1 + x) • q) ≤ η ∧ g u.val - C * x ^ 2 ≤ g a.val) :
    ∃ k : unitInterval, LineGood v m q R C η p (T u) k ∧
      k.val = if v = m ∧ u.val 1 = 0 then 1 else 0 := by
  simp only [LineGood, hreg, he]
  by_cases hz : v = m ∧ u.val 1 = 0
  · refine ⟨1, ⟨htan, hu, hmax, Or.inl ⟨rfl, hz⟩⟩, by rw [ite_eq_left hz]; rfl⟩
  refine ⟨0, ⟨htan, hu, hmax, Or.inr ⟨rfl, ?_⟩⟩, by rw [ite_eq_right hz]; rfl⟩
  intro hv x hx
  have hp : 0 < u.val 1 := (hu hv).lt_of_ne (fun h ↦ hz ⟨hv, h.symm⟩)
  obtain ⟨a, ha, hg⟩ := hc hv hp x hx
  exact ⟨T a, hedge a, by rw [hreg]; exact ha, by rw [he]; exact hg⟩

theorem LineExact.captured (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hB : 0 < B) (hd : 0 < δ) (hR : M + 1 ≤ R) (hRB : R * (‖q‖ + 1) ≤ B)
    {n : ℕ} (hn : 0 < n) (hreg : ∀ t : RegBox B, 0 < jointTrial v n t.val 1)
    (hfeas : ∀ t : RegBox B, (v = m → 0 ≤ t.val 1) → m ≤ jointTrial v n t.val 1)
    (he : e n ≤ R)
    (hlift : ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → ∀ u : ℝ, |u| ≤ B →
      (∃ w : JointParam, S (D / (n * c)) (A / n) (jointTrial v n w) ∧
        (v = m → w 1 = u) ∧
        dist w (u • q) ≤ e n) ∧
      ∀ w : JointParam, ‖w‖ ≤ B → S (D / (n * c)) (A / n) (jointTrial v n w) →
        w 1 = u → dist w (u • q) ≤ e n)
    {ω : Ω} (hx : ∀ i, 0 < s.obs i ω)
    (hex : LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))
    (hD : |D n ω| ≤ M) (hA : A n ω ≤ M) (hr : ‖r n ω‖ ≤ M)
    {Y : ℝ} (hY : IsLeast (range (depths s c n ω)) Y) (hy : |Y| ≤ M)
    (hcase : δ ≤ A n ω ∨ (A n ω = 0 ∧ D n ω = Y))
    (hc : v = m → 0 < r n ω 1 → ∀ u ∈ Icc (0 : ℝ) 1, ∀ t : JointParam, ‖t‖ ≤ B →
      t 1 = r n ω 1 + u → S (D n ω / (n * c)) (A n ω / n) (jointTrial v n t) →
      let F := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω)
      F (r n ω) - C * u ^ 2 ≤ F t) :
    ∃ t : BoundTrial B δ × unitInterval,
      let p := freeActual h s hN hφ hB hd n ω
      LineGood v m q R C (e n) p t.1 t.2 ∧ (freeReport (p, t.1), t.2.val) =
        lineSample s L N φ v c m D A r n ω := by
  have hMR := (lt_add_one M).le.trans hR
  have hRB' : R ≤ B := (le_mul_of_one_le_right ((norm_nonneg _).trans (hr.trans hMR))
    (le_add_of_nonneg_left (norm_nonneg q))).trans hRB
  have hb := hMR.trans hRB'
  let box := freeBox h.peak hB hd
  have hcap : capDepth s c box.R n ω = Y := by
    have heq := (capDepth_least s h.peak box.pos n hx).unique (hY.insert (c * box.R))
    have hq : c * box.R = B := mul_div_cancel₀ _ h.peak.ne'
    rwa [hq, min_eq_right ((le_abs_self _).trans (hy.trans hb))] at heq
  let p := freeActual h s hN hφ hB hd n ω
  let g := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω)
  have hsoft (t : SoftBox B δ) :
      p.2 (.inl t) = g t.1.val t.2.1.val t.2.2.val :=
    freePath_apply s h hN hφ (softReg B δ) box.D.continuous box.A.continuous box.widths
      (fun u ↦ hreg u.2.2) ω t
  have hhard (t : RegBox B) : p.2 (.inr t) = g Y 0 t.val := by
    rw [← hcap]
    exact freeHardPath_apply s h hN hφ box.R (hardReg B) hreg ω t
  have hl (d a x : ℝ) (hd' : |d| ≤ B) (ha : 0 ≤ a) (ha' : a ≤ B) (hx' : |x| ≤ R) :
      ∃ w : RegBox B, S (d / (n * c)) (a / n) (jointTrial v n w.val) ∧
        (v = m → w.val 1 = x) ∧ dist w.val (x • q) ≤ e n := by
    obtain ⟨w, hw, hw', hw''⟩ := (hlift d a hd' ha ha' x (hx'.trans hRB')).1
    have hwB : ‖w‖ ≤ B := by
      have h1 : ‖x • q‖ ≤ R * ‖q‖ := by
        rw [norm_smul, Real.norm_eq_abs]
        exact mul_le_mul_of_nonneg_right hx' (norm_nonneg _)
      have hi := dist_triangle w (x • q) 0
      rw [dist_zero_right, dist_zero_right] at hi
      linarith only [hi, hw'', he, h1, hRB]
    exact ⟨⟨w, by simpa using hwB⟩, hw, hw', hw''⟩
  have hmax (x : ℝ) (hx' : |x| ≤ R) (hm : v = m → 0 ≤ x) (j : BoundTrial B δ) :
      ∃ w, boundEdge w = boundEdge j ∧ dist (boundReg w) (x • q) ≤ e n ∧
        p.2 w ≤ g (D n ω) (A n ω) (r n ω) := by
    rcases j with t | t
    · have ha := hd.trans_le t.2.1.property.1
      obtain ⟨w, hw, hw', hw''⟩ := hl t.1.val t.2.1.val x (abs_le.mpr t.1.property)
        ha.le t.2.1.property.2 hx'
      refine ⟨.inl (t.1, t.2.1, w), rfl, hw'', ?_⟩
      rw [hsoft]
      exact hex.2.2.2 _ _ _ ⟨ha.le, fun e ↦ (ha.ne' e).elim⟩
        (hfeas w (fun hv ↦ (hw' hv).symm ▸ hm hv)) hw
    · obtain ⟨w, hw, hw', hw''⟩ := hl Y 0 x (hy.trans hb) le_rfl hB.le hx'
      refine ⟨.inr w, rfl, hw'', ?_⟩
      rw [hhard]
      exact hex.2.2.2 _ _ _ ⟨le_rfl, fun _ j ↦ hY.2 (mem_range_self j)⟩
        (hfeas w (fun hv ↦ (hw' hv).symm ▸ hm hv)) hw
  have hr' : |r n ω 1| ≤ M := (PiLp.norm_apply_le _ _).trans hr
  have htan := (hlift _ _ (hD.trans hb) hex.1.1 (hA.trans hb) _ (hr'.trans hb)).2
    _ (hr.trans hb) hex.2.2.1 rfl
  have hu : v = m → 0 ≤ r n ω 1 := by
    intro hv
    have hle := hex.2.1
    rw [← hv, jointTrial_one, le_add_iff_nonneg_right, le_div_iff₀ (by positivity),
      zero_mul] at hle
    exact hle
  have hcur (hv : v = m) (hp : 0 < r n ω 1) (x : ℝ) (hx' : x ∈ Icc (0 : ℝ) 1) :
      ∃ w : RegBox B, dist w.val ((r n ω 1 + x) • q) ≤ e n ∧
        g (D n ω) (A n ω) (r n ω) - C * x ^ 2 ≤ g (D n ω) (A n ω) w.val := by
    have hxr : |r n ω 1 + x| ≤ R := (abs_add_le _ _).trans
      ((add_le_add hr' ((abs_of_nonneg hx'.1).le.trans hx'.2)).trans hR)
    obtain ⟨w, hw, hw', hw''⟩ := hl _ _ _ (hD.trans hb) hex.1.1 (hA.trans hb) hxr
    exact ⟨w, hw'', hc hv hp x hx' w.val
      (by simpa only [Metric.mem_closedBall, dist_zero_right] using w.property) (hw' hv) hw⟩
  let u : RegBox B := ⟨r n ω, by simpa using hr.trans hb⟩
  have hfirst : p.1 = ⨅ i, depths s c n ω i := hcap.trans hY.csInf_eq.symm
  rcases hcase with ha | ⟨ha, hej⟩
  · let T : RegBox B → BoundTrial B δ := fun a ↦
      .inl (⟨D n ω, abs_le.mp (hD.trans hb)⟩, ⟨A n ω, ha, hA.trans hb⟩, a)
    obtain ⟨k, hk, he⟩ := mark_line p T (g (D n ω) (A n ω)) u (fun _ ↦ rfl)
      (fun _ ↦ rfl) (fun a ↦ hsoft (⟨_, abs_le.mp (hD.trans hb)⟩, ⟨_, ha, hA.trans hb⟩, a))
      htan hu hmax hcur
    refine ⟨(T u, k), hk, Prod.ext (Prod.ext ?_ (Prod.ext hfirst ?_)) he⟩
    · simp only [lineSample, freeSample, ite_eq_right (hd.trans_le ha).ne']
      rfl
    · exact hsoft (⟨_, abs_le.mp (hD.trans hb)⟩, ⟨_, ha, hA.trans hb⟩, u)
  · have heq (a : RegBox B) : p.2 (.inr a) = g (D n ω) (A n ω) a.val := by
      rw [hej, ha, hhard]
    obtain ⟨k, hk, he⟩ := mark_line p Sum.inr (g (D n ω) (A n ω)) u (fun _ ↦ rfl)
      (fun _ ↦ rfl) heq htan hu hmax hcur
    refine ⟨(.inr u, k), hk, Prod.ext (Prod.ext ?_ (Prod.ext hfirst (heq u))) he⟩
    change (capDepth s c box.R n ω, 0, r n ω, (1 : ℝ)) =
      (D n ω, A n ω, r n ω, if A n ω = 0 then 1 else 0)
    rw [hcap, hej, ha, ite_eq_left rfl]
end Asymptotics.ThinEdge
