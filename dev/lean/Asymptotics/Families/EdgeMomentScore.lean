module

public import Asymptotics.Families.EdgeMomentSlope

set_option linter.style.header false

/-! # Controlling scale changes using the clipped score

A bound on the empirical score throughout a rectangle gives a two-point
comparison by the mean value inequality. The rectangle includes clipped
observations equal to zero.

## Deviations

The score must differentiate the scale term at every nonnegative
residual, including zero.
-/

public section

open MeasureTheory Filter Set Real Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {φ : ℝ → ℝ} {S : ℝ → ℝ → ℝ} {ε δ : ℝ}

private theorem slope_of_score {n : ℕ} {x : Fin n → ℝ}
    (hd : ∀ y : ℝ, 0 ≤ y → ∀ r, HasDerivAt (scaleLog φ y) (S y r) r)
    (h : ∀ d r : ℝ, |d| ≤ δ → |r| ≤ δ →
      |∑ i, S (max (x i - d) 0) r| ≤ n * ε) :
    ScaleSlope φ ε δ x := by
  intro d t u hd' ht hu
  let F (r : ℝ) := ∑ i, broadGain φ (x i) d r
  let D (r : ℝ) := ∑ i, S (max (x i - d) 0) r
  have hf (r : ℝ) : HasDerivAt F (D r) r :=
    HasDerivAt.fun_sum fun i _ ↦ (hd _ (le_max_right _ _) r).add_const (φ (x i))
  have hb (r : ℝ) (hr : r ∈ Icc (-δ) δ) : ‖D r‖ ≤ n * ε := by
    rw [Real.norm_eq_abs]
    exact h d r hd' (abs_le.mpr hr)
  simpa only [Real.norm_eq_abs] using
    (convex_Icc (-δ) δ).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun r _ ↦ (hf r).hasDerivWithinAt) hb (abs_le.mp hu) (abs_le.mp ht)

private theorem slope_closed (hφ : Continuous φ) (ε δ : ℝ) (n : ℕ) :
    IsClosed {x : Fin n → ℝ | ScaleSlope φ ε δ x} := by
  unfold ScaleSlope
  simp only [ofPred_forall]
  repeat' apply isClosed_iInter; intro
  exact isClosed_le (by unfold broadGain; fun_prop) continuous_const

theorem scaleFlat_of_event [IsProbabilityMeasure P] (s : IIDSample P ν)
    (hφ : Continuous φ)
    (hd : ∀ y : ℝ, 0 ≤ y → ∀ r, HasDerivAt (scaleLog φ y) (S y r) r)
    (h : ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ d r : ℝ, |d| ≤ δ → |r| ≤ δ →
        |∑ i : Fin n, S (max (s.obs i ω - d) 0) r| ≤ n * ε) :
    ScaleFlat s φ := by
  intro ε hε
  obtain ⟨δ, hδ, hh⟩ := h ε hε
  have hm (n : ℕ) : AEMeasurable (fun ω ↦ fun i : Fin n ↦ s.obs i ω) P :=
    aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  let X n := (hm n).mk (fun ω ↦ fun i : Fin n ↦ s.obs i ω)
  let G n := {ω | ScaleSlope φ ε δ (X n ω)}
  have hg (n : ℕ) : MeasurableSet (G n) :=
    (hm n).measurable_mk (slope_closed hφ ε δ n).measurableSet
  have hgood : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hh, ae_all_iff.mpr fun n ↦ (hm n).ae_eq_mk] with ω hw hx
    filter_upwards [hw] with n hn
    change ScaleSlope φ ε δ (X n ω)
    rw [show X n ω = _ from (hx n).symm]
    exact slope_of_score hd hn
  refine ⟨δ, hδ, (tendsto_measure_compl_of_ae_eventually hg hgood).congr' ?_⟩
  filter_upwards with n
  apply measure_congr
  filter_upwards [(hm n).ae_eq_mk] with ω hw
  change (¬ ScaleSlope φ ε δ (X n ω)) ↔ _
  rw [show X n ω = _ from hw.symm]

theorem ScaleLoss.flat [IsProbabilityMeasure P] {L : ℝ → ℝ} {c I : ℝ} {J : ℝ → ℝ → ℝ}
    (h : ScaleLoss (halfLaw L c) φ S J I) (s : IIDSample P (halfLaw L c))
    (hφ : Continuous φ) (hc : Continuous (Function.uncurry S))
    (hz : ∀ r, S 0 r = -1) (hm : (∫ x, S x 0 ∂halfLaw L c) = 0)
    {H : ℝ → ℝ} (hi : Integrable H (halfLaw L c))
    (hb : ∀ x d r : ℝ, |d| ≤ 1 → |r| ≤ 1 → |S (max (x - d) 0) r| ≤ H x) :
    ScaleFlat s φ := by
  have hd (y : ℝ) (hy : 0 ≤ y) (r : ℝ) : HasDerivAt (scaleLog φ y) (S y r) r := by
    rcases hy.eq_or_lt with h0 | hp
    · rw [← h0, hz]
      convert (hasDerivAt_id' r).neg.sub_const (φ 0) using 1
      ext t
      simp [scaleLog]
    exact h.score _ hp r
  let f (x : ℝ) (t : ℝ × ℝ) := S (max (x - t.1) 0) t.2
  have hc' (x : ℝ) : Continuous (f x) := hc.comp
    (show Continuous (fun t : ℝ × ℝ ↦ (max (x - t.1) 0, t.2)) by fun_prop)
  have hx (t : ℝ × ℝ) : Continuous (fun x ↦ f x t) := hc.comp
    (show Continuous (fun x ↦ (max (x - t.1) 0, t.2)) by fun_prop)
  have he : (∫ x, f x (0, 0) ∂halfLaw L c) = 0 := by
    refine (integral_congr_ae ?_).trans hm
    have hp : ∀ᵐ x ∂halfLaw L c, 0 < x :=
      (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
    filter_upwards [hp] with x hpos
    simp [f, max_eq_left hpos.le]
  have hK : Icc (-1 : ℝ) 1 ∈ 𝓝 0 := Icc_mem_nhds (by norm_num) zero_lt_one
  obtain ⟨G, hg, hs⟩ := s.local_sum_event (isCompact_Icc.prod isCompact_Icc)
    (prod_mem_nhds hK hK) (fun x ↦ (hc' x).continuousOn) (fun t _ ↦ (hx t).measurable)
    hi (fun x t ht ↦ hb x _ _ (abs_le.mpr ht.1) (abs_le.mpr ht.2)) he
  apply scaleFlat_of_event s hφ hd
  intro ε hε
  obtain ⟨δ, hδ, hu⟩ := hs ε hε
  refine ⟨δ / 2, half_pos hδ, ?_⟩
  filter_upwards [hg] with ω hw
  filter_upwards [hu ω hw] with n hn d r hd' hr
  have ht : dist (d, r) ((0 : ℝ), (0 : ℝ)) < δ := by
    simpa [Prod.dist_eq, Real.dist_eq] using (max_le hd' hr).trans_lt (half_lt_self hδ)
  simpa only [f, mul_zero, sub_zero, mul_comm ε] using hn (d, r) ht

end Asymptotics.ThinEdge
