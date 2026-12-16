module

public import Asymptotics.Families.EdgeLineMargins
import all Asymptotics.Families.EdgeMomentScore

set_option linter.style.header false

/-! # Uniform empirical log-scale bounds with varying shape

A local uniform law for the score in shape, displacement and log scale
controls every two-point scale comparison in one rectangle. Only the
score at the true shape needs zero expectation.

## Deviations

The derivative identity includes clipped residuals equal to zero.
The score envelope must work on the indicated compact rectangle.
-/

public section

open MeasureTheory Filter Set Real Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {v : ℝ} {φ : ℝ → ℝ → ℝ} {S : ℝ → ℝ → ℝ → ℝ}

private theorem lineFlat_of_event (s : IIDSample P ν)
    (hφ : ∀ u > 0, Continuous (φ u))
    (h : ∀ ε > (0 : ℝ), ∃ δ > 0, δ < v ∧ ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ u : ℝ, |u - v| ≤ δ → ScaleSlope (φ u) ε δ (fun i : Fin n ↦ s.obs i ω)) :
    LineScaleFlat s φ v := by
  intro ε hε
  obtain ⟨δ, hδ, hd, hh⟩ := h ε hε
  have hm (n : ℕ) : AEMeasurable (fun ω ↦ fun i : Fin n ↦ s.obs i ω) P :=
    aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  let X n := (hm n).mk (fun ω ↦ fun i : Fin n ↦ s.obs i ω)
  let H n := {x : Fin n → ℝ | ∀ u : ℝ, |u - v| ≤ δ → ScaleSlope (φ u) ε δ x}
  have hc (n : ℕ) : IsClosed (H n) := by
    unfold H
    simp only [ofPred_forall]
    refine isClosed_iInter fun u ↦ isClosed_iInter fun hu ↦ ?_
    exact slope_closed (hφ u (by linarith [(abs_le.mp hu).1])) ε δ n
  let F n := X n ⁻¹' H n
  have hg (n : ℕ) : MeasurableSet (F n) := (hm n).measurable_mk (hc n).measurableSet
  have hgood : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ F n := by
    filter_upwards [hh, ae_all_iff.mpr fun n ↦ (hm n).ae_eq_mk] with ω hw hx
    filter_upwards [hw] with n hn
    change X n ω ∈ H n
    rw [show X n ω = _ from (hx n).symm]
    exact hn
  refine ⟨δ, hδ, (tendsto_measure_compl_of_ae_eventually hg hgood).congr' ?_⟩
  filter_upwards with n
  apply measure_congr
  filter_upwards [(hm n).ae_eq_mk] with ω hw
  change (X n ω ∉ H n) ↔ _
  rw [show X n ω = _ from hw.symm]
  rfl

theorem lineScaleFlat_of_score {L : ℝ → ℝ} {c : ℝ}
    (s : IIDSample P (halfLaw L c)) (hv : 0 < v)
    (hφ : ∀ u > 0, Continuous (φ u))
    (hd : ∀ u > 0, ∀ y > 0, ∀ r, HasDerivAt (scaleLog (φ u) y) (S u y r) r)
    (hc : ∀ t : ℝ × ℝ × ℝ, 0 < t.1 → ContinuousAt (fun p ↦ S p.1 p.2.1 p.2.2) t)
    (hz : ∀ u > 0, ∀ r, S u 0 r = -1) (hm : (∫ x, S v x 0 ∂halfLaw L c) = 0)
    {H : ℝ → ℝ} (hi : Integrable H (halfLaw L c))
    (hb : ∀ u ∈ Icc (v / 2) (v + 1), ∀ x d r : ℝ, |d| ≤ 1 → |r| ≤ 1 →
      |S u (max (x - d) 0) r| ≤ H x) :
    LineScaleFlat s φ v := by
  have hd' (u : ℝ) (hu : 0 < u) (y : ℝ) (hy : 0 ≤ y) (r : ℝ) :
      HasDerivAt (scaleLog (φ u) y) (S u y r) r := by
    rcases hy.eq_or_lt with h0 | hp
    · rw [← h0, hz u hu]
      convert (hasDerivAt_id' r).neg.sub_const (φ u 0) using 1
      ext t
      simp [scaleLog]
    exact hd _ hu _ hp r
  let f (x : ℝ) (t : ℝ × ℝ × ℝ) := S t.1 (max (x - t.2.1) 0) t.2.2
  let K := Icc (v / 2) (v + 1) ×ˢ Icc (-1 : ℝ) 1 ×ˢ Icc (-1 : ℝ) 1
  have hc' (x : ℝ) : ContinuousOn (f x) K := by
    intro t ht
    apply ContinuousAt.continuousWithinAt
    exact (hc (t.1, max (x - t.2.1) 0, t.2.2) ((half_pos hv).trans_le ht.1.1)).comp
      (f := fun t : ℝ × ℝ × ℝ ↦ (t.1, max (x - t.2.1) 0, t.2.2)) (by fun_prop)
  have hx (t : ℝ × ℝ × ℝ) (ht : t ∈ K) : Continuous (fun x ↦ f x t) := by
    refine continuous_iff_continuousAt.mpr fun x ↦ ?_
    exact (hc (t.1, max (x - t.2.1) 0, t.2.2) ((half_pos hv).trans_le ht.1.1)).comp
      (f := fun x ↦ (t.1, max (x - t.2.1) 0, t.2.2)) (by fun_prop)
  have he : (∫ x, f x (v, 0, 0) ∂halfLaw L c) = 0 := by
    refine (integral_congr_ae ?_).trans hm
    have hp : ∀ᵐ x ∂halfLaw L c, 0 < x :=
      (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
    filter_upwards [hp] with x hpos
    simp [f, max_eq_left hpos.le]
  have hK : Icc (-1 : ℝ) 1 ∈ 𝓝 0 := Icc_mem_nhds (by norm_num) zero_lt_one
  have h0 : K ∈ 𝓝 (v,0,0) :=
    prod_mem_nhds (Icc_mem_nhds (half_lt_self hv) (by linarith)) (prod_mem_nhds hK hK)
  obtain ⟨G, hg, hs⟩ := s.local_sum_event (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
    h0 hc' (fun t ht ↦ (hx t ht).measurable) hi
    (fun x t ht ↦ hb _ ht.1 x _ _ (abs_le.mpr ht.2.1) (abs_le.mpr ht.2.2)) he
  apply lineFlat_of_event s hφ
  intro ε hε
  obtain ⟨δ, hδ, hu⟩ := hs ε hε
  let η := min (δ / 2) (v / 2)
  have hη : η < v := (min_le_right ..).trans_lt (half_lt_self hv)
  refine ⟨η, lt_min (half_pos hδ) (half_pos hv), hη, ?_⟩
  filter_upwards [hg] with ω hw
  filter_upwards [hu ω hw] with n hn u hu'
  apply slope_of_score (hd' u (by linarith [(abs_le.mp hu').1]))
  intro d r hd' hr
  have ht : dist (u,d,r) (v,0,0) < δ := by
    simpa [Prod.dist_eq, Real.dist_eq] using (max_le hu' (max_le hd' hr)).trans_lt
      ((min_le_left ..).trans_lt (half_lt_self hδ))
  simpa only [f, mul_zero, sub_zero, mul_comm ε] using hn (u,d,r) ht

end Asymptotics.ThinEdge
