module

public import Asymptotics.Families.EdgeTrials

set_option linter.style.header false

/-! # Joint convergence of the held-shape likelihood on both branches

The soft likelihood and the best admissible hard join in a bounded
window depend on a single collection of rare observations. The joint
limit retains the first depth as well as both objective functions.
The same Gaussian score appears in both regular terms.

## Deviations

This is weak convergence for each fixed window. The contact depth is
capped at the right edge of that window. No uniqueness assumption is
needed for the convergence of the objective functions themselves.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
namespace Asymptotics.ThinEdge.Trials
open HalfFacePathLaw HalfPoissonFiniteLaw

local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 1) (𝕜 := ℝ)

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c v I : ℝ}
  (q : Trials T c) (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))

noncomputable def approxPath (f : ℝ → ℝ) (I : ℝ) (n : ℕ) (ω : Ω) :=
  q.limit I (markPath s (augment c q.R (q.mark h)) n ω, normalizedScore s (scalarScore f) n ω)

omit [CompactSpace T] in
theorem approx_depth (f : ℝ → ℝ) (I : ℝ) (n : ℕ) (ω : Ω) :
    (q.approxPath h s f I n ω).1 = capDepth s c q.R n ω :=
  capDepth_eq s c q.R (q.mark h) n ω

omit [CompactSpace T] in
theorem approx_soft (f : ℝ → ℝ) (I : ℝ) (n : ℕ) (ω : Ω) (t : T) :
    (q.approxPath h s f I n ω).2 (.inl t) =
      empirical (L v) (depths s c n ω) (q.D t) (q.A t) +
      ⟪normalizedScore s (scalarScore f) n ω, q.η t⟫ -
        ⟪op (scalarInfo I) (q.η t), q.η t⟫ / 2 := by
  change field (scalarInfo I) q.η q.D.continuous q.A.continuous
    (markPart (markPath s (augment c q.R (q.mark h)) n ω), normalizedScore s (scalarScore f) n ω)
    t = _
  rw [markPart_markPath]
  exact field_apply h s q.η q.D.continuous q.A.continuous continuous_const q.widths
    (fun _ ↦ h.shape) n ω t

omit [CompactSpace T] in
theorem approx_hard (f : ℝ → ℝ) (I : ℝ) (n : ℕ) (ω : Ω) (t : U) :
    (q.approxPath h s f I n ω).2 (.inr t) =
      empirical (L v) (depths s c n ω) (capDepth s c q.R n ω) 0 +
      ⟪normalizedScore s (scalarScore f) n ω, q.κ t⟫ -
        ⟪op (scalarInfo I) (q.κ t), q.κ t⟫ / 2 := by
  change (q.approxPath h s f I n ω).1 - 0 - 0 + _ - _ = _
  simp [q.approx_depth h s, empirical, h.zero _ h.shape]

theorem approx_limit [IsProbabilityMeasure P]
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I)) :
    TendstoInDistribution (q.approxPath h s f I) atTop (q.limit I)
      (fun _ ↦ P) (q.law h I) := by
  let _ := compound_probability (c := c) q.pos
    (augment_cont c q.R (q.mark_cont h)).measurable
  exact (h.marked_joint s hs q.pos (augment_cont c q.R (q.mark_cont h))
    (augment_zero h.peak q.pos (q.mark_zero h))).continuous_comp
      (windowField_cont (c * q.R) I q.η q.κ q.D.continuous q.A.continuous)

theorem both_limit [IsProbabilityMeasure P] (hφ : Continuous φ)
    (hb : BroadExpansion s φ f c I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I)) :
    TendstoInDistribution (q.actual h s hφ) atTop (q.limit I) (fun _ ↦ P) (q.law h I) := by
  have hw := q.approx_limit h s hs
  have hy := q.actual_meas h s hφ
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hw ?_ hy
  refine tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((hy n).sub (hw.forall_aemeasurable n)).aestronglyMeasurable) ?_
  let M := c * q.R + ‖q.D‖ + ‖q.A‖ + ‖q.η‖ + ‖q.κ‖
  have hB := mul_pos h.peak q.pos
  have hM : 0 < M := by unfold M; positivity
  have hd : ‖q.D‖ ≤ M := by unfold M; linarith [norm_nonneg q.A, norm_nonneg q.η, norm_nonneg q.κ]
  have ha : ‖q.A‖ ≤ M := by unfold M; linarith [norm_nonneg q.D, norm_nonneg q.η, norm_nonneg q.κ]
  have he : ‖q.η‖ ≤ M := by unfold M; linarith [norm_nonneg q.D, norm_nonneg q.A, norm_nonneg q.κ]
  have hk : ‖q.κ‖ ≤ M := by unfold M; linarith [norm_nonneg q.D, norm_nonneg q.A, norm_nonneg q.η]
  have hc : c * q.R ≤ M := by
    unfold M
    linarith [norm_nonneg q.D, norm_nonneg q.A, norm_nonneg q.η, norm_nonneg q.κ]
  filter_upwards [hb.approx h.peak hM, sample_pos s] with ω hω hx
  refine Metric.tendsto_nhds.mpr fun ε hε ↦ ?_
  filter_upwards [hω _ (half_pos hε)] with n hn
  rw [Pi.zero_apply, dist_zero_right, Pi.sub_apply, Pi.sub_apply, Prod.norm_def]
  refine lt_of_le_of_lt (max_le ?_ ?_) (half_lt_self hε)
  · change ‖capDepth s c q.R n ω - (q.approxPath h s f I n ω).1‖ ≤ _
    rw [approx_depth, sub_self, norm_zero]
    exact (half_pos hε).le
  refine (ContinuousMap.norm_le _ (half_pos hε).le).mpr ?_
  rintro (t | t) <;> rw [Prod.snd_sub, ContinuousMap.sub_apply, Real.norm_eq_abs]
  · rw [approx_soft]
    have hr : |q.η t 0| ≤ M := ((PiLp.norm_apply_le _ _).trans (q.η.norm_coe_le_norm t)).trans he
    have ht : |q.A t| ≤ M := (q.A.norm_coe_le_norm t).trans ha
    exact hn _ _ _ _ ((q.D.norm_coe_le_norm t).trans hd) (q.widths t).le
      ((le_abs_self _).trans ht) hr
  · rw [approx_hard]
    have hr : |q.κ t 0| ≤ M := ((PiLp.norm_apply_le _ _).trans (q.κ.norm_coe_le_norm t)).trans hk
    have hm := capDepth_least s h.peak q.pos n hx
    have hp : 0 ≤ capDepth s c q.R n ω := by
      rcases hm.1 with h' | ⟨i,h'⟩
      · exact h'.symm ▸ hB.le
      · rw [← h', depths]
        exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
    exact hn _ _ _ _ ((abs_of_nonneg hp).le.trans ((hm.2 (mem_insert _ _)).trans hc))
      le_rfl hM.le hr

end Asymptotics.ThinEdge.Trials
