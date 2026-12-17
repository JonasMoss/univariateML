module

public import Asymptotics.Families.EdgeBothEmpirical

import all Asymptotics.Families.BroadCalculus

set_option linter.style.header false

/-! # Uniform joint score and broad likelihood slope

The joint score is continuous where the reference observation is positive.
The empirical comparison tolerates nearby joins where clipping occurs.
The mean value bound then applies to the whole regular parameter ball.

## Deviations

The weight needs an integrable envelope under a unit displacement.
The population score has mean zero at the fixed truth.
-/

public section

open MeasureTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge

open JointCalculus RealInnerProductSpace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L N W : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {v c : ℝ}

local notation "E" => JointParam

private theorem score_cont (h : KernelRegular v N φ W) (x : ℝ) (hx : 0 < x) :
    ContinuousAt (fun p : ℝ × ℝ × E ↦ score (jointLog N φ (p.1 - p.2.1)) p.2.2)
      (x, 0, (jointPoint v).truth) := by
  let F (y : ℝ) := offset N - kernelLoss φ y
  let q := (jointPoint v).truth
  have hq : 0 < q 1 := h.pos
  have hs : ContDiffAt ℝ 2 (Function.uncurry F) (x, q) :=
    ((h.offset_smooth hq).comp (x, q) (f := Prod.snd) contDiffAt_snd).sub (h.smooth hq hx)
  have hc : ContinuousAt (fun z : ℝ × E ↦ score (F z.1) z.2) (x,q) :=
    riesz.continuous.continuousAt.comp (partial_smooth hs).continuousAt
  let g (p : ℝ × ℝ × E) := (max (p.1 - p.2.1) 0, p.2.2)
  have he : g (x, 0, q) = (x,q) := by simp [g, max_eq_left hx.le]
  rw [← he] at hc
  exact hc.comp (f := g) (x := (x,0,q)) (by unfold g; fun_prop)

private theorem slope_of_sum {δ ε : ℝ} {n : ℕ} {x : Fin n → ℝ}
    (h : KernelRegular v N φ W)
    (hp : ∀ z : E, dist z (jointPoint v).truth ≤ δ → 0 < z 1)
    (hs : ∀ p : ℝ × E, dist p (0, (jointPoint v).truth) ≤ δ →
      ‖∑ i, score (jointLog N φ (x i - p.1)) p.2‖ ≤ n * ε) :
    BothSlope N φ v ε δ x := by
  intro d hd z w hz hw
  let f (q : E) := ∑ i, jointLog N φ (x i - d) q
  let g (q : E) := ∑ i, score (jointLog N φ (x i - d)) q
  let K := Metric.closedBall (jointPoint v).truth δ
  have hd' (q : E) (hq : q ∈ K) : HasFDerivAt f (innerSL ℝ (g q)) q := by
    unfold g
    rw [map_sum]
    exact HasFDerivAt.fun_sum fun _ _ ↦ deriv_log (h.log_smooth (hp q hq) _)
  have hb (q : E) (hq : q ∈ K) : ‖innerSL ℝ (g q)‖ ≤ n * ε := by
    rw [innerSL_apply_norm]
    apply hs (d,q)
    simpa [Prod.dist_eq, Real.dist_eq] using
      max_le hd (show dist q (jointPoint v).truth ≤ δ from hq)
  have ht := (convex_closedBall (jointPoint v).truth δ).norm_image_sub_le_of_norm_hasFDerivWithin_le
    (f := f) (f' := fun q ↦ innerSL ℝ (g q)) (fun q hq ↦ (hd' q hq).hasFDerivWithinAt) hb
    (Metric.mem_closedBall.mpr hw) (Metric.mem_closedBall.mpr hz)
  rw [Real.norm_eq_abs, ← dist_eq_norm] at ht
  exact ht

theorem KernelRegular.both_flat (h : KernelRegular v N φ W)
    (s : IIDSample P (halfLaw L c)) {f : ℝ → E} {J : Matrix (Fin 2) (Fin 2) ℝ}
    (hg : ∀ {x}, 0 < x → HasFDerivAt (jointLog N φ x) (innerSL ℝ (f x))
      (jointPoint v).truth)
    (hs : ScoreMoments (halfLaw L c) f J)
    (hi : Integrable (fun x ↦ W (max x 0)) (halfLaw L c))
    {K : ℝ} (hw : ∀ x > 0, ∀ y ≥ 0, y ≤ 1 + x → W y ≤ K * W x) :
    BothFlat s N φ v := by
  let q := (jointPoint v).truth
  let F (x : ℝ) (p : ℝ × E) := score (jointLog N φ (x - p.1)) p.2
  let t := ((0 : ℝ),q)
  have hm : Measurable (fun x ↦ F x t) := by
    simpa only [F, t, sub_zero] using (h.meas_derivatives (q := q) h.pos).1
  obtain ⟨C, hC, hb⟩ := h.log_bound
  let H x := C * K * W (max x 0)
  have hH : Integrable H (halfLaw L c) := hi.const_mul (C * K)
  have hM : Measurable H := measurable_const.mul (h.meas.comp (measurable_id.max measurable_const))
  have hb' : ∀ᶠ p in 𝓝 t, ∀ x > 0, ‖F x p‖ ≤ H x := by
    filter_upwards [(continuous_snd.tendsto t).eventually hb,
      (continuous_fst.tendsto t).eventually (lt_mem_nhds (by norm_num : (-1 : ℝ) < 0))]
      with p hp hd x hx
    have hh := hw x hx (max (x - p.1) 0) (le_max_right ..) (max_le (by linarith) (by linarith))
    unfold H
    rw [max_eq_left hx.le, mul_assoc]
    exact ((le_add_of_nonneg_right (norm_nonneg _)).trans (hp (x - p.1))).trans
      (mul_le_mul_of_nonneg_left hh hC.le)
  have hfi : Integrable (fun x ↦ F x t) (halfLaw L c) :=
    hH.mono' hm.aestronglyMeasurable ((halfLaw_pos L c).mono fun x hx ↦ hb'.self_of_nhds x hx)
  have he : (∫ x, F x t ∂halfLaw L c) = 0 := by
    let z := ∫ x, F x t ∂halfLaw L c
    apply (inner_self_eq_zero (𝕜 := ℝ)).mp
    change innerSL ℝ z (∫ x, F x t ∂halfLaw L c) = 0
    rw [← (innerSL ℝ z).integral_comp_comm hfi]
    refine (integral_congr_ae ?_).trans (hs.centered z)
    filter_upwards [halfLaw_pos L c] with x hx
    have hEq : F x t = f x := by
      simp only [F, t, sub_zero, q, score, (hg hx).fderiv]
      exact (InnerProductSpace.toDual ℝ E).symm_apply_apply _
    rw [hEq]
    exact real_inner_comm (f x) z
  intro ε hε
  obtain ⟨δ, hd, hgood⟩ := joint_empirical_small (t₀ := t) (f := F)
    s (score_cont h) hm he hH hM hb' hε
  obtain ⟨r, hr, hpos⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp h.near
  refine ⟨min δ r, lt_min hd hr, tendsto_of_tendsto_of_tendsto_of_le_of_le
    tendsto_const_nhds hgood (fun _ ↦ bot_le) ?_⟩
  intro n
  apply measure_mono
  intro ω hbad hpass
  exact hbad (slope_of_sum h (fun _ hh ↦ hpos (Metric.mem_closedBall.mpr
    (hh.trans (min_le_right ..)))) (fun p hp ↦ hpass p (hp.trans (min_le_left ..))))

end Asymptotics.ThinEdge
