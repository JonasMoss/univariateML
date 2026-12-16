module

public import Asymptotics.Families.EdgeLineObjective
import Mathlib.Analysis.Calculus.ContDiff.WithLp

set_option linter.style.header false

/-! # Shape derivatives on the held moment chart

The second derivative of a log kernel along a smooth chart contains
the Hessian evaluated on the velocity and the score evaluated on the
acceleration. Both chart derivatives are locally bounded. The same
weight therefore controls curvature along the chart.

## Deviations

The shape variable is in physical units. The derivative bounds are
local in the chart and uniform in nonnegative residuals.
-/

public section

open Filter Real Set Topology RealInnerProductSpace
namespace Asymptotics.ThinEdge

open JointCalculus

variable {v : ℝ} {N W : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {G : LinePoint → ℝ}

section Direction
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

private noncomputable def slope (F : LinePoint → E) (p : LinePoint) :=
  fderiv ℝ F p ((0, 0), 1)

private theorem slope_deriv {F : LinePoint → E} {p : LinePoint}
    (hF : DifferentiableAt ℝ F p) :
    HasDerivAt (fun t ↦ F (p.1, t)) (slope F p) p.2 := by
  have hp : HasDerivAt (fun t ↦ (p.1, t)) ((0, 0), 1) p.2 :=
    (hasDerivAt_const p.2 p.1).prodMk (hasDerivAt_id' p.2)
  exact hF.hasFDerivAt.comp_hasDerivAt p.2 hp

private theorem slope_bound {F : LinePoint → E} {p : LinePoint}
    (hF : ContDiffAt ℝ 2 F p) :
    ∃ M > (0 : ℝ), ∀ᶠ q : LinePoint in 𝓝 p,
      HasDerivAt (fun t ↦ F (q.1, t)) (slope F q) q.2 ∧
      HasDerivAt (fun t ↦ slope F (q.1, t)) (slope (slope F) q) q.2 ∧
      ‖slope F q‖ ≤ M ∧ ‖slope (slope F) q‖ ≤ M := by
  have hg : ContDiffAt ℝ 1 (slope F) p :=
    (hF.fderiv_right (m := 1) (by norm_num)).clm_apply contDiffAt_const
  have hh : ContDiffAt ℝ 0 (slope (slope F)) p :=
    (hg.fderiv_right (m := 0) (by simp)).clm_apply contDiffAt_const
  let M := ‖slope F p‖ + ‖slope (slope F) p‖ + 1
  have hm : ‖slope F p‖ < M := by unfold M; linarith [norm_nonneg (slope (slope F) p)]
  have hn : ‖slope (slope F) p‖ < M := by unfold M; linarith [norm_nonneg (slope F p)]
  refine ⟨M, (norm_nonneg _).trans_lt hm, ?_⟩
  filter_upwards [hF.eventually (by simp), hg.eventually (by simp),
    hg.continuousAt.norm.eventually (gt_mem_nhds hm),
    hh.continuousAt.norm.eventually (gt_mem_nhds hn)] with q hf hg ha hb
  exact ⟨slope_deriv (hf.differentiableAt (by simp)), slope_deriv (hg.differentiableAt one_ne_zero),
    ha.le, hb.le⟩

end Direction

private theorem log_curve (h : KernelRegular v N φ W)
    (hG : G ((0, 0), v) = 0) (hs : ContDiffAt ℝ 2 G ((0, 0), v)) :
    ∃ C > (0 : ℝ), ∃ g k : ℝ → LinePoint → ℝ, ∀ᶠ p : LinePoint in 𝓝 ((0, 0), v),
      ∀ y : ℝ, 0 ≤ y →
      HasDerivAt (fun t ↦ jointLog N φ y (lineParam G (p.1, t))) (g y p) p.2 ∧
      HasDerivAt (fun t ↦ g y (p.1, t)) (k y p) p.2 ∧ ‖k y p‖ ≤ C * W y := by
  let F := lineParam G
  have hF : ContDiffAt ℝ 2 F ((0, 0), v) := by
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i
    · exact hs
    exact contDiffAt_snd
  have ht : Tendsto F (𝓝 ((0, 0), v)) (𝓝 (jointPoint v).truth) := by
    have he : F ((0, 0), v) = (jointPoint v).truth := by simp [F, lineParam, hG, jointPoint]
    rw [← he]
    exact hF.continuousAt
  obtain ⟨M, hm, hd⟩ := slope_bound hF
  obtain ⟨C, hc, hb⟩ := h.log_bound
  refine ⟨C * M + C * M ^ 2, by positivity,
    fun y p ↦ ⟪score (jointLog N φ y) (F p), slope F p⟫,
    fun y p ↦ ⟪score (jointLog N φ y) (F p), slope (slope F) p⟫ +
      ⟪hess (jointLog N φ y) (F p) (slope F p), slope F p⟫, ?_⟩
  filter_upwards [hd, ht.eventually h.near, ht.eventually hb] with p hd hp hb y hy
  obtain ⟨hf, hg, ha, hk⟩ := hd
  have hlog := h.log_smooth hp y
  have hlog₁ := (JointCalculus.deriv_log hlog).comp_hasDerivAt p.2 hf
  refine ⟨hlog₁, ?_, ?_⟩
  · exact ((deriv_score hlog).comp_hasDerivAt p.2 hf).inner ℝ hg
  have hsum := hb y
  rw [max_eq_left hy] at hsum
  have hb₁ := (le_add_of_nonneg_right (norm_nonneg _)).trans hsum
  have hb₂ := (le_add_of_nonneg_left (norm_nonneg _)).trans hsum
  refine (norm_add_le _ _).trans ?_
  rw [add_mul, mul_right_comm C M, mul_right_comm C (M ^ 2), sq, ← mul_assoc]
  apply add_le_add
  · exact (norm_inner_le_norm _ _).trans (mul_le_mul hb₁ hk (norm_nonneg _)
      ((norm_nonneg _).trans hb₁))
  refine (norm_inner_le_norm _ _).trans ?_
  have he := (ContinuousLinearMap.le_opNorm (hess (jointLog N φ y) (F p)) (slope F p)).trans
    (mul_le_mul hb₂ ha (norm_nonneg _) ((norm_nonneg _).trans hb₂))
  exact mul_le_mul he ha (norm_nonneg _) ((norm_nonneg _).trans he)


theorem KernelRegular.line_curve (h : KernelRegular v N φ W)
    {S : ℝ → ℝ → JointParam → Prop} (hg : LineChart v S G) :
    ∃ C > (0 : ℝ), ∃ g k : ℝ → ℝ → LinePoint → ℝ, ∀ᶠ p : LinePoint in 𝓝 ((0, 0), v),
      ∀ y w : ℝ, 0 ≤ y → 0 ≤ w →
      HasDerivAt (fun t ↦ lineTerm N φ G y w (p.1, t)) (g y w p) p.2 ∧
      HasDerivAt (fun t ↦ g y w (p.1, t)) (k y w p) p.2 ∧
      ‖k y w p‖ ≤ C * (W y + W w) := by
  obtain ⟨C, hc, g, k, hg₁⟩ := log_curve h hg.1 hg.2.1
  obtain ⟨D, hd, f, l, hg₂⟩ := log_curve (G := fun _ ↦ 0) h rfl contDiffAt_const
  have hoff : ContDiffAt ℝ 2 (lineOffset N G) ((0, 0), v) := by
    apply ((h.norm_smooth h.pos).comp (f := Prod.snd) _ contDiffAt_snd).add
    apply ContDiffAt.log
    · exact contDiffAt_const.add (contDiffAt_fst.snd.div hg.2.1.exp (exp_pos _).ne')
    simp
  obtain ⟨M, hm, hM⟩ := slope_bound hoff
  refine ⟨C + D + M, by positivity, fun y w p ↦ g y p + f w p - slope (lineOffset N G) p,
    fun y w p ↦ k y p + l w p - slope (slope (lineOffset N G)) p, ?_⟩
  filter_upwards [hg₁, hg₂, hM] with p hy hw hoff y w h₁ h₂
  obtain ⟨hgy, hky, hby⟩ := hy y h₁
  obtain ⟨hfw, hlw, hbw⟩ := hw w h₂
  obtain ⟨ho, ho', _, hbo⟩ := hoff
  refine ⟨(hgy.add hfw).sub ho, (hky.add hlw).sub ho', ?_⟩
  refine (norm_sub_le _ _).trans (add_le_add ((norm_add_le _ _).trans (add_le_add hby hbw))
    hbo |>.trans ?_)
  have hey := h.lower _ h₁
  have hew := h.lower _ h₂
  rw [add_mul, add_mul]
  exact add_le_add (add_le_add
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (zero_le_one.trans hew)) hc.le)
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (zero_le_one.trans hey)) hd.le))
    (le_mul_of_one_le_right hm.le (hey.trans (le_add_of_nonneg_right (zero_le_one.trans hew))))

end Asymptotics.ThinEdge
