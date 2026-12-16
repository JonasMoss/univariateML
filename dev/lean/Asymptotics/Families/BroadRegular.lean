module

public import Asymptotics.Families.BroadCalculus
public import Asymptotics.Families.BroadWeight

set_option linter.style.header false

/-! # A weighted derivative criterion for scale and shape

One weight controls both derivatives of the unnormalized loss. A common
Lebesgue envelope for the weighted kernels then controls the score, the
Hessian under the sampling law and both derivatives of the density.

## Deviations

Clipping acts on the observation alone. The shape must be strictly
positive in the ambient model. A fitted lower bound on shape may still
pass through the true parameter.
-/

@[expose] public section

open MeasureTheory Filter Set Topology Real

namespace Asymptotics.ThinEdge
open JointCalculus

local notation "E" => JointParam

noncomputable def offset (N : ℝ → ℝ) (q : E) := N (q 1) - q 0
noncomputable def kernelLoss (φ : ℝ → ℝ → ℝ) (x : ℝ) (q : E) := φ (q 1) (x / exp (q 0))

structure KernelRegular (v : ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (W : ℝ → ℝ) : Prop where
  pos : 0 < v
  norm_smooth : ∀ {u}, 0 < u → ContDiffAt ℝ 2 N u
  smooth : ∀ {q : E}, 0 < q 1 → ∀ {x}, 0 < x →
    ContDiffAt ℝ 2 (Function.uncurry (kernelLoss φ)) (x, q)
  zero : ∀ {u}, 0 < u → φ u 0 = 0
  meas : Measurable W
  lower : ∀ x, 0 ≤ x → 1 ≤ W x
  bound : ∃ C > 0, ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 ≤ x →
    size (kernelLoss φ x) q ≤ C * W x
  weight : ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
    ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 < x →
      exp (-φ (q 1) (x / exp (q 0))) * (W x) ^ 2 ≤ B x

namespace KernelRegular

variable {v : ℝ} {N W : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {q : E}
  (h : KernelRegular v N φ W)

include h

theorem offset_smooth (hq : 0 < q 1) : ContDiffAt ℝ 2 (offset N) q := by
  have hp (i : Fin 2) : ContDiffAt ℝ 2 (fun p : E ↦ p i) q :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).contDiff.contDiffAt
  exact ((h.norm_smooth hq).comp q (hp 1)).sub (hp 0)

theorem kernel_smooth (hq : 0 < q 1) {x : ℝ} (hx : 0 ≤ x) :
    ContDiffAt ℝ 2 (kernelLoss φ x) q := by
  rcases hx.eq_or_lt with he | hx
  · subst x
    have hp : ∀ᶠ p : E in 𝓝 q, 0 < p 1 :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually
        (lt_mem_nhds hq)
    apply (contDiffAt_const (c := (0 : ℝ))).congr_of_eventuallyEq
    filter_upwards [hp] with p hpos
    rw [kernelLoss, zero_div, h.zero hpos]
  exact (h.smooth hq hx).comp q (f := fun p ↦ (x, p)) (by fun_prop)

theorem log_smooth (hq : 0 < q 1) (x : ℝ) : ContDiffAt ℝ 2 (jointLog N φ x) q :=
  (h.offset_smooth hq).sub (h.kernel_smooth hq (le_max_right x 0))

theorem meas_derivatives (hq : 0 < q 1) :
    Measurable (fun x ↦ score (jointLog N φ x) q) ∧
    Measurable (fun x ↦ hess (jointLog N φ x) q) := by
  let F (x : ℝ) := offset N - kernelLoss φ x
  have hs (x : ℝ) (hx : 0 < x) : ContDiffAt ℝ 2 (Function.uncurry F) (x, q) :=
    ((h.offset_smooth hq).comp (x, q) (f := Prod.snd) contDiffAt_snd).sub (h.smooth hq hx)
  exact ⟨measurable_clipped (F := F) (G := fun f ↦ score f q)
    (fun x hx ↦ score_cont_data (hs x hx)),
    measurable_clipped (F := F) (G := fun f ↦ hess f q)
      (fun x hx ↦ hess_cont_data (hs x hx))⟩

theorem near : ∀ᶠ q in 𝓝 (jointPoint v).truth, 0 < q 1 :=
  (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually
    (lt_mem_nhds h.pos)

theorem log_bound :
    ∃ C > 0, ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ,
      ‖score (jointLog N φ x) q‖ + ‖hess (jointLog N φ x) q‖ ≤ C * W (max x 0) := by
  obtain ⟨K, hK, hb⟩ := h.bound
  let p := (jointPoint v).truth
  let M := size (offset N) p + 1
  have hm : 0 < M := by unfold M size; positivity
  have ho : ContDiffAt ℝ 2 (offset N) p := h.offset_smooth (q := p) h.pos
  refine ⟨M + K, by positivity, ?_⟩
  filter_upwards [hb, h.near, (size_cont ho).eventually
    (gt_mem_nhds (lt_add_one (size (offset N) p)))] with q hq hp hM x
  rw [score_norm, add_mul]
  refine (add_le_add le_rfl (hess_le _ _)).trans ?_
  have hx := le_max_right x (0 : ℝ)
  apply (size_sub (h.offset_smooth hp) (h.kernel_smooth hp hx)).trans
  exact add_le_add (hM.le.trans (le_mul_of_one_le_right hm.le (h.lower _ hx))) (hq _ hx)

theorem data {L : ℝ → ℝ} {c : ℝ} (hc : 0 < c) (hL : Continuous L)
    (hd : ∀ x, halfDensity L c x = c * exp (-φ v x)) :
    Nonempty (JointLoss (halfLaw L c) v N φ (fun x ↦ score (jointLog N φ x))
      (fun x ↦ hess (jointLog N φ x))) := by
  obtain ⟨C, _, hb⟩ := h.log_bound
  obtain ⟨r, hr, hsub⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp (h.near.and hb)
  have hi := integrable_weight hc hL hd h.meas h.lower h.weight
  refine ⟨⟨r, hr, subset_univ _, ?_, ?_, ?_, ?_, _, hi.const_mul C, ?_⟩⟩
  · exact fun x _ hq ↦ deriv_log (h.log_smooth (hsub hq).1 x)
  · exact fun x _ hq ↦ deriv_score (h.log_smooth (hsub hq).1 x)
  · exact fun x _ hq ↦ (hess_cont (h.log_smooth (hsub hq).1 x)).continuousWithinAt
  · exact fun _ hq ↦ (h.meas_derivatives (hsub hq).1).2
  exact fun x _ hq ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans ((hsub hq).2 x)

theorem domination :
    JointDomination v N φ (fun x ↦ score (jointLog N φ x))
      (fun x ↦ hess (jointLog N φ x)) := by
  refine ⟨h.near.mono fun _ hq ↦ (h.meas_derivatives hq).1, ?_⟩
  obtain ⟨C, hC, hb⟩ := h.log_bound
  obtain ⟨B, hi, hw⟩ := h.weight
  let p := (jointPoint v).truth
  let M := exp (offset N p) + 1
  have hm : 0 < M := by unfold M; positivity
  have ho : ContDiffAt ℝ 2 (offset N) p := h.offset_smooth (q := p) h.pos
  refine ⟨_, hi.const_mul (M * (C + C ^ 2)), ?_⟩
  filter_upwards [hb, hw, (Real.continuous_exp.continuousAt.comp ho.continuousAt).eventually
    (gt_mem_nhds (lt_add_one (exp (offset N p))))] with q hq hw' hM x hx
  let F := jointLog N φ x
  have he : exp (jointLog N φ x q) =
      exp (offset N q) * exp (-φ (q 1) (x / exp (q 0))) := by
    rw [jointLog, max_eq_left hx.le, sub_eq_add_neg _ (φ _ _), exp_add]
    rfl
  have hq' := hq x
  rw [max_eq_left hx.le] at hq'
  have hsq := pow_le_pow_left₀ (norm_nonneg _)
    ((le_add_of_nonneg_right (norm_nonneg _)).trans hq') 2
  rw [mul_pow] at hsq
  have hW := h.lower x hx.le
  have hle : W x ≤ W x ^ 2 := by nlinarith
  have hsum : ‖score F q‖ + ‖score F q‖ ^ 2 + ‖hess F q‖ ≤ (C + C ^ 2) * W x ^ 2 := by
    rw [add_mul, add_right_comm]
    exact add_le_add (hq'.trans (mul_le_mul_of_nonneg_left hle hC.le)) hsq
  rw [he]
  refine (mul_le_mul (mul_le_mul_of_nonneg_right hM.le (exp_pos _).le) hsum
    (by positivity) (by exact mul_nonneg hm.le (exp_pos _).le)).trans ?_
  refine le_trans (le_of_eq ?_)
    (mul_le_mul_of_nonneg_left (hw' x hx) (show 0 ≤ M * (C + C ^ 2) by positivity))
  ring

end KernelRegular
end Asymptotics.ThinEdge
