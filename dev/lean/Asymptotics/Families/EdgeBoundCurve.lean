module

public import Asymptotics.Families.EdgeBoundOpt
public import Asymptotics.Families.BroadRegular

set_option linter.style.header false

/-! # Curvature of a local shape perturbation

At an interior local maximum the shape derivative vanishes. The Hessian
bound for the joint log likelihood controls variations of this derivative
and hence bounds the loss from increasing the shape. Each differentiation
along the scaled shape line supplies an inverse square root of sample size.

## Deviations

The observations in the comparison are fixed nonnegative residuals.
The bound applies to bounded scaled displacements and uses their empirical
weight average. It does not require an iid assumption.
-/

public section

open Filter Topology Set Real RealInnerProductSpace
namespace Asymptotics.ThinEdge

private theorem lower_of_curvature {F G H : ℝ → ℝ} {t u K : ℝ}
    (hu : 0 ≤ u) (hK : 0 ≤ K) (hm : IsLocalMax F t)
    (hf : ∀ z ∈ Icc t (t + u), HasDerivAt F (G z) z)
    (hg : ∀ z ∈ Icc t (t + u), HasDerivAt G (H z) z)
    (hh : ∀ z ∈ Icc t (t + u), ‖H z‖ ≤ K) :
    F t - K * u ^ 2 ≤ F (t + u) := by
  have ht := left_mem_Icc.mpr (le_add_of_nonneg_right (a := t) hu)
  have he := hm.hasDerivAt_eq_zero (hf _ ht)
  have hb (z) (hz : z ∈ Icc t (t + u)) : ‖G z‖ ≤ K * u := by
    have h := (convex_Icc t (t + u)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun x hx ↦ (hg x hx).hasDerivWithinAt) hh ht hz
    rw [he, sub_zero, Real.norm_eq_abs (z - t), abs_of_nonneg (sub_nonneg.mpr hz.1)] at h
    exact h.trans (mul_le_mul_of_nonneg_left (by linarith [hz.2]) hK)
  have h := (convex_Icc t (t + u)).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun x hx ↦ (hf x hx).hasDerivWithinAt) hb ht (right_mem_Icc.mpr ht.2)
  rw [add_sub_cancel_left, Real.norm_eq_abs u, abs_of_nonneg hu, Real.norm_eq_abs] at h
  linarith [(abs_le.mp h).1]

open JointCalculus

private theorem curve_loss {n : ℕ} {C : ℝ} (hC : 0 < C) {W : ℝ → ℝ}
    (y : Fin n → ℝ) (hW : ∀ i, 1 ≤ W (y i))
    (f : ℝ → JointParam → ℝ) (q : ℝ → JointParam) (e : JointParam)
    (he : ‖e‖ ^ 2 = (n : ℝ)⁻¹)
    (hq : ∀ z, HasDerivAt q e z) {t u : ℝ} (hu : 0 ≤ u)
    (hs : ∀ z ∈ Icc t (t + u), ∀ i, ContDiffAt ℝ 2 (f (y i)) (q z))
    (hb : ∀ z ∈ Icc t (t + u), ∀ i, ‖hess (f (y i)) (q z)‖ ≤ C * W (y i))
    (hm : IsLocalMax (fun z ↦ ∑ i, f (y i) (q z)) t) :
    (∑ i, f (y i) (q t)) - C * ((∑ i, W (y i)) / n) * u ^ 2 ≤ ∑ i, f (y i) (q (t + u)) := by
  let G (z : ℝ) := ∑ i, ⟪score (f (y i)) (q z), e⟫
  let H (z : ℝ) := ∑ i, ⟪hess (f (y i)) (q z) e, e⟫
  have hw : 0 ≤ ∑ i, W (y i) := Finset.sum_nonneg fun i _ ↦ zero_le_one.trans (hW i)
  refine lower_of_curvature (G := G) (H := H) hu (by positivity) hm ?_ ?_ ?_
  · intro z hz
    exact HasDerivAt.fun_sum fun i _ ↦ (deriv_log (hs z hz i)).comp_hasDerivAt z (hq z)
  · intro z hz
    apply HasDerivAt.fun_sum
    intro i _
    have hd := (deriv_score (hs z hz i)).comp_hasDerivAt z (hq z)
    have hd' := hd.inner ℝ (hasDerivAt_const z e)
    rw [inner_zero_right, zero_add] at hd'
    exact hd'
  · intro z hz
    refine (norm_sum_le _ _).trans ?_
    rw [← mul_div_assoc, Finset.mul_sum, Finset.sum_div]
    apply Finset.sum_le_sum
    intro i _
    refine (norm_inner_le_norm _ _).trans ?_
    refine (mul_le_mul_of_nonneg_right (ContinuousLinearMap.le_opNorm _ _) (norm_nonneg e)).trans ?_
    rw [mul_assoc, ← sq, he, ← div_eq_mul_inv]
    exact div_le_div_of_nonneg_right (hb _ hz i) (Nat.cast_nonneg n)

theorem KernelRegular.bound_curve {N W : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {v : ℝ}
    (h : KernelRegular v N φ W) {B : ℝ} (_hB : 0 < B) :
    ∃ C > 0, ∀ᶠ n : ℕ in atTop, ∀ (y : Fin n → ℝ) (t u : ℝ),
      (∀ i, 0 ≤ y i) → |t| ≤ B → 0 < t → u ∈ Icc (0 : ℝ) 1 →
      IsLocalMax (fun z : ℝ ↦ ∑ i, jointLog N φ (y i) (jointTrial v n (z • shapeAxis))) t →
      let F := fun z : ℝ ↦ ∑ i, jointLog N φ (y i) (jointTrial v n (z • shapeAxis))
      F t - C * ((∑ i, W (y i)) / n) * u ^ 2 ≤ F (t + u) := by
  obtain ⟨C, hC, hb⟩ := h.log_bound
  obtain ⟨ρ, hρ, hnear⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp (h.near.and hb)
  have haxis : ‖shapeAxis‖ = 1 := by simp [shapeAxis]
  have ht : Tendsto (fun n : ℕ ↦ (B + 1) / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine ⟨C, hC, ?_⟩
  filter_upwards [ht.eventually (gt_mem_nhds hρ)] with n hn y t u hy ht' hp hu hm
  let e := (sqrt n)⁻¹ • shapeAxis
  let q (z : ℝ) := jointTrial v n (z • shapeAxis)
  have he : ‖e‖ ^ 2 = (n : ℝ)⁻¹ := by
    unfold e
    rw [norm_smul, haxis, mul_one, Real.norm_eq_abs, sq_abs,
      inv_pow, sq_sqrt (Nat.cast_nonneg _)]
  have hd (z : ℝ) : HasDerivAt q e z := by
    have H := (((hasDerivAt_id' z).smul_const shapeAxis).const_smul (sqrt n)⁻¹).const_add
      (jointPoint v).truth
    rw [one_smul] at H
    exact H
  have hq (z) (hz : z ∈ Icc t (t + u)) : q z ∈ Metric.closedBall (jointPoint v).truth ρ := by
    unfold q
    rw [Metric.mem_closedBall, dist_eq_norm,
      jointTrial_norm, norm_smul, haxis, mul_one, Real.norm_eq_abs,
      abs_of_pos (hp.trans_le hz.1)]
    exact (div_le_div_of_nonneg_right
      (hz.2.trans (add_le_add ((le_abs_self _).trans ht') hu.2)) (sqrt_nonneg _)).trans hn.le
  refine curve_loss hC y (fun i ↦ h.lower _ (hy i)) (jointLog N φ) q e he hd hu.1
    (fun z hz i ↦ h.log_smooth (hnear (hq z hz)).1 _) ?_ hm
  intro z hz i
  have hbound := (hnear (hq z hz)).2 (y i)
  rw [max_eq_left (hy i)] at hbound
  exact (le_add_of_nonneg_left (norm_nonneg _)).trans hbound

end Asymptotics.ThinEdge
