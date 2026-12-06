module

public import Asymptotics.Convex.Quadratic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Quadratic minimization on closed convex sets -/

public section

open Set Filter Topology RealInnerProductSpace

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E]

@[expose] noncomputable def criterion (J : E →L[ℝ] E) (z h : E) : ℝ :=
  ⟪J h, h⟫ / 2 - ⟪z, h⟫

structure Information (J : E →L[ℝ] E) where
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  curvature : ℝ
  positive : 0 < curvature
  lower : ∀ x, curvature * ‖x‖ ^ 2 ≤ ⟪J x, x⟫

omit [FiniteDimensional ℝ E] in
theorem continuous_criterion (J : E →L[ℝ] E) :
    Continuous (fun p : E × E ↦ criterion J p.1 p.2) := by
  unfold criterion
  fun_prop

theorem exists_minimum {C : Set E} (hC : IsClosed C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) (z : E) :
    ∃ b ∈ C, IsMinOn (criterion J z) C b := by
  let R := 2 * ‖z‖ / H.curvature
  have hR : 0 ≤ R := div_nonneg (by positivity) H.positive.le
  let K := C ∩ Metric.closedBall (0 : E) R
  have hz : (0 : E) ∈ K := ⟨h0, by simpa using hR⟩
  have hc : Continuous (criterion J z) :=
    (continuous_criterion J).comp (continuous_const.prodMk continuous_id)
  obtain ⟨b, hb, hmin⟩ := ((isCompact_closedBall (0 : E) R).inter_left hC)
    |>.exists_isMinOn (show K.Nonempty from ⟨0, hz⟩) hc.continuousOn
  refine ⟨b, hb.1, fun x hx ↦ ?_⟩
  by_cases hxb : x ∈ Metric.closedBall (0 : E) R
  · exact hmin (show x ∈ K from ⟨hx, hxb⟩)
  have hnorm : R < ‖x‖ := by simpa [Metric.mem_closedBall, not_le] using hxb
  have hlarge : 2 * ‖z‖ < ‖x‖ * H.curvature := (div_lt_iff₀ H.positive).mp hnorm
  have hp := mul_pos (sub_pos.mpr hlarge) (hR.trans_lt hnorm)
  have hb0 : criterion J z b ≤ 0 := (hmin hz).trans (by simp [criterion])
  change criterion J z b ≤ criterion J z x
  apply hb0.trans
  unfold criterion
  nlinarith [H.lower x, real_inner_le_norm z x]

omit [FiniteDimensional ℝ E] in
theorem variational {C : Set E} (hC : Convex ℝ C) {J : E →L[ℝ] E}
    (H : Information J) {z b x : E} (hb : b ∈ C) (hx : x ∈ C)
    (hmin : IsMinOn (criterion J z) C b) :
    0 ≤ ⟪J b - z, x - b⟫ := by
  let a := ⟪J b - z, x - b⟫
  let q := ⟪J (x - b), x - b⟫ / 2
  by_contra! hn
  change a < 0 at hn
  let t := min 1 (-a / (|q| + 1))
  have ht : 0 < t := lt_min one_pos (div_pos (neg_pos.mpr hn) (by positivity))
  have ht1 : t ≤ 1 := min_le_left _ _
  have htq : t * (|q| + 1) ≤ -a :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hmem : b + t • (x - b) ∈ C := by
    convert hC hb hx (sub_nonneg.mpr ht1) ht.le (sub_add_cancel 1 t) using 1
    module
  have he : criterion J z (b + t • (x - b)) - criterion J z b =
      t * (a + t * q) := by
    simp only [criterion, a, q, map_add, map_smul, inner_add_left, inner_add_right,
      real_inner_smul_left, real_inner_smul_right, inner_sub_left, H.symmetric (x - b) b]
    ring
  have hineq := hmin hmem
  change criterion J z b ≤ criterion J z (b + t • (x - b)) at hineq
  have hneg : a + t * q < 0 := by
    have hle := mul_le_mul_of_nonneg_left (le_abs_self q) ht.le
    linarith [show t * (|q| + 1) = t * |q| + t by ring]
  linarith [mul_neg_of_pos_of_neg ht hneg]

omit [FiniteDimensional ℝ E] in
theorem growth {C : Set E} (hC : Convex ℝ C) {J : E →L[ℝ] E}
    (H : Information J) {z b x : E} (hb : b ∈ C) (hx : x ∈ C)
    (hmin : IsMinOn (criterion J z) C b) :
    H.curvature / 2 * ‖x - b‖ ^ 2 ≤ criterion J z x - criterion J z b := by
  have hv := variational hC H hb hx hmin
  have hq := H.lower (x - b)
  simp only [map_sub, inner_sub_left, inner_sub_right, H.symmetric x b] at hv hq
  unfold criterion
  linarith

/-- The constrained argmax of the local log likelihood. -/
noncomputable def argmax {C : Set E} (hC : IsClosed C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) (z : E) : E :=
  (exists_minimum hC h0 H z).choose

theorem argmax_spec {C : Set E} (hC : IsClosed C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) (z : E) :
    argmax hC h0 H z ∈ C ∧ IsMinOn (criterion J z) C (argmax hC h0 H z) :=
  (exists_minimum hC h0 H z).choose_spec

theorem argmax_lipschitz {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C)
    (h0 : (0 : E) ∈ C) {J : E →L[ℝ] E} (H : Information J) :
    LipschitzWith ⟨H.curvature⁻¹, inv_nonneg.mpr H.positive.le⟩ (argmax hC h0 H) := by
  apply lipschitzWith_iff_dist_le_mul.mpr
  intro z w
  let b := argmax hC h0 H z
  let c := argmax hC h0 H w
  obtain ⟨hb, hbmin⟩ := argmax_spec hC h0 H z
  obtain ⟨hc', hcmin⟩ := argmax_spec hC h0 H w
  have hz := variational hc H hb hc' hbmin
  have hw := variational hc H hc' hb hcmin
  have hq := H.lower (b - c)
  have hi := real_inner_le_norm (z - w) (b - c)
  simp only [map_sub, inner_sub_left, inner_sub_right] at hz hw hq hi
  rw [dist_eq_norm, dist_eq_norm]
  change ‖b - c‖ ≤ H.curvature⁻¹ * ‖z - w‖
  by_cases hbc : b = c
  · rw [hbc, sub_self, norm_zero]; exact mul_nonneg (inv_nonneg.mpr H.positive.le) (norm_nonneg _)
  have hn : 0 < ‖b - c‖ := norm_pos_iff.mpr (sub_ne_zero.mpr hbc)
  rw [← div_eq_inv_mul, le_div_iff₀ H.positive]
  apply le_of_mul_le_mul_right _ hn
  nlinarith

theorem argmax_unique {C : Set E} (hc : Convex ℝ C)
    {J : E →L[ℝ] E} (H : Information J) {z b x : E}
    (hb : b ∈ C) (hx : x ∈ C) (hbmin : IsMinOn (criterion J z) C b)
    (hxmin : IsMinOn (criterion J z) C x) : b = x := by
  by_contra hn
  have hne : x - b ≠ 0 := sub_ne_zero.mpr (fun h ↦ hn h.symm)
  have hp := mul_pos (half_pos H.positive) (sq_pos_of_pos (norm_pos_iff.mpr hne))
  have hg := growth hc H hb hx hbmin
  have hm : criterion J z x ≤ criterion J z b := hxmin hb
  linarith

omit [FiniteDimensional ℝ E] in
theorem criterion_sub {J : E →L[ℝ] E} (H : Information J) (z x b : E) :
    criterion J z x - criterion J z b =
      ⟪J (x - b), x - b⟫ / 2 + ⟪J b - z, x - b⟫ := by
  simp only [criterion, map_sub, inner_sub_left, inner_sub_right, H.symmetric x b]
  ring

omit [FiniteDimensional ℝ E] in
/-- Completing the square identifies the optimizer as the information-metric projection. -/
theorem criterion_projection {J : E →L[ℝ] E} (H : Information J) {z b : E}
    (hb : J b = z) (x : E) :
    criterion J z x - criterion J z b = ⟪J (x - b), x - b⟫ / 2 := by
  rw [criterion_sub H, hb, sub_self, inner_zero_left, add_zero]

end Asymptotics.Face

end
