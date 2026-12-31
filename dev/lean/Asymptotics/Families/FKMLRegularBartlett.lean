module

public import Asymptotics.Families.FKMLRegularFlux
import all Asymptotics.Families.FKMLRegularRemainder
import all Asymptotics.Families.FKMLRegularExpansion
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML information identity

## Deviations
Issue #114. The argument is pointwise in the regular square, for positive
scale. At a constrained shape the identity concerns ambient derivatives.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

private theorem curvature_bound {f g : ℝ → ℝ} {A C : ℝ}
    (hf : ∀ᶠ t in 𝓝 0, HasDerivAt f (g t) t) (hg : HasDerivAt g A 0)
    (hb : ∀ᶠ t in 𝓝 0, |f t - f 0 - t * g 0| ≤ C * t ^ 2) :
    |A| ≤ 2 * C := by
  apply le_of_forall_pos_le_add
  intro ε he
  obtain ⟨r, hr, h⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (hf.and (hb.and (hg.isLittleO.bound (half_pos he))))
  have hm (t : ℝ) (ht : t ∈ Icc 0 r) : t ∈ Metric.closedBall (0 : ℝ) r := by
    simpa [abs_of_nonneg ht.1] using ht.2
  let F (t : ℝ) := f t - t * g 0 - t ^ 2 * A / 2
  have hd (t : ℝ) (ht : t ∈ Icc 0 r) :
      HasDerivWithinAt F (g t - g 0 - t * A) (Icc 0 r) t := by
    apply (((h (hm t ht)).1.sub ((hasDerivAt_id' t).mul_const (g 0))).sub
      ((((hasDerivAt_id' t).pow 2).mul_const A).div_const 2)).hasDerivWithinAt.congr_deriv
    simp
    ring
  have hle (t : ℝ) (ht : t ∈ Icc 0 r) : ‖g t - g 0 - t * A‖ ≤ ε / 2 * r := by
    have hh := (h (hm t ht)).2.2
    simp only [sub_zero, smul_eq_mul, Real.norm_eq_abs, abs_of_nonneg ht.1] at hh
    exact hh.trans (mul_le_mul_of_nonneg_left ht.2 (half_pos he).le)
  have H := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le hd hle (convex_Icc _ _)
    (left_mem_Icc.mpr hr.le) (right_mem_Icc.mpr hr.le)
  have B := (h (hm r (right_mem_Icc.mpr hr.le))).2.1
  simp only [F, sub_zero, Real.norm_eq_abs, abs_of_pos hr, zero_mul, zero_pow (by decide : 2 ≠ 0),
    zero_div] at H
  rw [abs_le] at H B ⊢
  constructor <;> apply le_of_mul_le_mul_right _ (sq_pos_of_pos hr) <;> linarith only [H, B]

variable {q : Chart} {p s : ℝ} (hs : 0 < q.1.2)

include hs in
private theorem transport_speed (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    direction (v, 0) (transport q) (0, p) =
      speed q.2.1 q.2.2 p v * displacement q.2.1 q.2.2 p := by
  obtain ⟨ha, hz, he⟩ := transport_local hs hp
  have hc : AnalyticAt ℝ (fun h : ScoreSpace ↦ (h, p)) 0 := analyticAt_id.prod analyticAt_const
  exact (line_deriv ha v).unique (inverse_speed (G := fun h ↦ transport q (h, p)) hs hp
    (ha.comp (f := fun h : ScoreSpace ↦ (h, p)) (x := 0) hc) hz
    (hc.continuousAt.eventually (he.mono fun _ h ↦ h.2)) v)

variable (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb

private theorem flux_bound (hp : p ∈ Ioo (0 : ℝ) 1) (hpos : 0 < s)
    (hr : Ready q.2.1 q.2.2 p s)
    (hi : ∀ h : ScoreSpace, ‖h‖ ≤ s → inverseAt q h p (1 * (‖h‖ / s))) (v : ScoreSpace) :
    |flux q v p| ≤ 2 * (17 * (‖v‖ / s) ^ 2 * min p (1 - p)) := by
  have hA := (transport_local hs hp).1
  have hc : Tendsto (fun t : ℝ ↦ (t • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun t : ℝ ↦ (t • v, p)) by fun_prop).tendsto 0
  refine curvature_bound (f := fun t : ℝ ↦ transport q (t • v, p)) ?_
    (line_deriv (analytic_direction hA (v, 0)) v) ?_
  · filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds hA)] with t ht
    have hd : HasDerivAt (fun r : ℝ ↦ r • v) v t :=
      ((hasDerivAt_id' t).smul_const v).congr_deriv (by simp)
    exact ht.differentiableAt.hasFDerivAt.comp_hasDerivAt t (hd.prodMk (hasDerivAt_const t p))
  have hlim : Tendsto (fun t : ℝ ↦ ‖t • v‖ / s) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun t : ℝ ↦ ‖t • v‖ / s) by fun_prop).tendsto 0
  filter_upwards [hlim.eventually_lt_const (by norm_num : (0 : ℝ) < 1 / 100)] with t ht
  let h := t • v
  have he : ‖h‖ / s ≤ 1 / 100 := ht.le
  have hv := hi h ((div_le_one hpos).mp (by linarith))
  rw [one_mul] at hv
  obtain ⟨u, hu, heq, hl, hr'⟩ := hv
  have aux (z : ℝ) (hz : s * z ≤ 1) : ‖h‖ * z ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hz (norm_nonneg h)]
  have hd : ‖h‖ * drift q.2.1 q.2.2 p ≤ ‖h‖ / s * min p (1 - p) * slopeQ q.2.1 q.2.2 p := by
    rw [div_mul_eq_mul_div, div_mul_eq_mul_div, le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hr.2.2 (norm_nonneg h)]
  have hab {z : ℝ} (hz : z ∈ Ico (-1 : ℝ) (1 / 2)) : |z - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [hz.1, hz.2]
  have ht' : trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3) u = quantile q.2.1 q.2.2 p := by
    apply mul_left_cancel₀ hs.ne'
    simp only [physical, move] at heq
    unfold trial quantile
    linarith only [heq]
  have H := inverse_error hp hu (hab ha) (hab hb) ht' hl hr' (aux _ hr.1) (aux _ hr.2.1) he hd
  have hspeed : speed q.2.1 q.2.2 p h = t * speed q.2.1 q.2.2 p v := by
    simp [speed, h]
    ring
  rw [zero_smul, transport_eq (z := (t • v, p)) hs hu heq, (transport_local hs hp).2.1,
    transport_speed hs hp]
  rw [hspeed, mul_assoc] at H
  refine H.trans_eq ?_
  rw [show h = t • v from rfl, norm_smul, Real.norm_eq_abs, div_pow, mul_pow, sq_abs]
  ring

/-- Both boundary terms vanish. The strict half threshold makes
the exponent of the bound positive. -/
theorem flux_limits (v : ScoreSpace) :
    Tendsto (flux q v) (𝓝[>] 0) (𝓝 0) ∧ Tendsto (flux q v) (𝓝[<] 1) (𝓝 0) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2)
    (max_lt ha.2 hb.2))
  obtain ⟨hc0, hab⟩ := max_lt_iff.mp hc
  obtain ⟨hca, hcb⟩ := max_lt_iff.mp hab
  have hl := (ready_left q.2.2 hc0 hca).and
    (inverse_left (q := q) (by linarith [ha.2]) hc0 hca zero_lt_one)
  have hr := (ready_left q.2.1 hc0 hcb).and
    (inverse_right (q := q) (by linarith [hb.2]) hc0 hcb zero_lt_one)
  let B (t : ℝ) := 34 * ‖v‖ ^ 2 * t ^ (1 - (c + c))
  have ht : Tendsto B (𝓝[>] 0) (𝓝 0) := by
    simpa [B] using (power_zero (show 0 < 1 - (c + c) by linarith)).const_mul (34 * ‖v‖ ^ 2)
  have hbnd (t : ℝ) (ht0 : 0 < t) (w : ℝ) (hw : w ≤ t) :
      2 * (17 * (‖v‖ / t ^ c) ^ 2 * w) ≤ B t := by
    unfold B
    rw [rpow_sub ht0, rpow_one, rpow_add ht0, div_pow, ← sq]
    field_simp
    nlinarith only [mul_le_mul_of_nonneg_left hw (sq_nonneg ‖v‖)]
  have hi : ∀ᶠ p : ℝ in 𝓝[>] 0, p ∈ Ioo (0 : ℝ) 1 :=
    Ioo_mem_nhdsGT zero_lt_one
  constructor
  · apply squeeze_zero_norm' _ ht
    filter_upwards [hi, hl] with t h h'
    rw [Real.norm_eq_abs]
    exact (flux_bound hs ha hb h (rpow_pos_of_pos h.1 _) h'.1 h'.2 v).trans
      (hbnd _ h.1 _ (min_le_left _ _))
  have hf : Tendsto (fun t : ℝ ↦ 1 - t) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun t : ℝ ↦ 1 - t) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with t h using sub_pos.mpr h
  apply squeeze_zero_norm' _ (ht.comp hf)
  filter_upwards [hf.eventually hi, hf.eventually hr] with t h h'
  have h₁ := h'.1.reflect
  have h₂ := h'.2
  rw [sub_sub_cancel] at h₁ h₂
  rw [Real.norm_eq_abs]
  exact (flux_bound hs ha hb (p := t) ⟨by linarith [h.2], by linarith [h.1]⟩
    (rpow_pos_of_pos h.1 _) h₁ h₂ v).trans (hbnd _ h.1 _ (min_le_right _ _))

def fisherOperator (q : Chart) : Curvature :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (information q.2.1 q.2.2)

private theorem mean_projection (u v : ScoreSpace) :
    ⟪meanHessian q u, v⟫ = ∫ p, ⟪jointHessian q (0, p) u, v⟫ ∂unitLaw := by
  let L : Curvature →L[ℝ] ℝ := (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ ScoreSpace u)
  have h := (L.integral_comp_comm (regular_hessian_integrable hs ha hb)).symm
  change ⟪v, meanHessian q u⟫ = ∫ p, ⟪v, jointHessian q (0, p) u⟫ ∂unitLaw at h
  simpa only [real_inner_comm v] using h

theorem bartlett_direction (v : ScoreSpace) : ⟪meanHessian q v, v⟫ = -⟪fisherOperator q v, v⟫ := by
  let S (p : ℝ) := ⟪scoreVector q.2.1 q.2.2 p, v⟫
  let H (p : ℝ) := ⟪jointHessian q (0, p) v, v⟫
  have hm := regular_moments ha hb
  have hv := hm.square_integrable v
  have hS : Integrable (fun p ↦ S p ^ 2) unitLaw := hv.integrable_sq
  have hH : Integrable H unitLaw := by
    have hi := (ContinuousLinearMap.apply ℝ ScoreSpace v).integrable_comp
      (regular_hessian_integrable hs ha hb)
    apply ((innerSL ℝ v).integrable_comp hi).congr
    exact ae_of_all _ fun p ↦ real_inner_comm (jointHessian q (0, p) v) v
  have hi : IntervalIntegrable (fun p ↦ H p + S p ^ 2) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact hH.add hS
  obtain ⟨hl, hr⟩ := flux_limits hs ha hb v
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hp ↦ flux_deriv hs hp v) hi hl hr
  rw [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h
  change (∫ p, H p + S p ^ 2 ∂unitLaw) = 0 at h
  have hvar : (∫ p, S p ^ 2 ∂unitLaw) = ⟪fisherOperator q v, v⟫ := by
    unfold fisherOperator
    rw [← hm.variance v, variance_eq_integral hv.aemeasurable]
    simp only [S, hm.centered v, sub_zero]
  rw [integral_add hH hS, hvar] at h
  rw [mean_projection hs ha hb]
  exact eq_neg_of_add_eq_zero_left h

/-- The full operator identity, including mixed location, scale and shape entries. -/
theorem information_identity : meanHessian q = -fisherOperator q := by
  have hsym (u v : ScoreSpace) : ⟪meanHessian q u, v⟫ = ⟪meanHessian q v, u⟫ := by
    rw [mean_projection hs ha hb, mean_projection hs ha hb]
    apply integral_congr_ae
    filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
      ae_restrict_mem measurableSet_Ioo] with p hp
    exact (hessian_symmetric hs hp u v).trans (real_inner_comm _ _)
  have hj (u v : ScoreSpace) : ⟪fisherOperator q u, v⟫ = ⟪fisherOperator q v, u⟫ :=
    (information_inner_comm (information_posDef ha hb).isHermitian u v).trans
      (real_inner_comm _ _)
  have hd := bartlett_direction hs ha hb
  have hp (u v : ScoreSpace) : ⟪meanHessian q u, v⟫ = -⟪fisherOperator q u, v⟫ := by
    have h := hd (u + v)
    simp only [map_add, inner_add_left, inner_add_right] at h
    linarith only [h, hd u, hd v, hsym u v, hj u v]
  apply ContinuousLinearMap.ext
  intro u
  have h : ⟪meanHessian q u + fisherOperator q u, meanHessian q u + fisherOperator q u⟫ = 0 := by
    rw [inner_add_left, hp, neg_add_cancel]
  exact eq_neg_of_add_eq_zero_left (inner_self_eq_zero.mp h)

/-- Fisher form of the local likelihood expansion, uniform over bounded
local coordinates. The Gaussian score limit is supplied by regular_moments. -/
theorem fisher_expansion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, 0 < R → ∀ ε : ℝ, 0 < ε → ∀ᶠ n : ℕ in atTop,
      ∀ v : ScoreSpace, ‖v‖ ≤ R →
        |(∑ i ∈ Finset.range n, (logAt q (s.obs i ω) ((√(n : ℝ))⁻¹ • v) -
          logAt q (s.obs i ω) 0)) -
          ⟪normalizedScore s (scoreVector q.2.1 q.2.2) n ω, v⟫ +
          ⟪fisherOperator q v, v⟫ / 2| ≤ ε := by
  filter_upwards [regular_expansion hs ha hb s] with ω hw R hR ε he
  filter_upwards [hw R hR ε he, eventually_gt_atTop (0 : ℕ)] with n hn hn' v hv
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have h := hn ((√(n : ℝ))⁻¹ • v) (by
    rw [norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right hv (by positivity))
  rw [information_identity hs ha hb, neg_apply, map_smul, inner_neg_left,
    real_inner_smul_left, real_inner_smul_right] at h
  simp only [residual, real_inner_smul_right, Finset.sum_sub_distrib, ← Finset.mul_sum] at h
  rw [normalizedScore, real_inner_smul_left, sum_inner, Finset.sum_sub_distrib]
  refine le_trans (le_of_eq (congrArg abs ?_)) h
  have hsqrt := Real.sq_sqrt hn0.le
  field_simp
  ring_nf
  simp [hsqrt, mul_comm]

end Asymptotics.FKMLRegular
