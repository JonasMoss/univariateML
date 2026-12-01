module

public import Asymptotics.Convex.Argmin
public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.Analysis.Convex.Function
public import Mathlib.Analysis.Normed.Module.FiniteDimension
public import Mathlib.Topology.Order.Compact

set_option linter.style.header false

/-! # Positive definite quadratic comparison

A symmetric positive definite continuous linear operator in finite dimension
has a uniform quadratic lower bound. This supplies the gap in the
Hjort–Pollard argmin theorem.
-/

public section

open Set Filter Topology MeasureTheory RealInnerProductSpace

namespace Asymptotics

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]

/-- Positive definiteness implies a norm-square lower bound. -/
theorem exists_quadratic_lower_bound (J : E →L[ℝ] E)
    (hJ : ∀ x : E, x ≠ 0 → 0 < ⟪J x, x⟫) :
    ∃ k : ℝ, 0 < k ∧ ∀ x : E, k * ‖x‖ ^ 2 ≤ ⟪J x, x⟫ := by
  by_cases hE : Subsingleton E
  · exact ⟨1, one_pos, fun x ↦ by rw [hE.elim x 0]; simp⟩
  let : Nontrivial E := not_subsingleton_iff_nontrivial.mp hE
  have hs : (Metric.sphere (0 : E) 1).Nonempty := by
    obtain ⟨x, hx⟩ := exists_ne (0 : E)
    refine ⟨‖x‖⁻¹ • x, ?_⟩
    rw [Metric.mem_sphere, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
      inv_mul_cancel₀ (norm_ne_zero_iff.mpr hx)]
  have hc : Continuous (fun x : E ↦ ⟪J x, x⟫) := J.continuous.inner continuous_id
  obtain ⟨y, hy, hymin⟩ := (isCompact_sphere (0 : E) 1).exists_isMinOn hs hc.continuousOn
  have hy1 : ‖y‖ = 1 := by simpa only [Metric.mem_sphere, dist_zero_right] using hy
  have hyne : y ≠ 0 := by intro h; simp [h] at hy1
  refine ⟨⟪J y, y⟫, hJ y hyne, fun x ↦ ?_⟩
  by_cases hx : x = 0
  · simp [hx]
  have hxpos : 0 < ‖x‖ := norm_pos_iff.mpr hx
  have hx1 : ‖x‖⁻¹ • x ∈ Metric.sphere (0 : E) 1 := by
    rw [Metric.mem_sphere, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
      inv_mul_cancel₀ hxpos.ne']
  have hm : ⟪J y, y⟫ ≤ ⟪J (‖x‖⁻¹ • x), ‖x‖⁻¹ • x⟫ := hymin hx1
  rw [map_smul, real_inner_smul_left, real_inner_smul_right] at hm
  have he : ‖x‖⁻¹ * (‖x‖⁻¹ * ⟪J x, x⟫) = ⟪J x, x⟫ / ‖x‖ ^ 2 := by
    field_simp
  exact (le_div_iff₀ (sq_pos_of_pos hxpos)).mp (he ▸ hm)

omit [FiniteDimensional ℝ E] in
/-- The quadratic part is convex whenever the symmetric operator is
positive semidefinite. -/
theorem convex_quadratic (J : E →L[ℝ] E)
    (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫)
    (hpos : ∀ x, 0 ≤ ⟪J x, x⟫) :
    ConvexOn ℝ univ (fun x ↦ ⟪J x, x⟫ / 2) := by
  refine ⟨convex_univ, ?_⟩
  intro x _ y _ a b ha hb hab
  have h := mul_nonneg (mul_nonneg ha hb) (hpos (x - y))
  simp only [map_sub, inner_sub_left, inner_sub_right, hsym y x] at h
  simp only [map_add, map_smul, inner_add_left, inner_add_right, real_inner_smul_left,
    real_inner_smul_right, hsym y x, smul_eq_mul]
  nlinarith [congrArg (fun t : ℝ ↦ t * (a * ⟪J x, x⟫ + b * ⟪J y, y⟫)) hab]

omit [FiniteDimensional ℝ E] in
/-- Completing the square converts the quadratic-form lower bound into
the comparison gap around a solution of `J b = u`. -/
theorem quadratic_growth (J : E →L[ℝ] E)
    (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫) {k : ℝ}
    (hpos : ∀ x, k * ‖x‖ ^ 2 ≤ ⟪J x, x⟫) {b u : E} (hb : J b = u) (x : E) :
    (k / 2) * ‖x - b‖ ^ 2 ≤
      (⟪J x, x⟫ / 2 - ⟪u, x⟫) - (⟪J b, b⟫ / 2 - ⟪u, b⟫) := by
  have h := hpos (x - b)
  rw [← hb]
  simp only [map_sub, inner_sub_left, inner_sub_right, hsym x b] at h
  linarith

/-- The Hjort–Pollard argmin theorem for a symmetric positive definite
quadratic. The comparison minimizer is the negative inverse image of the
random linear coefficient. -/
theorem quadratic_argmin_in_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : ℕ → Set E} (hD : ∀ K : Set E, IsCompact K → ∀ᶠ n in atTop, K ⊆ D n)
    {A : ℕ → Ω → E → ℝ} (hA : ∀ n ω, ConvexOn ℝ (D n) (A n ω))
    (J : E ≃L[ℝ] E) (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫)
    (hpos : ∀ x, x ≠ 0 → 0 < ⟪J x, x⟫)
    {U m : ℕ → Ω → E} (hU : BoundedInProbability P U)
    (hpoint : ∀ h, TendstoInMeasure P
      (fun n ω ↦ A n ω h - ⟪U n ω, h⟫) atTop (fun _ ↦ ⟪J h, h⟫ / 2))
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ m n ω + J.symm (U n ω)) atTop (fun _ ↦ 0) := by
  let T := J.symm.toContinuousLinearMap
  let b (n : ℕ) (ω : Ω) := -(T (U n ω))
  have hb : BoundedInProbability P b := by
    intro η hη
    obtain ⟨R, hR, htail⟩ := hU η hη
    refine ⟨‖T‖ * R, by positivity, ?_⟩
    filter_upwards [htail] with n hn
    refine (measure_mono (t := {ω | R < ‖U n ω‖}) ?_).trans_lt hn
    intro ω (hω : ‖T‖ * R < ‖b n ω‖)
    change R < ‖U n ω‖
    by_contra! h
    exact (not_lt_of_ge ((T.le_opNorm (U n ω)).trans
      (mul_le_mul_of_nonneg_left h (norm_nonneg T)))) (by simpa only [b, norm_neg] using hω)
  have hnonneg (x : E) : 0 ≤ ⟪J x, x⟫ := by
    by_cases hx : x = 0
    · simp [hx]
    exact (hpos x hx).le
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound J.toContinuousLinearMap hpos
  let L (n : ℕ) (ω : Ω) : E →ₗ[ℝ] ℝ := (innerSL ℝ (U n ω)).toLinearMap
  have hgap (n : ℕ) (ω : Ω) (x : E) :
      (k / 2) * ‖x - b n ω‖ ^ 2 ≤
        (⟪J x, x⟫ / 2 + L n ω x) - (⟪J (b n ω), b n ω⟫ / 2 + L n ω (b n ω)) := by
    have hcenter : J (b n ω) = -U n ω := by simp [b, T]
    simpa [L, sub_eq_add_neg] using
      (quadratic_growth J.toContinuousLinearMap hsym hbound hcenter x)
  have ht := convex_argmin_in_probability hD hA
    (convex_quadratic J.toContinuousLinearMap hsym hnonneg) L hpoint hb
    (half_pos hk) hgap hmin
  refine ht.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) Filter.EventuallyEq.rfl
  rw [show b n ω = -J.symm (U n ω) by rfl, sub_neg_eq_add]

end Asymptotics

end
