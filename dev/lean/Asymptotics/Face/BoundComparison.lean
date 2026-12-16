module

public import Asymptotics.Face.BoundGeometry

set_option linter.style.header false

/-!
# Comparing a likelihood fit to the quadratic optimum

A lower bound on quadratic growth controls the distance to either
the ambient optimum or the half-space optimum. Relative quadratic
remainders then give a distance bound relative to the optimum's norm.

## Deviations

These are deterministic comparisons. The application must establish
the likelihood ordering and the two approximation bounds on the event
where it uses them.
-/

public section

open RealInnerProductSpace

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] {J : E →L[ℝ] E}

/-- Growth above the minimum on the permitted side of a linear bound. -/
theorem project_growth [FiniteDimensional ℝ E] (H : Information J)
    {v w b z a : E} (hb : J b = z) (hw : J w = v) (hd : 0 < ⟪v, w⟫) (ha : 0 ≤ ⟪v, a⟫) :
    H.curvature / 2 * ‖a - project v w b‖ ^ 2 ≤
      criterion J z a - criterion J z (project v w b) := by
  obtain ⟨hc, hmin, _⟩ := halfspace_quadratic H hb hw hd
  have hconv : Convex ℝ {x : E | 0 ≤ ⟪v, x⟫} :=
    convex_halfSpace_ge (innerSL ℝ v).toLinearMap.isLinear 0
  exact growth hconv H hc ha hmin

/-- Growth above the ambient minimum. -/
theorem ambient_growth (H : Information J) {b z : E} (hb : J b = z) (a : E) :
    H.curvature / 2 * ‖a - b‖ ^ 2 ≤ criterion J z a - criterion J z b := by
  rw [criterion_projection H hb]
  linarith [H.lower (a - b)]

/-- Choose a single expansion tolerance to control every pair of
competitors, including an optimum at zero. -/
theorem relative_comparison (E : Type*) [NormedAddCommGroup E] {k δ : ℝ}
    (hk : 0 < k) (hδ : 0 < δ) :
    ∃ ε > 0, ∀ a c : E, k / 2 * ‖a - c‖ ^ 2 ≤ ε * ‖a‖ ^ 2 + ε * ‖c‖ ^ 2 →
      ‖a - c‖ ≤ δ * ‖c‖ := by
  let ε := min (k / 8) (k * δ ^ 2 / 12)
  have hε : 0 < ε := by unfold ε; positivity
  refine ⟨ε, hε, ?_⟩
  intro a c h
  have htri : ‖a‖ ≤ ‖a - c‖ + ‖c‖ := by simpa using norm_add_le (a - c) c
  have hsq : ‖a‖ ^ 2 ≤ 2 * ‖a - c‖ ^ 2 + 2 * ‖c‖ ^ 2 := by
    nlinarith [sq_nonneg (‖a - c‖ - ‖c‖), pow_le_pow_left₀ (norm_nonneg _) htri 2]
  have h₁ := mul_le_mul_of_nonneg_left hsq hε.le
  have h₂ := mul_le_mul_of_nonneg_right (show ε ≤ k / 8 from min_le_left _ _)
    (sq_nonneg ‖a - c‖)
  have h₃ := mul_le_mul_of_nonneg_right (show ε ≤ k * δ ^ 2 / 12 from min_le_right _ _)
    (sq_nonneg ‖c‖)
  have h₄ : k * ‖a - c‖ ^ 2 ≤ k * (δ * ‖c‖) ^ 2 := by linarith only [h, h₁, h₂, h₃]
  exact le_of_sq_le_sq ((mul_le_mul_iff_right₀ hk).mp h₄) (by positivity)

/-- Transfer a local quadratic comparison to a maximizer by testing
the rescaled optimum as a feasible competitor. -/
theorem optimal_relative {K : Set E} {t : E} {F : E → ℝ} {s ε δ k : ℝ} {z c a : E}
    (hs : 0 < s)
    (hcomp : ∀ a c : E, k / 2 * ‖a - c‖ ^ 2 ≤ ε * ‖a‖ ^ 2 + ε * ‖c‖ ^ 2 →
      ‖a - c‖ ≤ δ * ‖c‖)
    (happrox : ∀ x ∈ K, |F t - F x - criterion J z (s • (x - t))| ≤ ε * ‖s • (x - t)‖ ^ 2)
    (ha : a ∈ K) (hma : IsMaxOn F K a) (hc : t + s⁻¹ • c ∈ K)
    (hg : k / 2 * ‖s • (a - t) - c‖ ^ 2 ≤ criterion J z (s • (a - t)) - criterion J z c) :
    ‖s • (a - t) - c‖ ≤ δ * ‖c‖ := by
  have hc' := happrox _ hc
  rw [add_sub_cancel_left, smul_inv_smul₀ hs.ne'] at hc'
  have hle : F (t + s⁻¹ • c) ≤ F a := hma hc
  apply hcomp
  exact hg.trans (by linarith only [hle, (abs_le.mp (happrox a ha)).1, (abs_le.mp hc').2])

end Asymptotics.Face

end
