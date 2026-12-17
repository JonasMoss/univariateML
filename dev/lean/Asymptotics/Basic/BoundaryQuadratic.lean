module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Exact selection and quadratic approximation at a one-sided face

Compare a trial to the best fit on the face. Moving the nuisance parameter
a distance d costs at least c d² on the face. At the same nuisance value,
adding shape u gains u (z - b u) up to ε u (r + d + u). Here z is the
score, r controls sampling errors, and u can be a power of the physical
width. The factor u is crucial for excluding arbitrarily small widths.

## Deviations

These are finite deterministic inequalities. The lower comparison needs
only one trial, at the fitted nuisance value and projected shape. Applying
the conclusions globally requires controlling trials outside the expansion.
-/

@[expose] public section

namespace Asymptotics.BoundaryQuadratic

variable {b c ε r d u z w g : ℝ}

/-- Upper bound on the average gain over the best fit on the face. -/
def Upper (b c ε r z d u g : ℝ) : Prop :=
  g ≤ -c * d^2 + u * (z - b * u) + ε * u * (r + d + u)

/-- A negative score separated from the error excludes *every* positive shape. -/
theorem exclude (h : Upper b c ε r z d u g) (hu : 0 < u) (he : 0 ≤ ε)
    (hc : ε ≤ c) (hb : 2 * ε < b) (hz : z ≤ -ε * r) : g < 0 := by
  unfold Upper at h
  nlinarith only [h, mul_le_mul_of_nonneg_left hz hu.le,
    mul_nonneg (sub_nonneg.mpr hc) (sq_nonneg d),
    mul_pos (sub_pos.mpr hb) (sq_pos_of_pos hu),
    mul_nonneg he (sq_nonneg (u - d)), mul_nonneg he (sq_nonneg (u + d)),
    mul_nonneg he (sq_nonneg u), mul_nonneg he (sq_nonneg d)]

/-- A positive score can be tested at one explicit shape. -/
theorem improve (hw : 0 < w) (hz : ε * (r + w) < z - b * w)
    (h : w * (z - b * w) - ε * w * (r + w) ≤ g) : 0 < g := by
  nlinarith only [h, mul_lt_mul_of_pos_left hz hw]

/-- The projected maximizer of the one-sided quadratic. -/
noncomputable def projected (b z : ℝ) := max z 0 / (2 * b)

theorem projection (hb : 0 < b) (hu : 0 ≤ u) (hw : w = projected b z) :
    u * (z - b * u) + b * (u - w)^2 ≤ b * w^2 ∧ w * (z - b * w) = b * w^2 := by
  subst w
  unfold projected
  rcases le_total z 0 with hz | hz
  · rw [max_eq_right hz, zero_div]
    constructor
    · nlinarith only [mul_nonpos_of_nonneg_of_nonpos hu hz]
    · ring
  · rw [max_eq_left hz]
    have H : 2 * b * (z / (2 * b)) = z := by field_simp
    constructor
    · nlinarith only [congrArg (fun a => u * a) H]
    · nlinarith only [congrArg (fun a => z / (2 * b) * a) H]

/-- The nuisance error, projected shape error and optimized gain are
controlled simultaneously. The comparison is valid for any winning trial. -/
theorem localization (h : Upper b c ε r z d u g) (hu : 0 ≤ u)
    (he : 0 ≤ ε) (hc : 0 < c) (hb : c ≤ b) (hε : 8 * ε ≤ c)
    (hw : w = projected b z)
    (hl : w * (z - b * w) - ε * w * (r + w) ≤ g) :
    c * (d^2 + (u - w)^2) ≤ 12 * ε * (r^2 + w^2) ∧ |g - b * w^2| ≤ 5 * ε * (r^2 + w^2) := by
  obtain ⟨hp,heq⟩ := projection (hc.trans_le hb) hu hw
  rw [heq] at hl
  have h₁ : u * (r + d + u) ≤ r^2 + d^2 + 4 * (u - w)^2 + 4 * w^2 := by
    nlinarith only [sq_nonneg (r - u), sq_nonneg (d - u), sq_nonneg r, sq_nonneg d,
      sq_nonneg (u - 2 * w)]
  have h₂ : w * (r + w) ≤ r^2 + 2 * w^2 := by
    nlinarith only [sq_nonneg (r - w), sq_nonneg r, sq_nonneg w]
  have h₃ : g + c / 2 * (d^2 + (u - w)^2) ≤ b * w^2 + ε * (r^2 + 4 * w^2) := by
    unfold Upper at h
    nlinarith only [h,hp,mul_le_mul_of_nonneg_left h₁ he,
      mul_le_mul_of_nonneg_right hb (sq_nonneg (u - w)),
      mul_le_mul_of_nonneg_right hε (sq_nonneg d),
      mul_le_mul_of_nonneg_right hε (sq_nonneg (u - w)), mul_nonneg he (sq_nonneg d)]
  have h₄ : 0 ≤ ε * r^2 := mul_nonneg he (sq_nonneg r)
  have h₅ : 0 ≤ ε * w^2 := mul_nonneg he (sq_nonneg w)
  have h₆ := mul_le_mul_of_nonneg_left h₂ he
  have h₇ : 0 ≤ c * (d^2 + (u - w)^2) := by positivity
  constructor
  · nlinarith only [hl,h₃,h₄,h₅,h₆]
  · rw [abs_le]
    constructor <;> nlinarith only [hl,h₃,h₄,h₅,h₆,h₇]

end Asymptotics.BoundaryQuadratic
