module

public import Asymptotics.Families.PearsonIVLocationScale
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV derivatives in the location and scale coordinates

The two derivatives of the standardized log density are rational functions.
Multiplication by the powers of the standardized observation that enter the
score and the Hessian leaves both uniformly bounded.

## Deviations

The bounds are uniform in the observation for each fixed shape pair.
They are not uniform over unbounded sets of shape parameters.
-/

@[expose] public section

open Real

namespace Asymptotics.PearsonIV.LocationScale

noncomputable section

theorem first (m ν : ℝ) :
    deriv (base m ν) = fun y ↦ (-(2*m*y+ν)) / (1+y^2) := by
  ext y
  have hd := ((((((hasDerivAt_id' y).pow 2).const_add 1).log
    (by dsimp; positivity)).neg.mul_const m).sub
    ((hasDerivAt_arctan y).mul_const ν)).sub_const
      (log (UnivariateML.PearsonIV.normalizer m ν))
  exact hd.deriv.trans (by dsimp; ring)

theorem second (m ν : ℝ) :
    deriv (deriv (base m ν)) = fun y ↦ (2*m*(y^2-1)+2*ν*y) / (1+y^2)^2 := by
  rw [first]
  ext y
  have hd := ((((hasDerivAt_id' y).const_mul (2*m)).add_const ν).neg).div
    (((hasDerivAt_id' y).pow 2).const_add 1) (by dsimp; positivity)
  exact hd.deriv.trans (by dsimp; ring)

def bound (m ν : ℝ) := 2 * |m| + 2 * |ν|

theorem bounds (m ν y : ℝ) :
    |deriv (base m ν) y| ≤ bound m ν ∧
    |y * deriv (base m ν) y| ≤ bound m ν ∧
    |deriv (deriv (base m ν)) y| ≤ bound m ν ∧
    |y * deriv (deriv (base m ν)) y| ≤ bound m ν ∧
    |y^2 * deriv (deriv (base m ν)) y| ≤ bound m ν := by
  have hy : |y| ≤ 1 + y^2 := abs_le.mpr
    ⟨by nlinarith [sq_nonneg (y+1)], by nlinarith [sq_nonneg (y-1)]⟩
  have h1 : 1 ≤ 1 + y^2 := le_add_of_nonneg_right (sq_nonneg y)
  have hy2 : |y^2| ≤ 1 + y^2 := by rw [abs_of_nonneg (sq_nonneg y)]; linarith
  have hD : 0 < 1 + y^2 := by positivity
  have ht : |2*m*y+ν| ≤ 2 * |m| * |y| + |ν| := by
    simpa [abs_mul] using abs_add_le (2*m*y) ν
  have htop : |2*m*(y^2-1)+2*ν*y| ≤ bound m ν * (1+y^2) := by
    have hz : |y^2 - 1| ≤ 1 + y^2 := abs_le.mpr ⟨by nlinarith, by linarith⟩
    apply (abs_add_le _ _).trans
    unfold bound
    rw [add_mul]
    simp only [abs_mul, abs_of_pos (by norm_num : (0:ℝ)<2)]
    exact add_le_add (mul_le_mul_of_nonneg_left hz (by positivity))
      (mul_le_mul_of_nonneg_left hy (by positivity))
  have hs (z : ℝ) (hz : |z| ≤ 1 + y^2) :
      |z * deriv (deriv (base m ν)) y| ≤ bound m ν := by
    rw [second]
    dsimp only
    rw [abs_mul, abs_div, abs_of_pos (sq_pos_of_pos hD), ← mul_div_assoc,
      div_le_iff₀ (sq_pos_of_pos hD)]
    apply (mul_le_mul hz htop (abs_nonneg _) hD.le).trans_eq
    ring
  refine ⟨?_,?_,by simpa using hs 1 (by simpa using h1),hs _ hy,hs _ hy2⟩
  · rw [first]
    dsimp only
    rw [abs_div, abs_neg, abs_of_pos hD, div_le_iff₀ hD]
    unfold bound
    linarith only [ht, mul_le_mul_of_nonneg_left hy (abs_nonneg m),
      mul_le_mul_of_nonneg_left h1 (abs_nonneg ν), abs_nonneg ν]
  · rw [first]
    dsimp only
    rw [abs_mul, abs_div, abs_neg, abs_of_pos hD, ← mul_div_assoc, div_le_iff₀ hD]
    apply (mul_le_mul_of_nonneg_left ht (abs_nonneg _)).trans
    unfold bound
    have hh : |y| * |y| = y^2 := by rw [← sq,sq_abs]
    linarith only [mul_le_mul_of_nonneg_left hy (abs_nonneg ν),
      congrArg (fun z ↦ |m| * z) hh, abs_nonneg m, abs_nonneg ν,
      mul_le_mul_of_nonneg_left h1 (abs_nonneg ν)]

end
end Asymptotics.PearsonIV.LocationScale
end
