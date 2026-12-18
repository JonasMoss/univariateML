module

public import Asymptotics.Families.TukeyShapeConcavity
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyFixedEndpointShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A global inverse-square curvature bound for Tukey lambda

In quantile coordinates the slope term in the second derivative costs
at most twice the squared exponent times the product of two power sums.
The remaining negative term controls the distance to the nearer endpoint.

## Deviations

The standardized support is (0,2) and the shape is strictly between
zero and one. The constant is deliberately conservative.
-/

@[expose] public section
open Real Set
namespace Asymptotics.TukeyLambdaRegular.Joint

variable {s r u : ℝ}

private theorem scoreD_bound (hs : 0 < s) (hu : u ∈ Ioo (0 : ℝ) 1) :
    subuniformScoreD s u ≤ -((1-s)/s) * (u^(s-3)+(1-u)^(s-3)) /
      (u^(s-1)+(1-u)^(s-1))^3 := by
  let v := 1-u
  have hv : 0 < v := sub_pos.mpr hu.2
  let D := u^(s-1)+v^(s-1)
  let E := u^(s-3)+v^(s-3)
  let B := u^(s-2)-v^(s-2)
  have hD : 0 < D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos hv _)
  have hE : 0 < E := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos hv _)
  have hu2 : u^(s-3)*u^(s-1)=(u^(s-2))^2 := by
    rw [←rpow_add hu.1,←rpow_natCast,←rpow_mul hu.1.le]
    congr 1; push_cast; ring
  have hv2 : v^(s-3)*v^(s-1)=(v^(s-2))^2 := by
    rw [←rpow_add hv,←rpow_natCast,←rpow_mul hv.le]
    congr 1; push_cast; ring
  have hB : B^2≤E*D := by
    dsimp [B,E,D]
    rw [add_mul,mul_add,mul_add,hu2,hv2,sub_sq]
    have hcross1 : 0 ≤ u^(s-3)*v^(s-1) := mul_nonneg (rpow_nonneg hu.1.le _) (rpow_nonneg hv.le _)
    have hcross2 : 0 ≤ v^(s-3)*u^(s-1) := mul_nonneg (rpow_nonneg hv.le _) (rpow_nonneg hu.1.le _)
    have hcross3 : 0 ≤ u^(s-2)*v^(s-2) := mul_nonneg (rpow_nonneg hu.1.le _) (rpow_nonneg hv.le _)
    linarith
  change (-((s-1)*(s-2)*E)*D+2*((s-1)*B)^2)/(s^2*D^4) ≤ -((1-s)/s)*E/D^3
  have h := mul_le_mul_of_nonneg_left hB (show 0 ≤ 2*(s-1)^2 by positivity)
  field_simp
  linarith only [h]

private theorem gap_pow (hs : 0 < s) (hu : u ∈ Ioo (0 : ℝ) 1) :
    (min u (1-u))^s ≤ nearestEdge (physical (subuniformParam s) u) := by
  rw [nearestEdge,subuniform_physical_formula hs]
  have hv := sub_pos.mpr hu.2
  have hm := (lt_min hu.1 hv).le
  exact le_min
    (by linarith [rpow_le_one hv.le (show 1-u ≤ 1 by linarith [hu.1]) hs.le,
      rpow_le_rpow hm (min_le_left u (1-u)) hs.le])
    (by linarith [rpow_le_one hu.1.le hu.2.le hs.le,
      rpow_le_rpow hm (min_le_right u (1-u)) hs.le])

theorem pole (hs : 0 < s) (hsr : s ≤ r) (hr : r < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    subuniformScoreD s u ≤ -((1-r)/8) / nearestEdge (physical (subuniformParam s) u)^2 := by
  have h1 := hsr.trans_lt hr
  let m := min u (1-u)
  let D := u^(s-1)+(1-u)^(s-1)
  let E := u^(s-3)+(1-u)^(s-3)
  let d := nearestEdge (physical (subuniformParam s) u)
  have hv := sub_pos.mpr hu.2
  have hm : 0 < m := lt_min hu.1 hv
  have hD : 0 < D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos hv _)
  have hE : m^(s-3) ≤ E := by
    unfold E m
    rcases min_choice u (1-u) with h|h
    · rw [h]; exact le_add_of_nonneg_right (rpow_pos_of_pos hv _).le
    · rw [h]; exact le_add_of_nonneg_left (rpow_pos_of_pos hu.1 _).le
  have hD' : D ≤ 2*m^(s-1) := by
    rw [two_mul]
    exact add_le_add (rpow_le_rpow_of_nonpos hm (min_le_left _ _) (by linarith))
      (rpow_le_rpow_of_nonpos hm (min_le_right _ _) (by linarith))
  have hd : m^s ≤ d := gap_pow hs hu
  have hd0 := (rpow_pos_of_pos hm s).trans_le hd
  have hE' : 0 < E := (rpow_pos_of_pos hm _).trans_le hE
  have he : D^3 ≤ 8 * (E*d^2) := by
    calc
      _ ≤ (2*m^(s-1))^3 := pow_le_pow_left₀ hD.le hD' _
      _ = 8 * (m^(s-3)*(m^s)^2) := by
        rw [mul_pow,← rpow_mul_natCast hm.le,← rpow_mul_natCast hm.le,← rpow_add hm]
        push_cast
        ring_nf
      _ ≤ _ := by gcongr
  have hc : 1-r ≤ (1-s)/s := by
    rw [le_div_iff₀ hs]
    nlinarith
  apply (scoreD_bound hs hu).trans
  change -((1-s)/s)*E/D^3 ≤ -((1-r)/8)/d^2
  rw [div_le_div_iff₀ (by positivity) (by positivity)]
  have h := mul_le_mul_of_nonneg_left he (show 0 ≤ 1-r by linarith)
  linarith only [h,mul_le_mul_of_nonneg_right hc (show 0 ≤ E*d^2 by positivity)]

end Asymptotics.TukeyLambdaRegular.Joint
