module

public import Asymptotics.Families.FKMLMixedGainCompare
import all Asymptotics.Families.FKMLCriticalHeldCost
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A two-sided optimized likelihood bound on a curved mixed FKML slice

The upper comparison charges the fitted endpoint displacement, which
pays for the discrepancy between the actual slow coordinates and the
tangent cone. The lower comparison uses an attainable trial near the
quadratic optimum. The fitted slow coordinates need no prior bound.

## Deviations
The two likelihood comparisons and the relative charge inequality are
hypotheses here. Only the reference score and projection are bounded.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {t r c R ε : ℝ}

theorem sandwich_cost (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε) :
    ∃ e ∈ Ioc (0 : ℝ) 1, ∃ A > (0 : ℝ), ∀ (Z X U T : V) (S d L : ℝ),
      let Y := optimizer ht hr f Z
      let C := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) Z
      ‖Z‖ ≤ R → ‖Y‖ ≤ R → U ∈ cone t r f → ‖T-Y‖ ≤ e →
      ‖X-U‖ ≤ 2*|d| + e*(1+‖X‖^2) → A*d^2 ≤ S →
      L + c*S ≤ -C X + e*‖X‖^2 + e →
      -L ≤ C T + e*‖T‖^2 + e →
      |L + C Y| ≤ ε := by
  let J := Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)
  let H : Information J := matrixInformation (moments ht hr).posDef
  let D := ‖J‖ * R + R + ‖J‖
  have hD : 0 < D := by unfold D; positivity
  have hp := H.positive
  let e := min 1 (min (H.curvature / 4 / (D+1))
    (ε / ((D+2)*(2+2*R^2) + (R+1)^2)))
  have he : 0 < e := by unfold e; positivity
  have he' : e ≤ 1 := min_le_left _ _
  have ha : e * (D+1) ≤ H.curvature / 4 :=
    (le_div_iff₀ (by positivity)).mp ((min_le_right _ _).trans (min_le_left _ _))
  have hb : e * ((D+2)*(2+2*R^2) + (R+1)^2) ≤ ε :=
    (le_div_iff₀ (by positivity)).mp ((min_le_right _ _).trans (min_le_right _ _))
  let A := D^2/(c*e)
  have hA : 0 < A := by unfold A; positivity
  refine ⟨e, ⟨he, he'⟩, A, hA, ?_⟩
  intro Z X U T S d L Y C hZ hY hU hT hX hd hu hl
  have hgrad : ‖J Y - Z‖ + ‖J‖ ≤ D :=
    add_le_add_left ((norm_sub_le _ _).trans (add_le_add
      ((J.le_opNorm _).trans (mul_le_mul_of_nonneg_left hY (norm_nonneg _))) hZ)) _
  obtain ⟨hy, hm⟩ := optimizer_spec ht hr f Z
  have huv : C Y - C X ≤ D * (‖X-U‖ + ‖Y-Y‖) - H.curvature / 2 * ‖X-Y‖^2 :=
    FKMLCritical.quadratic (Y := Y) (T := Y) H (cone_convex _ _ f) hy hU hm hgrad (by simp)
  have hlv : C T - C Y ≤ D * (‖Y-Y‖ + ‖T-Y‖) - H.curvature / 2 * ‖Y-Y‖^2 :=
    FKMLCritical.quadratic (Y := Y) (X := Y) (U := Y) H (cone_convex _ _ f) hy hy hm hgrad (hT.trans he')
  simp only [sub_self, norm_zero, add_zero, zero_add, ne_eq, OfNat.ofNat_ne_zero,
    not_false_eq_true, zero_pow, mul_zero, sub_zero] at huv hlv
  have hd' : 2*D*|d| ≤ e + c*S := by
    unfold A at hd
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)] at hd
    apply le_of_mul_le_mul_left _ he
    nlinarith only [hd, sq_nonneg (e-D*|d|), congrArg (fun x : ℝ ↦ D^2*x) (sq_abs d)]
  have ht' : ‖T‖ ≤ R+1 := by linarith [norm_sub_norm_le T Y]
  have hx : ‖X‖^2 ≤ 2*‖X-Y‖^2 + 2*R^2 := by
    have h := (norm_sub_norm_le X Y).trans (le_refl _)
    have hh : ‖X‖ ≤ ‖X-Y‖ + R := by linarith
    nlinarith only [pow_le_pow_left₀ (norm_nonneg X) hh 2, sq_nonneg (‖X-Y‖-R)]
  rw [abs_le]
  constructor
  · linarith only [hl, hlv, hb, mul_le_mul_of_nonneg_left hT hD.le,
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg T) ht' 2) he.le,
      mul_nonneg he.le (show 0 ≤ D+3+(2*D+4)*R^2 by positivity)]
  linarith only [hu, huv, hd', hb, mul_le_mul_of_nonneg_left hX hD.le,
    mul_le_mul_of_nonneg_left hx (show 0 ≤ e*(D+1) by positivity),
    mul_le_mul_of_nonneg_right ha (sq_nonneg ‖X-Y‖),
    mul_nonneg he.le (show 0 ≤ D+2+2*R^2+(R+1)^2 by positivity)]

end Asymptotics.FKMLMixed
