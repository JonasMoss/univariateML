module

public import Asymptotics.Families.FKMLCriticalGlobal
import all Asymptotics.Families.FKMLMultiOptimizer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Quadratic comparison with a curved constraint

## Deviations
Issue #142. Only the trial and score are bounded in advance. A fitted
point may miss the tangent cone by an amount controlled by endpoint loss.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

private theorem quadratic {J : V →L[ℝ] V} (H : Information J) {C : Set V}
    (hc : Convex ℝ C) {Z X Y U T : V} (hy : Y ∈ C) (hu : U ∈ C)
    (hm : IsMinOn (criterion J Z) C Y) {L : ℝ}
    (hl : ‖J Y - Z‖ + ‖J‖ ≤ L) (ht : ‖T - Y‖ ≤ 1) :
    criterion J Z T - criterion J Z X ≤
      L * (‖X-U‖ + ‖T - Y‖) - H.curvature / 2 * ‖X-Y‖^2 := by
  have hv := variational hc H hy hu hm
  have hq := H.lower (X-Y)
  have hx := real_inner_le_norm (J Y - Z) (U-X)
  rw [norm_sub_rev U X] at hx
  have h₁ := real_inner_le_norm (J Y - Z) (T-Y)
  have h₂ := (real_inner_le_norm (J (T-Y)) (T-Y)).trans
    (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _))
  have h₃ := mul_le_of_le_one_right (by positivity : 0 ≤ ‖J‖ * ‖T - Y‖) ht
  have h₄ := mul_le_mul_of_nonneg_right hl (by positivity : 0 ≤ ‖X-U‖ + ‖T - Y‖)
  simp only [map_sub, inner_sub_left, inner_sub_right, H.symmetric X Y, H.symmetric T Y]
    at hv hx hq h₁ h₂
  unfold criterion
  linarith only [hv,hx,hq,h₁,h₂,h₃,h₄,
    show 0 ≤ ‖J‖ * ‖X-U‖ by positivity, show 0 ≤ ‖J‖ * ‖T - Y‖ by positivity]

def projectClosed {t r : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (f : Free) :=
  Face.argmax (cone_closed t r f) (cone_zero t r f)
    (matrixInformation (moments_closed ht hr).posDef)

theorem held_cost_closed {t r : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (f : Free)
    {c R α : ℝ} (hc : 0 < c) (hR : 0 < R) (hα : 0 < α) :
    ∃ e ∈ Ioc (0 : ℝ) 1, ∃ A > (0 : ℝ), ∀ (Z X U T : V) (S d : ℝ),
      let Y := projectClosed ht hr f Z
      ‖Z‖ ≤ R → ‖Y‖ ≤ R → U ∈ cone t r f →
      ‖T - Y‖ ≤ e → ‖X-U‖ ≤ 2*|d| + e*(1+‖X‖^2) → A*d^2 ≤ S →
      let F := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) Z
      c*S ≤ F T - F X + e*(‖X‖^2 + ‖T‖^2) + e →
      ‖X-Y‖ < α ∧ S < α^2/8 := by
  let J := Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)
  let H : Information J := matrixInformation (moments_closed ht hr).posDef
  let L := ‖J‖ * R + R + ‖J‖
  have hL : 0 < L := by unfold L; positivity
  have hp := H.positive
  obtain ⟨η,hη,habs⟩ := absorb_multi (R := R) (lt_min (half_pos hc) (half_pos hp))
    (show 0 < α/4 by positivity)
  let e := min 1 (η / (2*L + 2 + (R+1)^2))
  have he : 0 < e := by unfold e; positivity
  have hη' : e * (2*L + 2 + (R+1)^2) ≤ η :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have he' : e ≤ 1 := min_le_left _ _
  let A := 2*L^2/(c*e)
  have hA : 0 < A := by unfold A; positivity
  refine ⟨e,⟨he,he'⟩,A,hA,?_⟩
  intro Z X U T S d Y hZ hY hU hT hX hd _F hcost
  have hS := (mul_nonneg hA.le (sq_nonneg d)).trans hd
  have hl : ‖J Y - Z‖ + ‖J‖ ≤ L :=
    add_le_add_left ((norm_sub_le _ _).trans (add_le_add
      ((J.le_opNorm _).trans (mul_le_mul_of_nonneg_left hY (norm_nonneg _))) hZ)) _
  obtain ⟨hy,hm⟩ := argmax_spec (cone_closed _ _ f) (cone_zero _ _ f) H Z
  have hq := quadratic (X := X) H (cone_convex _ _ f) hy hU hm hl (hT.trans he')
  have hd' : 2*L*|d| ≤ e + c/2*S := by
    unfold A at hd
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)] at hd
    apply le_of_mul_le_mul_left _ he
    have h := sq_nonneg (e-L*|d|)
    nlinarith only [hd, h, congrArg (fun x : ℝ ↦ L^2*x) (sq_abs d)]
  have hT' : ‖T‖ ≤ R+1 := by linarith [norm_sub_norm_le T Y]
  have heX : e*(L+1) ≤ η := by
    linarith [mul_nonneg he.le (sq_nonneg (R+1)), mul_pos he hL]
  have hfin : min (c/2) (H.curvature/2) * (‖X-Y‖^2+S) ≤ η*(1+‖X‖^2) := by
    change c*S ≤ criterion J Z T - criterion J Z X + _ + _ at hcost
    change criterion J Z T - criterion J Z X ≤ L*(‖X-U‖+‖T - Y‖) - H.curvature/2*‖X-Y‖^2 at hq
    linarith only [hcost,hq,hd',hη',mul_le_mul_of_nonneg_left (add_le_add hX hT) hL.le,
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hT' 2) he.le,
      mul_le_mul_of_nonneg_right heX (sq_nonneg ‖X‖),
      mul_le_mul_of_nonneg_right (min_le_left (c/2) (H.curvature/2)) hS,
      mul_le_mul_of_nonneg_right (min_le_right (c/2) (H.curvature/2)) (sq_nonneg ‖X-Y‖)]
  obtain ⟨h₁,h₂⟩ := habs X Y S hY hS hfin
  exact ⟨by linarith, by nlinarith [sq_nonneg α]⟩

theorem held_cost {r : ℝ} (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (f : Free)
    {c R α : ℝ} (hc : 0 < c) (hR : 0 < R) (hα : 0 < α) :
    ∃ e ∈ Ioc (0 : ℝ) 1, ∃ A > (0 : ℝ), ∀ (Z X U T : V) (S d : ℝ),
      let Y := project hr f Z
      ‖Z‖ ≤ R → ‖Y‖ ≤ R → U ∈ cone (1 / 2) r f →
      ‖T - Y‖ ≤ e → ‖X-U‖ ≤ 2*|d| + e*(1+‖X‖^2) → A*d^2 ≤ S →
      c*S ≤ cost r Z T - cost r Z X + e*(‖X‖^2 + ‖T‖^2) + e →
      ‖X-Y‖ < α ∧ S < α^2/8 := by
  exact held_cost_closed (by constructor <;> norm_num : (1 / 2 : ℝ) ∈ Ico (1 / 2) 1) hr f hc hR hα

end Asymptotics.FKMLCritical
