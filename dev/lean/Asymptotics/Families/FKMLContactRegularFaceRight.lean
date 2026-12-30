module

public import Asymptotics.Families.FKMLContactRegularFaceTaylor
public import Asymptotics.Families.FKMLRegularWeightedSample
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical score bounds in the anchored FKML chart

Away from the contact the regular envelope controls a second step
about the fitted center. The map between the two charts contributes
its own quadratic error.

## Deviations
The estimate requires the regular weight and a small weighted step.
It is local in the scale and both shape increments.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace


variable {t p W : ℝ} {x d : V}

def change (t : ℝ) (y : V × V) :=
  offset (shifted t y.1) (shifted t (y.1 + y.2))

private theorem smooth (t : ℝ) : AnalyticAt ℝ (change t) 0 := by
  let L := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.toContinuousLinearMap
  let f := fun i : Fin 4 ↦ fun y ↦ change t y i
  have h₁ (i : Fin 3) : AnalyticAt ℝ (fun y : V × V ↦ y.1 i) 0 :=
    ((EuclideanSpace.proj (𝕜 := ℝ) i).analyticAt _).comp (x := 0) analyticAt_fst
  have h₂ (i : Fin 3) : AnalyticAt ℝ (fun y : V × V ↦ (y.1 + y.2) i) 0 :=
    ((EuclideanSpace.proj (𝕜 := ℝ) i).analyticAt _).comp (x := 0) (analyticAt_fst.add analyticAt_snd)
  have u (i : Fin 3) := (analyticAt_const (v := (1 : ℝ))).add (h₁ i)
  have v (i : Fin 3) := (analyticAt_const (v := (1 : ℝ))).add (h₂ i)
  have hf : ∀ i, AnalyticAt ℝ (f i) 0 := by
    intro i
    fin_cases i
    · exact (((v 0).div (v 1) (by simp)).sub ((u 0).div (u 1) (by simp))).div (u 0) (by simp [shifted])
    · have hh := (v 0).div (u 0) (by simp)
      exact (analyticAt_log (by simp [shifted])).comp hh
    · exact (v 1).sub (u 1)
    exact (analyticAt_const.add (h₂ 2)).sub (analyticAt_const.add (h₁ 2))
  exact (L.analyticAt _).comp (x := 0) (analyticAt_pi_iff.mpr hf)

private theorem apply_step (t p : ℝ) (x d : V) (hx : 0 < 1 + x 0)
    (hy : 0 < 1 + (x + d) 0) {u : ℝ} (he : physical (shifted t x) u = physical (trueParam 1 t) p) :
    entry t p (x + d) = logAt (shifted t x) u (change t (x, d)) := by
  rw [entry, logAt, logAt, he, move_step _ hy]
  have heq : move (shifted t x) (change t (x, d)) = shifted t (x + d) := by
    simp only [PiLp.add_apply] at hy
    simp [move, change, shifted, offset, exp_log (div_pos hy hx), mul_div_cancel₀ _ hx.ne', add_assoc]
  rw [heq]

private theorem change_zero (t : ℝ) (hx : 0 < 1 + x 0) : change t (x, 0) = 0 := by
  ext i
  fin_cases i <;> simp [change, offset, shifted, hx.ne']


theorem right_estimate (t : ℝ) :
    ∃ K > (0 : ℝ), ∃ r > (0 : ℝ), ∀ p W : ℝ, 1 ≤ W → ∀ x d : V,
    ‖x‖ ≤ r → ‖d‖ ≤ r → shifted t x ∈ domain → 0 < 1 + (x + d) 0 →
    Window.Center (trueParam 1 t) p (shifted t x) W → K * ‖d‖ * W ≤ 1 / 100 →
    Estimate t p x d ((8 * K + 181 * K ^ 2) * W ^ 2) := by
  obtain ⟨K, hK, r, hr, hh⟩ := local_bounds (smooth t)
  refine ⟨K, hK, r, hr, fun p W hw x d hx hd hq hs hc he ↦ ?_⟩
  have hx₀ : 0 < 1 + x 0 := hq.1
  obtain ⟨u, hu, hu', hu''⟩ := hc
  let v := fderiv ℝ (change t) (x, 0) (0, d)
  let h := change t (x, d)
  let q := shifted t x
  let S := scoreVector q.2.1 q.2.2 u
  have h₁ := hh (x, 0) (0, d) (by simp [Prod.norm_def, hx])
    (by simp [Prod.norm_def, hx, hd])
  have h₀ := change_zero t hx₀
  have hd' : HasDerivAt (fun c : ℝ ↦ change t (x, c • d)) v 0 := by
    simpa [v] using h₁.1
  have h₂ : ‖v‖ ≤ K * ‖d‖ := by simpa [v, Prod.norm_def] using h₁.2.1
  have h₃ : ‖h‖ ≤ K * ‖d‖ := by simpa [h, h₀, Prod.norm_def] using h₁.2.2.1
  have h₄ : ‖h - v‖ ≤ K * ‖d‖ ^ 2 := by simpa [h, v, h₀, Prod.norm_def] using h₁.2.2.2
  have ha : HasDerivAt (fun c : ℝ ↦ entry t p (x + c • d)) ⟪S, v⟫ 0 := by
    have hl := (logAt_analytic hq.1 hu).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
      0 hd' (by simp [h₀])
    rw [logAt_fderiv hq.1 hu] at hl
    apply hl.congr_of_eventuallyEq
    have ht : Continuous (fun c : ℝ ↦ 1 + (x + c • d) 0) := by fun_prop
    filter_upwards [ht.continuousAt.eventually (lt_mem_nhds
      (by simpa using hx₀ : 0 < 1 + (x + (0 : ℝ) • d) 0))] with c hc
    exact apply_step t p x _ hx₀ hc hu'
  have hw₀ := zero_lt_one.trans_le hw
  have hw' : W ≤ W ^ 2 := by nlinarith
  rw [Estimate, rate, ha.deriv]
  refine ⟨ha, ?_, ?_⟩
  · apply (Window.score_bound hq hu hu'' v).trans
    have hi := mul_le_mul h₂ hw' hw₀.le (by positivity)
    linarith [mul_nonneg (sq_nonneg (K * W)) (norm_nonneg d)]
  have hf := apply_step t p x 0 hx₀ (by simpa using hx₀) hu'
  rw [add_zero, h₀] at hf
  rw [apply_step t p x d hx₀ hs hu', hf]
  have hsmall := (mul_le_mul_of_nonneg_right h₃ hw₀.le).trans he
  have hres : |logAt q u h - logAt q u 0 - ⟪S, h⟫| ≤ 181 * (‖h‖ * W) ^ 2 :=
    Window.residual_estimate hq hu hu'' hsmall
  have hlin : |⟪S, h - v⟫| ≤ 8 * (‖h - v‖ * W) := Window.score_bound hq hu hu'' _
  have hi := mul_le_mul h₄ hw' hw₀.le (by positivity)
  have hj := pow_le_pow_left₀ (mul_nonneg (norm_nonneg _) hw₀.le)
    (mul_le_mul_of_nonneg_right h₃ hw₀.le) 2
  change |logAt q u h - logAt q u 0 - ⟪S, v⟫| ≤ _
  rw [inner_sub_right, abs_le] at hlin
  rw [abs_le] at hres ⊢
  constructor <;> linarith only [hi, hj, hlin, hres]

end RegularFace
end Asymptotics.FKMLContact
