module

public import Asymptotics.Families.FKMLMultiEdge
public import Asymptotics.Families.FKMLMultiPenalty
public import Asymptotics.Families.FKMLMultiChartNet
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Recovering the FKML likelihood and endpoint score

## Deviations
Issue #114. The expansion is local at a fractional fast shape. The
reference gap g is measured in the chart with zero central displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.MultiEdge

variable {q : Chart} {Z : E → ℝ} {p g b : ℝ} {x : V}

def factor (k : Bool) (t g : ℝ) := if k then g - 1 else t

theorem represent (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hb : 0 < 1 + b) (hg : 0 < g) (hu : g = pivotGap k (gap q.2.1 q.2.2 p) b)
    (hv : Valid Z (input k q.2.1 q.2.2 g x)) :
    let v := prob Z (input k q.2.1 q.2.2 g x)
    v ∈ Ioo (0 : ℝ) 1 ∧
    gap (q.2.1 + x 1) (q.2.2 + x 2) v = multiGap k q.2.1 (gap q.2.1 q.2.2 p) b x ∧
    logAt q p (multiStep k q.2.1 b (x 0) (x 1) (x 2)) =
      mainLog k q.2.1 q.2.2 g Z x - log q.1.2 - (if k then log (1+b) else 0) ∧
    g * multiRef k q.2.1 q.2.2 x v =
      factor k q.2.1 g * smoothPole Z (input k q.2.1 q.2.2 g x) - (if k then g else 0) := by
  intro v
  let a := q.2.1 + x 1
  let r := q.2.2 + x 2
  let H := g ^ (1 / a - 1)
  let c := if k then 1 else a / (q.2.1 * exp (x 0))
  let z := Z (a,r,g,H,c)
  obtain ⟨ha,hz,hv',he⟩ := hv
  change 0 < a at ha
  change 0 < z at hz
  change v < 1 at hv'
  change equation (a,r,g,H,c) z = c at he
  have hv₀ : v ∈ Ioo (0:ℝ) 1 :=
    ⟨mul_pos (mul_pos hg (rpow_pos_of_pos hg _)) hz, hv'⟩
  have hg₁ : gap a r v = c * g := gap_eq ha hg rfl hz hv' he
  have hg₂ : gap a r v = multiGap k q.2.1 (gap q.2.1 q.2.2 p) b x := by
    rw [hg₁, hu]
    cases k <;> simp [c, a, pivotGap, multiGap]
  refine ⟨hv₀,hg₂,?_⟩
  obtain ⟨hl,hp⟩ := smooth_formula (Z := Z) (r := r) (c := c) q.2.1 ha hg rfl hz hv'
  rw [multi_log k hq ht hb ha hv₀ hg₂]
  change FKMLFractionalDensity.logDensity a r v - log (a / (q.2.1*c)) = (1/a-1)*log g + smoothLog q.2.1 Z (a,r,g,H,c) at hl
  change smoothPole Z (a,r,g,H,c) = c*g/a * locationScore a r v at hp
  constructor
  · change FKMLFractionalDensity.logDensity a r v - log q.1.2 -
        (if k then log (1+b) + log (a/q.2.1) else x 0) =
        ((1/a-1)*log g + smoothLog q.2.1 Z (a,r,g,H,c)) - log q.1.2 - _
    rw [← hl]
    have hlog : log (a / (q.2.1 * c)) = if k then log (a/q.2.1) else x 0 := by
      cases k
      · have e : a / (q.2.1 * c) = exp (x 0) := by
          simp only [c, Bool.false_eq_true, ↓reduceIte]
          field_simp
        rw [e, log_exp]; rfl
      simp [c]
    rw [hlog]
    split <;> ring
  change g * (if k then scaleScore a r v else locationScore a r v / exp (x 0)) =
    factor k q.2.1 g * smoothPole Z (a,r,g,H,c) - _
  rw [hp]
  cases k
  · simp only [factor, c, Bool.false_eq_true, ↓reduceIte, sub_zero]
    field_simp
  have hh := scale_gap ha r v
  change scaleScore a r v + locationScore a r v / a = _ at hh
  rw [shift_eq, hg₁] at hh
  simp only [factor, c, ↓reduceIte, one_mul] at hh ⊢
  linear_combination g * hh

end Asymptotics.FKMLMixed.MultiEdge
