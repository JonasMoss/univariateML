module

public import Mathlib.Analysis.Calculus.Deriv.Pow
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Calculus at a join of two squared residuals -/

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.SS3Sides

/-- The square of the positive part is differentiable at the join as well
as on both open sides. -/
theorem differentiableAt_positive_square (z : ℝ) :
    DifferentiableAt ℝ (fun r : ℝ ↦ (max r 0)^2) z := by
  rcases lt_trichotomy z 0 with hz | rfl | hz
  · apply (differentiableAt_const (c := (0 : ℝ))).congr_of_eventuallyEq
    filter_upwards [gt_mem_nhds hz] with r hr
    simp [max_eq_right hr.le]
  · have hl : HasDerivWithinAt (fun r : ℝ ↦ (max r 0)^2) 0 (Iic 0) 0 := by
      apply (hasDerivWithinAt_const (s := Iic (0 : ℝ)) (x := (0 : ℝ)) (c := (0 : ℝ))).congr
      · intro r hr
        simp [max_eq_right (show r ≤ 0 from hr)]
      · norm_num
    have hr : HasDerivWithinAt (fun r : ℝ ↦ (max r 0)^2) 0 (Ici 0) 0 := by
      have hp : HasDerivAt (fun r : ℝ ↦ r^2) 0 0 := by
        convert hasDerivAt_pow 2 (0 : ℝ) using 1
        norm_num
      apply hp.hasDerivWithinAt.congr
      · intro r hr
        simp [max_eq_left (show 0 ≤ r from hr)]
      · norm_num
    have hd : HasDerivAt (fun r : ℝ ↦ (max r 0)^2) 0 0 := by
      simpa only [Iic_union_Ici, hasDerivWithinAt_univ] using hl.union hr
    exact hd.differentiableAt
  · apply ((differentiableAt_id (x := z)).pow 2).congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds hz] with r hr
    simp [max_eq_left hr.le]


/-- The two squared residuals agree to first order at a contact, even
when the positive side widths vary with the parameters. -/
theorem differentiableAt_loss {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {r v : E → ℝ} {p : E} (hr : DifferentiableAt ℝ r p) (hv : DifferentiableAt ℝ v p)
    (h0 : v p ≠ 0) (h1 : 1-v p ≠ 0) :
    DifferentiableAt ℝ (fun t ↦ Real.log (1 + (r t / (if r t < 0 then v t else 1-v t))^2)) p := by
  let P (t : E) := (max (r t) 0)^2 / (1-v t)^2
  let N (t : E) := (max (-(r t)) 0)^2 / (v t)^2
  have hD : DifferentiableAt ℝ (fun t ↦ (1-v t)^2) p := (hv.const_sub 1).pow 2
  have hp' : DifferentiableAt ℝ (fun t ↦ (max (r t) 0)^2) p :=
    (differentiableAt_positive_square (r p)).comp p hr
  have hP : DifferentiableAt ℝ P p := by
    unfold P
    simp only [div_eq_mul_inv]
    change DifferentiableAt ℝ
      ((fun t ↦ (max (r t) 0)^2) * (fun t ↦ (1-v t)^2)⁻¹) p
    exact hp'.mul (hD.inv (pow_ne_zero 2 h1))
  have hn : DifferentiableAt ℝ (fun t ↦ -(r t)) p := hr.neg
  have hn' : DifferentiableAt ℝ (fun t ↦ (max (-(r t)) 0)^2) p := by
    change DifferentiableAt ℝ ((fun z : ℝ ↦ (max z 0)^2) ∘ (fun t ↦ -(r t))) p
    exact
    (differentiableAt_positive_square (-(r p))).comp p hn
  have hN : DifferentiableAt ℝ N p := by
    unfold N
    simp only [div_eq_mul_inv]
    change DifferentiableAt ℝ ((fun t ↦ (max (-(r t)) 0)^2) * (v^2)⁻¹) p
    exact hn'.mul ((hv.pow 2).inv (pow_ne_zero 2 h0))
  have hpos : 0 < 1 + N p + P p := by dsimp [N,P]; positivity
  apply ((Real.hasDerivAt_log hpos.ne').differentiableAt.comp p ((hN.const_add 1).add hP)).congr_of_eventuallyEq
  apply Eventually.of_forall
  intro t
  by_cases ht : r t < 0
  · have hp : 0 ≤ -(r t) := by linarith
    simp [N,P,ht,max_eq_left hp,max_eq_right ht.le,div_pow]
  · have hp : -(r t) ≤ 0 := by linarith
    simp [N,P,ht,max_eq_right hp,max_eq_left (le_of_not_gt ht),div_pow]

end UnivariateML.SS3Sides
end
