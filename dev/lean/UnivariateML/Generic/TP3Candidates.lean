module

public import Mathlib.Analysis.Calculus.LocalExtr.Basic
public import Mathlib.Topology.Order.LocalExtr
public import UnivariateML.Generic.SG3HalfTrace
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.Analysis.Calculus.Deriv.Polynomial
public import Mathlib.Analysis.Calculus.FDeriv.Mul

/-! Stationary comparisons and smoothness of the joined normal kernel. -/

@[expose] public section

namespace UnivariateML.TP3Candidates

open Set Filter Real

/-- A sufficient face comparison restricts the search to stationary points,
and all stationary points tying for the highest eligible height are retained. -/
theorem stationaryComparison {E : Set (ℝ × ℝ)} {F : ℝ × ℝ → ℝ}
    {face : ℝ → Prop} (ho : IsOpen E)
    (hc : (∃ a ∈ E, IsMaxOn F E a) ↔ ∃ a ∈ E, face (F a))
    (hm : ∀ a ∈ E, IsMaxOn F E a → face (F a)) :
    ((∃ a ∈ E, IsMaxOn F E a) ↔
      ∃ a ∈ E, fderiv ℝ F a = 0 ∧ face (F a)) ∧
    {a | a ∈ E ∧ IsMaxOn F E a} =
      {a | a ∈ E ∧ fderiv ℝ F a = 0 ∧ face (F a) ∧
        ∀ b ∈ E, fderiv ℝ F b = 0 → F b ≤ F a} := by
  have hd {a} (ha : a ∈ E) (h : IsMaxOn F E a) :
      fderiv ℝ F a = 0 := (h.isLocalMax (ho.mem_nhds ha)).fderiv_eq_zero
  refine ⟨⟨?_, ?_⟩, ?_⟩
  · rintro ⟨a, ha, h⟩
    exact ⟨a, ha, hd ha h, hm a ha h⟩
  · rintro ⟨a, ha, _, h⟩
    exact hc.mpr ⟨a, ha, h⟩
  ext a
  constructor
  · rintro ⟨ha, h⟩
    exact ⟨ha, hd ha h, hm a ha h, fun _ hb _ ↦ h hb⟩
  · rintro ⟨ha, _, hf, hs⟩
    obtain ⟨b, hb, h⟩ := hc.mpr ⟨a, ha, hf⟩
    exact ⟨ha, fun c hce ↦ (h hce).trans (hs b hb (hd hb h))⟩

private theorem differentiableAt_positive_square (z : ℝ) :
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

/-- A power-two side factor is differentiable through a zero residual
provided its width stays on the positive finite chart. -/
theorem side_differentiableAt {r w : ℝ × ℝ → ℝ} {y : ℝ × ℝ}
    (hr : DifferentiableAt ℝ r y) (hw : DifferentiableAt ℝ w y) (hpos : 0 < w y) :
    DifferentiableAt ℝ (fun a ↦ SG3HalfTrace.side 2 (r a) (w a)) y := by
  have hr' : DifferentiableAt ℝ (fun a ↦ (max (r a) 0)^2) y :=
    (differentiableAt_positive_square (r y)).comp y hr
  have hw' : DifferentiableAt ℝ (fun a ↦ (w a)^2) y := hw.pow 2
  have hd : DifferentiableAt ℝ (fun a ↦ (max (r a) 0)^2 / (w a)^2) y :=
    by simpa only [div_eq_mul_inv] using hr'.fun_mul (hw'.fun_inv (pow_ne_zero _ hpos.ne'))
  apply hd.neg.exp.congr_of_eventuallyEq
  filter_upwards [hw.continuousAt.eventually (lt_mem_nhds hpos)] with a ha
  rw [SG3HalfTrace.side, ite_eq_left ha, rpow_two, div_pow]
  rfl

/-- A finite product of differentiable factors is differentiable. -/
theorem differentiableAt_finiteProduct {ι : Type*} [Fintype ι]
    {f : ι → ℝ × ℝ → ℝ} {y : ℝ × ℝ} (hf : ∀ i, DifferentiableAt ℝ (f i) y) :
    DifferentiableAt ℝ (fun a ↦ ∏ i, f i a) y := by
  classical
  have h (s : Finset ι) : DifferentiableAt ℝ (fun a ↦ ∏ i ∈ s, f i a) y := by
    induction s using Finset.induction_on with
    | empty =>
      simp only [Finset.prod_empty]
      exact differentiableAt_const _
    | insert i s hi hs =>
      simp only [Finset.prod_insert hi]
      exact (hf i).mul hs
  exact h Finset.univ

end UnivariateML.TP3Candidates

end
