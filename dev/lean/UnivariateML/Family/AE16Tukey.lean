module

public import UnivariateML.Family.TL3HeldLambda

import Mathlib.Tactic

set_option linter.style.header false

/-! The exact sample comparison at held Tukey lambda shape five.

## Deviations

This proves the exact shape-five counterexample. The fixed-count
uniqueness claim and the pointwise singleton range are separate.
-/

@[expose] public section

namespace UnivariateML.AE16Tukey

open Real LocScaleTukeyLambda TLHeldScale

private theorem q_five (p : ℝ) : quantile 5 p = (p^5-(1-p)^5)/5 := by
  norm_num [quantile, Real.rpow_natCast]

private theorem w_five (p : ℝ) : weight 5 p = 1/(p^4+(1-p)^4) := by
  norm_num [weight, Real.rpow_natCast]

private theorem shape_five_off_center_comparison :
    let x : Fin 2 → ℝ := ![-1,1]
    let p : ℝ × (Fin 2 → ℝ) := (1, ![0,1/2])
    let q : ℝ × (Fin 2 → ℝ) := (0, ![0,1])
    p ∈ graph x 5 10 ∧ q ∈ graph x 5 5 ∧
      graphLikelihood 5 10 p = 2/25 ∧ graphLikelihood 5 5 q = 1/25 := by
  dsimp only
  refine ⟨?_,?_,?_,?_⟩
  · rw [graph,ite_eq_right (by norm_num : ¬ (5 : ℝ) ≤ 0)]
    intro i
    fin_cases i <;> norm_num [heldScaleGraph, q_five, Set.mem_Icc]
  · rw [graph,ite_eq_right (by norm_num : ¬ (5 : ℝ) ≤ 0)]
    intro i
    fin_cases i <;> norm_num [heldScaleGraph, q_five, Set.mem_Icc]
  · norm_num [graphLikelihood, Fin.prod_univ_two, w_five]
  · norm_num [graphLikelihood, Fin.prod_univ_two, w_five]


private theorem centered_five_bound {s : ℝ} (hs : 0 < s) (p : Fin 2 → ℝ)
    (h : (0,p) ∈ graph ![-1,1] 5 s) : graphLikelihood 5 s (0,p) ≤ 1/25 := by
  rw [graph,ite_eq_right (by norm_num : ¬ (5 : ℝ) ≤ 0)] at h
  have hCell (i : Fin 2) : 0 ≤ weight 5 (p i)/s ∧ weight 5 (p i)/s ≤ 1/5 := by
    let u := p i
    let v := 1-u
    obtain ⟨hp,hx⟩ := h i
    have hu : u ∈ Set.Icc (0:ℝ) 1 := hp
    have hv : v ∈ Set.Icc (0:ℝ) 1 := ⟨by dsimp [v]; linarith [hu.2],
      by dsimp [v]; linarith [hu.1]⟩
    have hD : 0 < u^4+v^4 := by
      rcases eq_or_lt_of_le hu.1 with he | he
      · have hV : v = 1 := by dsimp [v]; linarith
        rw [← he,hV]
        norm_num
      · positivity
    have hAbs : |u^5-v^5| ≤ u^4+v^4 := by
      rw [abs_le]
      have hU := pow_le_pow_of_le_one hu.1 hu.2 (show 4 ≤ 5 by decide)
      have hV := pow_le_pow_of_le_one hv.1 hv.2 (show 4 ≤ 5 by decide)
      constructor <;> linarith [pow_nonneg hu.1 5,pow_nonneg hv.1 5]
    have he : s*((u^5-v^5)/5) = (![(-1:ℝ),1] : Fin 2 → ℝ) i := by
      simpa only [q_five,zero_add,u,v] using hx
    have hz : s*|u^5-v^5| = 5 := by
      have hX : |(![(-1:ℝ),1] : Fin 2 → ℝ) i| = 1 := by fin_cases i <;> norm_num
      have hAbs' := congrArg abs he
      rw [abs_mul, abs_of_pos hs, abs_div, abs_of_pos (by norm_num : (0:ℝ) < 5),hX] at hAbs'
      linarith
    have hden : 5 ≤ (u^4+v^4)*s := by
      nlinarith [mul_le_mul_of_nonneg_left hAbs hs.le]
    rw [w_five, div_div]
    change 0 ≤ 1/((u^4+v^4)*s) ∧ 1/((u^4+v^4)*s) ≤ 1/5
    exact ⟨by positivity,one_div_le_one_div_of_le (by norm_num) hden⟩
  rw [graphLikelihood,Fin.prod_univ_two]
  have H := mul_le_mul (hCell 0).2 (hCell 1).2 (hCell 1).1 (by norm_num : (0:ℝ) ≤ 1/5)
  norm_num at H ⊢
  exact H

/-- The exact shape-five pair has two distinct reflected global
maximizers, with positive scale and nonzero opposite locations. -/
theorem shape_five_reflected_maxima :
    let x : Fin 2 → ℝ := ![-1,1]
    let M := fun (s m : ℝ) (p : Fin 2 → ℝ) ↦
      (m,p) ∈ graph x 5 s ∧
        ∀ t > 0, ∀ q ∈ graph x 5 t, graphLikelihood 5 t q ≤ graphLikelihood 5 s (m,p)
    ∃ s > 0, ∃ m : ℝ, m ≠ 0 ∧ ∃ p q, M s m p ∧ M s (-m) q := by
  dsimp only
  let x : Fin 2 → ℝ := ![-1,1]
  have hA : TL3HeldLambda.HeldShapeAttains x 5 :=
    ((TL3HeldLambda.held_lambda_criterion x 0 5).1 (by norm_num)).2
      ⟨1, by norm_num [x]⟩
  obtain ⟨s,hs,m,p,hp,_,hMax⟩ := hA
  have hm : m ≠ 0 := by
    rintro rfl
    have H := hMax 10 (by norm_num) (1, ![0,1/2]) shape_five_off_center_comparison.1
    rw [shape_five_off_center_comparison.2.2.1] at H
    exact (by norm_num : ¬ (2:ℝ)/25 ≤ 1/25) (H.trans (centered_five_bound hs p hp))
  let q : Fin 2 → ℝ := fun i ↦ 1-p (Fin.rev i)
  have hSwap (i : Fin 2) : x (Fin.rev i) = -x i := by
    fin_cases i <;> norm_num [x,Fin.rev]
  have hq : (-m,q) ∈ graph x 5 s := by
    rw [graph,ite_eq_right (by norm_num : ¬ (5 : ℝ) ≤ 0)] at hp ⊢
    intro i
    obtain ⟨hPi,hXi⟩ := hp (Fin.rev i)
    rw [hSwap] at hXi
    refine ⟨⟨by dsimp [q]; linarith [hPi.2], by dsimp [q]; linarith [hPi.1]⟩,?_⟩
    have hRef (u : ℝ) : quantile 5 (1-u) = -quantile 5 u := by rw [q_five,q_five]; ring
    change -m + s*quantile 5 (1-p (Fin.rev i)) = x i
    rw [hRef]
    linarith
  have hVal : graphLikelihood 5 s (-m,q) = graphLikelihood 5 s (m,p) := by
    have hW (u : ℝ) : weight 5 (1-u) = weight 5 u := by rw [w_five,w_five]; ring
    have h0 : Fin.rev (0 : Fin 2) = 1 := by decide
    have h1 : Fin.rev (1 : Fin 2) = 0 := by decide
    simp only [graphLikelihood,Fin.prod_univ_two,q,h0,h1,hW]
    ring
  refine ⟨s,hs,m,hm,p,q,⟨hp,hMax⟩,⟨hq,?_⟩⟩
  intro t ht r hr
  exact (hMax t ht r hr).trans_eq hVal.symm

end UnivariateML.AE16Tukey

end
