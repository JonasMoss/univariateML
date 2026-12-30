module

public import Asymptotics.Families.GandhBoundaryGrowth
import all UnivariateML.Family.GandhZero
import all Asymptotics.Families.GandhTailModel

/-!
# Clearance of the sample-dependent support boundary

At zero tail, displacing the latent coordinate by one creates an
observation gap of order exp(gz). The perturbation of the median and
scale can be dominated by this gap when the parameter change is small
on an exponential scale in |z|. Increasing the tail only pushes the
bracketing endpoints outward.

## Deviations

This is an observation-dependent neighborhood. There is no fixed
positive radius valid simultaneously for all support points.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

theorem base_add (g z a : ℝ) :
    B g (z+a) = B g z + exp (g*z)*B g a := by
  by_cases hg : g = 0
  · simp [B,Gandh.shape,Gandh.base,hg]
  simp only [B,Gandh.shape,Gandh.base,hg,↓reduceIte,mul_add,exp_add]
  ring

theorem mono_B (g : ℝ) : StrictMono (B g) := by
  apply strictMono_of_deriv_pos
  intro y
  rw [B,(Gandh.deriv_B g y).deriv]
  exact (Gandh.regular g).monoD y

theorem coord_bound (u p : E) (i : Fin 3) : |u i-p i| ≤ ‖u-p‖ :=
  (Real.norm_eq_abs _).symm.trans_le (PiLp.norm_apply_le (u-p) i)

theorem W_mono {a b : ℝ} (h : a ≤ b) (z : ℝ) : W a z ≤ W b z :=
  exp_le_exp.mpr (mul_le_mul_of_nonneg_right h (by positivity))

theorem W_ge {c : ℝ} (hc : 0 ≤ c) (z : ℝ) : 1 ≤ W c z :=
  one_le_exp_iff.mpr (by positivity)

theorem W_add (a b z : ℝ) : W (a+b) z = W a z * W b z := by
  rw [W,W,W,add_mul,exp_add]

theorem W_const (b z : ℝ) : b ≤ W |b| z := by
  unfold W
  linarith [add_one_le_exp (|b| * (1+|z|)),le_abs_self b,mul_nonneg (abs_nonneg b) (abs_nonneg z)]

theorem normal_gap (g : ℝ) {a : ℝ} (ha : 0 < a) :
    ∃ c : ℝ, 0 ≤ c ∧ ∀ z : ℝ, 1+|B g z| ≤ W c z * (exp (g*z)*a) := by
  let c := 1+2*|g|
  let b := 2/a
  refine ⟨c+|b|,by unfold c; positivity,fun z ↦ ?_⟩
  have he : exp ((1+|g|)*|z|) ≤ W c z * exp (g*z) := by
    rw [W,← exp_add,exp_le_exp]
    have h := neg_le_abs (g*z)
    rw [abs_mul] at h
    unfold c
    linarith [abs_nonneg g]
  have h1 : 1+|B g z| ≤ W c z * exp (g*z) * 2 := by
    have hb : |B g z| ≤ exp ((1+|g|)*|z|) := GandhZero.growth g z
    linarith [one_le_exp_iff.mpr (by positivity : 0 ≤ (1+|g|)*|z|)]
  have h2 : 2 ≤ W |b| z * a := (div_le_iff₀ ha).mp (W_const b z)
  rw [W_add]
  refine h1.trans ((mul_le_mul_of_nonneg_left h2
    (show 0 ≤ W c z * exp (g*z) from mul_nonneg (exp_pos _).le (exp_pos _).le)).trans
      (by exact le_of_eq (by ring)))

theorem gap_bound (hp : pack p ∈ D) (ht : p 2 = 0) (g : ℝ) :
    ∃ c : ℝ, 0 ≤ c ∧ ∀ z (u : E), p 1 / 2 ≤ u 1 → W c z * ‖u-p‖ ≤ 1 →
      (u 0 + u 1 * B g (z + (-1)) ≤ Q g (pack p) z ∧
       Q g (pack p) z ≤ u 0 + u 1 * B g (z+1)) := by
  let d := min (-(B g (-1))) (B g 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hs : 0 < p 1 := hp.1
  obtain ⟨c,hc,h⟩ := normal_gap g (mul_pos (half_pos hs) hd)
  refine ⟨c,hc,fun z u hu hw ↦ ?_⟩
  have he : Q g (pack p) z = p 0 + p 1 * B g z := by
    simp [Q,forward,pack,ht,B]
  have hg : |(u 0 - p 0) + (u 1-p 1)*B g z| ≤ exp (g*z)*(p 1 / 2*d) := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul]
    calc
      _ ≤ ‖u-p‖ + ‖u-p‖ * |B g z| := add_le_add (coord_bound _ _ _)
        (mul_le_mul_of_nonneg_right (coord_bound _ _ _) (abs_nonneg _))
      _ = (1+|B g z|)*‖u-p‖ := by ring
      _ ≤ _ := by
        linarith only [mul_le_mul_of_nonneg_right (h z) (norm_nonneg (u-p)),
          mul_le_mul_of_nonneg_left hw (show 0 ≤ exp (g*z)*(p 1/2*d) by positivity)]
  have ht' := mul_le_mul_of_nonneg_left hu (mul_pos (exp_pos (g*z)) hd).le
  have hu' := mul_pos (lt_of_lt_of_le (half_pos hs) hu) (exp_pos (g*z))
  rw [he,base_add,base_add]
  constructor
  · linarith [(abs_le.mp hg).2,mul_le_mul_of_nonneg_left
      (show d ≤ -(B g (-1)) from min_le_left _ _) hu'.le]
  · linarith [(abs_le.mp hg).1,mul_le_mul_of_nonneg_left
      (show d ≤ B g 1 from min_le_right _ _) hu'.le]

theorem clearance (hp : pack p ∈ D) (ht : p 2 = 0) (g : ℝ) :
    ∃ c : ℝ, 0 ≤ c ∧ ∀ z (u : E), p 1 / 2 ≤ u 1 → 0 ≤ u 2 → W c z * ‖u-p‖ ≤ 1 →
      u ∈ feasible g (Q g (pack p) z) ∧ |Z g (Q g (pack p) z) u| ≤ |z| + 1 := by
  obtain ⟨c,hc,h⟩ := gap_bound hp ht g
  refine ⟨c,hc,fun z u hs hu hw ↦ ?_⟩
  let r := |z|+1
  have hr : 0 ≤ r := by unfold r; positivity
  have h0 : B g 0 = 0 := (Gandh.regular g).center
  have hu' : 0 < u 1 := lt_of_lt_of_le (half_pos hp.1) hs
  have hd : pack u ∈ D := ⟨hu',hu⟩
  have he (y : ℝ) := le_mul_of_one_le_right hu'.le (UnivariateML.GandhTail.expansion g y hu)
  have h1 : Q g (pack u) (-r) ≤ Q g (pack p) z := by
    refine le_trans ?_ (h z u hs hw).1
    apply add_le_add le_rfl
    refine (mul_le_mul_of_nonpos_right (he (-r))
      (show B g (-r) ≤ 0 from ((mono_B g).monotone (neg_nonpos.mpr hr)).trans_eq h0)).trans ?_
    exact mul_le_mul_of_nonneg_left ((mono_B g).monotone
      (by unfold r; linarith [neg_le_abs z])) hu'.le
  have h2 : Q g (pack p) z ≤ Q g (pack u) r := by
    refine (h z u hs hw).2.trans ?_
    apply add_le_add le_rfl
    refine le_trans ?_ (mul_le_mul_of_nonneg_right (he r)
      (show 0 ≤ B g r from h0.symm.trans_le ((mono_B g).monotone hr)))
    exact mul_le_mul_of_nonneg_left ((mono_B g).monotone
      (by unfold r; linarith [le_abs_self z])) hu'.le
  have hx := GandhTail.bracket hd h1 h2
  refine ⟨⟨hd,hx⟩,abs_le.mpr ⟨(mono hd g).le_iff_le.mp ?_,(mono hd g).le_iff_le.mp ?_⟩⟩
  · exact h1.trans_eq (eval_inv hx).symm
  · exact (eval_inv hx).trans_le h2

end
end Asymptotics.GandhBoundary
end
