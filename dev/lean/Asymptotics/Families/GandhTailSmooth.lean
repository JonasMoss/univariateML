module

public import Asymptotics.Families.GandhTailGrowth

/-!
# Growth of the score and Hessian on a compact interior region

J dominates exp(gz), so its reciprocal grows at most exponentially in
|z|. The only quadratic exponential needed in inverse derivatives has
a nonpositive exponent. Taking one more derivative preserves this bound.

## Deviations

No statement on the zero-tail face is made.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

variable {K : Set E}

theorem smooth_coord (hc : IsCompact K) (g : ℝ) (i : Fin 3) :
    Smooth g K (fun _ u ↦ u i) :=
  Smooth.of_deriv (Mild.of_compact g hc (pr i).continuous.continuousOn)
    (Mild.const g K (pr i)) (fun _ _ _ ↦ (pr i).hasFDerivAt)

theorem mild_normal (hs : K ⊆ O) (g : ℝ) : Mild g K (Z g) := by
  refine ⟨(joint_Z g).mono (prod_mono (subset_refl _) hs), 1, zero_le_one, fun x u _ ↦ ?_⟩
  rw [Real.norm_eq_abs,one_mul]
  linarith [add_one_le_exp (1+|Z g x u|)]

theorem mild_b (hs : K ⊆ O) (g : ℝ) : Mild g K (fun x u ↦ B g (Z g x u)) := by
  have hz := mild_normal hs g
  have he : Mild g K (fun x u ↦ exp (|g| * |Z g x u|)) := by
    refine ⟨(continuousOn_const.mul hz.cont.abs).rexp, |g|, abs_nonneg _, fun x u _ ↦ ?_⟩
    rw [Real.norm_of_nonneg (exp_pos _).le,exp_le_exp]
    exact mul_le_mul_of_nonneg_left (by linarith) (abs_nonneg _)
  refine he.bilinear hz ((Gandh.regular g).contB.comp_continuousOn hz.cont) ?_
  intro x u
  rw [Real.norm_of_nonneg (exp_pos _).le,Real.norm_eq_abs,Real.norm_eq_abs]
  exact UnivariateML.GandhTail.B_bound _ _

theorem mild_linear_exp (hs : K ⊆ O) (g : ℝ) :
    Mild g K (fun x u ↦ exp (g * Z g x u)) := by
  have hz := mild_normal hs g
  refine ⟨(continuousOn_const.mul hz.cont).rexp,|g|,abs_nonneg _,fun x u _ ↦ ?_⟩
  rw [Real.norm_of_nonneg (exp_pos _).le,exp_le_exp]
  have h := le_abs_self (g * Z g x u)
  rw [abs_mul] at h
  linarith [abs_nonneg g]

theorem mild_invJ (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) :
    Mild g K (fun x u ↦ (J g (u 2) (Z g x u))⁻¹) := by
  have hz := mild_normal hs g
  have hj := (mild_linear_exp hs g).add
    ((smooth_coord hc g 2).toMild.mul (hz.mul (mild_b hs g)))
  refine ⟨hj.cont.inv₀ (fun _ h ↦ (J_pos _ _ (hs h.2)).ne'),|g|,abs_nonneg _,fun x u hu ↦ ?_⟩
  rw [Real.norm_of_nonneg (inv_pos.mpr (J_pos _ _ (hs hu))).le]
  have hlo : exp (g * Z g x u) ≤ J g (u 2) (Z g x u) :=
    le_add_of_nonneg_right (mul_nonneg (hs hu).2.le ((Gandh.regular g).monoP _))
  rw [← one_div]
  refine (one_div_le_one_div_of_le (exp_pos _) hlo).trans ?_
  · rw [one_div,← exp_neg,exp_le_exp]
    have h := neg_le_abs (g * Z g x u)
    rw [abs_mul] at h
    linarith [abs_nonneg g]

theorem mild_tail_exp (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) :
    Mild g K (fun x u ↦ exp (-(u 2 * ((Z g x u)^2/2)))) := by
  have hz := (mild_normal hs g).cont
  have ht := (smooth_coord hc g 2).cont
  refine Mild.bounded g (ht.mul ((hz.pow 2).div_const _)).neg.rexp 1 ?_
  intro x u hu
  rw [Real.norm_of_nonneg (exp_pos _).le,exp_le_one_iff]
  exact neg_nonpos.mpr (mul_nonneg (hs hu).2.le (by positivity))

theorem mild_scale_inv (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) :
    Mild g K (fun _ u ↦ (u 1)⁻¹) :=
  Mild.of_compact g hc ((pr 1).continuous.continuousOn.inv₀ (fun _ hu ↦ (hs hu).1.ne'))

theorem smooth_Z (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) : Smooth g K (Z g) := by
  have hz := mild_normal hs g
  have hi := mild_scale_inv hc hs g
  have hb := mild_b hs g
  refine Smooth.of_deriv hz (A := fun x u ↦ dZ g (Z g x u) u) ?_ (fun x _ hu ↦ deriv_Z (hs hu) g x)
  have h2 : Mild g K (fun x u ↦ (Z g x u)^2 / 2) := by
    simp_rw [pow_two,div_eq_mul_inv]
    exact (hz.mul hz).mul (Mild.const _ _ _)
  exact (mild_invJ hc hs g).neg.smul
    (((((mild_tail_exp hc hs g).mul hi).smul (Mild.const _ _ (pr 0))).add
      ((hb.mul hi).smul (Mild.const _ _ (pr 1)))).add
        ((h2.mul hb).smul (Mild.const _ _ (pr 2))))

theorem smooth_gradient (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) :
    Smooth g K (grad g) := by
  have hz := smooth_Z hc hs g
  have ht := smooth_coord hc g 2
  have hσ := (smooth_coord hc g 1).inverse (mild_scale_inv hc hs g)
    (fun _ _ hu ↦ (hs hu).1.ne')
  have he := ((Smooth.const g K g).mul hz).exp_of (mild_linear_exp hs g)
  have hb : Smooth g K (fun x u ↦ B g (Z g x u)) := by
    apply Smooth.of_deriv (mild_b hs g) (he.toMild.smul hz.der)
    exact fun x u hu ↦ (Gandh.deriv_B g _).comp_hasFDerivAt u (hz.diff x u hu).hasFDerivAt
  have hj : Smooth g K (fun x u ↦ (J g (u 2) (Z g x u))⁻¹) :=
    (he.add (ht.mul (hz.mul hb))).inverse (mild_invJ hc hs g)
      (fun _ _ hu ↦ (J_pos _ _ (hs hu)).ne')
  have hT := (ht.mul hz.sq.half).neg.exp_of (mild_tail_exp hc hs g)
  have hd : Smooth g K (fun x u ↦ dZ g (Z g x u) u) :=
    hj.neg.smul ((((hT.mul hσ).smul (Smooth.const _ _ (pr 0))).add
      ((hb.mul hσ).smul (Smooth.const _ _ (pr 1)))).add
        ((hz.sq.half.mul hb).smul (Smooth.const _ _ (pr 2))))
  have hjz := ((Smooth.const g K g).mul he).add (ht.mul (hb.add (hz.mul he)))
  have hslope := ((((Smooth.const g K (1:ℝ)).add ht).mul hz).add (hjz.mul hj)).neg
  have hH := (hz.sq.half.add ((hz.mul hb).mul hj)).neg
  have hdu : Smooth g K (fun x u ↦ du g (Z g x u) u) :=
    ((hslope.smul hd).add (hσ.neg.smul (Smooth.const _ _ (pr 1)))).add
      (hH.smul (Smooth.const _ _ (pr 2)))
  exact hdu.linear (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.toContinuousLinearMap

end
end Asymptotics.GandhTail
end
