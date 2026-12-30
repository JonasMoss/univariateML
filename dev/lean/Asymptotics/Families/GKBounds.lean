module

public import Asymptotics.Families.GQuantileBounds
public import Asymptotics.Families.GKConsistency
import all UnivariateML.Family.GKFit

/-!
# Polynomial derivatives of the g-and-k log density

We write the derivatives of the skew factor as polynomials of a logistic
variable. The lower bound for the Jacobian, together with the linear bound
on the normal coordinate in terms of the observation, gives polynomial
growth of the two weighted derivatives.

## Deviations

The exponent four is a bound sufficient to integrate the envelope. It
need not be the least possible exponent.
-/

@[expose] public section

open Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileBounds
open Asymptotics.GQuantileWeighted

namespace Asymptotics.GKBounds

noncomputable section

private def u (g z : ℝ) := exp (g*z) / (exp (g*z) + 1)
private def v (g z : ℝ) := g * u g z * (1 - u g z)
private def w (g z : ℝ) := g * v g z * (1 - 2 * u g z)
private def a (g z : ℝ) := g * w g z * (1 - 2 * u g z) - 2 * g * v g z ^ 2
private def t (z : ℝ) := 1 / (1 + z^2)

private theorem du (g z : ℝ) : HasDerivAt (u g) (v g z) z := by
  have he := ((hasDerivAt_id' z).const_mul g).exp
  convert he.div (he.add_const 1) (by dsimp; positivity) using 1 <;> try rfl
  unfold v u
  field_simp

private theorem dv (g z : ℝ) : HasDerivAt (v g) (w g z) z := by
  convert ((du g z).const_mul g).mul ((du g z).const_sub 1) using 1 <;> try rfl
  unfold w
  ring

private theorem dw (g z : ℝ) : HasDerivAt (w g) (a g z) z := by
  convert ((dv g z).const_mul g).mul (((du g z).const_mul 2).const_sub 1) using 1 <;> try rfl
  unfold a
  ring

private theorem dt (z : ℝ) : HasDerivAt t (-2*z * t z ^ 2) z := by
  convert (hasDerivAt_const z (1 : ℝ)).div (((hasDerivAt_id' z).pow 2).const_add 1)
    (by dsimp; positivity) using 1 <;> try rfl
  unfold t
  norm_num
  field_simp

private def jet (g : ℝ) : Jet (GK.shape g) where
  dD z := (8/5) * (2 * v g z + z * w g z)
  d2D z := (8/5) * (3 * w g z + z * a g z)
  dP z := 2 * t z - 4 * (z * t z) ^ 2
  d2P z := -12 * (z * t z) * t z + 16 * (z * t z) ^ 3
  firstD z := by
    have he : (GK.shape g).D = fun y ↦ (1/5 : ℝ) + (8/5) * (u g y + y * v g y) := by
      funext y
      dsimp [GK.shape,v,u]
      field_simp
      ring
    rw [he]
    convert (((du g z).add ((hasDerivAt_id' z).mul (dv g z))).const_mul (8/5)).const_add
      (1/5) using 1
    ring
  secondD z := by
    convert (((dv g z).const_mul 2).add ((hasDerivAt_id' z).mul (dw g z))).const_mul
      (8/5) using 1
    ring
  firstP z := by
    have he : (GK.shape g).P = fun y ↦ 2*y * t y := by
      funext y
      simp [GK.shape,t,div_eq_mul_inv]
    rw [he]
    convert ((hasDerivAt_id' z).const_mul 2).mul (dt z) using 1
    ring
  secondP z := by
    convert ((dt z).const_mul 2).sub
      ((((hasDerivAt_id' z).mul (dt z)).pow 2).const_mul 4) using 1
    simp only [Pi.mul_apply]
    ring

private theorem invM (g : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    UB (fun z ↦ (M (GK.shape g) k z)⁻¹) := by
  refine ⟨500,fun z ↦ ?_⟩
  have hm := M_pos (GKConsistency.transport g hk) z
  have hl : 1/500 ≤ M (GK.shape g) k z :=
    (GKFit.slope g z).trans (le_add_of_nonneg_right
      (mul_nonneg hk ((GK.regular g).monoP z)))
  rw [abs_of_pos (inv_pos.mpr hm), inv_le_iff_one_le_mul₀ hm]
  linarith

private theorem u_bounds (g : ℝ) : UB (u g) := by
  refine ⟨1,fun z ↦ ?_⟩
  unfold u
  rw [abs_of_pos (by positivity),div_le_iff₀ (by positivity)]
  linarith

private theorem t_bounds : UB t ∧ UB (fun z ↦ z * t z) := by
  constructor
  · refine ⟨1,fun z ↦ ?_⟩
    unfold t
    rw [abs_of_pos (by positivity),div_le_iff₀ (by positivity)]
    nlinarith
  · refine ⟨1,fun z ↦ ?_⟩
    unfold t
    rw [abs_mul,abs_of_pos (by positivity : 0 < 1 / (1 + z^2)),← mul_div_assoc,
      div_le_iff₀ (by positivity)]
    nlinarith [sq_abs z,sq_nonneg (|z| - 1)]

private theorem jet_bounds (g : ℝ) {k : ℝ} (hk : 0 ≤ k) : Bounds (jet g) k := by
  have hi := invM g hk
  have hu := u_bounds g
  have hv : UB (v g) := (hu.scale g).mul ((UB.const 1).sub hu)
  have hh := (UB.const 1).sub (hu.scale 2)
  have hw : UB (w g) := (hv.scale g).mul hh
  have ha : UB (a g) := ((hw.scale g).mul hh).sub (hv.sq.scale (2*g))
  obtain ⟨ht,hz⟩ := t_bounds
  constructor
  · refine ((idR.mul ((UB.const (1/5)).add (hu.scale (8/5)))).mul hi).eq ?_
    intro z
    dsimp only [GK.shape,u]
    have hp := exp_pos (g*z)
    have hy := R_pos z
    field_simp
    ring
  · refine (((((hv.scale 2).mul invR).add (idR.mul hw)).scale (8/5)).mul hi).eq ?_
    intro z
    dsimp only [jet]
    ring
  · refine (((((hw.scale 3).mul invR).add (idR.mul ha)).scale (8/5)).mul hi).eq ?_
    intro z
    dsimp only [jet]
    ring
  · refine ((hz.scale 2).mul invR).eq ?_
    intro z
    dsimp only [GK.shape,t]
    ring
  · exact (ht.scale 2).sub (hz.sq.scale 4)
  · exact ((hz.scale (-12)).mul ht).add ((hz.pow 3).scale 16)

private theorem jac_bound (g z : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    1/500 ≤ jac (GK.shape g) 1 k z ∧
    R z ≤ 5 * R (forward (GK.shape g) 0 1 k z) := by
  have he : 1 ≤ exp (k * (GK.shape g).L z) := by
    apply Real.one_le_exp_iff.mpr
    apply mul_nonneg hk
    exact Real.log_nonneg (by nlinarith)
  constructor
  · rw [jac,one_mul]
    apply (GKFit.slope g z).trans
    have h := (GK.regular g).monoD z
    exact (le_mul_of_one_le_left h.le he).trans (mul_le_mul_of_nonneg_left
      (le_add_of_nonneg_right (mul_nonneg hk ((GK.regular g).monoP z))) (exp_pos _).le)
  · have hb : |z| ≤ 5 * |(GK.shape g).B z| := by
      dsimp only [GK.shape]
      rw [abs_mul, abs_of_pos (by positivity : 0 < (9*exp (g*z)+1)/(5*(exp (g*z)+1)))]
      field_simp
      nlinarith [mul_nonneg (abs_nonneg z) (exp_pos (g*z)).le]
    rw [forward,zero_add,one_mul,R,R,abs_mul,abs_of_pos (exp_pos _)]
    linarith [le_mul_of_one_le_left (abs_nonneg ((GK.shape g).B z)) he]

theorem weight (g : ℝ) {k : ℝ} (hk : 0 ≤ k) (hf : ContDiff ℝ 2 (base (GK.shape g) k)) :
    ∃ A : ℝ, Weighted (base (GK.shape g) k) A 4 := by
  have ht := GKConsistency.transport g hk
  apply weighted (jet g) ht hf (jet_bounds g hk) (m := 2)
  refine ⟨2500,fun z ↦ ?_⟩
  obtain ⟨hj,hr⟩ := jac_bound g z hk
  have hz := ht.reg.positive zero_lt_one hk z
  have hx := R_pos (forward (GK.shape g) 0 1 k z)
  have hy := R_pos z
  rw [abs_of_pos (by positivity)]
  field_simp
  nlinarith [mul_le_mul_of_nonneg_right hj hx.le]

end
end Asymptotics.GKBounds
end
