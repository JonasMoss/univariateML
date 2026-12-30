module

public import Asymptotics.Families.GKSkewDifferential

set_option linter.style.header false

/-!
# The g-and-k score when skew is fitted

A latent-coordinate perturbation and a skew perturbation jointly
change the logistic argument. We keep this differential explicit
when differentiating the logarithm of the Jacobian.

## Deviations

The derivative is evaluated on an open extension. The original and
extended log densities agree on the estimation domain.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

def grad (C : Chart d) (x : ℝ) (q : V) :=
  let z := Z C x q
  let g := skew C q
  let k := (par C q).2
  let t := g * z
  let A := GK.shape 0
  let dz := dZ C x q
  let dt := g • dz + z • C.e
  let B := z * factor t
  let dB := z • (slope t • dt) + factor t • dz
  let dD := turn t • dt
  let dP := (GKTail.Regular.jet 0).dP z • dz
  let dM := dD + (k • (A.P z • dB + B • dP) + (A.P z * B) • C.c)
  (-z) • dz - ((((par C q).1.2)⁻¹ • C.b +
    (k • (A.P z • dz) + A.L z • C.c)) + (head t + k * (A.P z * B))⁻¹ • dM)

theorem deriv_ell (x : ℝ) (hq : q ∈ dom C) :
    HasFDerivAt (ell C x) (innerSL ℝ (grad C x q)) q := by
  let z := Z C x q
  let t := skew C q * z
  have hs := deriv_s C q
  have hk := deriv_k C q
  have hz := deriv_Z x hq
  have ht := (deriv_g C q).mul hz
  have hL := (GK.deriv_L 0 z).comp_hasFDerivAt q hz
  have hD := (deriv_head t).comp_hasFDerivAt q ht
  have hB := hz.mul ((deriv_factor t).comp_hasFDerivAt q ht)
  have hP := ((GKTail.Regular.jet 0).firstP z).comp_hasFDerivAt q hz
  have hm := hD.add (hk.mul (hP.mul hB))
  have hp : par C q ∈ Ext := hq
  have hp' := M_pos' hp.2 (skew C q) z
  rw [M, shape_D, shape_B, shape_P] at hp'
  have he : ell C x =ᶠ[𝓝 q] fun w ↦ -(Z C x w ^ 2) / 2 -
      (log (par C w).1.2 + (par C w).2 * (GK.shape 0).L (Z C x w) +
        log (M (GK.shape (skew C w)) (par C w).2 (Z C x w))) := by
    filter_upwards [(dom_open C).mem_nhds hq] with w hw
    have ho : par C w ∈ Ext := hw
    change -(Z C x w ^ 2) / 2 - log ((par C w).1.2 *
      exp ((par C w).2 * (GK.shape 0).L (Z C x w)) *
        M (GK.shape (skew C w)) (par C w).2 (Z C x w)) = _
    rw [log_mul (mul_pos ho.1 (exp_pos _)).ne' (M_pos' ho.2 _ _).ne',
      log_mul ho.1.ne' (exp_pos _).ne', log_exp]
  have h := (((hz.pow 2).neg.mul_const (2:ℝ)⁻¹).sub
    (((hs.log hp.1.ne').add (hk.mul hL)).add (hm.log hp'.ne')))
  simp only [div_eq_mul_inv, M, shape_D, shape_B, shape_P] at he
  refine (h.congr_of_eventuallyEq he).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [grad, z, t]
  ring

end
end Asymptotics.GKSkew.Regular
end
