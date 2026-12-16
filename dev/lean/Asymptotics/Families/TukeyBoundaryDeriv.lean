module

public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamFlux

set_option linter.style.header false

/-!
# The derivative of the Tukey information boundary term

Differentiating in probability gives the mixed log likelihood curvature plus
the product of the two directional scores. The quotient rules use the same
logarithmic derivative of the probability Jacobian throughout.

## Deviations

This identity is local to the open probability interval. Integrating it
requires additional integrability and endpoint conditions.
-/

public section

open Real Set

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {l u : ℝ}

private theorem rpow_log_deriv (l : ℝ) (hu : 0 < u) :
    HasDerivAt (fun x : ℝ ↦ x ^ (l - 1) * log x)
      (u ^ (l - 2) + (l - 1) * (u ^ (l - 2) * log u)) u := by
  apply ((hasDerivAt_rpow_const (p := l - 1) (Or.inl hu.ne')).mul
    (hasDerivAt_log hu.ne')).congr_deriv
  rw [show l - 2 = l - 1 - 1 by ring, rpow_sub_one hu.ne']
  ring

theorem jacL_prob_deriv (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (jacL l) (jacLU l u) u := by
  have ha := rpow_log_deriv l hu.1
  have hb := (rpow_log_deriv l (sub_pos.mpr hu.2)).comp u ((hasDerivAt_id u).const_sub 1)
  apply (ha.add hb).congr_deriv
  unfold jacLU
  ring

theorem jacU_prob_deriv (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (jacU l) (jacUU l u) u := by
  have ha := hasDerivAt_rpow_const (p := l - 2) (Or.inl hu.1.ne')
  have hb := (hasDerivAt_rpow_const (p := l - 2) (Or.inl (sub_pos.mpr hu.2).ne')).comp u
    ((hasDerivAt_id u).const_sub 1)
  apply ((ha.sub hb).const_mul (l - 1)).congr_deriv
  unfold jacUU
  rw [show l - 2 - 1 = l - 3 by ring]
  ring

theorem ratioA_prob_deriv (p v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (ratioA p v) (ratioC p v u - ratioA p v u * ratioB p u) u := by
  have hj := (jac_pos (l := p 2) hu).ne'
  have h := (jacL_prob_deriv (l := p 2) hu).div (jac_deriv hu) hj
  apply ((h.const_mul (v 2)).const_add (v 1 / p 1)).congr_deriv
  unfold ratioC ratioA ratioB
  field_simp
  ring

theorem ratioB_prob_deriv (p : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (ratioB p) (ratioD p u - ratioB p u ^ 2) u := by
  have hj := (jac_pos (l := p 2) hu).ne'
  apply ((jacU_prob_deriv hu).div (jac_deriv hu) hj).congr_deriv
  unfold ratioB ratioD
  field_simp

theorem flux₂_deriv (hs : 0 < p 1) (v w : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (flux₂ p v w) (ratioAA p v w u - ratioB p u * flux₂ p v w u) u := by
  have hj := jac_pos (l := p 2) hu
  have h1 : HasDerivAt (jet 1 (p 2)) (jacL (p 2) u) u := by
    simpa only [pow_one, jacL] using jet_prob_deriv hu 1 (p 2)
  have h2 : HasDerivAt (jet 2 (p 2)) (jacLL (p 2) u) u := jet_prob_deriv hu 2 (p 2)
  have hnum := (h1.const_mul (v 1 * w 2 + w 1 * v 2)).add (h2.const_mul (p 1 * v 2 * w 2))
  apply (hnum.div ((jac_deriv (l := p 2) hu).const_mul (p 1)) (mul_pos hs hj).ne').congr_deriv
  simp only [ratioAA, ratioB, flux₂, Pi.add_apply]
  field_simp

theorem boundary_deriv (hs : 0 < p 1) (v w : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (boundary p v w) (curvature p v w u + score p v u * score p w u) u := by
  have hv := flux_deriv hs v hu
  have hw := flux_deriv hs w hu
  have hsum := ((ratioA_prob_deriv p v hu).mul hw).add ((ratioA_prob_deriv p w hu).mul hv)
  have hprod := ((ratioB_prob_deriv p hu).mul hv).mul hw
  apply ((hsum.sub hprod).sub (flux₂_deriv hs v w hu)).congr_deriv
  simp only [score_ratio, curvature, Pi.mul_apply]
  ring

end Asymptotics.TukeyLambdaRegular.Seam

end
