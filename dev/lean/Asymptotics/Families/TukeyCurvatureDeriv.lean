module

public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamLikelihood
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Differentiating the Tukey score at a fixed observation

First differentiate the Jacobian, tangent and score ratios along arbitrary
paths of the shape, scale and probability. The inverse quantile derivative
then fixes the probability velocity at minus the flux.

## Deviations

This is a pointwise result in the interior of the support. It makes no
assertion about the score at a moving endpoint.
-/

public section

open Real Set
open UnivariateML.TLHeldScale (Q)
namespace Asymptotics.TukeyLambdaRegular.Seam

section Jacobian

variable {l U : ℝ → ℝ} {a b : ℝ}

private theorem jac_path (hl : HasDerivAt l a 0) (hU : HasDerivAt U b 0)
    (hu : U 0 ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t ↦ jac (l t) (U t))
      (jacL (l 0) (U 0) * a + jacU (l 0) (U 0) * b) 0 := by
  have h := (hU.rpow (hl.sub_const 1) hu.1).add
    ((hU.const_sub 1).rpow (hl.sub_const 1) (sub_pos.mpr hu.2))
  apply h.congr_deriv
  unfold jacL jacU
  ring_nf

private theorem jacL_path (hl : HasDerivAt l a 0) (hU : HasDerivAt U b 0)
    (hu : U 0 ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t ↦ jacL (l t) (U t))
      (jacLL (l 0) (U 0) * a + jacLU (l 0) (U 0) * b) 0 := by
  have hm := hU.const_sub 1
  have hv := sub_pos.mpr hu.2
  have h := ((hU.rpow (hl.sub_const 1) hu.1).mul (hU.log hu.1.ne')).add
    ((hm.rpow (hl.sub_const 1) hv).mul (hm.log hv.ne'))
  apply h.congr_deriv
  unfold jacLL jacLU
  rw [show l 0 - 2 = l 0 - 1 - 1 by ring, rpow_sub_one hu.1.ne', rpow_sub_one hv.ne']
  ring_nf

private theorem jacU_path (hl : HasDerivAt l a 0) (hU : HasDerivAt U b 0)
    (hu : U 0 ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t ↦ jacU (l t) (U t))
      (jacLU (l 0) (U 0) * a + jacUU (l 0) (U 0) * b) 0 := by
  have h := (hl.sub_const 1).mul ((hU.rpow (hl.sub_const 2) hu.1).sub
    ((hU.const_sub 1).rpow (hl.sub_const 2) (sub_pos.mpr hu.2)))
  apply h.congr_deriv
  simp only [Pi.sub_apply, jacLU, jacUU]
  ring_nf

private theorem quantile_path (hl : HasDerivAt l a 0) (hU : HasDerivAt U b 0)
    (hu : U 0 ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t ↦ Q (l t) (U t))
      (jet 1 (l 0) (U 0) * a + jac (l 0) (U 0) * b) 0 := by
  have ha : AnalyticAt ℝ (fun z : ℝ × ℝ ↦ Q z.1 z.2) (l 0,U 0) :=
    UnivariateML.AE4TukeyLambda.quantileExtended_analytic _ _ hu
  have hp : HasDerivAt (fun t ↦ (l t,U t)) (a,b) 0 := hl.prodMk hU
  have h := ha.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hp rfl
  rw [quantile_fderiv hu] at h
  exact h

private theorem jet_path (hl : HasDerivAt l a 0) (hU : HasDerivAt U b 0)
    (hu : U 0 ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t ↦ jet 1 (l t) (U t))
      (jet 2 (l 0) (U 0) * a + jacL (l 0) (U 0) * b) 0 := by
  have hp : HasDerivAt (fun t ↦ (l t,U t)) (a,b) 0 := hl.prodMk hU
  have h := (jet_analytic hu 1 (l 0)).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hp rfl
  rw [jet_fderiv hu, pow_one, pow_one] at h
  exact h

end Jacobian

section Ratios

variable {q : ℝ → V} {w : V} {U : ℝ → ℝ} {b : ℝ}
  (hs : 0 < q 0 1) (hq : ∀ i, HasDerivAt (fun t ↦ q t i) (w i) 0)
  (hU : HasDerivAt U b 0) (hu : U 0 ∈ Ioo (0 : ℝ) 1)

include hs hq hU hu

private theorem ratioA_path (v : V) :
    HasDerivAt (fun t ↦ ratioA (q t) v (U t))
      (ratioAA (q 0) v w (U 0) - ratioA (q 0) v (U 0) * ratioA (q 0) w (U 0) +
        (ratioC (q 0) v (U 0) - ratioA (q 0) v (U 0) * ratioB (q 0) (U 0)) * b) 0 := by
  have hj := (jac_pos (l := q 0 2) hu).ne'
  have h := ((hasDerivAt_const 0 (v 1)).div (hq 1) hs.ne').add
    (((jacL_path (hq 2) hU hu).div (jac_path (hq 2) hU hu) hj).const_mul (v 2))
  apply h.congr_deriv
  unfold ratioAA ratioC ratioA ratioB
  field_simp [hs.ne', hj]
  ring

private theorem ratioB_path :
    HasDerivAt (fun t ↦ ratioB (q t) (U t))
      (ratioC (q 0) w (U 0) - ratioB (q 0) (U 0) * ratioA (q 0) w (U 0) +
        (ratioD (q 0) (U 0) - ratioB (q 0) (U 0)^2) * b) 0 := by
  have hj := (jac_pos (l := q 0 2) hu).ne'
  apply ((jacU_path (hq 2) hU hu).div (jac_path (hq 2) hU hu) hj).congr_deriv
  unfold ratioC ratioD ratioA ratioB
  field_simp [hs.ne', hj]
  ring

private theorem flux_path (v : V) :
    HasDerivAt (fun t ↦ flux (q t) v (U t))
      (flux₂ (q 0) v w (U 0) + ratioA (q 0) v (U 0) * b -
        flux (q 0) v (U 0) * (ratioA (q 0) w (U 0) + ratioB (q 0) (U 0) * b)) 0 := by
  have hj := (jac_pos (l := q 0 2) hu).ne'
  have ht := (((quantile_path (hq 2) hU hu).const_mul (v 1)).const_add (v 0)).add
    (((hq 1).mul_const (v 2)).mul (jet_path (hq 2) hU hu))
  have hd := (hq 1).mul (jac_path (hq 2) hU hu)
  apply (ht.div hd (mul_ne_zero hs.ne' hj)).congr_deriv
  simp only [Pi.mul_apply, Pi.add_apply, flux₂, flux, ratioA, ratioB, tangent]
  field_simp [hs.ne', hj]
  ring

end Ratios

/-- Directional derivative of the score when the observation is held fixed.
The subuniform restriction identifies the score with that of the fitted density.
The analytic differentiation itself needs only positive scale. -/
theorem score_observed_deriv {p : V} (hs : 0 < p 1) (_hl : p 2 < 1)
    (v w : V) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t : ℝ ↦ score (p + t • w) v (probCoord (physical p u) (p + t • w)))
      (curvature p v w u) 0 := by
  let q (t : ℝ) := p + t • w
  let U (t : ℝ) := probCoord (physical p u) (q t)
  have hq0 : q 0 = p := by simp [q]
  have hU0 : U 0 = u := by simp only [U, hq0, probCoord_physical hs hu]
  have hs' : 0 < q 0 1 := hq0.symm ▸ hs
  have hu' : U 0 ∈ Ioo (0 : ℝ) 1 := hU0.symm ▸ hu
  have hq (i : Fin 3) : HasDerivAt (fun t ↦ q t i) (w i) 0 := by
    simpa [q, smul_eq_mul] using ((hasDerivAt_id' (0 : ℝ)).mul_const (w i)).const_add (p i)
  have hU : HasDerivAt U (-flux p w u) 0 := probCoord_deriv hs w hu
  have h := (ratioA_path hs' hq hU hu' v).neg.add
    ((ratioB_path hs' hq hU hu').mul (flux_path hs' hq hU hu' v))
  simp_rw [score_ratio]
  apply h.congr_deriv
  rw [hq0, hU0, curvature]
  ring

end Asymptotics.TukeyLambdaRegular.Seam
