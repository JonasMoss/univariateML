module

public import Asymptotics.Families.TukeyHessianIdentity
public import Asymptotics.Families.TukeySeamInformation

set_option linter.style.header false

/-!
# Differentiating the Tukey score vector

At fixed interior data, the vector score locally represents the Fréchet
derivative of the log likelihood. The Riesz isomorphism therefore turns
its second derivative into the derivative of the score vector.

## Deviations

These derivatives apply at positive scale, shape below one and interior
observations. They do not cover parameter changes across a support contact.
-/

public section

open Real Set Filter Topology
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u : ℝ}

private noncomputable abbrev riesz : (V →L[ℝ] ℝ) →L[ℝ] V :=
  (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.toContinuousLinearMap

private theorem gradient_hasFDerivAt (hs : 0 < p 1) (hl : p 2 < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasFDerivAt (fun q ↦ gradient q (physical p u))
      (riesz.comp (fderiv ℝ (fderiv ℝ (fun q ↦ log (density (physical p u) q))) p)) p := by
  let x := physical p u
  let L (q : V) := log (density x q)
  have hd := (log_param_analytic hs hl hu).fderiv.differentiableAt.hasFDerivAt
  apply ((riesz.hasFDerivAt (x := fderiv ℝ L p)).comp p hd).congr_of_eventuallyEq
  have hpair : Tendsto (fun q : V ↦ (q, x)) (𝓝 p) (𝓝 (p, x)) :=
    tendsto_id.prodMk_nhds tendsto_const_nhds
  filter_upwards [hpair.eventually (eventually_inverse hs hu),
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt.eventually (lt_mem_nhds hs),
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually (gt_mem_nhds hl)]
    with q ⟨hu',he⟩ (hs' : 0 < q 1) (hl' : q 2 < 1)
  have hx : physical q (probCoord x q) = x := by
    rw [physical, he, mul_div_cancel₀ _ hs'.ne']
    ring
  have h := (log_fderiv_physical hs' hl' hu').fderiv
  rw [hx] at h
  change gradient q x = riesz (fderiv ℝ (fun r ↦ log (density x r)) q)
  rw [h]
  exact ((InnerProductSpace.toDual ℝ V).symm_apply_apply _).symm

theorem gradient_differentiable (hs : 0 < p 1) (hl : p 2 < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (fun q ↦ gradient q (physical p u)) p :=
  (gradient_hasFDerivAt hs hl hu).differentiableAt

theorem gradient_hessian (hs : 0 < p 1) (hl : p 2 < 1) (v w : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ⟪fderiv ℝ (fun q ↦ gradient q (physical p u)) p w, v⟫_ℝ =
      observedHessian v w (physical p u) p := by
  rw [(gradient_hasFDerivAt hs hl hu).fderiv, observedHessian_eq hs hl v w hu]
  exact InnerProductSpace.toDual_symm_apply

end Asymptotics.TukeyLambdaRegular.Seam

end
