module

public import Asymptotics.Families.TukeyCurvatureDeriv
public import Asymptotics.Families.TukeyCurvatureContinuous

set_option linter.style.header false

/-! # The observed Tukey curvature is the log likelihood Hessian

At an interior observation the score agrees with the first Fréchet derivative
on a whole parameter neighborhood. Differentiating this identity with the
observation held fixed identifies the curvature with the second derivative.

## Deviations

These identities concern observations of positive density and shapes below
the uniform endpoint. They do not differentiate through support contacts.
-/

public section

open Real Set Filter Topology
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u x : ℝ}

theorem log_param_analytic (hs : 0 < p 1) (hl : p 2 < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (fun q : V ↦ log (density (physical p u) q)) p :=
  (log_joint_analytic hs hl hu).comp (f := fun q : V ↦ (q, physical p u)) (x := p)
    (analyticAt_id.prod analyticAt_const)

private theorem line_hasDerivAt (p v : V) : HasDerivAt (fun t : ℝ ↦ p + t • v) v 0 := by
  simpa using ((hasDerivAt_id (0 : ℝ)).smul_const v).const_add p

theorem score_eq_fderiv (hs : 0 < p 1) (hl : p 2 < 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    score p v u = fderiv ℝ (fun q : V ↦ log (density (physical p u) q)) p v := by
  have hd := (log_param_analytic hs hl hu).differentiableAt.hasFDerivAt
  exact (score_deriv hs hl v hu).unique
    (hd.comp_hasDerivAt_of_eq 0 (line_hasDerivAt p v) (by simp))

private theorem interior_of_pos (hs : 0 < p 1) (hl : p 2 < 1) (hx : 0 < density x p) :
    x ∈ physical p '' Ioo (0 : ℝ) 1 := by
  rw [density, ite_eq_right hl.ne] at hx
  split at hx
  · next h =>
      obtain ⟨u,hu,he⟩ := h
      refine ⟨u,hu,?_⟩
      rw [physical, he, mul_div_cancel₀ _ hs.ne']
      ring
  · exact (lt_irrefl _ hx).elim

theorem log_param_analytic_of_pos (hs : 0 < p 1) (hl : p 2 < 1) (hx : 0 < density x p) :
    AnalyticAt ℝ (fun q : V ↦ log (density x q)) p := by
  obtain ⟨u,hu,rfl⟩ := interior_of_pos hs hl hx
  exact log_param_analytic hs hl hu

theorem score_eq_fderiv_of_pos (hs : 0 < p 1) (hl : p 2 < 1) (v : V) (hx : 0 < density x p) :
    score p v (probCoord x p) = fderiv ℝ (fun q : V ↦ log (density x q)) p v := by
  obtain ⟨u,hu,rfl⟩ := interior_of_pos hs hl hx
  rw [probCoord_physical hs hu]
  exact score_eq_fderiv hs hl v hu

theorem observedHessian_eq (hs : 0 < p 1) (hl : p 2 < 1) (v w : V)
    (hu : u ∈ Ioo (0 : ℝ) 1) :
    observedHessian v w (physical p u) p =
      (fderiv ℝ (fderiv ℝ (fun q : V ↦ log (density (physical p u) q))) p w) v := by
  let L (q : V) := log (density (physical p u) q)
  let ev := ContinuousLinearMap.apply ℝ ℝ v
  have hd := (log_param_analytic hs hl hu).fderiv.differentiableAt.hasFDerivAt
  have he := (ev.hasFDerivAt (x := fderiv ℝ L p)).comp p hd
  have heq : (fun q : V ↦ score q v (probCoord (physical p u) q)) =ᶠ[𝓝 p]
      ev ∘ fderiv ℝ L := by
    have hpair : Tendsto (fun q : V ↦ (q, physical p u)) (𝓝 p) (𝓝 (p, physical p u)) :=
      tendsto_id.prodMk_nhds tendsto_const_nhds
    filter_upwards [hpair.eventually (eventually_log_eq hs hl hu),
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt.eventually (lt_mem_nhds hs),
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually (gt_mem_nhds hl)]
      with q hpos (hs' : 0 < q 1) (hl' : q 2 < 1)
    exact score_eq_fderiv_of_pos hs' hl' v hpos.1
  rw [observedHessian, probCoord_physical hs hu]
  exact (score_observed_deriv hs hl v w hu).unique
    ((he.congr_of_eventuallyEq heq).comp_hasDerivAt_of_eq 0 (line_hasDerivAt p w) (by simp))

theorem observedHessian_eq_of_pos (hs : 0 < p 1) (hl : p 2 < 1) (v w : V)
    (hx : 0 < density x p) :
    observedHessian v w x p =
      (fderiv ℝ (fderiv ℝ (fun q : V ↦ log (density x q))) p w) v := by
  obtain ⟨u,hu,rfl⟩ := interior_of_pos hs hl hx
  exact observedHessian_eq hs hl v w hu

end Asymptotics.TukeyLambdaRegular.Seam
