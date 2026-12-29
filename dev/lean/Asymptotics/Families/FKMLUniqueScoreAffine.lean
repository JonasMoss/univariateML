module

public import Asymptotics.Families.FKMLUniqueScore
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Score equality forces affine quantile matching

Equality of spatial log scores on an open interval fixes a positive
density ratio. Composing the second local inverse with the first
quantile then has constant positive derivative.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLUnique

variable {q r : Chart} {x : ℝ}

private theorem locally_constant {f : ℝ → ℝ} (h : ∀ᶠ y in 𝓝 x, HasDerivAt f 0 y) :
    ∃ a : ℝ, ∀ᶠ y in 𝓝 x, f y = a := by
  obtain ⟨ε, hε, hh⟩ := Metric.mem_nhds_iff.mp h
  obtain ⟨a, ha⟩ := Metric.isOpen_ball.exists_is_const_of_deriv_eq_zero
    (convex_ball x ε).isPreconnected
    (show DifferentiableOn ℝ f (Metric.ball x ε) from fun y hy ↦
      (hh hy).differentiableAt.differentiableWithinAt)
    (fun _ hy ↦ (hh hy).deriv)
  exact ⟨a, Filter.eventually_of_mem (Metric.ball_mem_nhds _ hε) ha⟩

private theorem inside_near (h : (q, x) ∈ inside) : ∀ᶠ y in 𝓝 x, (q, y) ∈ inside :=
  (show ContinuousAt (fun y ↦ (q, y)) x by fun_prop).eventually (isOpen_inside.mem_nhds h)

theorem score_ratio (hq : (q, x) ∈ inside) (hr : (r, x) ∈ inside)
    (he : ∀ᶠ y in 𝓝 x, score (q, y) = score (r, y)) :
    ∃ c : ℝ, 0 < c ∧ ∀ᶠ y in 𝓝 x, density y r = c * density y q := by
  have hd : ∀ᶠ y in 𝓝 x, HasDerivAt (fun t ↦ ell (r, t) - ell (q, t)) 0 y := by
    filter_upwards [inside_near hq, inside_near hr, he] with y hy hz hh
    have hd := (ell_deriv hz).sub (ell_deriv hy)
    rw [hh, sub_self] at hd
    exact hd
  obtain ⟨a, ha⟩ := locally_constant hd
  refine ⟨exp a, exp_pos a, ?_⟩
  filter_upwards [inside_near hq, inside_near hr, ha] with y hy hz hh
  change log (density y r) - log (density y q) = a at hh
  rw [← hh, exp_sub, exp_log (density_pos hz), exp_log (density_pos hy),
    div_mul_cancel₀ _ (density_pos hy).ne']

private theorem inverse_deriv (hr : (r, x) ∈ inside) :
    ∃ G : ℝ → ℝ, ∀ᶠ y in 𝓝 x, G y ∈ Ioo (0 : ℝ) 1 ∧ physical r (G y) = y ∧
      HasDerivAt G (density y r) y := by
  obtain ⟨F, hf, he⟩ := inverse hr
  let G := fun y ↦ F (r, y)
  have hg : AnalyticAt ℝ G x := hf.comp (f := fun y ↦ (r, y)) (analyticAt_const.prod analyticAt_id)
  have hnear : ∀ᶠ y in 𝓝 x, G y ∈ Ioo (0 : ℝ) 1 ∧ physical r (G y) = y := by
    have hc : ContinuousAt (fun y ↦ (r, y)) x := by fun_prop
    filter_upwards [hc.eventually he] with y hy
    exact hy.2
  refine ⟨G, ?_⟩
  filter_upwards [eventually_eventually_nhds.mpr hnear,
    (isOpen_analyticAt ℝ G).mem_nhds hg] with y hy ha
  obtain ⟨hu, hh⟩ := hy.self_of_nhds
  refine ⟨hu, hh, ?_⟩
  have hd := ha.differentiableAt.hasDerivAt
  have hid : HasDerivAt (physical r ∘ G) 1 y :=
    (hasDerivAt_id y).congr_of_eventuallyEq (hy.mono fun _ ht ↦ ht.2)
  have h := ((physical_deriv r hu).comp y hd).unique hid
  have hw := density_physical hr.1 hu
  rw [hh] at hw
  rw [hw, weight, inv_eq_of_mul_eq_one_right h]
  exact hd

theorem score_affine (hq : (q, x) ∈ inside) (hr : (r, x) ∈ inside)
    (he : ∀ᶠ y in 𝓝 x, score (q, y) = score (r, y)) :
    ∃ u c e : ℝ, u ∈ Ioo (0 : ℝ) 1 ∧ c*u+e ∈ Ioo (0 : ℝ) 1 ∧
      0 < c ∧ physical q u = physical r (c*u+e) ∧
      ∀ᶠ v in 𝓝 u, q.1.2 * (v ^ (q.2.1-1) + (1-v) ^ (q.2.2-1)) =
        c * r.1.2 * ((c*v+e) ^ (r.2.1-1) + (1-(c*v+e)) ^ (r.2.2-1)) := by
  obtain ⟨c, hc, hratio⟩ := score_ratio hq hr he
  obtain ⟨G, hG⟩ := inverse_deriv hr
  obtain ⟨hs, u, hu, hx⟩ := hq
  change physical q u = x at hx
  subst x
  have ht := (physical_deriv q hu).continuousAt
  have hd : ∀ᶠ v in 𝓝 u, HasDerivAt (fun t ↦ G (physical q t) - c*t) 0 v := by
    filter_upwards [ht.eventually hG, ht.eventually hratio,
      isOpen_Ioo.mem_nhds hu] with v hv hrat hv'
    have h := (hv.2.2.comp v (physical_deriv q hv')).sub ((hasDerivAt_id' v).const_mul c)
    have hp : 0 < q.1.2 * (v ^ (q.2.1-1) + (1-v) ^ (q.2.2-1)) :=
      mul_pos hs (add_pos (rpow_pos_of_pos hv'.1 _) (rpow_pos_of_pos (sub_pos.mpr hv'.2) _))
    rw [hrat, density_physical hs hv', weight, mul_assoc, inv_mul_cancel₀ hp.ne', sub_self] at h
    exact h
  obtain ⟨e, he'⟩ := locally_constant hd
  have hh : ∀ᶠ v in 𝓝 u, c*v+e ∈ Ioo (0 : ℝ) 1 ∧ physical q v = physical r (c*v+e) := by
    filter_upwards [ht.eventually hG, he'] with v hv hv'
    rw [← hv', add_sub_cancel]
    exact ⟨hv.1, hv.2.1.symm⟩
  refine ⟨u, c, e, hu, hh.self_of_nhds.1, hc, hh.self_of_nhds.2, ?_⟩
  filter_upwards [eventually_eventually_nhds.mpr hh, isOpen_Ioo.mem_nhds hu] with v hv hv'
  have ha := (physical_deriv r hv.self_of_nhds.1).comp v
    (((hasDerivAt_id' v).const_mul c).add_const e)
  have hb := (physical_deriv q hv').unique
    (ha.congr_of_eventuallyEq (hv.mono fun _ hw ↦ hw.2))
  rw [hb]
  ring

end Asymptotics.FKMLUnique
