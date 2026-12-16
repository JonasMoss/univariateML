module

public import Asymptotics.Families.TukeyLambdaCompact
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv

set_option linter.style.header false

/-!
# Strict log concavity for Tukey shapes from zero to one

At the quantile indexed by u the spatial log-density derivative equals
the derivative of the quantile weight divided by scale. The weight is
the parallel sum of the two powers of u and 1 − u. Its derivative
splits into a decreasing positive term minus an increasing positive term.

## Deviations

The result concerns observations strictly inside the support and
includes shape zero. Shape one has constant density on the support.
-/

@[expose] public section

open Real Set Filter Topology

namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.LocScaleTukeyLambda (weight)
open UnivariateML.TLHeldScale (Q)

private noncomputable def part (a x y : ℝ) :=
  a * x ^ (a - 1) * (y ^ a / (x ^ a + y ^ a)) ^ 2

private theorem part_lt {a x y z t : ℝ} (ha : 0 < a) (ha' : a ≤ 1)
    (hx : 0 < x) (ht : 0 < t) (hxz : x < z) (hty : t < y) :
    part a z t < part a x y := by
  have hz := hx.trans hxz
  have hy := ht.trans hty
  have hprod : t ^ a * x ^ a < y ^ a * z ^ a :=
    mul_lt_mul (rpow_lt_rpow ht.le hty ha) (rpow_lt_rpow hx.le hxz ha).le
      (by positivity) (by positivity)
  have h : t ^ a / (z ^ a + t ^ a) < y ^ a / (x ^ a + y ^ a) :=
    (div_lt_div_iff₀ (by positivity) (by positivity)).mpr (by linarith only [hprod])
  unfold part
  exact mul_lt_mul_of_pos_of_nonneg
    (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos hx hxz.le (sub_nonpos.mpr ha')) ha.le)
    ((sq_lt_sq₀ (by positivity) (by positivity)).mpr h) (by positivity) (by positivity)

private theorem weight_deriv_parts {l u : ℝ} (hl : l < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (weight l)
      (part (1 - l) u (1 - u) - part (1 - l) (1 - u) u) u := by
  have h0 := hu.1
  have h1 := sub_pos.mpr hu.2
  let a := 1 - l
  have hA := (hasDerivAt_id' u).rpow_const (p := a) (Or.inl h0.ne')
  have hB := ((hasDerivAt_id' u).const_sub 1).rpow_const (p := a) (Or.inl h1.ne')
  have h : 0 < u ^ a + (1 - u) ^ a := by positivity
  have hd := (hA.mul hB).div (hA.add hB) h.ne'
  rw [show weight l = fun v ↦ v ^ a * (1 - v) ^ a / (v ^ a + (1 - v) ^ a) by
    funext v; rw [weight, ite_eq_left hl]]
  apply hd.congr_deriv
  simp only [Pi.add_apply, Pi.mul_apply]
  change _ = part a u (1 - u) - part a (1 - u) u
  unfold part
  rw [add_comm ((1-u)^a) (u^a)]
  field_simp
  ring

theorem strictAntiOn_weight_deriv {l : ℝ} (hl : 0 ≤ l) (hu : l < 1) :
    StrictAntiOn (deriv (weight l)) (Ioo 0 1) := by
  intro x hx y hy hxy
  rw [(weight_deriv_parts hu hx).deriv,(weight_deriv_parts hu hy).deriv]
  have ha := sub_pos.mpr hu
  have ha' : 1 - l ≤ 1 := sub_le_self _ hl
  have hy' := sub_pos.mpr hy.2
  have hxy' : 1 - y < 1 - x := by linarith
  exact sub_lt_sub (part_lt ha ha' hx.1 hy' hxy hxy') (part_lt ha ha' hy' hx.1 hxy' hxy)

private theorem quantile_eq {p : V} (hs : 0 < p 1) (u : ℝ) :
    Q (p 2) u = (physical p u - p 0) / p 1 := by
  rw [physical, add_sub_cancel_left, mul_div_cancel_left₀ _ hs.ne']

theorem deriv_logDensity_physical {p : V} (hs : 0 < p 1) (hl : p 2 < 1)
    {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    deriv (fun x ↦ logDensity x p) (physical p u) = deriv (weight (p 2)) u / p 1 := by
  have hh := (obs_log_analytic hs hu (quantile_eq hs u)).differentiableAt.hasDerivAt
  have hcomp := hh.comp u (physical_deriv (p := p) hu)
  have hJ := UnivariateML.AE10TukeyLambda.jac_pos (l := p 2) hu
  have hw : 0 < weight (p 2) u := by
    rw [UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
    exact inv_pos.mpr hJ
  have hd := (weight_deriv_parts hl hu).differentiableAt.hasDerivAt
  have he := ((hd.div_const (p 1)).log (div_pos hw hs).ne').congr_of_eventuallyEq
    (f₁ := (fun x ↦ logDensity x p) ∘ physical p) (by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv
      exact UnivariateML.AE10TukeyLambda.interior_logDensity_eq hs hv (quantile_eq hs v))
  have h := hcomp.unique he
  rw [UnivariateML.AE10TukeyLambda.weight_eq_jac hu] at h
  change _ * (p 1 * UnivariateML.AE10TukeyLambda.jac (p 2) u) = _ at h
  field_simp at h ⊢
  linarith only [h]

theorem strictConcaveOn_logDensity {p : V} (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1) :
    StrictConcaveOn ℝ (physical p '' Ioo 0 1) (fun x ↦ logDensity x p) := by
  have hconv : Convex ℝ (physical p '' Ioo 0 1) := by
    rcases hl.eq_or_lt with h | h
    · rw [physical_covers hs h.ge]
      exact convex_univ
    rw [physical_image_positive hs h]
    exact convex_Ioo _ _
  apply StrictAntiOn.strictConcaveOn_of_deriv hconv
  · rintro _ ⟨u,hu',rfl⟩
    exact (obs_log_analytic hs hu' (quantile_eq hs u)).continuousAt.continuousWithinAt
  intro x hx y hy hxy
  obtain ⟨u,hu',rfl⟩ := interior_subset hx
  obtain ⟨v,hv,rfl⟩ := interior_subset hy
  rw [deriv_logDensity_physical hs hu hu', deriv_logDensity_physical hs hu hv]
  exact div_lt_div_of_pos_right (strictAntiOn_weight_deriv hl hu hu' hv
    (((physical_strictMono hs).lt_iff_lt hu' hv).mp hxy)) hs

theorem strictConcaveOn_log_density {p : V} (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1) :
    StrictConcaveOn ℝ (physical p '' Ioo 0 1) (fun x ↦ log (density x p)) := by
  apply (strictConcaveOn_logDensity hs hl hu).congr
  rintro _ ⟨u,hu',rfl⟩
  dsimp only
  rw [density_on_graph_wide (p := p) ⟨hs,hu.le⟩ hu']
  exact UnivariateML.AE10TukeyLambda.interior_logDensity_eq hs hu' (quantile_eq hs u)

end Asymptotics.TukeyLambdaRegular

end
