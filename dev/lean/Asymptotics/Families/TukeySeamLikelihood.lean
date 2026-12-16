module

public import Asymptotics.Families.TukeySeamScore
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # The Tukey likelihood score at interior observations

The inverse quantile is analytic jointly in parameters and observation, including
at shape zero. At a fixed observation its directional derivative is minus the
quantile flux. Differentiating the log density along this inverse gives the score.

## Deviations

Positivity and analyticity are local to each interior observation. The size of
the neighborhood can shrink towards the support endpoints.
-/

@[expose] public section

open Real Set Filter Topology
open UnivariateML.TLHeldScale (Q)
open UnivariateML.AE10TukeyLambda (interiorCDF)
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u : ℝ}

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

private theorem standardize_physical (hs : 0 < p 1) (u : ℝ) :
    Q (p 2) u = (physical p u - p 0) / p 1 := by
  rw [physical, add_sub_cancel_left, mul_div_cancel_left₀ _ hs.ne']

theorem probCoord_physical (hs : 0 < p 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    probCoord (physical p u) p = u :=
  UnivariateML.AE10TukeyLambda.interiorCDF_eq hu (standardize_physical hs u)

private theorem analytic_param (p : V) (x : ℝ) (i : Fin 3) :
    AnalyticAt ℝ (fun z : V × ℝ ↦ z.1 i) (p,x) :=
  ((pr i).analyticAt _).comp (x := (p,x)) analyticAt_fst

private theorem analytic_standardize (hs : 0 < p 1) (x : ℝ) :
    AnalyticAt ℝ (fun z : V × ℝ ↦ (z.1 2, (z.2 - z.1 0) / z.1 1)) (p,x) :=
  (analytic_param p x 2).prod ((analyticAt_snd.sub (analytic_param p x 0)).div
    (analytic_param p x 1) hs.ne')

theorem probCoord_joint_analytic (hs : 0 < p 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (fun z : V × ℝ ↦ probCoord z.2 z.1) (p, physical p u) := by
  have h := UnivariateML.AE10TukeyLambda.analytic_CDF (l := p 2) hu
  change AnalyticAt ℝ interiorCDF (p 2, Q (p 2) u) at h
  rw [standardize_physical hs u] at h
  exact h.comp (x := (p, physical p u)) (analytic_standardize hs _)

theorem eventually_inverse (hs : 0 < p 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ z : V × ℝ in 𝓝 (p, physical p u), probCoord z.2 z.1 ∈ Ioo (0 : ℝ) 1 ∧
      Q (z.1 2) (probCoord z.2 z.1) = (z.2 - z.1 0) / z.1 1 :=
  (analytic_standardize hs (physical p u)).continuousAt.eventually
    (UnivariateML.AE10TukeyLambda.close_inversion hu (standardize_physical hs u))

theorem eventually_log_eq (hs : 0 < p 1) (hl : p 2 < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ z : V × ℝ in 𝓝 (p, physical p u), 0 < density z.2 z.1 ∧
      logDensity z.2 z.1 = log (density z.2 z.1) := by
  filter_upwards [eventually_inverse hs hu,
    (analytic_param p (physical p u) 1).continuousAt.eventually (lt_mem_nhds hs),
    (analytic_param p (physical p u) 2).continuousAt.eventually (gt_mem_nhds hl)]
    with ⟨q,x⟩ ⟨hu',he⟩ (hs' : 0 < q 1) (hl' : q 2 < 1)
  have hex : ∃ w ∈ Ioo (0 : ℝ) 1, Q (q 2) w = (x - q 0) / q 1 := ⟨_,hu',he⟩
  change 0 < density x q ∧ logDensity x q = log (density x q)
  rw [density, ite_eq_right hl'.ne, ite_eq_left hex]
  refine ⟨?_, UnivariateML.AE10TukeyLambda.interior_logDensity_eq hs' hu' he⟩
  unfold probCoord at hu'
  rw [UnivariateML.AE10TukeyLambda.weight_eq_jac hu']
  exact div_pos (inv_pos.mpr (jac_pos hu')) hs'

theorem log_joint_analytic (hs : 0 < p 1) (hl : p 2 < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (fun z : V × ℝ ↦ log (density z.2 z.1)) (p, physical p u) := by
  have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hs hu
    (standardize_physical hs u)
  have hj := analytic_param p (physical p u)
  have ha : AnalyticAt ℝ (fun z : V × ℝ ↦ logDensity z.2 z.1) (p, physical p u) :=
    h.comp (f := fun z : V × ℝ ↦ (z.1 2, z.1 0, z.1 1, z.2)) (x := (p, physical p u))
      ((hj 2).prod ((hj 0).prod ((hj 1).prod analyticAt_snd)))
  exact ha.congr ((eventually_log_eq hs hl hu).mono fun _ h' ↦ h'.2)

private theorem line_deriv (p v : V) :
    HasDerivAt (fun t : ℝ ↦ p + t • v) v 0 := by
  simpa using ((hasDerivAt_id (0 : ℝ)).smul_const v).const_add p

private theorem line_tendsto (p v : V) (x : ℝ) :
    Tendsto (fun t : ℝ ↦ (p + t • v, x)) (𝓝 0) (𝓝 (p,x)) := by
  apply Tendsto.prodMk_nhds _ tendsto_const_nhds
  simpa using (line_deriv p v).continuousAt.tendsto

theorem eventually_density_pos (hs : 0 < p 1) (hl : p 2 < 1) (v : V)
    (hu : u ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ t : ℝ in 𝓝 0, 0 < density (physical p u) (p + t • v) :=
  ((line_tendsto p v _).eventually (eventually_log_eq hs hl hu)).mono fun _ h ↦ h.1

private theorem line_coord (p v : V) (i : Fin 3) :
    HasDerivAt (fun t : ℝ ↦ (p + t • v) i) (v i) 0 := by
  have h := ((pr i).hasFDerivAt (x := p + (0 : ℝ) • v)).comp_hasDerivAt 0 (line_deriv p v)
  exact h

/-- Implicit differentiation at a fixed observation. -/
theorem probCoord_deriv (hs : 0 < p 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t : ℝ ↦ probCoord (physical p u) (p + t • v)) (-flux p v u) 0 := by
  let x := physical p u
  let q (t : ℝ) := p + t • v
  let w (t : ℝ) := probCoord x (q t)
  have hq : q 0 = p := by simp [q]
  have hw : w 0 = u := by simp only [w, hq]; exact probCoord_physical hs hu
  have hp : HasDerivAt (fun t ↦ (q t,x)) (v,0) 0 :=
    (line_deriv p v).prodMk (hasDerivAt_const 0 x)
  have hd : HasDerivAt w (deriv w 0) 0 :=
    ((probCoord_joint_analytic hs hu).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
      0 hp (by simp [hq, x])).differentiableAt.hasDerivAt
  have ha : AnalyticAt ℝ (fun z : ℝ × ℝ ↦ Q z.1 z.2) (p 2,u) :=
    UnivariateML.AE4TukeyLambda.quantileExtended_analytic _ _ hu
  have hpath : HasDerivAt (fun t ↦ (q t 2,w t)) (v 2,deriv w 0) 0 :=
    (line_coord p v 2).prodMk hd
  have hQ := ha.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hpath (by rw [hq, hw])
  rw [quantile_fderiv hu] at hQ
  have he : (fun t ↦ Q (q t 2) (w t)) =ᶠ[𝓝 0] fun t ↦ (x - q t 0) / q t 1 :=
    ((line_tendsto p v x).eventually (eventually_inverse hs hu)).mono fun _ h ↦ h.2
  have hs' : q 0 1 ≠ 0 := by rw [hq]; exact hs.ne'
  have h := (hQ.congr_of_eventuallyEq he.symm).unique
    (((line_coord p v 0).const_sub x).div (line_coord p v 1) hs')
  simp only [hq, zero_smul, add_zero, x, physical, add_sub_cancel_left] at h
  apply hd.congr_deriv
  rw [flux, tangent, ← neg_div, eq_div_iff (mul_pos hs (jac_pos hu)).ne']
  field_simp [hs.ne'] at h
  linarith only [h]

/-- The score of the support-aware likelihood, including at shape zero. -/
theorem score_deriv (hs : 0 < p 1) (hl : p 2 < 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t : ℝ ↦ log (density (physical p u) (p + t • v))) (score p v u) 0 := by
  let x := physical p u
  let q (t : ℝ) := p + t • v
  let w (t : ℝ) := probCoord x (q t)
  have hq : q 0 = p := by simp [q]
  have hw : w 0 = u := by simp only [w, hq]; exact probCoord_physical hs hu
  have hd : HasDerivAt w (-flux p v u) 0 := probCoord_deriv hs v hu
  have hl' : HasDerivAt (fun t ↦ q t 2 - 1) (v 2) 0 := (line_coord p v 2).sub_const 1
  have hJ : HasDerivAt (fun t ↦ jac (q t 2) (w t))
      (jacL (p 2) u * v 2 - jacU (p 2) u * flux p v u) 0 := by
    have h := (hd.rpow hl' (hw.symm ▸ hu.1)).add
      ((hd.const_sub 1).rpow hl' (by rw [hw]; exact sub_pos.mpr hu.2))
    apply h.congr_deriv
    simp only [hw, hq, jacL, jacU]
    ring_nf
  have hs' : HasDerivAt (fun t ↦ q t 1) (v 1) 0 := line_coord p v 1
  have h := (hs'.log (by rw [hq]; exact hs.ne')).neg.sub
    (hJ.log (by rw [hq, hw]; exact (jac_pos hu).ne'))
  have he : (fun t ↦ log (density x (q t))) =ᶠ[𝓝 0] fun t ↦ logDensity x (q t) :=
    ((line_tendsto p v x).eventually (eventually_log_eq hs hl hu)).mono fun _ e ↦ e.2.symm
  apply (h.congr_of_eventuallyEq he).congr_deriv
  simp only [hq, hw, score, flux]
  field_simp [hs.ne', (jac_pos (l := p 2) hu).ne']
  ring_nf

end Asymptotics.TukeyLambdaRegular.Seam
