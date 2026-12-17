module

public import Asymptotics.Families.NIGSideBase
public import Asymptotics.Families.NIGBoundaryConfinement
public import UnivariateML.Family.NIG3Failure
import all UnivariateML.Family.NIG3Identification
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-!
# Identifying a skew-Cauchy side from a competitive NIG trace

Equal rational density evaluations determine the continuous limit.
A nonzero side cannot be symmetric about any center, ruling out
the normal and Cauchy branches. Two tail slopes and the two tail
constants recover all four coordinates of the remaining trace.

## Deviations

Recovery gives a subsequence, sufficient for compact exclusion. The
observations are oriented to have a heavy right tail.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIG3Failure UnivariateML.NIGFaces
open UnivariateML.NIGCollapse UnivariateML.NIG3Identification

namespace Asymptotics.NIGSide
open NIGDistinctEscape hiding V law_eq

variable {p : V}

theorem density_continuous (hp : p ∈ domain) :
    Continuous (observationDensity (point p 0)) :=
  (closedCone_density_continuous (show 0 ≤ p 0 + 0 by simpa using hp.1.le) hp.2).comp
    (continuous_id.sub continuous_const)

private theorem asymmetric (hp : p ∈ domain) (c : ℝ)
    (he : ∀ x, observationDensity (point p 0) (c + x) =
      observationDensity (point p 0) (c - x)) : False := by
  have h (x : ℝ) : log (density (p 0) (p 0) (p 1) (x-(p 2-c))) -
      log (density (p 0) (-(p 0)) (p 1) (x-(c-p 2))) = 0 := by
    rw [show x-(c-p 2) = -(c-x-p 2) by ring, density_reflect,
      show x-(p 2-c) = c+x-p 2 by ring]
    exact sub_eq_zero.mpr (congrArg log (by simpa [observationDensity, point] using he x))
  have H := (tail_difference hp.1 hp.1 hp.2 hp.2 h).1
  linarith only [H, hp.1]

private theorem side_id (hp : p ∈ domain) {a b d z : ℝ} (ha : 0 ≤ a)
    (hb : |b| = a) (hd : 0 < d)
    (he : observationDensity (point p 0) = fun x ↦ density a b d (x - z)) :
    (a,b,d,z) = point p 0 := by
  rcases ha.eq_or_lt with hz | ha
  · subst hz
    have := abs_eq_zero.mp hb
    subst b
    exfalso
    apply asymmetric hp z
    intro x
    rw [he]
    simp only [add_sub_cancel_left, show z-x-z = -x by ring]
    simpa only [neg_zero] using (density_reflect 0 0 d x).symm
  have h (x : ℝ) : log (density a b d (x-z)) -
      log (density (p 0) (p 0) (p 1) (x-p 2)) = 0 := by
    exact sub_eq_zero.mpr (congrArg log (by simpa [observationDensity, point] using
      (congrFun he x).symm))
  have hflip (x : ℝ) : log (density a (-b) d (x- -z)) -
      log (density (p 0) (-(p 0)) (p 1) (x- -(p 2))) = 0 := by
    rw [show x - -z = -(-x-z) by ring, show x - -(p 2) = -(-x-p 2) by ring,
      density_reflect, density_reflect]
    exact h (-x)
  obtain ⟨h₁,hr⟩ := tail_difference ha hp.1 hd hp.2 h
  obtain ⟨h₂,hl⟩ := tail_difference ha hp.1 hd hp.2 hflip
  have ha' : a = p 0 := by linarith only [h₁,h₂]
  have hb' : b = p 0 := by linarith only [h₁,h₂]
  subst ha'
  subst hb'
  simp only [sub_self, Real.sqrt_zero, mul_zero, zero_mul, add_zero] at hr
  have hd' : d = p 1 := by
    have he' : log (p 0*d^2/(2*π)) = log (p 0*(p 1)^2/(2*π)) := by linarith only [hr]
    have hd1 : 0 < p 1 := hp.2
    have he'' := log_injOn_pos (show p 0*d^2/(2*π) ∈ Ioi 0 from by rw [mem_Ioi]; positivity)
      (show p 0*(p 1)^2/(2*π) ∈ Ioi 0 from by rw [mem_Ioi]; positivity) he'
    have he''' := mul_left_cancel₀ ha.ne' ((div_left_inj₀ (by positivity : 2*π ≠ 0)).mp he'')
    nlinarith
  subst d
  have hz : z = p 2 := by
    have hh : 2*p 0*(z-p 2) = 0 := by linarith only [hl]
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left (by positivity))
  simp [point, hz]

theorem rational_recovery (hp : p ∈ domain) {u : ℕ → Param} (hu : ∀ n, u n ∈ feasible)
    (hr : ∀ r : ℚ, Tendsto (fun n ↦ observationDensity (u n) r) atTop
      (𝓝 (observationDensity (point p 0) r))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (u ∘ φ) atTop (𝓝 (point p 0)) := by
  let f := observationDensity (point p 0)
  have hc := density_continuous hp
  have he : escaping u := by
    rintro ⟨q,hq,φ,hφ,hlim⟩
    have H (r : ℚ) : observationDensity q r = f r :=
      tendsto_nhds_unique
        ((density_continuousOn_param r q hq).tendsto.comp
          (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall (fun n ↦ hu (φ n))⟩))
        ((hr r).comp hφ.tendsto_atTop)
    exact closed_cone_ne_truth (b := p 0) hq (show 0 < p 0 + 0 by simpa using hp.1)
      (by simp [abs_of_pos hp.1]) hp.2 (z := p 2)
      (continuous_trace_unique (observationDensity_continuous hq) hc H).symm
  let x : Fin 4 → ℝ := fun i ↦ (i.val:ℝ)+1
  have hx : Function.Injective x := by
    intro i j hij
    apply Fin.ext
    dsimp [x] at hij
    exact_mod_cast (add_right_cancel hij)
  have hij : x 0<x 1 := by norm_num [x]
  have hprod : 0 < ∏ i, f (x i) := Finset.prod_pos fun i _ ↦ density_pos hp _
  have hl : Tendsto (fun n ↦ joint x (u n)) atTop (𝓝 (∏ i,f (x i))) := by
    have H (i : Fin 4) : Tendsto (fun n ↦ observationDensity (u n) (x i)) atTop (𝓝 (f (x i))) := by
      simpa [x,f] using hr ((i.val:ℚ)+1)
    simpa only [joint_eq_prod] using (tendsto_finsetProd _ fun i _ ↦ H i)
  obtain ⟨φ,hφ,H⟩ := detailed_competitive_escape_subsequence x hij (half_pos hprod)
    (Eventually.of_forall hu)
    (hl.eventually (Ioi_mem_nhds (half_lt_self hprod)) |>.mono fun _ hn ↦ hn.le) he
  rcases H with ⟨L,hL,hlim,trace⟩ | ⟨L,hL,hlim,trace⟩
  · cases trace with
    | normal κ c hk hQ hK hcenter hd hL =>
      have eq := continuous_trace_unique hc
        (show Continuous (fun y : ℝ ↦ √(κ/(2*π))*exp (-(κ*(y-c)^2/2))) from by fun_prop)
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hd r))
      exfalso
      apply asymmetric hp c
      intro y
      rw [eq]
      simp only [add_sub_cancel_left, show c-y-c = -y by ring, neg_sq]
    | boundedShape a b δ z ha hb hd hα hβ hδ hμ hpoint hL =>
      have he := side_id hp ha hb hd (z := z) (continuous_trace_unique hc
        ((closedCone_density_continuous ha hd).comp (continuous_id.sub continuous_const))
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hpoint r)))
      refine ⟨φ,hφ,?_⟩
      rw [← he]
      exact hα.prodMk_nhds (hβ.prodMk_nhds (hδ.prodMk_nhds hμ))
    | inverseGaussian s H T z hs hH hT hα hδ hμ hshape hrate hsg hd hL =>
      have eq := continuous_trace_unique hc
        ((igDensity_continuous hH hT).comp
          (continuous_const.mul (continuous_id.sub continuous_const)))
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hd r))
      have H := density_pos hp z
      rw [eq] at H
      simp [igDensity] at H
    | halfMass z a b v hm ha hb hα hβ hδ hμ hv hL hU =>
      have := multiplicity_le_one hx z
      omega
    | thirdMass z s T hs hside hm hα hδ hμ hh ht hrate hreg hL =>
      have := multiplicity_le_one hx z
      omega
  · have safe := strict_mass_safe (by decide : 4≤4) hx
    cases trace with
    | boundedShape z a b hz => exact ((safe.1 z).not_gt hz).elim
    | largeShape z hz =>
      rcases hz with hz | ⟨he,hz⟩
      · exact ((safe.1 z).not_gt hz).elim
      · exact ((safe.2 z he).not_gt hz).elim

end Asymptotics.NIGSide
