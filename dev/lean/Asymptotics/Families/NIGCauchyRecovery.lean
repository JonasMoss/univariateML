module

public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGSideConfine
import all UnivariateML.Family.NIG3Identification
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-!
# Recovery of the Cauchy apex from NIG density traces

A quadratic log density cannot interpolate the standard Cauchy density at
four particular points. Symmetry rules out any nonzero side through the
two tail slopes. The remaining Cauchy trace identifies location and scale.

## Deviations

Recovery gives a subsequence, sufficient for compact exclusion.
The truth is standardized.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIG3Failure UnivariateML.NIGFaces
open UnivariateML.NIGCollapse UnivariateML.NIG3Identification
open UnivariateML.NIGExponent UnivariateML.NIGBessel

namespace Asymptotics.NIGCauchy
open NIGDistinctEscape hiding V law_eq

theorem zero_density {d : ℝ} (hd : 0 < d) (x : ℝ) :
    density 0 0 d x = cauchyDensity d x := by
  unfold density prefactor exponent q cauchyDensity
  simp [scaled_zero, sq_sqrt (by positivity : 0 ≤ d^2+x^2)]

theorem truth_density (x : ℝ) : observationDensity truth x = cauchyDensity 1 x := by
  simp only [truth, observationDensity, sub_zero, zero_density one_pos]

private theorem normal_ne {κ c : ℝ} (hk : 0 < κ) :
    observationDensity truth ≠ fun y ↦ √(κ/(2*π))*exp (-(κ*(y-c)^2/2)) := by
  intro he
  have h (x : ℝ) : log (1+x^2) =
      -log π - log (√(κ/(2*π))) + κ*(x-c)^2/2 := by
    have hx := congrArg log (congrFun he x)
    rw [truth_density, cauchyDensity, one_pow, log_div one_ne_zero (by positivity),
      log_mul pi_ne_zero (by positivity), log_one,
      log_mul (by positivity) (exp_pos _).ne', log_exp] at hx
    linarith
  have h' := h 0
  have h₁ := h 1
  have h₂ := h (-1)
  have h₃ := h 2
  norm_num only [zero_pow, OfNat.ofNat_ne_zero, add_zero, log_one, neg_sq, one_pow,
    show (1:ℝ)+1=2 by norm_num, show (1:ℝ)+2^2=5 by norm_num] at h' h₁ h₂ h₃
  have ht := log_lt_log (by norm_num : (0 : ℝ) < 5) (by norm_num : (5:ℝ) < 2^4)
  rw [log_pow] at ht
  norm_num at ht
  linarith only [h',h₁,h₂,h₃,ht]

private theorem apex_id {a b d z : ℝ} (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d)
    (he : observationDensity truth = fun x ↦ density a b d (x - z)) :
    (a,b,d,z) = truth := by
  rcases ha.eq_or_lt with hz | ha
  · subst hz
    have := abs_eq_zero.mp hb
    subst b
    have h (x : ℝ) : d * (1+x^2) = d^2 + (x-z)^2 := by
      have hx := congrFun he x
      rw [truth_density, zero_density hd, cauchyDensity, cauchyDensity, one_pow,
        div_eq_div_iff (by positivity) (by positivity)] at hx
      apply mul_left_cancel₀ pi_ne_zero
      linarith only [hx]
    have hd' : d = 1 := by linarith only [h 0,h 1,h (-1)]
    have hz' : z = 0 := by linarith only [h 1,h (-1)]
    simp [truth,hd',hz']
  have h (x : ℝ) : log (density a b d (x-z)) -
      log (density a (-b) d (x- -z)) = 0 := by
    rw [show x - -z = -(-x-z) by ring, density_reflect,
      ← show observationDensity truth x = _ from congrFun he x,
      ← show observationDensity truth (-x) = _ from congrFun he (-x)]
    simp [truth_density,cauchyDensity]
  have h₁ := (tail_difference ha ha hd hd h).1
  have h₂ : b = 0 := by linarith
  rw [h₂, abs_zero] at hb
  exact (ha.ne hb).elim

theorem rational_recovery {u : ℕ → Param} (hu : ∀ n, u n ∈ feasible)
    (hr : ∀ r : ℚ, Tendsto (fun n ↦ observationDensity (u n) r) atTop
      (𝓝 (observationDensity truth r))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (u ∘ φ) atTop (𝓝 truth) := by
  let f := observationDensity truth
  have hc : Continuous (observationDensity truth) :=
    (closedCone_density_continuous (show (0 : ℝ) ≤ 0 from le_rfl) one_pos).comp
      (continuous_id.sub continuous_const)
  have hpos := NIGSide.positive (show truth ∈ NIGSide.cone by simp [truth,NIGSide.cone])
  have he : escaping u := by
    rintro ⟨q,hq,φ,hφ,hlim⟩
    have H (r : ℚ) : observationDensity q r = f r :=
      tendsto_nhds_unique
        ((density_continuousOn_param r q hq).tendsto.comp
          (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall (fun n ↦ hu (φ n))⟩))
        ((hr r).comp hφ.tendsto_atTop)
    exact zero_cone_ne_truth hq one_pos (z := 0)
      (continuous_trace_unique (observationDensity_continuous hq) hc H).symm
  let x : Fin 4 → ℝ := fun i ↦ (i.val:ℝ)+1
  have hx : Function.Injective x := by
    intro i j hij
    apply Fin.ext
    dsimp [x] at hij
    exact_mod_cast (add_right_cancel hij)
  have hij : x 0<x 1 := by norm_num [x]
  have hprod : 0 < ∏ i, f (x i) := Finset.prod_pos fun i _ ↦ hpos _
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
      exact (normal_ne hk eq).elim
    | boundedShape a b δ z ha hb hd hα hβ hδ hμ hpoint hL =>
      have he := apex_id ha hb hd (z := z) (continuous_trace_unique hc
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
      have H := hpos z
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

end Asymptotics.NIGCauchy
