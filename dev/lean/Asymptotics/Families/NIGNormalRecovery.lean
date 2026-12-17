module

public import Asymptotics.Families.NIGNormalBase
public import Asymptotics.Families.NIGContinuationNormalTrace
import all UnivariateML.Family.NIGExponent
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Recovery at the normal apex from rational density evaluations

Every bounded-shape limit, including the Cauchy face, has at worst
linear log decay on the positive tail. Thus only the normal branch
of the detailed escape classification can yield a standard normal trace.

## Deviations

The truth is standardized. The subsequence conclusion suffices to
separate closed sets away from the origin of the moment chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIG3Failure UnivariateML.NIGFaces
open UnivariateML.NIGCollapse UnivariateML.NIGBessel UnivariateML.NIGExponent

namespace Asymptotics.NIGNormalFit
open NIGDistinctEscape NIGContinuationNormalConfine

private theorem bounded_ne {a b δ z : ℝ} (ha : 0 ≤ a) (hd : 0 < δ) :
    d ≠ (fun x ↦ density a b δ (x-z)) := by
  intro he
  let C := -log (2*π)/2 - log δ + log π + (a+2)*δ
  let M := a+2-b-z
  obtain ⟨y,hy⟩ := exists_gt (2*(|C|+|M|+1))
  have hy1 : 1 < y := by linarith [abs_nonneg C, abs_nonneg M]
  have hy0 : 0 < y := zero_lt_one.trans hy1
  have hbig : C + M*y < y^2/2 := by
    linarith only [mul_lt_mul_of_pos_right hy hy0, le_abs_self C,
      mul_le_mul_of_nonneg_right (le_abs_self M) hy0.le,
      mul_le_mul_of_nonneg_left hy1.le (abs_nonneg C), hy0]
  have hq := qpos hd y
  have hqu : q δ y ≤ δ+y := by
    unfold q
    rw [sqrt_le_left (by positivity)]
    nlinarith [mul_pos hd hy0]
  have hP : δ/(π*(q δ y)^2) ≤ prefactor a δ (q δ y) := by
    unfold prefactor
    have hh := mul_le_mul_of_nonneg_left (scaled_small_bounds (mul_nonneg ha hq.le)).1 hd.le
    exact div_le_div_of_nonneg_right (by simpa only [mul_one] using hh) (by positivity)
  have hl : log (δ/(π*(q δ y)^2)*exp (-exponent a b δ y)) ≤ log (d (y+z)) := by
    simp only [he, add_sub_cancel_right]
    exact log_le_log (by positivity) (mul_le_mul_of_nonneg_right hP (exp_nonneg _))
  rw [log_mul (by positivity) (exp_pos _).ne', log_div hd.ne' (by positivity),
    log_mul pi_ne_zero (pow_ne_zero _ hq.ne'), log_pow, log_exp, d_log] at hl
  norm_num [exponent] at hl
  unfold C M at hbig
  linarith only [hbig, hl, hqu, log_le_sub_one_of_pos hq,
    mul_le_mul_of_nonneg_left hqu ha, mul_nonneg hd.le (sqrt_nonneg (a^2-b^2)), sq_nonneg z]

private theorem normal_id {κ c : ℝ} (hk : 0 < κ)
    (he : d = fun x ↦ √(κ / (2 * π)) * exp (-(κ * (x - c) ^ 2 / 2))) : κ = 1 ∧ c = 0 := by
  have h (x : ℝ) := d_log x
  have hh (x : ℝ) : log (√(κ/(2*π))) - κ*(x-c)^2/2 = -log (2*π)/2-x^2/2 := by
    have hx := h x
    rw [he, log_mul (by positivity) (exp_pos _).ne', log_exp] at hx
    linarith
  have he' : κ = 1 := by linarith only [hh 1, hh 0, hh (-1)]
  subst κ
  exact ⟨rfl, by linarith only [hh 1, hh (-1)]⟩

private theorem recover_coords {u : ℕ → Param} (hu : ∀ n, u n ∈ feasible)
    (hQ : Tendsto (fun k ↦ q (u k).2.2.1 (u k).2.2.2) atTop atTop)
    (hK : Tendsto (fun k ↦ (u k).1 * (u k).2.2.1 ^ 2 / (q (u k).2.2.1 (u k).2.2.2) ^ 3)
      atTop (𝓝 1))
    (hc : Tendsto (fun k ↦ normalCenter (u k).2.1 (u k).2.2.1 (u k).2.2.2
      (√((u k).1 ^ 2 - (u k).2.1 ^ 2))) atTop (𝓝 0)) :
    Tendsto (coords ∘ u) atTop (𝓝 0) := by
  let g (n : ℕ) := √((u n).1^2-(u n).2.1^2)
  have ha (n : ℕ) : 0 < (u n).1 := (abs_nonneg _).trans_lt (hu n).2
  have hs (n : ℕ) : 0 < (u n).1^2-(u n).2.1^2 := by
    have := (hu n).2
    nlinarith [sq_abs (u n).2.1, abs_nonneg (u n).2.1]
  have hg (n : ℕ) : 0 < g n := sqrt_pos.mpr (hs n)
  have he (n : ℕ) : (u n).1^2 = (u n).2.1^2 + (g n)^2 := by
    rw [show (g n)^2 = _ from sq_sqrt (hs n).le]; ring
  obtain ⟨hv,hA,hB⟩ := NIGContinuationNormalTrace.chart_recovery one_pos ha
    (fun n ↦ (hu n).1) hg he hQ hK hc
  have hv' := hv.sub_const 1
  rw [inv_one,sub_self] at hv'
  have hl : Tendsto (fun n i ↦ coords (u n) i) atTop (𝓝 (0 : Fin 4 → ℝ)) := by
    apply tendsto_pi_nhds.mpr
    intro i
    fin_cases i
    · exact hc
    · exact hv'
    · exact hA
    · exact hB
  exact (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.tendsto.comp hl

theorem rational_recovery {u : ℕ → Param} (hu : ∀ n, u n ∈ feasible)
    (hr : ∀ r : ℚ, Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (d r))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (coords ∘ u ∘ φ) atTop (𝓝 0) := by
  have hc := d_continuous
  have he : escaping u := by
    rintro ⟨p,hp,φ,hφ,hlim⟩
    have H (r : ℚ) : observationDensity p r = d r :=
      tendsto_nhds_unique
        ((density_continuousOn_param r p hp).tendsto.comp
          (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall (fun n ↦ hu (φ n))⟩))
        ((hr r).comp hφ.tendsto_atTop)
    exact bounded_ne ((abs_nonneg _).trans hp.2.le) hp.1
      (continuous_trace_unique (observationDensity_continuous hp) hc H).symm
  let x : Fin 4 → ℝ := fun i ↦ (i.val:ℝ)+1
  have hx : Function.Injective x := by
    intro i j hij
    apply Fin.ext
    dsimp [x] at hij
    exact_mod_cast (add_right_cancel hij)
  have hij : x 0<x 1 := by norm_num [x]
  have hprod : 0 < ∏ i, d (x i) := Finset.prod_pos fun i _ ↦ d_pos _
  have hl : Tendsto (fun n ↦ joint x (u n)) atTop (𝓝 (∏ i,d (x i))) := by
    have H (i : Fin 4) : Tendsto (fun n ↦ observationDensity (u n) (x i)) atTop (𝓝 (d (x i))) := by
      simpa [x] using hr ((i.val:ℚ)+1)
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
      obtain ⟨rfl, rfl⟩ := normal_id hk eq
      exact ⟨φ, hφ, recover_coords (u := u ∘ φ) (fun n ↦ hu (φ n)) hQ hK hcenter⟩
    | boundedShape a b δ z ha hb hd hα hβ hδ hμ hpoint hL =>
      exact (bounded_ne (b := b) (z := z) ha hd
        (continuous_trace_unique hc
          ((closedCone_density_continuous ha hd).comp (continuous_id.sub continuous_const))
          (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hpoint r)))).elim
    | inverseGaussian s H T z hs hH hT hα hδ hμ hshape hrate hsg hd hL =>
      have eq := continuous_trace_unique hc
        ((igDensity_continuous hH hT).comp
          (continuous_const.mul (continuous_id.sub continuous_const)))
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hd r))
      have H := d_pos z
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

end Asymptotics.NIGNormalFit
