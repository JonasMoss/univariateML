module

public import Asymptotics.Families.NIGNormalStraight
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local equivalence of the NIG tangent chart and physical trials

When location is held the exact shape relation is quadratic. Its
small root is forced near the normal law because the signed derivative
of the equation keeps its sign. This gives an exact right inverse on
nearby physical trials with a linear norm bound.

## Deviations

Only strictly positive shape is realized by finite parameters. The
inverse works near the normal law in moment coordinates.
-/

@[expose] public section
open Set Real Filter Topology UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryHeldChart
open NIGNormalChartInverse NIGNormalConeChart

private theorem recover {a b d g : ℝ} (μ : ℝ) (ha : 0 < a) (hd : 0 < d) (hg : 0 < g)
    (he : a ^ 2 = b ^ 2 + g ^ 2) :
    (a,b,d,μ) ∈ feasible ∧ coords (a,b,d,μ) =
      WithLp.toLp 2 ![center b d g μ, variance a d g - 1, A a b d g, B a d g] := by
  have hab : |b| < a := by
    rw [← sq_lt_sq₀ (abs_nonneg b) ha.le, sq_abs, he]
    exact lt_add_of_pos_right _ (by positivity)
  have hs : sqrt (a^2-b^2) = g := by rw [he, add_sub_cancel_left, sqrt_sq hg.le]
  exact ⟨⟨hd,hab⟩, by simp only [coords,hs]⟩

theorem accessible (m : Mask) : ∀ᶠ u in 𝓝 (0 : V), 0 < u 3 →
    ∃ p ∈ trials m, coords p = chart m u := by
  have hv : ∀ᶠ u in 𝓝 (0 : V), 0 < 1 + u 1 :=
    (show Continuous (fun u : V ↦ 1 + u 1) by fun_prop).continuousAt.eventually
      (lt_mem_nhds (by simp))
  cases m with
  | free =>
    filter_upwards [hv] with u hv hb
    obtain ⟨a,b,d,g,μ,ha,hd,hg,hc,hv',hm,hA,hB⟩ :=
      moment_chart_onto (u 0) _ (u 2) _ hv hb
    obtain ⟨hf,he⟩ := recover μ ha hd hg hc
    refine ⟨_,⟨hf,trivial⟩,?_⟩
    rw [he,hv',hm,hA,hB]
    ext i
    fin_cases i <;> simp [chart]
  | location k =>
    have he : ∀ᶠ u in 𝓝 (0 : V), 0 < 1 + u 1 - 4 * (u 0 - -k)^2 * u 3 :=
      (show Continuous (fun u : V ↦ 1 + u 1 - 4 * (u 0 - -k)^2 * u 3)
        by fun_prop).continuousAt.eventually (lt_mem_nhds (by simp))
    filter_upwards [hv,he] with u hv he hb
    obtain ⟨a,b,d,g,ha,hd,hg,hc,hv',hm,hA,hB⟩ :=
      held_mu_small_root_onto (u 0) _ _ (-k) hv hb he.le
    obtain ⟨hf,he⟩ := recover (-k) ha hd hg hc
    refine ⟨_,⟨hf,rfl⟩,?_⟩
    rw [he,hv',hm,hA,hB]
    simp [chart]
  | both k =>
    filter_upwards [hv] with u hv hb
    obtain ⟨a,d,g,ha,hd,hg,hc,hv',hm,hA,hB⟩ := held_both_onto k (-k) _ _ hv hb
    obtain ⟨hf,he⟩ := recover (-k) ha hd hg hc
    refine ⟨_,⟨hf,rfl,rfl⟩,?_⟩
    rw [he,hv',hm,hA,hB]
    simp [chart,sub_eq_add_neg,add_comm]

private theorem smallRoot_eq {a D v b : ℝ} (hv : 0 < v)
    (he : D * (a ^ 2 + b) = sqrt v * a) (hd : 0 < sqrt v - 2 * D * a) :
    smallRoot D v b = a := by
  have hs : sqrt (v-4*D^2*b) = sqrt v - 2*D*a := by
    have he' : v-4*D^2*b = (sqrt v - 2*D*a)^2 := by
      linear_combination -4*D*he - sq_sqrt hv.le
    rw [he', sqrt_sq hd.le]
  unfold smallRoot
  rw [hs,div_eq_iff (add_pos (sqrt_pos.mpr hv) hd).ne']
  linear_combination 2*he

private noncomputable def back (m : Mask) (u : V) : V :=
  match m with
  | .free => u
  | .location k => WithLp.toLp 2 ![u 0,u 1,k*u 3,u 3]
  | .both k => WithLp.toLp 2 ![k*u 1-k^3*u 3,u 1,k*u 3,u 3]

private theorem back_bound (m : Mask) :
    ∃ L > (0 : ℝ), ∀ᶠ u in 𝓝 (0 : V), ‖back m u‖ ≤ L * ‖u‖ := by
  have hc (i : Fin 4) : ContDiffAt ℝ 1 (fun u : V ↦ u i) 0 := contDiffAt_piLp_apply 2
  have hf : ContDiffAt ℝ 1 (back m) 0 := by
    apply contDiffAt_piLp' 2
    intro i
    cases m <;> fin_cases i <;> first
      | exact hc 0
      | exact hc 1
      | exact hc 2
      | exact hc 3
      | exact contDiffAt_const.mul (hc 3)
      | exact (contDiffAt_const.mul (hc 1)).sub (contDiffAt_const.mul (hc 3))
  have hz : back m 0 = 0 := by
    ext i
    cases m <;> fin_cases i <;> simp [back]
  obtain ⟨L,hL,hb⟩ := (hf.differentiableAt one_ne_zero).isBigO_sub.exists_pos
  exact ⟨L,hL,by simpa only [hz,sub_zero] using hb.bound⟩

private theorem coord_relations {p : Param} {u : V} (hp : p ∈ feasible) (hu : coords p = u) :
    0 < u 3 ∧ 0 < 1 + u 1 ∧
    (u 0 - p.2.2.2)*((u 2)^2+u 3) = sqrt (1+u 1)*u 2 ∧
    u 2 = p.2.1*sqrt (1+u 1)*u 3 ∧
    (u 0 - p.2.2.2)*(1+p.2.1^2*(1+u 1)*u 3) = p.2.1*(1+u 1) := by
  subst u
  obtain ⟨a,b,d,μ⟩ := p
  obtain ⟨hd,hb⟩ : 0 < d ∧ |b| < a := hp
  have ha := (abs_nonneg b).trans_lt hb
  have hs : 0 < a^2-b^2 := by
    rw [sub_pos,← sq_abs b]
    exact (sq_lt_sq₀ (abs_nonneg b) ha.le).mpr hb
  have hg := sqrt_pos.mpr hs
  have he : a^2 = b^2 + (sqrt (a^2-b^2))^2 := by rw [sq_sqrt hs.le]; ring
  simp only [coords, Matrix.cons_val, Matrix.cons_val_one, Matrix.cons_val_zero, add_sub_cancel]
  exact ⟨B_pos ha hd hg,by unfold variance; positivity,
    held_location_relation ha hd hg he,held_tilt_relation ha hd hg,
    doubly_held_relation ha hd hg he⟩

theorem straighten (m : Mask) : ∃ L > (0 : ℝ), ∀ᶠ u in 𝓝 (0 : V),
    ∀ p ∈ trials m, coords p = u → ∃ v ∈ cone m, chart m v = u ∧ ‖v‖ ≤ L * ‖u‖ := by
  obtain ⟨L,hL,hl⟩ := back_bound m
  refine ⟨L,hL,?_⟩
  cases m with
  | free =>
    filter_upwards [hl] with u hl p hp hu
    exact ⟨u,⟨trivial,(coord_relations hp.1 hu).1.le⟩,rfl,hl⟩
  | location k =>
    have he : ∀ᶠ u in 𝓝 (0 : V), 0 < sqrt (1+u 1) - 2*(u 0+k)*u 2 :=
      (show Continuous (fun u : V ↦ sqrt (1+u 1) - 2*(u 0+k)*u 2)
        by fun_prop).continuousAt.eventually (lt_mem_nhds (by simp))
    filter_upwards [hl,he] with u hl he p hp hu
    obtain ⟨hb,hv,hm,_⟩ := coord_relations hp.1 hu
    have hk : p.2.2.2 = -k := hp.2
    rw [hk,sub_neg_eq_add] at hm
    refine ⟨back (.location k) u,⟨rfl,hb.le⟩,?_,hl⟩
    ext i
    fin_cases i <;> first | rfl | exact smallRoot_eq hv hm he
  | both k =>
    filter_upwards [hl] with u hl p hp hu
    obtain ⟨hb,hv,_,hA,hm⟩ := coord_relations hp.1 hu
    obtain ⟨hμ,hk⟩ : p.2.2.2 = -k ∧ p.2.1 = k := hp.2
    rw [hk] at hA
    rw [hμ,sub_neg_eq_add,hk] at hm
    have hm' : k*(1+u 1)/(1+k^2*(1+u 1)*u 3)-k = u 0 := by
      rw [sub_eq_iff_eq_add,div_eq_iff (by positivity)]
      exact hm.symm
    refine ⟨back (.both k) u,⟨⟨rfl,rfl⟩,hb.le⟩,?_,hl⟩
    ext i
    fin_cases i <;> first | rfl | exact hm' | exact hA.symm

end Asymptotics.NIGNormalFit
