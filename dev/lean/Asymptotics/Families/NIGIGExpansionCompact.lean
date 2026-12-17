module

public import Asymptotics.Families.NIGContinuationJet
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform cubic bound for a compact family of scalar paths

Joint smoothness near the compact set of starting points gives a common
interval and a uniform third derivative bound on each path. The Taylor
coefficients can then be supplied by the existing scalar jets.

## Deviations

Only nonnegative scalar increments are needed. Smoothness is assumed
in an open neighborhood, including on the negative side at zero.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGIGExpansion
open NIGContinuationJet

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

private theorem partial_diff {n : ℕ} {F : E → ℝ → ℝ} {p : E × ℝ}
    (h : ContDiffAt ℝ (n + 1) (Function.uncurry F) p) :
    ContDiffAt ℝ n (fun q : E × ℝ ↦ deriv (F q.1) q.2) p := by
  let G (q : E × ℝ) := F q.1
  have hg : ContDiffAt ℝ (n + 1) (Function.uncurry G) (p,p.2) :=
    h.comp (p,p.2) (f := fun y : (E × ℝ) × ℝ ↦ (y.1.1,y.2)) (by fun_prop)
  exact (hg.fderiv (g := Prod.snd) contDiffAt_snd le_rfl).clm_apply contDiffAt_const

private theorem third_cont {F : E → ℝ → ℝ} {p : E × ℝ}
    (h : ContDiffAt ℝ 3 (Function.uncurry F) p) :
    ContinuousAt (fun q : E × ℝ ↦ iteratedDeriv 3 (F q.1) q.2) p := by
  have h₁ := partial_diff (n := 2) h
  have h₂ := partial_diff (n := 1) (F := fun z ↦ deriv (F z)) h₁
  have h₃ := partial_diff (n := 0) (F := fun z ↦ deriv (deriv (F z))) h₂
  simpa only [iteratedDeriv_succ,iteratedDeriv_zero] using h₃.continuousAt

theorem compact_cubic {K : Set E} (hK : IsCompact K) {F : E → ℝ → ℝ}
    (hs : ∀ z ∈ K, ContDiffAt ℝ 3 (Function.uncurry F) (z, 0)) :
    ∃ ε > 0, ∃ C > 0, ∀ z ∈ K, ∀ k ∈ Icc (0 : ℝ) ε, ∀ A B D : ℝ,
      Jet (F z) A B D → |F z k - A - B*k - D/2*k^2| ≤ C*k^3 := by
  let U := {p : E × ℝ | ContDiffAt ℝ 3 (Function.uncurry F) p}
  have ho : IsOpen U := isOpen_iff_mem_nhds.mpr fun _ hp ↦
    ContDiffAt.eventually hp (by norm_num)
  obtain ⟨u,v,_,hv,hku,hv0,hsub⟩ := generalized_tube_lemma hK
    (isCompact_singleton (x := (0:ℝ))) ho (by
      rintro ⟨z,k⟩ ⟨hz,hk⟩
      change k = 0 at hk
      subst k
      exact hs z hz)
  obtain ⟨δ,hδ,hinc⟩ := Metric.mem_nhds_iff.mp (hv.mem_nhds (hv0 rfl))
  let ε := δ / 2
  have hε : 0 < ε := by positivity
  have hu (z) (hz : z ∈ K) (k) (hk : k ∈ Icc 0 ε) :
      ContDiffAt ℝ 3 (Function.uncurry F) (z,k) := by
    refine hsub ⟨hku hz,hinc ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_nonneg hk.1]
    exact hk.2.trans_lt (half_lt_self hδ)
  obtain ⟨M,hM⟩ := (hK.prod isCompact_Icc).exists_bound_of_continuousOn
    (f := fun p : E × ℝ ↦ iteratedDeriv 3 (F p.1) p.2)
    (s := K ×ˢ Icc 0 ε) (fun p hp ↦ (third_cont (hu p.1 hp.1 p.2 hp.2)).continuousWithinAt)
  refine ⟨ε,hε,|M|+1,by positivity,?_⟩
  intro z hz k hk A B D hj
  have hf (y) (hy : y ∈ Icc 0 ε) : ContDiffAt ℝ 3 (F z) y :=
    (hu z hz y hy).comp y (f := fun t ↦ (z,t)) (by fun_prop)
  have hw {m : ℕ} (hm : m ≤ 3) (y) (hy : y ∈ Icc 0 ε) :
      iteratedDerivWithin m (F z) (Icc 0 ε) y = iteratedDeriv m (F z) y :=
    iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc hε)
      ((hf y hy).of_le (by exact_mod_cast hm)) hy
  have ht := taylor_mean_remainder_bound (n:=2) (f:=F z) (C:=M)
    (fun y hy ↦ (hf y hy).contDiffWithinAt) hk (fun y hy ↦ by
      rw [hw (by decide) y hy]
      exact hM (z,y) ⟨hz,hy⟩)
  rw [taylorWithinEval_succ _ 1, taylorWithinEval_succ _ 0, taylor_within_zero_eval,
      hw (m:=1) (by decide) 0 ⟨le_rfl,hε.le⟩,hw (m:=2) (by decide) 0 ⟨le_rfl,hε.le⟩] at ht
  norm_num [iteratedDeriv_succ,iteratedDeriv_zero,hj.value,hj.first.deriv,hj.second.deriv,
    Real.norm_eq_abs] at ht
  convert ht.trans (show M*k^3/2 ≤ (|M|+1)*k^3 by
    have := pow_nonneg hk.1 3
    nlinarith [mul_le_mul_of_nonneg_right (le_abs_self M) this, mul_nonneg (abs_nonneg M) this])
    using 2
  ring

/-- Change the scalar step and remove an affine term. -/
theorem rescale {f : ℝ → ℝ} {A B D : ℝ} (hj : Jet f A B D) (v L M : ℝ) :
    Jet (fun k ↦ v * (f (v^2*k) + L + M*k))
      (v*(A+L)) (v*(B*v^2+M)) (v*(D*v^4)) := by
  have hk (k : ℝ) := (hasDerivAt_id' k).const_mul (v^2)
  have hs : Tendsto (fun k ↦ v^2*k) (𝓝 (0:ℝ)) (𝓝 0) := by
    simpa using (hk 0).continuousAt.tendsto
  have hc : Jet (fun k ↦ f (v^2*k)) A (B*v^2) (D*v^4) := by
    refine ⟨by rw [mul_zero,hj.value],?_,?_,?_⟩
    · have h : HasDerivAt f B (v^2 * 0) := by simpa using hj.first
      simpa only [mul_one] using! h.comp 0 (hk 0)
    · have h : HasDerivAt (deriv f) D (v^2 * 0) := by simpa using hj.second
      have he : HasDerivAt (fun k ↦ deriv f (v^2*k)*v^2) (D*v^4) 0 := by
        rw [show D*v^4 = D * (v^2 * 1) * v^2 by ring]
        exact (h.comp 0 (hk 0)).mul_const (v^2)
      apply he.congr_of_eventuallyEq
      filter_upwards [hs.eventually hj.near] with k hk'
      simpa only [mul_one] using! (hk'.hasDerivAt.comp k (hk k)).deriv
    · filter_upwards [hs.eventually hj.near] with k hk'
      exact hk'.comp k (hk k).differentiableAt
  convert NIGContinuationJet.mul (const v)
    (NIGContinuationJet.add (NIGContinuationJet.add hc (const L))
      (NIGContinuationJet.mul (const M) identity)) using 1 <;> ring

theorem jet_congr {f g : ℝ → ℝ} {A B D : ℝ} (hj : Jet f A B D)
    (hg : g =ᶠ[𝓝 0] f) : Jet g A B D := by
  refine ⟨hg.eq_of_nhds.trans hj.value, hj.first.congr_of_eventuallyEq hg,
    hj.second.congr_of_eventuallyEq hg.deriv, ?_⟩
  filter_upwards [hg.eventuallyEq_nhds,hj.near] with k he hk
  exact hk.congr_of_eventuallyEq he

end Asymptotics.NIGIGExpansion
