module

public import UnivariateML.Family.NIG3Counterexample
public import UnivariateML.Family.NIG3Identification
public import UnivariateML.Family.NIG3UniqueAE
public import UnivariateML.Generic.NIG3BesselAnalytic

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-! The fixed-count almost-everywhere uniqueness and explicit global
nonuniqueness assertions for the all-free NIG family. The null-set proof
uses analytic incidence and compact-envelope Rademacher. -/

@[expose] public section

namespace UnivariateML.NIG3Uniqueness

open Set Filter MeasureTheory Real
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIGExponent
open UnivariateML.NIGBessel UnivariateML.NIG3BesselAnalytic UnivariateML.NIG3UniqueAE
open UnivariateML.NIG3Identification UnivariateML.NIG3Counterexample UnivariateML.NIG3Reflection

noncomputable section

private theorem sqrt_analyticAt {x : ℝ} (hx : 0 < x) : AnalyticAt ℝ sqrt x := by
  have h := ((analyticAt_log hx).fun_mul (analyticAt_const (v := (1/2:ℝ)))).rexp'
  apply h.congr
  filter_upwards [Ioi_mem_nhds hx] with t ht
  rw [sqrt_eq_rpow, rpow_def_of_pos ht]

/-- The scalar NIG log density is jointly analytic on the open feasible chart. -/
theorem logKernel_analytic : AnalyticOnNhd ℝ logKernel chart := by
  intro v hv
  have hf : coords v.1 ∈ feasible := hv
  have hd : 0 < v.1 2 := hf.1
  have hb : |v.1 1| < v.1 0 := hf.2
  have ha : 0 < v.1 0 := (abs_nonneg _).trans_lt hb
  have hg : 0 < (v.1 0)^2-(v.1 1)^2 := by
    have h := (sq_lt_sq₀ (abs_nonneg _) ha.le).2 hb
    simpa only [sq_abs,sub_pos] using h
  have hc (i : Fin 4) : AnalyticAt ℝ (fun z : (Fin 4 → ℝ) × ℝ ↦ z.1 i) v :=
    ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 4 ↦ ℝ) i).comp
      (ContinuousLinearMap.fst ℝ (Fin 4 → ℝ) ℝ)).analyticAt v
  have hy : AnalyticAt ℝ (fun z : (Fin 4 → ℝ) × ℝ ↦ z.2-z.1 3) v :=
    analyticAt_snd.fun_sub (hc 3)
  have hQ : AnalyticAt ℝ (fun z : (Fin 4 → ℝ) × ℝ ↦ q (z.1 2) (z.2-z.1 3)) v :=
    (sqrt_analyticAt (by positivity : 0 < (v.1 2)^2+(v.2-v.1 3)^2)).fun_comp (x := v)
      (((hc 2).fun_pow 2).fun_add (hy.fun_pow 2))
  have hQp : 0 < q (v.1 2) (v.2-v.1 3) := by unfold q; positivity
  have hS := (scaled_analyticAt (mul_pos ha hQp)).fun_comp (x := v) ((hc 0).fun_mul hQ)
  have hP := ((hc 2).fun_mul hS).fun_div (analyticAt_const.fun_mul (hQ.fun_pow 2))
    (show π*(q (v.1 2) (v.2-v.1 3))^2 ≠ 0 by positivity)
  have hG := (sqrt_analyticAt hg).fun_comp (x := v) (((hc 0).fun_pow 2).fun_sub ((hc 1).fun_pow 2))
  have hE := (((hc 0).fun_mul hQ).fun_sub ((hc 1).fun_mul hy)).fun_sub ((hc 2).fun_mul hG)
  have hh : AnalyticAt ℝ (fun z : (Fin 4 → ℝ) × ℝ ↦
      density (z.1 0) (z.1 1) (z.1 2) (z.2-z.1 3)) v := hP.fun_mul hE.fun_neg.rexp'
  have hs := zero_lt_one.trans_le (scaled_small_bounds (show 0 ≤ v.1 0*q (v.1 2) (v.2-v.1 3)
    by positivity)).1
  have hpos : 0 < density (v.1 0) (v.1 1) (v.1 2) (v.2-v.1 3) := by
    unfold density prefactor
    positivity
  unfold logKernel
  exact (analyticAt_log hpos).fun_comp (x := v) hh

private theorem score_hasDerivAt {a : Fin 4 → ℝ} (ha : coords a ∈ feasible) (t : ℝ) :
    HasDerivAt (fun x ↦ logKernel (a,x)) (AE5Weighted.score logKernel a t) t :=
  (logKernel_analytic (a,t) ha).differentiableAt.hasFDerivAt.comp_hasDerivAt t
    ((hasDerivAt_const t a).prodMk (hasDerivAt_id t))

/-- Two distinct feasible parameter points have different spatial score functions. -/
theorem sample_score_identifies {a b : Fin 4 → ℝ} (ha : coords a ∈ feasible)
    (hb : coords b ∈ feasible) (hne : a ≠ b) :
    ∃ t, AE5Weighted.score logKernel a t ≠ AE5Weighted.score logKernel b t := by
  by_contra! he
  let f (t : ℝ) := logKernel (a,t)-logKernel (b,t)
  have hder (t : ℝ) : HasDerivAt f 0 t := by
    have h := (score_hasDerivAt ha t).sub (score_hasDerivAt hb t)
    rw [he t,sub_self] at h
    convert h using 1
  have hc : EqOn f (fun _ ↦ f 0) univ :=
    isOpen_univ.eqOn_of_deriv_eq isPreconnected_univ
      (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt)
      (differentiableOn_const _) (fun t _ ↦ by rw [(hder t).deriv,deriv_const])
      (mem_univ (0:ℝ)) rfl
  have H : coords a = coords b := eq_of_constant_log_density_difference ha hb
    (fun t ↦ hc (mem_univ t))
  apply hne
  funext i
  fin_cases i
  · exact congrArg (fun p : Param ↦ p.1) H
  · exact congrArg (fun p : Param ↦ p.2.1) H
  · exact congrArg (fun p : Param ↦ p.2.2.1) H
  · exact congrArg (fun p : Param ↦ p.2.2.2) H

/-- On each fixed positive-count stratum with at least nine distinct levels,
the full set of attained all-free NIG maximizers is almost surely a singleton. -/
theorem ae_weighted_unique {k : ℕ} (hk : 9 ≤ k) (w : Fin k → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
      q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q :=
  ae_weighted_unique_of_analytic_identification hk w hw logKernel_analytic
    (fun _ _ ha hb hne ↦ sample_score_identifies ha hb hne)

/-- For a jointly absolutely continuous sample of size at least nine,
any two feasible all-free global maximizers coincide almost surely. -/
theorem ae_joint_unique {n : ℕ} (hn : 9 ≤ n) {ν : Measure (Fin n → ℝ)} (hν : ν ≪ volume) :
    ∀ᵐ x : Fin n → ℝ ∂ν, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (joint x) feasible p →
      q ∈ feasible → IsMaxOn (joint x) feasible q → p = q := by
  have h := (ae_weighted_unique hn (fun _ ↦ 1) (fun _ ↦ Nat.one_pos)).filter_mono hν.ae_le
  filter_upwards [h] with x hx
  have he : weightedJoint (fun _ ↦ 1) x = joint x := by
    funext p
    simp [weightedJoint,joint,likelihood]
  rwa [he] at hx

/-- Almost-everywhere uniqueness when attained, together with two distinct
reflected global maximizers on the explicit 2002-observation sample. -/
theorem all_free_uniqueness :
    (∀ (k : ℕ), 9 ≤ k → ∀ (w : Fin k → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
        p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
        q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q) ∧
    (Function.Injective symmetricSample ∧
      ∃ p ∈ feasible, IsMaxOn (joint symmetricSample) feasible p ∧
        reflect p ≠ p ∧ reflect p ∈ feasible ∧ IsMaxOn (joint symmetricSample) feasible (reflect p)) :=
  ⟨fun _ ↦ ae_weighted_unique, symmetricSample_reflected_global_maximizers⟩

end
end UnivariateML.NIG3Uniqueness
end
