module

public import Asymptotics.Families.HalfTMinSelect
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Comparing half-Student fits along nuisance segments

The location is fixed along the segment, so only the log-scale and
reciprocal-df scores enter the change in log likelihood. Differentiating
within the closed Student domain covers segments lying entirely on the
Gaussian or Cauchy face as well as segments leaving a face.

## Deviations

This deterministic comparison is for the bulk objective. The sample
support test is unchanged along the segment and is not needed here.
-/

@[expose] public section

open Set Real Filter Topology RealInnerProductSpace
open ContinuousLinearMap

namespace Asymptotics.SkewTHalfSegment
open Face.StudentT HalfTMin

local notation "V" => EuclideanSpace ℝ (Fin 3)

variable {p a : V}

theorem mem_domain (hp : p ∈ domain) (ha : a ∈ domain) {u : ℝ}
    (hu : u ∈ Icc (0 : ℝ) 1) : p + u • (a-p) ∈ domain := by
  rw [show p + u • (a-p) = (1-u) • p + u • a by
    rw [sub_smul, one_smul, smul_sub]
    abel]
  exact domain_convex hp ha (sub_nonneg.mpr hu.2) hu.1 (sub_add_cancel _ _)

theorem line_deriv (n : ℕ) (x : ℕ → ℝ) (hp : p ∈ domain) (ha : a ∈ domain)
    (he : a 0 = p 0) {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    let w := p + u • (a-p)
    HasDerivWithinAt (fun v : ℝ ↦ objective n x (p + v • (a-p)))
      (gradSum n x w 1 * (a 1-p 1) + gradSum n x w 2 * (a 2-p 2)) (Icc 0 1) u := by
  let w := p + u • (a-p)
  have hline : HasDerivWithinAt (fun v : ℝ ↦ p + v • (a-p)) (a-p) (Icc 0 1) u := by
    apply HasDerivAt.hasDerivWithinAt
    simpa using ((hasDerivAt_id' u).smul_const (a-p)).const_add p
  have hobs (j : ℕ) : HasDerivWithinAt
      (fun v : ℝ ↦ logDensity (x j) (p + v • (a-p)))
      (gradientCoord (x j) w 1 * (a 1-p 1) + gradientCoord (x j) w 2 * (a 2-p 2))
      (Icc 0 1) u := by
    have h := (logDensity_gradient_within (x j) (mem_domain hp ha hu)).comp_hasDerivWithinAt
      u hline (fun _ h ↦ mem_domain hp ha h)
    simpa only [Function.comp_def, add_apply, smul_apply, smul_eq_mul, coordCLM,
      innerSL_apply_apply, axis_inner, Fin.sum_univ_three, PiLp.sub_apply, he, sub_self,
      mul_zero, zero_add, w] using h
  simpa only [objective, gradSum, Finset.sum_add_distrib, ← Finset.sum_mul, w] using
    HasDerivWithinAt.fun_sum (u := Finset.range n) (fun j _ ↦ hobs j)

/-- A common intermediate point for the two empirical scores. -/
theorem increment (n : ℕ) (x : ℕ → ℝ) (hp : p ∈ domain) (ha : a ∈ domain)
    (he : a 0 = p 0) {s : ℝ} (hs : s ∈ Ioc (0 : ℝ) 1) :
    ∃ u ∈ Ioo (0 : ℝ) s, let w := p + u • (a-p)
      objective n x (p + s • (a-p)) - objective n x p =
        s * (gradSum n x w 1 * (a 1-p 1) + gradSum n x w 2 * (a 2-p 2)) := by
  let F (v : ℝ) := objective n x (p + v • (a-p))
  let G (v : ℝ) :=
    gradSum n x (p + v • (a-p)) 1 * (a 1-p 1) +
      gradSum n x (p + v • (a-p)) 2 * (a 2-p 2)
  have hd (v : ℝ) (hv : v ∈ Icc (0 : ℝ) s) :
      HasDerivWithinAt F (G v) (Icc 0 s) v :=
    (line_deriv n x hp ha he ⟨hv.1, hv.2.trans hs.2⟩).mono (Icc_subset_Icc_right hs.2)
  obtain ⟨u, hu, h⟩ := exists_hasDerivAt_eq_slope F G hs.1
    (fun v hv ↦ (hd v hv).continuousWithinAt)
    (fun v hv ↦ (hd v (Ioo_subset_Icc_self hv)).hasDerivAt (Icc_mem_nhds hv.1 hv.2))
  refine ⟨u, hu, ?_⟩
  rw [sub_zero, eq_div_iff hs.1.ne', mul_comm] at h
  simpa only [F, G, zero_smul, add_zero] using h.symm

theorem segment (n : ℕ) (x : ℕ → ℝ) (hp : p ∈ domain) (ha : a ∈ domain)
    (he : a 0 = p 0) :
    ∃ u ∈ Icc (0 : ℝ) (1/2), let w := p + u • (a-p)
      objective n x (p + (1/2 : ℝ) • (a-p)) - objective n x p =
        (1/2 : ℝ) * (gradSum n x w 1 * (a 1-p 1) + gradSum n x w 2 * (a 2-p 2)) := by
  obtain ⟨u, hu, h⟩ := increment n x hp ha he (show (1/2 : ℝ) ∈ Ioc 0 1 by norm_num)
  exact ⟨u, Ioo_subset_Icc_self hu, h⟩

end Asymptotics.SkewTHalfSegment
