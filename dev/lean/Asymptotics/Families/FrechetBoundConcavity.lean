module

public import Asymptotics.Families.FrechetMajorantExpansion
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-!
# Strict concavity of the Fréchet upper likelihood

Along a segment of the ambient ball the second derivative of the upper
log likelihood is a sum of the directional Hessians used in the curvature
law of large numbers. Negativity in every nonzero direction gives strict
concavity, including on slices that meet the shape bound.

## Deviations

This deterministic result concerns the smooth majorant, with observations
strictly above the true threshold. Equality with the original likelihood
near the optimizer requires a separate clearance argument.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem continuousOn_VUpper {p : V} (hp : p ∈ vectorAmbient) {x : ℝ} (hx : p 1 < x) :
    ContinuousOn (VUpper p x) vectorAmbient := by
  intro q hq
  have hc := upperLog_contDiffAt (physicalV_positive.mpr hp) (x := x) hx (p := physicalV q)
    hq.1 hq.2
  exact (hc.continuousAt.comp (x := q) continuous_physicalV.continuousAt).continuousWithinAt

theorem continuousOn_sample_VUpper {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) {n : ℕ} (w : Ω)
    (hobs : ∀ i ∈ Finset.range n, p 1 < s.obs i w) :
    ContinuousOn (sampleLogLikelihood s (VUpper p) n w) vectorAmbient := by
  unfold sampleLogLikelihood
  exact continuousOn_finsetSum _ fun i hi ↦ continuousOn_VUpper hp (hobs i hi)

/-- The directional curvature condition on the entire ball gives strict
concavity there without any condition on the maximizer. -/
theorem strictConcave_VUpper {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) {r : ℝ}
    (hsub : Metric.closedBall p r ⊆ vectorAmbient) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hobs : ∀ i ∈ Finset.range n, p 1 < s.obs i w)
    (hneg : ∀ q ∈ Metric.closedBall p r, ∀ h : V, h ≠ 0 →
      empiricalMean s (fun x ↦ VH p x q h) n w < 0) :
    StrictConcaveOn ℝ (Metric.closedBall p r) (sampleLogLikelihood s (VUpper p) n w) := by
  have hK := convex_closedBall p r
  refine ⟨hK, ?_⟩
  intro x hx y hy hxy a b ha hb hab
  let h := y - x
  have hh : h ≠ 0 := sub_ne_zero.mpr hxy.symm
  let q := fun t : ℝ ↦ x + t • h
  have hq (t : ℝ) : q t = (1-t) • x + t • y := by
    unfold q h
    module
  have hqK (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : q t ∈ Metric.closedBall p r := by
    rw [hq]
    exact hK hx hy (sub_nonneg.mpr ht.2) ht.1 (by ring)
  let f := fun t ↦ sampleLogLikelihood s (VUpper p) n w (q t)
  let g := fun t ↦ ∑ i ∈ Finset.range n,
    majorantScoreD (physicalV p) (s.obs i w) (physicalV (q t)) (physicalV h)
  let H := fun t ↦ ∑ i ∈ Finset.range n, VH p (s.obs i w) (q t) h
  have hf (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt f (g t) t := by
    have ht' := hsub (hqK t ht)
    unfold f g sampleLogLikelihood
    exact HasDerivAt.fun_sum (u := Finset.range n) fun i hi ↦
      upperLog_line_deriv (physicalV_positive.mpr hp) (hobs i hi)
        (physicalV x) (physicalV h) t ht'.1 ht'.2
  have hg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt g (H t) t := by
    have ht' := hsub (hqK t ht)
    unfold g H
    apply HasDerivAt.fun_sum
    intro i hi
    rw [VH, ite_eq_left (hobs i hi)]
    exact majorantScoreD_line_deriv (physicalV_positive.mpr hp) (hobs i hi)
      (physicalV x) (physicalV h) t ht'.1 ht'.2
  have hF : StrictConcaveOn ℝ (Icc (0 : ℝ) 1) f := by
    apply strictConcaveOn_of_deriv2_neg (convex_Icc _ _)
    · exact fun t ht ↦ (hf t ht).continuousAt.continuousWithinAt
    intro t ht
    have he : deriv f =ᶠ[𝓝 t] g := by
      filter_upwards [mem_interior_iff_mem_nhds.mp ht] with u hu
      exact (hf u hu).deriv
    have ht' := interior_subset ht
    change deriv (deriv f) t < 0
    rw [he.deriv_eq, (hg t ht').deriv]
    by_contra! hH
    have hN : 0 ≤ (n : ℝ)⁻¹ := (inv_pos.mpr (Nat.cast_pos.mpr hn)).le
    exact (hneg _ (hqK t ht') h hh).not_ge (mul_nonneg hN hH)
  have hc := hF.2 (show (0 : ℝ) ∈ Icc 0 1 by norm_num) (show (1 : ℝ) ∈ Icc 0 1 by norm_num)
    (by norm_num : (0 : ℝ) ≠ 1) ha hb hab
  have h0 : q 0 = x := by simp [q]
  have h1 : q 1 = y := by simp [q, h]
  have hbt : q b = a • x + b • y := by rw [hq, show 1-b = a by linarith]
  simpa only [smul_eq_mul, mul_zero, zero_add, mul_one, f, h0, h1, hbt] using hc

end Asymptotics.Frechet

end
