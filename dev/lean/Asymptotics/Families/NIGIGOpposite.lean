module

public import Asymptotics.Families.NIGIGClose
public import Asymptotics.Families.NIGIGGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Excluding inverse Gaussian winners in the opposite orientation

A supported reflected IG trial can be approached by ordinary finite
parameters with negative tilt. If it dominates the whole finite family,
the approximating path eventually consists of negative-tilt near fits.

## Deviations

This deterministic exclusion requires nonnegative tilt for every finite
near fit. The opposite face here has strictly positive rate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse

namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify NIGIGOrientation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

theorem no_opposite (s : IIDSample P (law h t)) {n : ℕ} (hn : 0 < n) {ω : Ω}
    (he : ∀ p, Close s n ω p → 0 ≤ p.2.1) {H T u : ℝ} (hH : 0 < H) (hT : 0 < T)
    (hx : ∀ i < n, s.obs i ω < u)
    (hb : ∀ p ∈ feasible, sampleLogLikelihood s nigLog n ω p ≤
      ∑ i ∈ Finset.range n, log (igDensity H T (u - s.obs i ω))) : False := by
  let q (a : ℝ) : Param := (a,a-T,sqrt (H/a),0)
  let L := ∑ i ∈ Finset.range n, log (igDensity H T (u - s.obs i ω))
  have hr : (-1 : ℝ) = 1 ∨ (-1 : ℝ) = -1 := Or.inr rfl
  have hl : Tendsto (fun a ↦ sampleLogLikelihood s nigLog n ω (restore (-1) u (q a)))
      atTop (𝓝 L) := by
    apply tendsto_finsetSum
    intro i hi
    have hp := (side_pos_iff (t := T) hH).mpr (sub_pos.mpr (hx i (Finset.mem_range.mp hi)))
    simp only [← log_eq hr u (s.obs i ω),orient_restore hr,neg_one_mul,neg_sub]
    simpa only [nigLog,observationDensity,q,sub_zero,Function.comp_def] using
      (Real.continuousAt_log hp.ne').tendsto.comp (ig_face_path hH hT (u-s.obs i ω)).2
  obtain ⟨a,⟨ha,hat⟩,hg⟩ := (((ig_face_path hH hT 0).1.and (eventually_gt_atTop T)).and
    (hl.eventually (lt_mem_nhds (sub_lt_self L
      (show 0 < (n : ℝ)⁻¹ / 2 by positivity))))).exists
  have hf : restore (-1) u (q a) ∈ feasible := by
    rw [← feasible_iff hr u,orient_restore hr]
    exact ha
  have hn := he _ ⟨hf,fun p hp ↦ (hb p hp).trans (sub_lt_iff_lt_add.mp hg).le⟩
  exact (not_le_of_gt (neg_neg_of_pos (sub_pos.mpr hat))) (by simpa [restore,q] using hn)

end Asymptotics.NIGIGApprox
