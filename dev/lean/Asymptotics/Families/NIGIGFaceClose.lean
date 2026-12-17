module

public import Asymptotics.Families.NIGIGClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Passing the finite near-fit bound to the inverse Gaussian face

An inverse Gaussian trial dominating the finite family can be approached
by finite near-maximizers at fixed sample size. Their chart coordinates
converge to those of the trial, so a common radius bound on near fits
also applies to every such face winner.

## Deviations

This deterministic transfer assumes a supported face trial at a
strictly positive rate, in the right orientation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse

namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify NIGSecondIGTrace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem face_close {h t H T u ε : ℝ} (s : IIDSample P (law h t))
    {n : ℕ} (hn : 0 < n) {ω : Ω} (hH : 0 < H) (hT : 0 < T)
    (hx : ∀ i < n, u < s.obs i ω)
    (hb : ∀ p ∈ feasible, sampleLogLikelihood s nigLog n ω p ≤
      ∑ i ∈ Finset.range n, log (igDensity H T (s.obs i ω - u)))
    (he : ∀ p, Close s n ω p → 0 ≤ p.2.1 ∧
      ‖√(n : ℝ) • shift h t (chart p) - projected s n ω‖ < ε) :
    ‖√(n : ℝ) • shift h t (H,T,u,0) - projected s n ω‖ ≤ ε := by
  let q (a : ℝ) : Param := (a,a-T,sqrt (H/a),u)
  let L := ∑ i ∈ Finset.range n, log (igDensity H T (s.obs i ω - u))
  have hl : Tendsto (fun a ↦ sampleLogLikelihood s nigLog n ω (q a)) atTop (𝓝 L) := by
    apply tendsto_finsetSum
    intro i hi
    have hp := (side_pos_iff (t := T) hH).mpr (sub_pos.mpr (hx i (Finset.mem_range.mp hi)))
    exact (Real.continuousAt_log hp.ne').tendsto.comp (ig_face_path hH hT (s.obs i ω-u)).2
  have hc : Tendsto (fun a ↦ chart (q a)) atTop (𝓝 (H,T,u,0)) := by
    have hu : Tendsto (fun a : ℝ ↦ (H,T,u,a⁻¹)) atTop (𝓝 (H,T,u,0)) :=
      tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds
        (tendsto_const_nhds.prodMk_nhds tendsto_inv_atTop_zero))
    apply hu.congr'
    filter_upwards [eventually_gt_atTop T] with a ha
    have ha' := hT.trans ha
    simp only [chart,q,sq_sqrt (div_nonneg hH.le ha'.le),mul_div_cancel₀ H ha'.ne',
      abs_of_pos (sub_pos.mpr ha),sub_sub_cancel]
  have hs := ((shift_continuous h t).continuousAt.tendsto.comp hc).const_smul (√(n : ℝ))
  apply le_of_tendsto (hs.sub_const (projected s n ω)).norm
  filter_upwards [(ig_face_path hH hT 0).1,hl.eventually
    (lt_mem_nhds (sub_lt_self L (show 0 < (n : ℝ)⁻¹ / 2 by positivity)))] with a ha hg
  exact (he (q a) ⟨ha,fun p hp ↦ (hb p hp).trans (sub_lt_iff_lt_add.mp hg).le⟩).2.le

end Asymptotics.NIGIGApprox
