module

public import Asymptotics.Families.NIGLevyEvents
public import Asymptotics.Families.NIGLevyBase
public import Asymptotics.Families.NIGIGOpposite
public import Asymptotics.Families.NIGIGFaceClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Inverse Gaussian winners inherit localization at Lévy truth

Any supported positive-rate IG witness dominating the finite likelihood
can be approached with the same threshold along a finite path. The tilt
of this path has the sign of the IG witness for large shape parameters.

## Deviations

The data are oriented distances from the true threshold. Uniform
localization and nonnegative tilt of all near-maximizers are hypotheses.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse
namespace Asymptotics.NIGLevySelect
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify NIGSecondIGTrace
open NIGIGOrientation NIGLevyExpansion NIGLevyFit NIGLevyProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem face_close {h H T u σ δ : ℝ} {held : Bool} (s : IIDSample P (law h 0))
    {n : ℕ} (hn : 0 < n) {ω : Ω} {b : NIGLevyExpansion.V} (hs : σ = 1 ∨ σ = -1)
    (hw : RawIG held 0 (data s n ω) σ H T u)
    (he : ∀ p, Close held s n ω p → 0 ≤ p.2.1 ∧
      ‖√(n : ℝ) • shift h (chart p) - b‖ < δ) :
    σ = 1 ∧ ‖√(n : ℝ) • shift h (H,T,u,0) - b‖ ≤ δ := by
  obtain ⟨hH, hT, hu, hx, hb⟩ := hw
  let q (a : ℝ) : Param := (a, a-T, sqrt (H/a), 0)
  let p (a : ℝ) := restore σ u (q a)
  let L := ∑ i, log (igDensity H T (σ * (data s n ω i - u)))
  have hl : Tendsto (fun a ↦ finLogLikelihood nigLog (data s n ω) (p a))
      atTop (𝓝 L) := by
    apply tendsto_finsetSum
    intro i _
    have hp := (side_pos_iff (t := T) hH).mpr (hx i)
    simp only [p, ← log_eq hs u (data s n ω i), orient_restore hs]
    simpa only [nigLog, observationDensity, q, sub_zero, Function.comp_def] using
      (Real.continuousAt_log hp.ne').tendsto.comp (ig_face_path hH hT (σ * (data s n ω i - u))).2
  have hf : ∀ᶠ a in atTop, Close held s n ω (p a) := by
    filter_upwards [(ig_face_path hH hT 0).1, hl.eventually
      (lt_mem_nhds (sub_lt_self L (show 0 < (n : ℝ)⁻¹ / 2 by positivity)))] with a ha hg
    refine ⟨⟨?_, ?_⟩, fun z hz ↦ ?_⟩
    · unfold p
      rw [← feasible_iff hs u, orient_restore hs]
      exact ha
    · simpa [p, restore, q] using hu
    · rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin]
      exact (hb z hz).trans (sub_lt_iff_lt_add.mp hg).le
  have hσ : σ = 1 := by
    obtain ⟨a, ha, ht⟩ := (hf.and (eventually_gt_atTop T)).exists
    have ht' := (he (p a) ha).1
    rcases hs with rfl | rfl
    · rfl
    · exact (not_le_of_gt (neg_neg_of_pos (sub_pos.mpr ht))
        (by simpa [p, restore, q] using ht')).elim
  refine ⟨hσ, ?_⟩
  have hc : Tendsto (fun a ↦ chart (p a)) atTop (𝓝 (H,T,u,0)) := by
    have hi : Tendsto (fun a : ℝ ↦ (H,T,u,a⁻¹)) atTop (𝓝 (H,T,u,0)) :=
      tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds
        (tendsto_const_nhds.prodMk_nhds tendsto_inv_atTop_zero))
    apply hi.congr'
    filter_upwards [eventually_gt_atTop T] with a ha
    have ha' := hT.trans ha
    simp only [chart, p, restore, q, hσ, one_mul, add_zero,
      sq_sqrt (div_nonneg hH.le ha'.le), mul_div_cancel₀ H ha'.ne',
      abs_of_pos (sub_pos.mpr ha), sub_sub_cancel]
  have hsc : Continuous (shift h) := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i <;> dsimp <;> fun_prop
  have ht := (hsc.continuousAt.tendsto.comp hc).const_smul (√(n : ℝ))
  exact le_of_tendsto (ht.sub_const b).norm (hf.mono fun a ha ↦ (he (p a) ha).2.le)

end Asymptotics.NIGLevySelect
