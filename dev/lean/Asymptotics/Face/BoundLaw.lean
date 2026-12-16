module

public import Asymptotics.Basic.Limit
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-!
# Joint convergence of a fit and exact boundary selection

The projected displacement and the decision are functions of the same
unconstrained limit. Joint convergence keeps their dependence, including
when the projected displacement itself puts mass on the boundary.

## Deviations

The decision must agree with the score sign with probability tending to
one. The score limit must put zero mass on a tie. The projection may be
any continuous map satisfying the stated approximation.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.Face

variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Replace each coordinate of the joint continuous-mapping limit by its
observed counterpart. The second replacement uses exact event agreement. -/
theorem joint_bound_limit {x b : ℕ → Ω → E} {v : E} {B : Ω' → E} {proj : E → E}
    (hCLT : TendstoInDistribution b atTop B (fun _ ↦ P) Q)
    (ha : ∀ᵐ ω ∂Q, ⟪v, B ω⟫ ≠ 0) (hp : Continuous proj)
    (hx : ∀ n, AEMeasurable (x n) P)
    (herr : TendstoInMeasure P (fun n ω ↦ x n ω - proj (b n ω)) atTop (fun _ ↦ 0))
    (hsign : Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, b n ω⟫ ≤ 0)})
      atTop (𝓝 0)) :
    TendstoInDistribution
      (fun n ω ↦ (x n ω, if ⟪v, x n ω⟫ = 0 then (1 : ℝ) else 0)) atTop
      (fun ω ↦ (proj (B ω), if ⟪v, B ω⟫ ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P) Q := by
  let f (u : E) := (proj u, if ⟪v, u⟫ ≤ 0 then (1 : ℝ) else 0)
  let g (u : E) := (u, if ⟪v, u⟫ = 0 then (1 : ℝ) else 0)
  have hc : Continuous (fun u : E ↦ ⟪v, u⟫) := continuous_const.inner continuous_id
  have hf : Measurable f := hp.measurable.prodMk
    (Measurable.ite (measurableSet_le hc.measurable measurable_const)
      measurable_const measurable_const)
  have hg : Measurable g := measurable_id.prodMk
    (Measurable.ite (measurableSet_eq_fun hc.measurable measurable_const)
      measurable_const measurable_const)
  have hcont : ∀ᵐ ω ∂Q, ContinuousAt f (B ω) := by
    filter_upwards [ha] with ω hω
    rcases lt_or_gt_of_ne hω with h | h
    · apply (hp.prodMk (continuous_const (y := (1 : ℝ)))).continuousAt.congr
      filter_upwards [hc.continuousAt.eventually (gt_mem_nhds h)] with u hu
      simp only [f, ite_eq_left (le_of_lt hu)]
    · apply (hp.prodMk (continuous_const (y := (0 : ℝ)))).continuousAt.congr
      filter_upwards [hc.continuousAt.eventually (lt_mem_nhds h)] with u hu
      simp only [f, ite_eq_right (not_le.mpr hu)]
  refine limit_of_sub_tendstoInMeasure (hCLT.comp_of_ae_continuousAt_eval hf hcont)
    (fun n ↦ hg.comp_aemeasurable (hx n)) ?_
  rw [tendstoInMeasure_iff_norm] at herr ⊢
  intro ε hε
  have lim := (herr ε hε).add hsign
  rw [zero_add] at lim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds lim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases he : ⟪v, x n ω⟫ = 0 ↔ ⟪v, b n ω⟫ ≤ 0
  · left
    simpa only [mem_ofPred_eq, Function.comp_apply, f, Prod.mk_sub_mk, sub_zero, he,
      sub_self, Prod.norm_def, norm_zero, max_eq_left (norm_nonneg _)] using hω
  · exact Or.inr he

end Asymptotics.Face
end
