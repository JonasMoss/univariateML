module

public import Asymptotics.Families.FKMLPivotInfoLeft
public import Asymptotics.Families.FKMLPivotInfoRight
public import Asymptotics.Families.FKMLPivotWeak
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML information along an endpoint-preserving fast-shape tangent

## Deviations
Issue #114. The location or scale moves with the fractional shape.
We integrate the Hessian on compact probability intervals and prove
convergence only after projection onto the tangent.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t : ℝ}

theorem pivot_inner (k : Bool) (ht : 0 < t) (r p : ℝ) :
    ⟪scoreVector t r p, pivotAxis k t⟫ = pivotScore k t r p := by
  cases k
  · simp [pivotScore_false, pivotAxis, locAxis, fastAxisBoth, inner_add_right,
      real_inner_smul_right, EuclideanSpace.inner_single_right, scoreVector]
    ring
  simp [pivotScore_true ht, pivotAxis, scaleAxisSS, fastAxisBoth, inner_add_right,
    real_inner_smul_right, EuclideanSpace.inner_single_right, scoreVector]
  ring

private theorem compact_identity (hs : 0 < q.1.2) (v : ScoreSpace) (J : ℝ → ℝ)
    (hJ : Integrable J unitLaw)
    (he : ∀ p, J p = ⟪scoreVector q.2.1 q.2.2 p, v⟫ ^ 2)
    {d : ℝ} (hd : d ∈ Ioo (0 : ℝ) (1 / 2)) :
    ⟪centerMean q (core d) v, v⟫ + (∫ p, (core d).indicator J p ∂unitLaw) =
      FKMLRegular.flux q v (1 - d) - FKMLRegular.flux q v d := by
  let H := fun p ↦ jointHessian q (0, p)
  let L : Curvature →L[ℝ] ℝ :=
    (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ ScoreSpace v)
  have hsub : core d ⊆ Ioo (0 : ℝ) 1 :=
    fun _ hp ↦ ⟨hd.1.trans_le hp.1, hp.2.trans_lt (sub_lt_self _ hd.1)⟩
  have hh : ContinuousOn H (core d) := by
    intro p hp
    exact ((analytic_hessian (jointLog_analytic hs (hsub hp))).continuousAt.comp
      (x := p) (f := fun u : ℝ ↦ ((0 : ScoreSpace), u))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  have hv : IntegrableOn H (core d) volume := hh.integrableOn_compact isCompact_Icc
  have hi : IntegrableOn J (core d) volume := IntegrableOn.mono_set hJ hsub
  have hu : unitLaw.restrict (core d) = volume.restrict (core d) :=
    Measure.restrict_restrict_of_subset hsub
  have hm : centerMean q (core d) = ∫ p in core d, H p := by
    change (∫ p, (core d).indicator H p ∂unitLaw) = _
    rw [integral_indicator (show MeasurableSet (core d) from measurableSet_Icc), hu]
  rw [hm, real_inner_comm,
    integral_indicator (show MeasurableSet (core d) from measurableSet_Icc), hu]
  change L (∫ p in core d, H p) + _ = _
  rw [← L.integral_comp_comm hv, ← integral_add (L.integrable_comp hv) hi]
  have hd' : d ≤ 1 - d := by linarith [hd.2]
  rw [core, integral_Icc_eq_integral_Ioc, ← intervalIntegral.integral_of_le hd']
  apply intervalIntegral.integral_eq_sub_of_hasDerivAt
  · intro p hp
    rw [uIcc_of_le hd'] at hp
    rw [he]
    change HasDerivAt _ (⟪v, jointHessian q (0, p) v⟫ + _) _
    rw [real_inner_comm]
    exact flux_deriv hs (hsub hp) v
  rw [intervalIntegrable_iff_integrableOn_Icc_of_le hd']
  exact (L.integrable_comp hv).add hi

theorem pivot_information (k : Bool) (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun d ↦ ⟪centerMean q (core d) (pivotAxis k q.2.1), pivotAxis k q.2.1⟫)
      (𝓝[>] 0) (𝓝 (-pivotInfo k q.2.1 q.2.2)) := by
  let J := fun p ↦ pivotScore k q.2.1 q.2.2 p ^ 2
  have hi : Integrable J unitLaw := (pivotScore_memLp k ht hr).integrable_sq
  have hj : Tendsto (fun d ↦ ∫ p, (core d).indicator J p ∂unitLaw)
      (𝓝[>] 0) (𝓝 (∫ p, J p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ ‖J p‖)
      (.of_forall fun d ↦ (hi.indicator measurableSet_Icc).aestronglyMeasurable) ?_ hi.norm ?_
    · filter_upwards [] with d
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
      ae_restrict_mem measurableSet_Ioo] with p hp
    apply tendsto_const_nhds.congr'
    filter_upwards [Ioo_mem_nhdsGT hp.1, Ioo_mem_nhdsGT (sub_pos.mpr hp.2)] with d hd hd'
    exact (indicator_of_mem (show p ∈ core d from ⟨hd.2.le, by linarith [hd'.2]⟩) J).symm
  have hc : Tendsto (fun d : ℝ ↦ 1 - d) (𝓝[>] 0) (𝓝[<] 1) := by
    rw [tendsto_nhdsWithin_iff]
    constructor
    · simpa using ((show Continuous (fun d : ℝ ↦ 1 - d) by fun_prop).continuousAt
        (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with d hd using sub_lt_self _ hd
  have h := (((mixed_flux_right hs ht hr (pivotAxis k q.2.1)).comp hc).sub
    (pivot_flux_left k hs ht hr)).sub hj
  rw [sub_zero, zero_sub] at h
  rw [pivotInfo_eq k ht hr]
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1 / 2)] with d hd
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  exact (eq_sub_iff_add_eq.mpr (compact_identity hs _ J hi
    (fun p ↦ by rw [pivot_inner k ht0]) hd)).symm

theorem pivot_choose_core (k : Bool) (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), δ ≤ d ∧ |⟪centerMean q (core δ) (pivotAxis k q.2.1), pivotAxis k q.2.1⟫ +
      (∫ p, ⟪score q.2.1 q.2.2 p, pivotVector k q.2.1⟫ ^ 2 ∂unitLaw)| < ε := by
  have h := (pivot_information k hs ht hr).eventually (Metric.ball_mem_nhds _ he)
  obtain ⟨δ, hδ, h'⟩ := (h.and (Ioo_mem_nhdsGT hd)).exists
  refine ⟨δ, h'.1, h'.2.le, ?_⟩
  simpa [Real.dist_eq, pivotInfo_eq k ht hr, pivotScore] using hδ

end Asymptotics.FKMLMixed
