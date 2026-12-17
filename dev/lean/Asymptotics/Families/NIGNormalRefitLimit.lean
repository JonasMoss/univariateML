module

public import Asymptotics.Families.NIGNormalRefitApprox
public import Asymptotics.Families.NIGNormalCompactMax
public import Asymptotics.Families.NIGNormalClosedLAN
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood gain of the refitted Gaussian face

The normal tangent subspace lies in the exact chart and the chart
acts as the identity there. On bounded score windows the closed
likelihood expansion thus applies directly to the refit. Tightness
of the score removes the window.

## Deviations

The gain is in log-likelihood units, before doubling for a likelihood
ratio statistic. The sample is standardized to Gaussian truth.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem chart_normal {m : Mask} {u : V} (hu : u ∈ normal m) : chart m u = u := by
  obtain ⟨ht,ha,hb⟩ := hu
  cases m with
  | free => rfl
  | location k =>
    ext i
    fin_cases i <;> simp [chart,NIGBoundaryHeldChart.smallRoot,ha,hb]
  | both k =>
    have he : u 0 = k * u 1 := by simpa only [hb,mul_zero,sub_zero] using ht.2
    ext i
    fin_cases i <;> simp [chart,he,ha,hb]
    ring

private theorem refit_local (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    (M : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ‖normalizedScore s score n ω‖ ≤ M →
      |refitGain m (data s n ω) -
        objective (normalizedScore s score n ω)
          (bestNormal m (normalizedScore s score n ω))| < ε := by
  obtain ⟨C,hC⟩ := (isCompact_closedBall (0 : V) M).exists_bound_of_continuousOn
    (continuous_bestNormal m).continuousOn
  let R := |C| + 1
  have hR : 0 < R := by unfold R; positivity
  have hc := ((isCompact_closedBall (0 : V) M).prod
    (isCompact_closedBall (0 : V) R)).uniformContinuousOn_of_continuous objective_cont.continuousOn
  obtain ⟨δ,hd,hδ⟩ := Metric.uniformContinuousOn_iff.mp hc _ (half_pos he)
  filter_upwards [closed_lan m s hR M] with ω hl
  filter_upwards [hl _ (half_pos he),refit_approx m s M (lt_min hd one_pos),
    eventually_gt_atTop 0] with n hl hf hn hz
  let y := data s n ω
  let z := normalizedScore s score n ω
  let u := refit m (stats y).1 (stats y).2
  let v := √(n : ℝ) • u
  obtain ⟨hb,hv⟩ := hf ω hz
  change ‖v - bestNormal m z‖ < min δ 1 at hv
  have hu : u ∈ normal m := (refit_mem m hb).1
  have hv' : v ∈ cone m :=
    cone_smul (show u ∈ cone m from ⟨hu.1,hu.2.2.ge⟩) (sqrt_nonneg _)
  have hz' : z ∈ Metric.closedBall (0 : V) M := by
    simpa only [Metric.mem_closedBall,dist_zero_right] using hz
  have hbest : ‖bestNormal m z‖ ≤ |C| := (hC z hz').trans (le_abs_self _)
  have hsize : ‖v‖ ≤ R := by
    unfold R
    linarith only [norm_sub_norm_le v (bestNormal m z),hbest,hv.trans_le (min_le_right _ _)]
  have hdif : |objective z v - objective z (bestNormal m z)| < ε / 2 := by
    rw [← Real.dist_eq]
    apply hδ (x := (z,v)) (y := (z,bestNormal m z))
    · exact ⟨hz',by simpa only [Metric.mem_closedBall,dist_zero_right] using hsize⟩
    · refine ⟨hz',?_⟩
      simpa only [R,Metric.mem_closedBall,dist_zero_right] using hbest.trans (lt_add_one _).le
    · rw [Prod.dist_eq,dist_self,dist_eq_norm,max_lt_iff]
      exact ⟨hd,hv.trans_le (min_le_left _ _)⟩
  have hgain : refitGain m y = value m s n ω v := by
    rw [refitGain_eq m hn y hb,value_eq]
    unfold v
    rw [inv_smul_smul₀ (by positivity : √(n : ℝ) ≠ 0),chart_normal hu,Finset.sum_sub_distrib]
  rw [show refitGain m (data s n ω) = _ from hgain]
  exact (abs_sub_le _ (objective z v) _).trans_lt
    ((add_lt_add_of_le_of_lt (hl hz v hv' hsize) hdif).trans_eq (add_halves ε))

theorem refit_limit [IsProbabilityMeasure P] (m : Mask) (s : IIDSample P (gaussianReal 0 1)) :
    TendstoInMeasure P (fun n ω ↦ refitGain m (data s n ω) -
      objective (normalizedScore s score n ω) (bestNormal m (normalizedScore s score n ω)))
      atTop (fun _ ↦ 0) := by
  let z := normalizedScore s score
  let r := fun n ω ↦ refitGain m (data s n ω) - objective (z n ω) (bestNormal m (z n ω))
  have hz := scoreMoments.clt s
  have hm (n : ℕ) : AEMeasurable (r n) P := by
    have hy : AEMeasurable (data s n) P :=
      AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
    have hc := objective_cont.comp (continuous_id.prodMk (continuous_bestNormal m))
    exact ((measurable_refitGain m n).comp_aemeasurable hy).sub
      (hc.measurable.comp_aemeasurable (hz.forall_aemeasurable n))
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  have h : ∀ᶠ i in highProbability P, |r i.1 i.2| < ε := by
    apply highProbability_of_bounded (boundedInProbability_of_limit hz)
    intro M _
    refine highProbability_of_ae_imp (D := fun _ ↦ True)
      (Eventually.of_forall fun _ ↦ trivial) ?_ ?_
    · intro n
      simp only [imp_iff_not_or,not_le,Set.ofPred_or]
      exact (nullMeasurableSet_lt aemeasurable_const (hz.forall_aemeasurable n).norm).union
        (nullMeasurableSet_lt (hm n).norm aemeasurable_const)
    filter_upwards [refit_local m s M he] with ω hw
    exact hw.mono fun _ hn _ ↦ hn
  simpa only [r,z,sub_zero,Real.norm_eq_abs,not_lt] using highProbability_iff.mp h

end Asymptotics.NIGNormalFit
