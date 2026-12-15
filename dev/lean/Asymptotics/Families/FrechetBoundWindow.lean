module

public import Asymptotics.Families.FrechetBoundConcavity
public import Asymptotics.Families.FrechetLimit
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Face.Exponential

set_option linter.style.header false

/-!
# Fréchet likelihood comparison through shape one

A fixed ball controls all competitive trials using a strictly concave
majorant. On the smaller ball of radius (n + 1)^(-1/4), every observation
clears the moving support by enough that the two likelihoods coincide.

## Deviations

The comparison holds with probability tending to one at each fixed
truth in the fitted domain. Only the majorant is used outside the
support. The likelihood for infeasible observations remains minus infinity.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Event shared by all isometric slices through the truth. -/
structure WindowComparison (p : V) (s : IIDSample P (law (physicalV p)))
    (n : ℕ) (w : Ω) (r ε : ℝ) : Prop where
  positive : 0 < n
  small : window n ≤ r
  cont : ContinuousOn (sampleLogLikelihood s (VUpper p) n w) (Metric.closedBall p r)
  strict : StrictConcaveOn ℝ (Metric.closedBall p r) (sampleLogLikelihood s (VUpper p) n w)
  approx : ∀ q ∈ Metric.closedBall p r,
    let a := Real.sqrt (n : ℝ) • (q - p)
    let u := normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w
    |sampleLogLikelihood s (VUpper p) n w p - sampleLogLikelihood s (VUpper p) n w q -
      Face.criterion (op (information (p 0) (p 2))) u a| ≤ ε * ‖a‖ ^ 2
  upper : ∀ q ∈ Metric.closedBall p r ∩ vectorDomain,
    (∑ i ∈ Finset.range n, VLogE (s.obs i w) q) ≤
      (sampleLogLikelihood s (VUpper p) n w q : EReal)
  eq : ∀ q ∈ Metric.closedBall p (window n),
    (∑ i ∈ Finset.range n, VLogE (s.obs i w) q) =
      (sampleLogLikelihood s (VUpper p) n w q : EReal)
  gap : ∀ q ∈ vectorDomain,
    (∑ i ∈ Finset.range n, VLogE (s.obs i w) p) ≤
      (∑ i ∈ Finset.range n, VLogE (s.obs i w) q) → q ∈ Metric.closedBall p r

theorem window_comparison {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∃ r > 0, r ≤ R ∧ ∀ᶠ nw in Face.highProbability P, WindowComparison p s nw.1 nw.2 r ε := by
  have hpD := physicalV_mem.mpr hp
  let H := Face.matrixInformation (information_posDef (zero_lt_one.trans_le hp.1) hp.2)
  let e := min ε (H.curvature / 2)
  have he : 0 < e := lt_min hε (half_pos H.positive)
  obtain ⟨r₀, hr₀, hsub, hscale, G, hG, hc⟩ := vector_curvature_ambient hp s he
  let r := min R r₀
  have hr : 0 < r := lt_min hR hr₀
  have hrr : Metric.closedBall p r ⊆ Metric.closedBall p r₀ :=
    Metric.closedBall_subset_closedBall (min_le_right _ _)
  have ha := hrr.trans hsub
  obtain ⟨δ, hδ, B, hB, hgap⟩ := vector_full_domain_excludes hp s hr
  have hT : ∀ᶠ nw in Face.highProbability P, ∀ i, p 1 < s.obs i nw.2 := by
    rw [Face.highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp (all_above_truth_ae p s)).symm)
  have hL : ∀ᶠ nw in Face.highProbability P, ¬ ∃ i : Fin nw.1,
      s.obs i nw.2 < p 1 + clearance (physicalV p) nw.1 := by
    rw [Face.highProbability_iff]
    simpa only [not_not, physicalV] using clearance_failure_tendsto hpD s
  have hW : ∀ᶠ n in atTop, window n ≤ r ∧ window n ≤ clearance (physicalV p) n / 2 := by
    filter_upwards [window_tendsto_zero.eventually (eventually_lt_nhds hr),
      (window_div_clearance hpD).eventually (eventually_lt_nhds (by norm_num : (0 : ℝ) < 1/2)),
      eventually_gt_atTop (0 : ℕ)] with n hn1 hn2 hn
    have hpos : 0 < clearance (physicalV p) n := by
      unfold clearance
      exact mul_pos hp.2 (Real.rpow_pos_of_pos (mul_pos two_pos
        (Real.log_pos (by exact_mod_cast Nat.lt_add_of_pos_left hn))) _)
    exact ⟨hn1.le, by linarith [(div_lt_iff₀ hpos).mp hn2]⟩
  have hG' : ∀ᶠ nw in Face.highProbability P, nw.2 ∈ G nw.1 := hG
  have hB' : ∀ᶠ nw in Face.highProbability P, nw.2 ∈ B nw.1 := hB
  refine ⟨r, hr, min_le_left _ _, ?_⟩
  filter_upwards [hT, hL, Face.highProbability_atTop P hW, hG', hB'] with nw hobs hclear hw hg hb
  obtain ⟨n, w⟩ := nw
  obtain ⟨hn, hcurv⟩ := hc n w hg
  have ho : ∀ i ∈ Finset.range n, p 1 < s.obs i w := fun i _ ↦ hobs i
  refine ⟨hn, hw.1, (continuousOn_sample_VUpper hp s w ho).mono ha,
    strictConcave_VUpper hp s ha hn w ho ?_, ?_, ?_, ?_, ?_⟩
  · intro q hq h hh
    have hlt : e < H.curvature :=
      (min_le_right _ _).trans_lt (half_lt_self H.positive)
    have hbnd := (abs_le.mp (hcurv q (hrr hq) h)).2
    have hlt' := (mul_lt_mul_of_pos_right hlt (sq_pos_of_pos (norm_pos_iff.mpr hh))).trans_le
      (H.lower h)
    exact neg_of_add_lt_left (hbnd.trans_lt hlt')
  · apply vector_relative_ambient hp s hr hε.le ha hn w ho
    intro q hq h
    exact (hcurv q (hrr hq) h).trans (mul_le_mul_of_nonneg_right (min_le_left _ _) (sq_nonneg _))
  · intro q hq
    unfold sampleLogLikelihood
    rw [coe_sum_ereal]
    exact Finset.sum_le_sum fun i hi ↦ upper_majorizes hp hq.2 (ho i hi) (hscale _ (hrr hq.1))
  · intro q hq
    unfold sampleLogLikelihood
    rw [coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    apply upper_eq_when_close hp (ho i hi)
    have hi' : p 1 + clearance (physicalV p) n ≤ s.obs i w :=
      le_of_not_gt fun h ↦ hclear ⟨⟨i, Finset.mem_range.mp hi⟩, h⟩
    have hcoord : q 1 - p 1 ≤ window n := (le_abs_self _).trans
      ((PiLp.norm_apply_le (q - p) 1).trans (Metric.mem_closedBall.mp hq))
    have hw' : window n ≤ clearance (physicalV p) n / 2 := hw.2
    linarith
  · intro q hq hfit
    by_contra hout
    have hlt := hδ.trans (hgap n w hb q ⟨hq, (not_le.mp (mt Metric.mem_closedBall.mpr hout)).le⟩)
    have ht : (∑ i ∈ Finset.range n, VLogE (s.obs i w) p) =
        ((∑ i ∈ Finset.range n, truthLog (physicalV p) (s.obs i w)) : ℝ) := by
      rw [coe_sum_ereal]
      exact Finset.sum_congr rfl fun i hi ↦ truthLog_eq hpD (ho i hi)
    apply hlt.not_ge
    apply extendedMeanGap_le_of_competitive s hn le_rfl
    simpa only [mul_zero, EReal.coe_zero, add_zero] using ht.symm.trans_le hfit

end Asymptotics.Frechet

end
