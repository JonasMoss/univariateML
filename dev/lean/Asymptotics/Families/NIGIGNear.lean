module

public import Asymptotics.Families.NIGIGApprox
public import Asymptotics.Face.BoundProbability
import all UnivariateML.Family.NIGExponent
import Mathlib.Tactic

set_option linter.style.header false

/-! # Consistency of finite near maximizers at positive-rate IG truth

Approximation of each translated IG law on the observed support
preserves a finite trial's total likelihood tolerance. The block
exclusion theorem then removes both the incorrect orientation and
every fixed chart error with probability tending to one.

## Deviations

The sampling variable is the positively oriented distance from the true
threshold. The finite fits have total log likelihood tolerance 1/n.
This gives chart consistency and does not decide exact attainment.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse

namespace Asymptotics.NIGIGNear
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify
open NIGBoundaryConfinement NIGSecondIGTrace Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Any upper bound over the finite family also bounds every translated
positive-rate IG score on samples lying above its threshold. -/
theorem face_bound {n : ℕ} {x : ℕ → ℝ} {H T u b : ℝ} (hH : 0 < H) (hT : 0 < T)
    (hx : ∀ i < n, u < x i)
    (hb : ∀ p ∈ feasible, (∑ i ∈ Finset.range n, nigLog (x i) p) ≤ b) :
    (∑ i ∈ Finset.range n, log (igDensity H T (x i-u))) ≤ b := by
  let q (a : ℝ) : Param := (a,a-T,sqrt (H/a),u)
  have hlim : Tendsto (fun a : ℝ ↦ ∑ i ∈ Finset.range n, nigLog (x i) (q a)) atTop
      (𝓝 (∑ i ∈ Finset.range n, log (igDensity H T (x i-u)))) := by
    apply tendsto_finsetSum
    intro i hi
    have hp := (side_pos_iff (t := T) hH).mpr (sub_pos.mpr (hx i (Finset.mem_range.mp hi)))
    exact (Real.continuousAt_log hp.ne').tendsto.comp (ig_face_path hH hT (x i-u)).2
  apply le_of_tendsto hlim
  filter_upwards [(ig_face_path hH hT 0).1] with a ha
  exact hb (q a) ha

variable [IsProbabilityMeasure P] {h t : ℝ}
  (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param)
  (hm : NIGIGApprox.Near s m)
include hh ht hm

omit [IsProbabilityMeasure P] in
theorem dominates : ∀ᶠ z in highProbability P,
    m.estimate z.1 z.2 ∈ feasible ∧
    (∑ i ∈ Finset.range z.1, log (igDensity h t (s.obs i z.2))) ≤
      sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1 : ℝ)⁻¹ := by
  have hs : ∀ᶠ z in highProbability P, ∀ i, 0 < s.obs i z.2 := by
    have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
        (positive_side hh ht)
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hpos).symm
  have hn : ∀ᶠ z in highProbability P, m.estimate z.1 z.2 ∈ feasible ∧ ∀ p ∈ feasible,
      sampleLogLikelihood s nigLog z.1 z.2 p ≤
        sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1 : ℝ)⁻¹ := hm
  filter_upwards [hs,hn] with z hz hfit
  refine ⟨hfit.1,?_⟩
  simpa only [sub_zero] using
    face_bound (n := z.1) (x := fun i ↦ s.obs i z.2) hh ht (fun i _ ↦ hz i) hfit.2

theorem localization {ε : ℝ} (hε : 0 < ε) : ∀ᶠ z in highProbability P,
    dist (chart (m.estimate z.1 z.2)) (h,t,0,0) < ε ∧ 0 ≤ (m.estimate z.1 z.2).2.1 := by
  obtain ⟨δ,hδ,G,hG,hE⟩ := global_chart_exclusion hh ht hε s
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have hi2 := hi.mul hi
  rw [mul_zero] at hi2
  filter_upwards [hg,dominates hh ht s m hm,
    highProbability_atTop P (hi2.eventually (gt_mem_nhds hδ))] with z hz hf he
  by_contra! hb
  have hbad : ε ≤ dist (chart (m.estimate z.1 z.2)) (h,t,0,0) ∨
      (m.estimate z.1 z.2).2.1 < 0 := by
    rcases le_or_gt ε (dist (chart (m.estimate z.1 z.2)) (h,t,0,0)) with h | h
    · exact Or.inl h
    · exact Or.inr (hb h)
  have hgap := hE z.1 z.2 hz _ ⟨m.estimate z.1 z.2,hf.1,rfl,hbad⟩
  apply (not_le_of_gt hgap)
  unfold meanGap empiricalMean
  simp only [boundaryLog,smul_eq_mul,←mul_sub]
  exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf.2)
    (inv_nonneg.mpr (Nat.cast_nonneg _))).trans he.le

theorem competitive : ∀ᶠ z in highProbability P,
    m.estimate z.1 z.2 ∈ feasible ∧ 0 ≤ (m.estimate z.1 z.2).2.1 ∧
    (∑ i ∈ Finset.range z.1, log (igDensity h t (s.obs i z.2))) ≤
      sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1 : ℝ)⁻¹ := by
  filter_upwards [dominates hh ht s m hm, localization hh ht s m hm one_pos] with z hz hn
  exact ⟨hz.1,hn.2,hz.2⟩

theorem consistent :
    Tendsto (fun z ↦ chart (m.estimate z.1 z.2)) (highProbability P) (𝓝 (h,t,0,0)) :=
  Metric.tendsto_nhds.mpr fun _ hε ↦ (localization hh ht s m hm hε).mono fun _ hz ↦ hz.1

end Asymptotics.NIGIGNear
