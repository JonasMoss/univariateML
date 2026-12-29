module

public import Asymptotics.Families.FKMLContactGap
public import Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint contact spacing and regular score on the same FKML sample

Issue #142. The left gap event pulls back to the quantile sample.
This permits the score to depend on either endpoint.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r : ℝ}

def window (r t : ℝ) (n : ℕ) := (gap 1 r ∘ inside) ⁻¹' Iic (t/(n:ℝ))

theorem measurable_window (r t : ℝ) (n : ℕ) : MeasurableSet (window r t n) :=
  ((measurable_gap 1 r).comp measurable_inside) measurableSet_Iic

theorem window_mass (hr : r ∈ Icc (-1:ℝ) 1) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*unitLaw.real (window r t n)) atTop (𝓝 (1/2 * max t 0)) := by
  have hs : Tendsto (fun d : ℝ ↦ cdf (gapLaw 1 r) (0+d) / d) (𝓝[>] 0) (𝓝 (1/2)) := by
    simpa only [zero_add,cdf_eq_real] using gap_tail hr
  apply (jump_threshold_mass hs t).congr
  intro n
  rw [zero_add,← ((gap_hasLaw 1 r).comp inside_law).map_eq,measureReal_def,
    Measure.map_apply ((measurable_gap 1 r).comp measurable_inside) measurableSet_Iic]
  rfl

omit [IsProbabilityMeasure P] in
theorem gap_event {n : ℕ} (hn : 0 < n) (t : ℝ) :
    {w | t < (n:ℝ)*sampleMin (leftGaps s 1 r) n w} =
      {w | (-1/2:ℝ) < ∑ i ∈ Finset.range n, -(window r t n).indicator 1 (s.obs i w)} := by
  ext w
  simp only [mem_ofPred_eq,Finset.sum_neg_distrib]
  rw [← div_lt_iff₀' (Nat.cast_pos.mpr hn),lt_sampleMin_iff _ hn]
  constructor
  · intro h
    rw [Finset.sum_eq_zero fun i hi ↦
      indicator_of_notMem (show s.obs i w ∉ window r t n from
        not_le.mpr (h i (Finset.mem_range.mp hi))) _]
    norm_num
  intro h i hi
  by_contra hx
  have h1 := Finset.single_le_sum
    (f := fun i ↦ (window r t n).indicator (1 : ℝ → ℝ) (s.obs i w))
    (fun j _ ↦ indicator_nonneg (fun _ _ ↦ zero_le_one) _) (Finset.mem_range.mpr hi)
  simp only [indicator_of_mem (show s.obs i w ∈ window r t n from not_lt.mp hx),Pi.one_apply] at h1
  linarith

omit [IsProbabilityMeasure P] in
theorem gap_survival (hr : r ∈ Icc (-1:ℝ) 1) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ P.real {w | t < (n:ℝ)*sampleMin (leftGaps s 1 r) n w})
      atTop (𝓝 ((expMeasure (1/2)).real (Ioi t))) := by
  have hs : Tendsto (fun d : ℝ ↦ cdf (gapLaw 1 r) (0+d) / d) (𝓝[>] 0) (𝓝 (1/2)) := by
    simpa only [zero_add,cdf_eq_real] using gap_tail hr
  have h := sampleMin_tail_limit (leftGaps s 1 r) 0 t (1/2*max t 0) (r := fun n : ℕ ↦ (n:ℝ))
    ((eventually_gt_atTop 0).mono fun n hn ↦ Nat.cast_pos.mpr hn)
    (by simpa only [cdf_eq_real] using jump_threshold_mass hs t)
  simp only [sub_zero] at h
  rw [exp_tail (by norm_num : (0:ℝ)<1/2)]
  by_cases ht : 0 ≤ t
  · simpa [ht,max_eq_left ht] using h
  simpa [ht,max_eq_right (le_of_not_ge ht)] using h

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] {Q : Measure E}
  [IsProbabilityMeasure Q]

theorem gap_rows (hr : r ∈ Icc (-1:ℝ) 1)
    {S : ℕ → ℝ → E} (hS : ∀ n, Measurable (S n))
    (hc : TendstoInDistribution (fun n ↦ normalizedScore s (S n) n) atTop id (fun _ ↦ P) Q)
    (ho : ∀ t u, Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in window r t n,
      ‖scoreChar u (S n) n x - ∫ y, scoreChar u (S n) n y ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0)) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*sampleMin (leftGaps s 1 r) n w,
      normalizedScore s (S n) n w)) atTop id (fun _ ↦ P) ((expMeasure (1/2)).prod Q) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine joint_of_mixed_char (fun n ↦ (aemeasurable_sampleMin _ n).const_mul _)
    hc.forall_aemeasurable fun t u ↦ ?_
  let m (n : ℕ) (x : ℝ) := -(window r t n).indicator (1 : ℝ → ℝ) x
  have he := (eventually_gt_atTop (0:ℕ)).mono fun n hn ↦ gap_event s (r:=r) hn t
  have h := Endpoint.score_window_rows s hS hc (measurable_window r t) u (ho t u) (w:=m)
    (fun n ↦ (measurable_one.indicator (measurable_window r t n)).neg)
    (Eventually.of_forall fun n x hx ↦ by simp [m,hx]) (fun _ ↦ -1/2)
    ((gap_survival s hr t).congr' (he.mono fun n hn ↦ by rw [hn]))
  refine h.congr' ?_
  filter_upwards [he] with n hn
  unfold m
  rw [← hn]
  rfl

theorem gap_score (hr : r ∈ Icc (-1:ℝ) 1) {g : ℝ → E} (hg : Measurable g)
    (h2 : MemLp g 2 unitLaw)
    (hc : TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*sampleMin (leftGaps s 1 r) n w,
      normalizedScore s g n w)) atTop id (fun _ ↦ P) ((expMeasure (1/2)).prod Q) :=
  gap_rows s hr (S := fun _ ↦ g) (fun _ ↦ hg) hc
    (fun t u ↦ Endpoint.scoreChar_oscillation hg h2 (window_mass hr t) u)

end Asymptotics.FKMLContact
