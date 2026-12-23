module

public import Asymptotics.Families.FKMLJointGainLimit
public import Asymptotics.Families.FKMLFractionalOracle
public import Asymptotics.Families.FKMLJointLimit
import all Asymptotics.Families.FKMLFractionalOptimal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Optimized canonical gains at fractional FKML endpoints

A concavity inequality controls the loss incurred by evaluating a canonical
gain at a nearly stationary shift. Both shifts are tight, so no separate
bound on their difference is needed.

## Deviations
The actual gain holds shapes at truth. This result compares it to the
optimized canonical likelihoods on the same data.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r v z R ε : ℝ} {n : ℕ} {w : Ω}

theorem gain_tangent (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (s : IIDSample P (gapLaw t r))
    (hn : 0 < n) (hw : ∀ j < n, 0 < s.obs j w)
    (hv : Accurate s n w v ε)
    (hz : feasible (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) z)
    (hs : score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) z = 0) :
    |Window.sampleLog 1 (1/t) s v n w - Window.sampleLog 1 (1/t) s z n w| ≤
      |z-v| * ε := by
  have ha := (exponent ht).1
  have hmax : Window.sampleLog 1 (1/t) s v n w ≤ Window.sampleLog 1 (1/t) s z n w :=
    score_optimal ha s hn hw hz hs hv.1
  rw [abs_sub_comm,abs_of_nonneg (sub_nonneg.mpr hmax)]
  by_cases he : z = v
  · simp [he]
  have hR : 0 < scale 1 (1/t) n :=
    Real.rpow_pos_of_pos (mul_pos one_pos (Nat.cast_pos.mpr hn)) _
  have hsum := Finset.sum_lt_sum_of_nonempty
    (show (Finset.range n).Nonempty from ⟨0, Finset.mem_range.mpr hn⟩)
    (fun i hi ↦ mark_tangent (mul_pos hR (hw i (Finset.mem_range.mp hi)))
      (hz i (Finset.mem_range.mp hi)) (hv.1 i (Finset.mem_range.mp hi)) he)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  have hb := mul_lt_mul_of_pos_left hsum (sub_pos.mpr ha)
  have he' := mul_le_mul_of_nonneg_left hv.2.le (abs_nonneg (z-v))
  rw [← abs_mul] at he'
  refine le_trans ?_ ((le_abs_self _).trans he')
  unfold Window.sampleLog Window.sampleDistance score
  linear_combination hb.le

variable [IsProbabilityMeasure P]

theorem canonical_loss (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    {Y Z : ℕ → Ω → ℝ} (hf : LocalFits t r s Y)
    (hY : BoundedInProbability P Y) (hZ : BoundedInProbability P Z)
    (hz : ∀ n > 0, ∀ w, feasible (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) ∧
      score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) = 0) :
    Tendsto (fun i ↦ Window.sampleLog 1 (1/t) y (Y i.1 i.2) i.1 i.2 -
      Window.sampleLog 1 (1/t) y (Z i.1 i.2) i.1 i.2) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro e he
  apply highProbability_of_bounded hY
  intro a ha
  apply highProbability_of_bounded hZ
  intro b hb
  filter_upwards [residual ht hr s y hy hf (show 0 < e / (a+b+1) by positivity),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  intro h2 h1
  rw [Real.norm_eq_abs] at h1 h2
  rw [Real.dist_eq,sub_zero]
  have hpos (j : ℕ) (_ : j < i.1) : 0 < y.obs j i.2 := by
    rw [hy]
    exact Path.gap_pos' ht hr (hp j _)
  obtain ⟨hz',hs⟩ := hz i.1 hn i.2
  apply (gain_tangent ht y hn hpos hi hz' hs).trans_lt
  rw [← mul_div_assoc,div_lt_iff₀ (by positivity),mul_comm]
  exact mul_lt_mul_of_pos_left (by linarith [abs_sub (Z i.1 i.2) (Y i.1 i.2)]) he

omit [IsProbabilityMeasure P] in
private theorem split_bound {Y : ℕ → Ω → ℝ × ℝ} (h : BoundedInProbability P Y) :
    BoundedInProbability P (fun n w ↦ (Y n w).1) ∧
    BoundedInProbability P (fun n w ↦ (Y n w).2) := by
  constructor <;> intro e he <;> obtain ⟨R,hR,hs⟩ := h e he <;>
    refine ⟨R,hR,?_⟩ <;> filter_upwards [hs] with n hn <;>
    refine lt_of_le_of_lt (measure_mono ?_) hn <;> intro w hw <;>
    change R < ‖Y n w‖ <;> rw [Prod.norm_def,lt_max_iff]
  · exact Or.inl hw
  · exact Or.inr hw

omit [IsProbabilityMeasure P] in
theorem ae_poleFit (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (n : ℕ) : AEMeasurable (poleFit ht hr s n) P := by
  let f := fun i ↦ (s.law i).aemeasurable.mk (s.obs i)
  have he (i) : s.obs i =ᵐ[P] f i := (s.law i).aemeasurable.ae_eq_mk
  let y : IIDSample P (gapLaw t r) := {
    obs := f
    independent := (iIndepFun_congr he).mp s.independent
    law := fun i ↦ (s.law i).congr (he i).symm }
  refine ⟨poleFit ht hr y n, measurable_poleFit ht hr y
    (fun i ↦ (s.law i).aemeasurable.measurable_mk) n, ?_⟩
  filter_upwards [ae_all_iff.mpr he] with w hw
  simp only [poleFit,hw,y]

def roots (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (n : ℕ) (w : Ω) :=
  (poleFit ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) n w,
   poleFit ⟨by linarith [hr.1],hr.2⟩ ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) n w)

theorem roots_bound (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) : BoundedInProbability P (roots s ht hr) := by
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  have hm : ∀ n, AEMeasurable (roots s ht hr n) P := by
    intro n
    unfold roots
    exact (ae_poleFit _ _ _ _).prodMk (ae_poleFit _ _ _ _)
  refine boundedInProbability_of_limit (joint_root_law s ht hr _ hm ?_)
  intro u v
  filter_upwards [eventually_gt_atTop 0] with n hn
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hr.1],hr.2⟩
  have ht'' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hr'' : r ∈ Icc (-1:ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  rw [← poleFit_tail ht' hr'' _ hn, ← poleFit_tail hr' ht'' _ hn]
  filter_upwards with w
  exact Iff.rfl

def oracleGain (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (n : ℕ) (w : Ω) :=
  Window.sampleLog 1 (1/t) (leftGaps s t r) (roots s ht hr n w).1 n w +
  Window.sampleLog 1 (1/r) (rightGaps s t r) (roots s ht hr n w).2 n w

def fittedGain (s : IIDSample P unitLaw) (t r : ℝ)
    (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ∑ j ∈ Finset.range n, fixedGain t r (inside (s.obs j w)) (Q n w).1.1 (Q n w).1.2

theorem mle_gain_oracle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      IsMaxOn (likelihood s t r i.1 i.2) S (Q i.1 i.2)) :
    Tendsto (fun i ↦ fittedGain s t r Q i.1 i.2 - oracleGain s ht hr i.1 i.2)
      (highProbability P) (𝓝 0) := by
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  obtain ⟨hL,hR⟩ := split_bound (boundedInProbability_of_limit (mle_endpoints s ht hr hS Q hm hmax))
  obtain ⟨hz,hv⟩ := split_bound (roots_bound s ht hr)
  obtain ⟨hf,hg⟩ := mle_localFits s ht hr hS Q hmax
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := canonical_loss ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl)
    hp hf hL hz (fun _ hn w ↦ poleFit_spec ⟨by linarith [ht.1],ht.2⟩
      ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) hn w)
  have hr' := canonical_loss hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl)
    hp' hg hR hv (fun _ hn w ↦ poleFit_spec ⟨by linarith [hr.1],hr.2⟩
      ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) hn w)
  have hh := (mle_gain_fixed s ht hr hS Q hm hmax).add (hl.add hr')
  simp only [zero_add] at hh
  refine hh.congr' (Eventually.of_forall fun i ↦ ?_)
  simp only [fittedGain,oracleGain,gainError,scaledReport]
  ring

end Asymptotics.FKMLFractional

namespace Asymptotics.FKMLJoint
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

/-- At a global fit the fixed-shape endpoint gain is approximated by
the sum of the two optimized canonical gains on the same observations. -/
theorem global_gain_oracle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {t r : ℝ} (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    Tendsto (fun i ↦ fittedGain s t r (fun n w ↦ toChart t r (Q n w)) i.1 i.2 -
      oracleGain s ht hr i.1 i.2) (highProbability P) (𝓝 0) := by
  obtain ⟨S,hS,hmax⟩ := regular_max s ht hr h
  exact mle_gain_oracle s ht hr hS (fun n w ↦ toChart t r (Q n w))
    (fun n ↦ (measurable_toChart t r).comp_aemeasurable (hm n)) hmax

end Asymptotics.FKMLJoint
