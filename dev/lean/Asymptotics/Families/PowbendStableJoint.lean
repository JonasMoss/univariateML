module

public import Asymptotics.Basic.PairedThresholds
public import Asymptotics.Families.PowbendStableSlices
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Transferring the power-bend joint law at two different rates

Intersect each rank comparison with any lower log-rank score event.
The sign equivalence for the fitted cutoff and tight marginal limits
then give a product law. Finally replace the log-rank score by the
estimated exponent using the root-n expansion.

## Deviations

The comparison limits are hypotheses in this module. The exponent
lies strictly between one and three and the true cutoff is zero.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ} {s w u t : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {sample : IIDSample P (law (s, 0))} {S W X Y : ℕ → Ω → ℝ}
  {Q R L : Measure ℝ} {D : ℝ → ℝ}

def JointComparison (sample : IIDSample P (law (s, 0))) (S X : ℕ → Ω → ℝ)
    (R Q : Measure ℝ) (D : ℝ → ℝ) (a u : ℝ) :=
  Tendsto (fun n : ℕ ↦ P {ω | X n ω ≤ a ∧ (n : ℝ) * mean (S n ω) (u / scale s n) ≤
    total (data sample n ω)}) atTop (𝓝 (R (Iic a) * Q (Ici (-D u))))

theorem SliceFit.paired (h : SliceFit sample S W) (hs : 1 < s)
    [IsProbabilityMeasure R] [IsProbabilityMeasure L]
    (hx : TendstoInDistribution X atTop id (fun _ ↦ P) R)
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-D u))) L)
    (hw : TendstoInDistribution (fun n ω ↦ scale s n * W n ω) atTop id (fun _ ↦ P) L)
    (hc : ∀ a, ∀ u > 0, JointComparison sample S X R Q D a u) :
    TendstoInDistribution (fun n ω ↦ (X n ω,scale s n * W n ω)) atTop id
      (fun _ ↦ P) (R.prod L) := by
  apply PositiveThresholds.pair hx hw
  intro a b hb
  rw [PositiveThresholds.box,Measure.prod_prod]
  rcases hb.lt_or_gt with hu|hu
  · have hz := measure_mono_null (Iic_subset_Iio.mpr hu) hL.1
    rw [hz,mul_zero]
    refine h.transfer 1 le_rfl hs (E := fun _ ↦ ∅) (by simp) ?_
    intro n hn ω _ hw _
    have ht : 0 ≤ scale s n := by unfold scale; positivity
    exact iff_of_false (notMem_empty _) (fun h ↦ hu.not_ge ((mul_nonneg ht hw).trans h.2))
  rw [hL.2 b hu]
  refine h.transfer 1 le_rfl hs (hc a b hu) ?_
  intro n hn ω ht hw hm
  have hp : 0 < scale s n := by unfold scale; positivity
  simp only [mem_ofPred_eq]
  rw [← threshold ht hn _ (div_pos hu hp) hw hm,le_div_iff₀ hp,mul_comm (W n ω)]

theorem mixed [IsProbabilityMeasure R] [IsProbabilityMeasure Q]
    (ha : ∀ x, R {x} = 0) (hb : ∀ y, Q {y} = 0)
    (h : TendstoInDistribution (fun n ω ↦ (X n ω, Y n ω)) atTop id (fun _ ↦ P) (R.prod Q))
    (a b : ℝ) :
    Tendsto (fun n ↦ P {ω | X n ω ≤ a ∧ b ≤ Y n ω}) atTop (𝓝 (R (Iic a) * Q (Ici b))) := by
  let B := Iic a ×ˢ Ici b
  have hm : MeasurableSet B := measurableSet_Iic.prod measurableSet_Ici
  have hn : (R.prod Q).map id (frontier B) = 0 := by
    unfold B
    rw [Measure.map_id,frontier_prod_eq,frontier_Ici,frontier_Iic]
    apply measure_union_null <;> rw [Measure.prod_prod] <;> simp [ha,hb]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hn
  change Tendsto (fun n ↦ (P.map (fun ω ↦ (X n ω, Y n ω))) B)
    atTop (𝓝 ((R.prod Q).map id B)) at ht
  rw [Measure.map_id,show R.prod Q B = R (Iic a) * Q (Ici b) from Measure.prod_prod _ _] at ht
  refine ht.congr fun n ↦ ?_
  exact Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) hm

theorem mixed_shift [IsProbabilityMeasure R] [IsProbabilityMeasure Q]
    (ha : ∀ x, R {x} = 0) (hb : ∀ y, Q {y} = 0)
    (h : TendstoInDistribution (fun n ω ↦ (X n ω, Y n ω)) atTop id (fun _ ↦ P) (R.prod Q))
    {H : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (H n) P)
    {b : ℝ} (ht : TendstoInMeasure P H atTop (fun _ ↦ b)) (a : ℝ) :
    Tendsto (fun n ↦ P {ω | X n ω ≤ a ∧ H n ω ≤ Y n ω})
      atTop (𝓝 (R (Iic a) * Q (Ici b))) := by
  let Z n ω := Y n ω - H n ω + b
  have hl : TendstoInDistribution (fun n ω ↦ (X n ω,Z n ω)) atTop id (fun _ ↦ P) (R.prod Q) := by
    refine limit_of_sub_tendstoInMeasure h ?_ ?_
    · exact fun n ↦ (h.forall_aemeasurable n).fst.prodMk
        (((h.forall_aemeasurable n).snd.sub (hm n)).add_const _)
    rw [tendstoInMeasure_iff_norm] at ht ⊢
    intro ε hε
    refine (ht ε hε).congr fun n ↦ congrArg P (Set.ext fun ω ↦ ?_)
    simp only [mem_ofPred_eq,sub_zero,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,sub_self,
      norm_zero,max_eq_right (norm_nonneg _)]
    rw [show Z n ω - Y n ω = -(H n ω-b) by unfold Z; ring,norm_neg]
  refine (mixed ha hb hl a b).congr fun n ↦ congrArg P (Set.ext fun ω ↦ ?_)
  simp only [mem_ofPred_eq,Z]
  exact and_congr_right' (by constructor <;> intro <;> linarith)

def logScoreLaw (s : ℝ) := gaussianReal 0 (Singular.I s).toNNReal

instance (s : ℝ) : IsProbabilityMeasure (logScoreLaw s) := by unfold logScoreLaw; infer_instance

def pairProxy (s : ℝ) (p : ℝ × ℝ) := ((Singular.proxy s p.1).1,p.2)

def errors (m : EstimatorSequence Ω Param) (s : ℝ) (n : ℕ) (ω : Ω) :=
  (sqrt (n:ℝ)*((m.estimate n ω).1-s),scale s n * (m.estimate n ω).2)

theorem SliceFit.expansion [IsProbabilityMeasure L]
    (hs : 1 < s) (hu : s < 3) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability sample logMass domain m)
    (h : TendstoInDistribution
      (fun n ω ↦ (Singular.score sample n ω, scale s n * (m.estimate n ω).2))
        atTop id (fun _ ↦ P) ((logScoreLaw s).prod L)) :
    TendstoInDistribution (errors m s) atTop (pairProxy s) (fun _ ↦ P)
      ((logScoreLaw s).prod L) := by
  have hc : Continuous (pairProxy s) :=
    ((Singular.continuous_proxy s).fst.comp continuous_fst).prodMk continuous_snd
  refine limit_of_sub_tendstoInMeasure (h.continuous_comp hc) ?_ ?_
  · intro n
    exact (((m.measurable_estimate n).fst.sub_const _).const_mul _).aemeasurable.prodMk
      ((m.measurable_estimate n).snd.const_mul _).aemeasurable
  obtain ⟨c⟩ := Singular.has_control hs hu.le
  have he := Singular.approximation sample m c hm
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (he _ hε)
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hw
  simp only [mem_ofPred_eq,errors,pairProxy,Function.comp_apply,sub_zero,Prod.norm_def,
    Prod.fst_sub,Prod.snd_sub,sub_self,norm_zero,max_eq_left (norm_nonneg _)] at hw ⊢
  exact hw.trans (le_max_left _ _)

omit [IsProbabilityMeasure P] in
theorem SliceFit.contact_pair (h : SliceFit sample S W) (hs : 2 < s)
    (hc : ∀ a, JointComparison sample S X R Q D a 0) (a : ℝ) :
    Tendsto (fun n ↦ P {ω | X n ω ≤ a ∧ W n ω = 0}) atTop
      (𝓝 (R (Iic a) * Q (Ici (-D 0)))) := by
  refine h.transfer 2 (by norm_num) hs (hc a) ?_
  intro n hn ω ht hw hm
  simp only [mem_ofPred_eq,zero_div]
  apply and_congr_right'
  rcases hw.eq_or_lt with h₀|h₀
  · rw [← h₀] at hm ⊢
    exact iff_of_true (contact ht _ hm) rfl
  exact iff_of_false (not_le.mpr (positive_fit ht _ hn h₀ hm).2) h₀.ne'

end
end Asymptotics.Powbend.Stable
end
