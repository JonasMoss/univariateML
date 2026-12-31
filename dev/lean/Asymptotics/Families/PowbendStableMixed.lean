module

public import Asymptotics.Families.PowbendStableJoint
public import Asymptotics.Families.PowbendStableChar
public import Asymptotics.Families.PowbendThreeLaws
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing the two power-bend scores at a fixed cutoff

Express the finite-sample threshold as the difference between the
tilted rank mean and the centering used in the stable limit. A
vanishing random error in this threshold preserves the joint
rectangle probabilities with the log-rank score.

## Deviations

The perturbation convergence and the joint limit of the two scores
are inputs here. Only the fitted exponent needs to be measurable.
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

variable {sample : IIDSample P (law (s, 0))} {S : ℕ → Ω → ℝ}
  {Q L : Measure ℝ} {D : ℝ → ℝ}

def criticalValue (s u : ℝ) (S : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  (n : ℝ) * mean (S n ω) (u / scale s n) / scale s n - n * baseline s n

omit [IsProbabilityMeasure P] in
theorem criticalValue_meas (s u : ℝ) (hm : ∀ n, Measurable (S n)) (n : ℕ) :
    AEMeasurable (criticalValue s u S n) P := by
  have hz (v t : ℝ) : Measurable (fun r : ℝ ↦ Z (r-v,t)) := by
    apply Measurable.tsum
    intro k
    unfold weight potential
    fun_prop
  have hm' (t : ℝ) : Measurable (fun r : ℝ ↦ mean r t) :=
    (hz 1 t).div (by simpa only [sub_zero] using hz 0 t)
  exact ((((hm' _).comp (hm n)).const_mul (n:ℝ)).div_const _).sub_const _
    |>.aemeasurable

theorem log_atomless (hs : 1 < s) (a : ℝ) : logScoreLaw s {a} = 0 := by
  let _ := nullSingletonClass_gaussianReal (μ := 0)
    (Real.toNNReal_pos.mpr (Singular.I_pos hs)).ne'
  exact measure_singleton (μ := gaussianReal 0 (Singular.I s).toNNReal) a

theorem compare_scores (hs : 1 < s) [IsProbabilityMeasure Q]
    (hq : ∀ y, Q {y} = 0) (hm : ∀ n, Measurable (S n))
    (hp : TendstoInDistribution
      (fun n ω ↦ (Singular.score sample n ω, fluctuation sample n ω))
      atTop id (fun _ ↦ P) ((logScoreLaw s).prod Q))
    (ht : TendstoInMeasure P (criticalValue s u S) atTop (fun _ ↦ -D u)) (a : ℝ) :
    JointComparison sample S (Singular.score sample) (logScoreLaw s) Q D a u := by
  refine (mixed_shift (log_atomless hs) hq hp (criticalValue_meas s u hm) ht a).congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine congrArg P (Set.ext fun ω ↦ ?_)
  have hv : 0 < scale s n := by unfold scale; positivity
  simp only [mem_ofPred_eq,criticalValue,fluctuation_eq,sub_le_sub_iff_right,
    div_le_div_iff_of_pos_right hv]

theorem joint_estimator (hs : 1 < s) (hu : s < 3)
    [IsProbabilityMeasure Q] [IsProbabilityMeasure L]
    (hq : ∀ y, Q {y} = 0)
    (hp : TendstoInDistribution
      (fun n ω ↦ (Singular.score sample n ω, fluctuation sample n ω))
      atTop id (fun _ ↦ P) ((logScoreLaw s).prod Q))
    (m : EstimatorSequence Ω Param) (hm : MaximizesInProbability sample logMass domain m)
    (ht : ∀ u > 0, TendstoInMeasure P (criticalValue s u (fun n ω ↦ (m.estimate n ω).1))
      atTop (fun _ ↦ -D u))
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-D u))) L)
    (hw : TendstoInDistribution (fun n ω ↦ scale s n * (m.estimate n ω).2)
      atTop id (fun _ ↦ P) L) :
    TendstoInDistribution (errors m s) atTop (pairProxy s) (fun _ ↦ P)
      ((logScoreLaw s).prod L) := by
  refine SliceFit.expansion hs hu m hm ?_
  exact (joint_fit sample m hs hu hm).paired hs (Singular.log_clt sample hs) hL hw
    (fun a u h ↦ compare_scores hs hq (fun n ↦ (m.measurable_estimate n).fst) hp (ht u h) a)

omit [IsProbabilityMeasure P] in
theorem true_contact {p : ℝ≥0∞} (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability sample logMass domain m)
    (hz : Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 p)) :
    Tendsto (fun n ↦ P {ω | Three.atFace (data sample n ω)}) atTop (𝓝 p) := by
  have hl := ENNReal.Tendsto.sub hz hm (Or.inr ENNReal.zero_ne_top)
  have hu := hz.add hm
  rw [tsub_zero] at hl
  rw [add_zero] at hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine tsub_le_iff_right.mpr ((measure_mono ?_).trans (measure_union_le _ _))
    intro ω hω
    by_cases h : Three.atFace (data sample n ω)
    · exact Or.inl h
    right
    rintro ⟨hp,hmax⟩
    rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
    exact h ((Three.atFace_iff _ hn hp hmax).mpr hω)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hω
  by_cases h : (m.estimate n ω).2 = 0
  · exact Or.inl h
  right
  rintro ⟨hp,hmax⟩
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  exact h ((Three.atFace_iff _ hn hp hmax).mp hω)

end
end Asymptotics.Powbend.Stable
end
