module

public import Asymptotics.Families.PowbendThreeFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Power-bend cutoff laws at tail exponent three

In both fitting schemes the limiting cutoff is the positive part
of a centered normal of variance `2 Z(3,0)` after multiplication
by `sqrt (n * log n)`. The actual event that the maximizing cutoff
is exactly zero has probability tending to one half.

## Deviations

The fitted-exponent result is the marginal cutoff law, alongside
the root-n exponent limit. Independence of those two limits is
not needed or asserted.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P μ)

def held (n : ℕ) (ω : Ω) := estimate 3 (data sample n ω)

theorem held_fit : Fit sample (fun _ _ ↦ 3) (held sample) := by
  constructor
  · intro n
    have h : AEMeasurable (data sample n) P :=
      AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    exact (measurable_of_countable (f := estimate 3 (n := n))).comp_aemeasurable h
  · intro η hη
    exact ⟨0, le_rfl, .of_forall fun _ ↦ by simpa using hη⟩
  · exact critical_rate sample
  apply mass_failure sample (fun n ↦ {x | 0 ≤ estimate 3 x ∧
    (2 < (3 : ℝ) → IsMaxOn (objective 3 x) (Ici 0) (estimate 3 x))})
  filter_upwards [ae_fit sample (by norm_num : (1 : ℝ) < 3)] with ω hw
  filter_upwards [hw] with n hn
  exact ⟨hn.1, fun _ ↦ hn.2⟩

theorem held_cutoff_limit :
    TendstoInDistribution (fun n ω ↦ criticalScale n * held sample n ω) atTop positive
      (fun _ ↦ P) (gaussianReal 0 J.toNNReal) :=
  (held_fit sample).cutoff_limit

theorem held_zero_probability :
    Tendsto (fun n ↦ P {ω | held sample n ω = 0}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) :=
  (held_fit sample).zero_probability

variable (m : EstimatorSequence Ω Param)

theorem joint_fit (hm : MaximizesInProbability sample logMass domain m) :
    Fit sample (fun n ω ↦ (m.estimate n ω).1) (fun n ω ↦ (m.estimate n ω).2) := by
  refine ⟨fun n ↦ (m.measurable_estimate n).snd.aemeasurable, ?_,
    Singular.joint_critical_rate sample m hm, ?_⟩
  · have h := Singular.joint_limit sample m (by norm_num : (1 : ℝ) < 3) le_rfl hm
    exact boundedInProbability_of_limit
      (h.continuous_comp (continuous_fst : Continuous (Prod.fst : Param → ℝ)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (.of_forall fun _ ↦ bot_le) (.of_forall fun n ↦ measure_mono ?_)
  intro ω hbad hgood
  obtain ⟨hp,hmax⟩ := hgood
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  exact hbad ⟨(mem_domain.mp hp).1, fun hs t ht ↦
    hmax (Boundary.valid (show 1 < (m.estimate n ω).1 by linarith) ht)⟩

theorem joint_cutoff_limit (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInDistribution (fun n ω ↦ criticalScale n * (m.estimate n ω).2) atTop positive
      (fun _ ↦ P) (gaussianReal 0 J.toNNReal) :=
  (joint_fit sample m hm).cutoff_limit

theorem joint_zero_probability (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) :=
  (joint_fit sample m hm).zero_probability

theorem exists_joint :
    ∃ m : EstimatorSequence Ω Param, MaximizesInProbability sample logMass domain m ∧
      Consistent P m.estimate (3, 0) ∧
      TendstoInDistribution (rootNError m.estimate (3, 0)) atTop (Singular.proxy 3)
        (fun _ ↦ P) (gaussianReal 0 (Singular.I 3).toNNReal) ∧
      TendstoInDistribution (fun n ω ↦ criticalScale n * (m.estimate n ω).2) atTop positive
        (fun _ ↦ P) (gaussianReal 0 J.toNNReal) ∧
      Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) := by
  obtain ⟨u,hm,hc,hl⟩ := Singular.exists_joint sample (by norm_num : (1 : ℝ) < 3) le_rfl
  exact ⟨u, hm, hc, hl, joint_cutoff_limit sample u hm, joint_zero_probability sample u hm⟩

/-- This event makes no reference to any choice on samples without a maximizer. -/
def atFace (x : Fin n → ℕ) :=
  ∃ p : Param, p ∈ domain ∧ IsMaxOn (logLik x) domain p ∧ p.2 = 0

theorem atFace_iff {p : Param} (x : Fin n → ℕ) (hn : 0 < n) (hp : p ∈ domain)
    (hm : IsMaxOn (logLik x) domain p) : atFace x ↔ p.2 = 0 := by
  refine ⟨?_, fun he ↦ ⟨p, hp, hm, he⟩⟩
  rintro ⟨q, hq, hq', he⟩
  have h := unique_mle x hn (H := univ) convex_univ (p := p) (q := q)
  rw [inter_univ] at h
  rw [h hp hq hm hq']
  exact he

/-- The probability that the joint likelihood has a global maximizer on
the zeta face tends to one half. -/
theorem joint_contact_probability :
    Tendsto (fun n ↦ P {ω | atFace (data sample n ω)}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) := by
  obtain ⟨u,hm,_,_,_,hz⟩ := exists_joint sample
  have hl := ENNReal.Tendsto.sub hz hm (Or.inr ENNReal.zero_ne_top)
  have hu := hz.add hm
  rw [tsub_zero] at hl
  rw [add_zero] at hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine tsub_le_iff_right.mpr ((measure_mono ?_).trans (measure_union_le _ _))
    intro ω hω
    by_cases h : atFace (data sample n ω)
    · exact Or.inl h
    right
    rintro ⟨hp,hmax⟩
    rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
    exact h ((atFace_iff _ hn hp hmax).mpr hω)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hω
  by_cases h : (u.estimate n ω).2 = 0
  · exact Or.inl h
  right
  rintro ⟨hp,hmax⟩
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  exact h ((atFace_iff _ hn hp hmax).mp hω)

end
end Asymptotics.Powbend.Three
end
