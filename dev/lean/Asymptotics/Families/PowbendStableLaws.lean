module

public import Asymptotics.Families.PowbendStableRates
public import Asymptotics.Families.PowbendStableComparison
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Power-bend pointwise limits below exponent three

The compensated rank characteristic function specifies an atomless
probability law Q. At u > 0 the limiting cutoff CDF is the Q mass at
or above minus the deterministic drift at u. The cutoff limit is the
same with a held or a fitted exponent. In the latter case it is
independent of the limiting Gaussian exponent error.

The exact contact probability vanishes through exponent two and is
Q [0, ∞) above two. This also describes the probability that the
full likelihood admits a maximizer on the zero-cutoff face.

## Deviations

These are mathematical global fits at true cutoff zero with
1 < s < 3. The stable law is specified by its characteristic function
and compensation convention.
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

variable (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)
  {Q : Measure ℝ} [IsProbabilityMeasure Q]

def contactMass (s : ℝ) (Q : Measure ℝ) := if 2 < s then Q (Ici 0) else 0

theorem contact_limits (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | held sample n ω = 0}) atTop (𝓝 (contactMass s Q)) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 (contactMass s Q)) := by
  unfold contactMass
  split
  next h =>
    have ha := (held_fit sample hs).zero h (compare_zero sample h hu hQ _ (held_tight s))
    have hb := (joint_fit sample m hs hu hm).zero h
      (compare_zero sample h hu hQ _ (exponent_tight sample m hs hu hm))
    simpa only [drift_zero h,neg_zero] using And.intro ha hb
  next h => exact no_contact sample m hs (not_lt.mp h) hm

theorem contact_and_score (hs : 2 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    (hm : MaximizesInProbability sample logMass domain m) (a : ℝ) :
    Tendsto (fun n ↦ P {ω | Singular.score sample n ω ≤ a ∧ (m.estimate n ω).2 = 0})
      atTop (𝓝 (logScoreLaw s (Iic a) * Q (Ici 0))) := by
  have h : 1 < s := by linarith
  let _ := atomless h hu hQ
  have ht := nuisance h hu (show Window s 0 0 0 from ⟨le_rfl,le_rfl,le_rfl,Or.inl hs⟩)
    (exponent_tight sample m h hu hm)
  have hc := (joint_fit sample m h hu hm).contact_pair hs
    (D := drift s) (R := logScoreLaw s) (Q := Q)
    (fun z ↦ compare_scores h (fun _ ↦ measure_singleton _)
      (fun n ↦ (m.measurable_estimate n).fst) (pair_limit sample h hu hQ) ht z) a
  simpa only [drift_zero hs,neg_zero] using hc

def CutoffLaw (s : ℝ) (Q L : Measure ℝ) :=
  PositiveThresholds.Values (fun u ↦ Q (Ici (-drift s u))) L

theorem held_limit (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s) :
    ∃ L : ProbabilityMeasure ℝ, CutoffLaw s Q L ∧
      TendstoInDistribution (fun n ω ↦ scale s n * held sample n ω)
        atTop id (fun _ ↦ P) (L : Measure ℝ) := by
  let _ := atomless hs hu hQ
  exact (held_fit sample hs).weak hs (fun _ ↦ measure_singleton _) (drift_cont hs hu)
    (comparison sample hs hu hQ _ (held_tight s))

theorem joint_limit (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    {L : ProbabilityMeasure ℝ} (hL : CutoffLaw s Q L)
    (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInDistribution (errors m s) atTop (pairProxy s) (fun _ ↦ P)
      ((logScoreLaw s).prod (L : Measure ℝ)) := by
  let _ := atomless hs hu hQ
  obtain ⟨R,hR,_,hw⟩ := common sample m hs hu hm (Q := Q) (fun _ ↦ measure_singleton _)
    (drift_cont hs hu) (comparison sample hs hu hQ)
  obtain rfl := PositiveThresholds.unique (Q := L) (R := R) hL hR
  exact two_rates hs hu hQ m hm hL hw

theorem face_probability (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s) :
    Tendsto (fun n ↦ P {ω | Three.atFace (data sample n ω)}) atTop (𝓝 (contactMass s Q)) := by
  obtain ⟨z,hz,_,_⟩ := Singular.exists_joint sample hs hu.le
  exact true_contact z hz (contact_limits sample z hs hu hQ hz).2

/-- One pair of laws works for every measurable maximizing sequence. -/
theorem laws (hs : 1 < s) (hu : s < 3) :
    ∃ Q : Measure ℝ, ∃ _ : IsProbabilityMeasure Q, NullSingletonClass Q ∧
      charFun Q = characteristic s ∧ ∃ L : ProbabilityMeasure ℝ, CutoffLaw s Q L ∧
      TendstoInDistribution (fun n ω ↦ scale s n * held sample n ω) atTop id
        (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun n ↦ P {ω | held sample n ω = 0}) atTop (𝓝 (contactMass s Q)) ∧
      Tendsto (fun n ↦ P {ω | Three.atFace (data sample n ω)}) atTop (𝓝 (contactMass s Q)) ∧
      ∀ z : EstimatorSequence Ω Param, MaximizesInProbability sample logMass domain z →
        Consistent P z.estimate (s, 0) ∧
        TendstoInDistribution (errors z s) atTop (pairProxy s) (fun _ ↦ P)
          ((logScoreLaw s).prod (L : Measure ℝ)) ∧
        Tendsto (fun n ↦ P {ω | (z.estimate n ω).2 = 0}) atTop (𝓝 (contactMass s Q)) := by
  obtain ⟨Q,hq,ha,hQ,_⟩ := exists_pair sample hs hu
  obtain ⟨L,hL,hc⟩ := held_limit sample hs hu hQ
  obtain ⟨z,hz,_,_⟩ := Singular.exists_joint sample hs hu.le
  refine ⟨Q,hq,ha,hQ,L,hL,hc,(contact_limits sample z hs hu hQ hz).1,
    face_probability sample hs hu hQ,?_⟩
  intro z hz
  exact ⟨consistent sample (valid hs le_rfl) (H := univ) (mem_univ _) z
    (by simpa only [inter_univ] using hz),joint_limit sample z hs hu hQ hL hz,
    (contact_limits sample z hs hu hQ hz).2⟩

end
end Asymptotics.Powbend.Stable
end
