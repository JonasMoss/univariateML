module

public import Asymptotics.Families.FKMLGlobalMLE
public import Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape equations for the global FKML maximum

Consistency places the fitted parameter in the open endpoint chart.
Competitiveness excludes all observations outside the fitted interior.
Holding the fitted endpoints fixed then gives both shape equations.

## Deviations
Stationarity holds with probability tending to one. The score's
definition outside the fitted interior is only a totalization.
-/

@[expose] public section
noncomputable section

open MeasureTheory Filter Topology Set Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def fittedScore (t r : ℝ) (q : Chart) (p : ℝ) : ℝ × ℝ :=
  score q.2.1 q.2.2 (trialProb (spanUnits t r q) (distance t r p q) q.2.1 q.2.2)

theorem fittedScore_truth (ht : 0 < t) (hr : 0 < r) (p : ℝ) :
    fittedScore t r (truth t r) p = score t r (inside p) := by
  have h : 0 < 1+t/r := by positivity
  have he : cdfGap t r (gap t r (inside p)) = inside p := gap_cdf_eq ht r (inside_mem p)
  simp only [fittedScore, trialProb, spanUnits, distance, truth, mul_zero,add_zero,
    mul_div_cancel_left₀ _ h.ne', he]

private theorem open_localSet (t r : ℝ) : IsOpen (localSet t r) := by
  have ha : Continuous (fun z : Chart ↦ z.2.1) := by fun_prop
  have hb : Continuous (fun z : Chart ↦ z.2.2) := by fun_prop
  have hL : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
  exact (isOpen_Ioo.preimage ha).inter
    ((isOpen_Ioo.preimage hb).inter (isOpen_Ioi.preimage hL))

theorem local_score_zero (s : IIDSample P unitLaw) {q : Chart} {n : ℕ} {w : Ω}
    (hq : q ∈ localSet t r)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsLocalMax (likelihood s t r n w) q) :
    ∑ i ∈ Finset.range n, fittedScore t r q (s.obs i w) = 0 := by
  let d := fun i ↦ distance t r (s.obs i w) q
  let p := fun i ↦ trialProb (spanUnits t r q) (d i) q.2.1 q.2.2
  have hu := fun i hi ↦ trial_eq hq.1.1 hq.2.1.1 hq.2.2 (hf i hi)
  apply score_zero (p := p) hq.1.1 hq.2.1.1 hq.2.2 hf
    (fun i hi ↦ (hu i hi).1) (fun i hi ↦ (hu i hi).2)
  intro v
  apply peak_along s (fun x : ℝ ↦ (q.1, q.2.1+x*v.1, q.2.2+x*v.2))
    (by fun_prop) (by simp) hf hm
  exact fun _ _ ↦ rfl

variable [IsProbabilityMeasure P]

theorem global_score_zero (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q) :
    ∀ᶠ i in highProbability P, ∑ j ∈ Finset.range i.1,
      fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := consistent_of_maximizes ht hr _ h
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  have hn := localSet_mem ht hr
  filter_upwards [h,hlim.eventually hn] with i hi hq
  have hm := isMaxOn_toChart s ht0 hr0 hq hi.2
  have hf := supported ht0 hr0 s (hm (mem_of_mem_nhds hn))
  exact local_score_zero s hq hf (hm.isLocalMax ((open_localSet t r).mem_nhds hq))

end Asymptotics.FKMLJoint
