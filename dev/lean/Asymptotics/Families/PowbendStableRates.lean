module

public import Asymptotics.Families.PowbendStablePair
public import Asymptotics.Families.PowbendStableMixed
public import Asymptotics.Families.PowbendStableComparison
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Independent limits for the fitted exponent and power-bend cutoff

In the zero-cutoff model with infinite rank variance, the estimated
exponent has the ordinary normal limit. The cutoff has a faster rate,
and its law is determined by a compensated rank distribution and a
deterministic tilt. The two limits are independent.

## Deviations

Only 1 < s < 3 and true cutoff zero are considered. The estimator
maximizes the mathematical likelihood with probability tending to one.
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

variable {sample : IIDSample P (law (s, 0))} {Q : Measure ℝ} [IsProbabilityMeasure Q]
  {L : Measure ℝ} [IsProbabilityMeasure L] {S : ℕ → Ω → ℝ} {a b : ℝ}

omit [IsProbabilityMeasure P] in
theorem nuisance (hs : 1 < s) (hu : s < 3) (hw : Window s a b u)
    (ht : BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s))) :
    TendstoInMeasure P (criticalValue s u S) atTop (fun _ ↦ -drift s u) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine (drift_probability hs hu hw ht hε).congr fun n ↦ congrArg P (Set.ext fun ω ↦ ?_)
  have hi : criticalValue s u S n ω = -shift s u (S n ω) n := by
    unfold criticalValue shift
    ring
  rw [mem_ofPred_eq,mem_ofPred_eq,hi,dist_neg_neg,Real.dist_eq]

theorem two_rates (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    (m : EstimatorSequence Ω Param) (hm : MaximizesInProbability sample logMass domain m)
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-drift s u))) L)
    (hw : TendstoInDistribution (fun n ω ↦ scale s n * (m.estimate n ω).2)
      atTop id (fun _ ↦ P) L) :
    TendstoInDistribution (errors m s) atTop (pairProxy s) (fun _ ↦ P)
      ((logScoreLaw s).prod L) := by
  let _ := atomless hs hu hQ
  refine joint_estimator hs hu (fun _ ↦ measure_singleton _) (pair_limit sample hs hu hQ)
    m hm ?_ hL hw
  intro u h
  exact nuisance hs hu (a := u) (b := u) ⟨h.le,le_rfl,le_rfl,Or.inr h⟩
    (exponent_tight sample m hs hu hm)

theorem independence (s : ℝ) (L : Measure ℝ) [IsProbabilityMeasure L] :
    IndepFun (fun z ↦ (pairProxy s z).1) (fun z ↦ (pairProxy s z).2)
      ((logScoreLaw s).prod L) := by
  have ha : Measurable (fun x ↦ -x / Singular.I s) := by fun_prop
  exact indepFun_prod ha measurable_id

end
end Asymptotics.Powbend.Stable
end
