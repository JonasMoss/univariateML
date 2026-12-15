module

public import Asymptotics.Families.ParetoShapeBasic
public import Asymptotics.Families.ParetoJointTransfer

set_option linter.style.header false

/-!
# Joint limits from local Pareto threshold and upper shape fits

The chart varies only the threshold and upper shape. The common
transfer lemma reflects the outward shift to report a lower endpoint.

## Deviations

The comparison takes global consistency and local agreement as inputs.
The limit transfer requires exact global optimality with probability tending
to one. The two normalizations may diverge at different rates.
-/

public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoShapeGlobal

open ParetoClanMoving
open ParetoThresholdGlobal (excesses)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Comparison on the finite part of the joint likelihood. -/
theorem dominates (p : GB2.Parameter) (t : ℝ) {n : ℕ} (d : Fin n → ℝ)
    {x m : ℝ × ℝ} (hx : 0 < x.2) (hf : ∀ i, 0 < d i + x.1)
    (hm : IsMaxOn (fun q ↦ ∑ i, criterion p (t + d i) q) region m) :
    (∀ i, 0 < d i + (t - m.1)) ∧ outward p d x ≤ outward p d (t - m.1, m.2) :=
  ParetoJointTransfer.dominates params p t d hx hf hm

/-- Consequence of strict concavity on a neighborhood of truth intersected
with the feasible region, in the coordinates used by the local fits. -/
@[expose] def OutwardAgreement (p : GB2.Parameter)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) : Prop :=
  ParetoJointTransfer.OutwardAgreement params (p 2) p sample

/-- Compare in the outward chart before applying either normalization. -/
theorem physical_agreement (p : GB2.Parameter) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m)
    (hc : Consistent P m.estimate (t, p 2)) (hag : OutwardAgreement p (excesses t p s))
    {x : ℕ → Ω → ℝ × ℝ} (hx : Consistent P x (0, p 2))
    (hl : Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧
      (∀ i : Fin n, 0 < (excesses t p s).obs i ω + (x n ω).1) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ (t - (m.estimate n ω).1, (m.estimate n ω).2)})
      atTop (𝓝 0) :=
  ParetoJointTransfer.physical_agreement params (p 2) p t s m hm hc hag hx hl

variable [IsProbabilityMeasure P]

/-- Joint global law for the physical threshold and upper shape. Only the first
component of the outward limit changes sign. -/
theorem reflected_limit (p : GB2.Parameter) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m)
    (hc : Consistent P m.estimate (t, p 2)) (hag : OutwardAgreement p (excesses t p s))
    {x : ℕ → Ω → ℝ × ℝ} {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    (hl : Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧
      (∀ i : Fin n, 0 < (excesses t p s).obs i ω + (x n ω).1) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0))
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → ℝ × ℝ}
    (hx : TendstoInDistribution (fun n ω ↦
      (r n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p 2))) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦
      (r n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - p 2)))
      atTop (fun z ↦ (-(Z z).1, (Z z).2)) (fun _ ↦ P) Q :=
  ParetoJointTransfer.reflected_limit params (p 2) p t s m hm hc hag hr hl hx

end Asymptotics.ParetoShapeGlobal
end
