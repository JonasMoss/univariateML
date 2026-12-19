module

public import Asymptotics.Basic.Model

set_option linter.style.header false

/-! # Maximizers of an extended-real likelihood

`ExtendedMaximizes` and `ExtendedNearMaximizes` mirror
`MaximizesInProbability` for log-likelihoods with values in `EReal`,
so a fit may range over a domain where the likelihood can be $-\infty$.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

-- Use the same probability convention as MaximizesInProbability, but
-- with the extended likelihood on the full parameter domain.
@[expose] def ExtendedMaximizes {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    (s : IIDSample P ν) (L : ℝ → E → EReal) (D : Set E) (m : EstimatorSequence Ω E) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈D ∧
    IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n,L (s.obs i w) q) D (m.estimate n w))})
    atTop (𝓝 0)

/-- Total log-likelihood error tending to zero in probability is the
near-maximizer convention used for the Gaussian limit. -/
@[expose] def ExtendedNearMaximizes {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    (s : IIDSample P ν) (L : ℝ → E → EReal) (D : Set E) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈D ∧ ∀ q∈D,
    (∑ i ∈ Finset.range n,L (s.obs i w) q) ≤
      (∑ i ∈ Finset.range n,L (s.obs i w) (m.estimate n w))+(slack n w:EReal))})
    atTop (𝓝 0)

theorem ExtendedMaximizes.near_zero {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    {s : IIDSample P ν} {L : ℝ → E → EReal} {D : Set E} {m : EstimatorSequence Ω E}
    (hm : ExtendedMaximizes s L D m) :
    ExtendedNearMaximizes s L D m (fun _ _ ↦ 0) := by
  simpa [ExtendedNearMaximizes,ExtendedMaximizes,IsMaxOn,IsMaxFilter,Filter.EventuallyLE] using hm

theorem coe_sum_ereal {ι : Type*} (S : Finset ι) (f : ι→ℝ) :
    ((∑ i∈S,f i : ℝ):EReal)=∑ i∈S,(f i:EReal) := by
  classical
  induction S using Finset.induction_on with
  | empty => simp
  | @insert i S hi ih => rw [Finset.sum_insert hi,Finset.sum_insert hi,EReal.coe_add,ih]

end Asymptotics
