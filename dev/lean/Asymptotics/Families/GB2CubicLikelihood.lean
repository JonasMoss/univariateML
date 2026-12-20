module

public import Asymptotics.Families.GB2CubicProcess
import all Asymptotics.Families.RateupCompactCusp

set_option linter.style.header false

/-! # The likelihood process on a cube-root width window

The exact cubic drift limit controls all smaller widths at once.
Combining this uniform deterministic convergence with the centered
path law gives convergence in the uniform topology of actual likelihood
gains relative to the sharp double Pareto density.

## Deviations

The join and both tail rates are fixed. The reciprocal power ranges
from zero to a fixed constant times the cube-root step.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment RateupCompactCusp
noncomputable section

def driftPath (A B T : ℝ) : Paths :=
  ⟨fun s ↦ -information A B / 2 * width T s ^ 3,
    ((width_continuous T).pow 3).const_mul _⟩

variable {A B T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def likelihood (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (sample : IIDSample P (law A B))
    (n : ℕ) (ω : Ω) : Paths :=
  ⟨fun s ↦ ∑ i ∈ Finset.range n, D A B T n s (sample.obs i ω),
    continuous_finsetSum _ fun _ _ ↦ D_cont hA hB hT n _⟩

theorem likelihood_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (sample : IIDSample P (law A B)) :
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      TendstoInDistribution (likelihood hA hB hT sample) atTop
        (fun f : Paths ↦ f + driftPath A B T) (fun _ ↦ P) (Q : Measure Paths) := by
  obtain ⟨Q,hQ,hm⟩ := centered_limit hA hB hT sample
  have hd : Tendsto (fun w ↦ (∫ x, ratio A B w x ∂law A B)/w^3)
      (𝓝[>] 0) (𝓝 (-information A B/2)) := by
    apply (actual_drift hA hB).congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    rw [ratio_mean hA hB (show 0 < w from hw).le]
    rfl
  exact ⟨Q,hm,drift_window hT hQ hd (by simp) (d := driftPath A B T) (fun _ ↦ rfl) fun n ω s ↦ by
    simp [likelihood,centeredPath,D,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_range,nsmul_eq_mul]⟩

end
end Asymptotics.GB2Cubic
end
