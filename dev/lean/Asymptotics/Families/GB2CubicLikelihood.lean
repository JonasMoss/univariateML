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

variable {A B T : ℝ}

def meanPath (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (n : ℕ) : Paths :=
  ⟨fun s ↦ (n : ℝ) * ∫ x, D A B T n s x ∂law A B, (D_mean hA hB hT n).const_mul _⟩

theorem drift_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    Tendsto (meanPath hA hB hT) atTop (𝓝 (driftPath A B T)) := by
  have hd : Tendsto (fun w ↦ (∫ x, ratio A B w x ∂law A B)/w^3)
      (𝓝[>] 0) (𝓝 (-information A B/2)) := by
    apply (actual_drift hA hB).congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    rw [ratio_mean hA hB (show 0 < w from hw).le]
    rfl
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨δ,hδ,hd'⟩ := Metric.tendsto_nhdsWithin_nhds.mp hd (ε/2/T^3) (by positivity)
  have ht : Tendsto (fun n ↦ step n*T) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T
  filter_upwards [eventually_gt_atTop 0,ht.eventually (gt_mem_nhds hδ)] with n hn hn'
  apply (ContinuousMap.dist_le (half_pos hε).le).mpr ?_ |>.trans_lt (half_lt_self hε)
  intro s
  change dist ((n : ℝ) * ∫ x, ratio A B (step n * width T s) x ∂law A B)
    (-information A B/2 * width T s^3) ≤ ε/2
  obtain ⟨hs,hs'⟩ := width_bounds hT s
  rcases hs.eq_or_lt with hz|hs
  · simp [← hz,(half_pos hε).le]
  have hp := mul_pos (step_pos hn) hs
  have hl := hd' (show step n*width T s ∈ Set.Ioi 0 from hp)
    (by rw [Real.dist_eq,sub_zero,abs_of_pos hp]
        exact (mul_le_mul_of_nonneg_left hs' (step_nonneg n)).trans_lt hn')
  rw [Real.dist_eq] at hl ⊢
  have he (a : ℝ) : (n : ℝ)*a = a/(step n*width T s)^3*width T s^3 := by
    have hh : (n : ℝ) = 1 / step n ^ 3 :=
      (eq_div_iff (pow_pos (step_pos hn) 3).ne').mpr (step_cube hn)
    conv_lhs => lhs; rw [hh]
    have := step_pos hn
    field_simp
  rw [he,← sub_mul,abs_mul,abs_of_pos (pow_pos hs 3)]
  exact (mul_le_mul hl.le (pow_le_pow_left₀ hs.le hs' 3) (by positivity)
    (by positivity)).trans_eq (div_mul_cancel₀ _ (by positivity))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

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
  have hd : TendstoInMeasure P (fun n (_ : Ω) ↦ meanPath hA hB hT n)
      atTop (fun _ ↦ driftPath A B T) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ drift_limit hA hB hT)
  refine ⟨Q,hm,?_⟩
  apply (hQ.add_of_tendstoInMeasure_const hd (fun _ ↦ aemeasurable_const)).congr
  · intro n
    filter_upwards with ω
    ext s
    simp [likelihood,centeredPath,meanPath,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_range,nsmul_eq_mul]
  · exact EventuallyEq.rfl

end
end Asymptotics.GB2Cubic
end
