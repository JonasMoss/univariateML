module

public import Asymptotics.Families.HuberCoreProcess
import all Asymptotics.Families.RateupCompactCusp

set_option linter.style.header false

/-! # Huber likelihood on a compact cube-root window

The mean of the normalized log ratio has a cubic leading term.
Its scalar expansion controls the whole window, including zero.
Adding this continuous drift gives the actual likelihood process.

## Deviations

The Laplace location and effective scale are held fixed at truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open LeftHuberLaplaceFDD
open GB2Cubic (Window Paths width step lo hi width_bounds width_continuous step_limit
  step_cube step_pos step_nonneg scaled_width width_lo width_hi width_strict best best_max
  best_measurable outcome outcome_continuous radius radius_pos radius_limit near width_near)
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

open RateupCompactCusp

def driftPath (T : ℝ) : Paths :=
  ⟨fun s ↦ -(1/40 : ℝ) * width T s ^ 3,
    ((width_continuous T).pow 3).const_mul _⟩

variable {T : ℝ}

def meanPath (hT : 0 < T) (n : ℕ) : Paths :=
  ⟨fun s ↦ (n : ℝ) * ∫ x, D T n s x ∂law, (D_mean hT n).const_mul _⟩

theorem drift_limit (hT : 0 < T) :
    Tendsto (meanPath hT) atTop (𝓝 (driftPath T)) := by
  have hd : Tendsto (fun w ↦ (∫ x, contrast w x ∂law)/w^3)
      (𝓝[>] 0) (𝓝 (-(1/40 : ℝ))) := by
    apply drift.congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    rw [ratio_mean (show 0 < w from hw).le]
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨δ,hδ,hd'⟩ := Metric.tendsto_nhdsWithin_nhds.mp hd (ε/2/T^3) (by positivity)
  have ht : Tendsto (fun n ↦ step n*T) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T
  filter_upwards [eventually_gt_atTop 0,ht.eventually (gt_mem_nhds hδ)] with n hn hn'
  apply (ContinuousMap.dist_le (half_pos hε).le).mpr ?_ |>.trans_lt (half_lt_self hε)
  intro s
  change dist ((n : ℝ) * ∫ x, contrast (step n * width T s) x ∂law)
    (-(1/40 : ℝ) * width T s^3) ≤ ε/2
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

def likelihood (hT : 0 < T) (sample : IIDSample P (law))
    (n : ℕ) (ω : Ω) : Paths :=
  ⟨fun s ↦ ∑ i ∈ Finset.range n, D T n s (sample.obs i ω),
    continuous_finsetSum _ fun _ _ ↦ D_cont hT n _⟩

theorem likelihood_limit (hT : 0 < T)
    (sample : IIDSample P (law)) :
    ∃ Q : ProbabilityMeasure Paths, Marginals T Q ∧
      TendstoInDistribution (likelihood hT sample) atTop
        (fun f : Paths ↦ f + driftPath T) (fun _ ↦ P) (Q : Measure Paths) := by
  obtain ⟨Q,hQ,hm⟩ := centered_limit hT sample
  have hd : TendstoInMeasure P (fun n (_ : Ω) ↦ meanPath hT n)
      atTop (fun _ ↦ driftPath T) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ drift_limit hT)
  refine ⟨Q,hm,?_⟩
  apply (hQ.add_of_tendstoInMeasure_const hd (fun _ ↦ aemeasurable_const)).congr
  · intro n
    filter_upwards with ω
    ext s
    simp [likelihood,centeredPath,meanPath,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_range,nsmul_eq_mul]
  · exact EventuallyEq.rfl

omit [IsProbabilityMeasure P] in
/-- In the positive-width part of the window the process is the
ordinary Huber log likelihood gain over the true Laplace law. -/
theorem likelihood_eq (hT : 0 < T) (sample : IIDSample P law) (n : ℕ) (ω : Ω)
    (s : Window) {ε : ℝ} (hε : 0 < ε) (he : ε ^ 2 = step n * width T s) :
    likelihood hT sample n ω s =
      ∑ i ∈ Finset.range n, (HuberRegular.logDensity (sample.obs i ω)
        (WithLp.toLp 2 ![0,ε,ε]) - (-log 2 - |sample.obs i ω|)) := by
  simp only [likelihood,ContinuousMap.coe_mk,D,← he,original_contrast hε]

end
end Asymptotics.HuberCore
end
