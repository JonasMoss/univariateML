module

public import Asymptotics.Families.HuberCoreRefit
public import Asymptotics.Families.HuberCoreLikelihood
public import Asymptotics.Basic.Limit
import TauCeti.MeasureTheory.Constructions.BorelSpace.ContinuousMap

set_option linter.style.header false

/-! # Plug-in location and scale for the Huber core

At standardized Laplace truth, a common data-dependent location and
effective scale may replace the true values throughout the gain path.

## Deviations

Root-n tightness of the two nuisance errors is a hypothesis. At nonpositive
scale the formula supplies only a fallback value. Root-n tightness forces
the probability of such a scale to vanish.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberCore
open LeftHuberLaplaceMoments
open GB2Cubic (Paths step width width_bounds step_nonneg scaled_width)
noncomputable section

variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Gain against the Laplace model at the same standardized location m
and effective scale b. -/
def refitted (hT : 0 < T) (sample : IIDSample P law) (n : ℕ) (ω : Ω) (m b : ℝ) : Paths :=
  ⟨fun s ↦ ∑ i ∈ Finset.range n, D T n s ((sample.obs i ω - m)/b),
    continuous_finsetSum _ fun _ _ ↦ D_cont hT n _⟩

omit [IsProbabilityMeasure P] in
theorem refitted_aemeasurable (hT : 0 < T) (sample : IIDSample P law)
    (n : ℕ) {m b : Ω → ℝ} (hm : AEMeasurable m P) (hb : AEMeasurable b P) :
    AEMeasurable (fun ω ↦ refitted hT sample n ω (m ω) (b ω)) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro s
  change AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n, D T n s ((sample.obs i ω - m ω)/b ω)) P
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    (D_meas hT n s).comp_aemeasurable (((sample.law i).aemeasurable.sub hm).div hb)

theorem refitted_locScale_sub_tendsto (hT : 0 < T) (sample : IIDSample P law)
    {m b : ℕ → Ω → ℝ}
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * m n ω, sqrt n * (b n ω - 1)))) :
    TendstoInMeasure P (fun n ω ↦ refitted hT sample n ω (m n ω) (b n ω) -
      likelihood hT sample n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := ht _ hη'
  filter_upwards [hr,(uniform_gain hT sample hR hε).eventually (Iio_mem_nhds hη'),
    eventually_gt_atTop (0:ℕ)] with n hn he hn'
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hω
  by_cases hlarge : R < ‖(sqrt n * m n ω, sqrt n * (b n ω - 1))‖
  · exact Or.inl hlarge
  have hp : 0 < sqrt n := by positivity
  have hsmall := le_of_not_gt hlarge
  rw [Prod.norm_def,max_le_iff] at hsmall
  have hd {u : ℝ} (hu : ‖sqrt n * u‖ ≤ R) : |u| ≤ R / sqrt n := by
    rwa [le_div_iff₀ hp,mul_comm,← abs_of_pos hp,← abs_mul,← Real.norm_eq_abs]
  right
  by_contra herr
  have h : dist (refitted hT sample n ω (m n ω) (b n ω)) (likelihood hT sample n ω) < ε := by
    apply ContinuousMap.dist_lt_of_nonempty
    intro s
    rw [Real.dist_eq]
    exact lt_of_not_ge fun h ↦ herr ⟨_,_,_,hd hsmall.1,hd hsmall.2,
      ⟨scaled_width hT n s,mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg n)⟩,h⟩
  rw [dist_eq_norm] at h
  exact h.not_ge hω

end
end Asymptotics.HuberCore
end
