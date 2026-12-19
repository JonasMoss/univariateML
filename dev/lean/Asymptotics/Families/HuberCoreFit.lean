module

public import Asymptotics.Families.HuberCoreCovariance
public import Asymptotics.Families.HuberGaussianWindow

set_option linter.style.header false

/-! # Compact Huber tuning and gain at Laplace truth

A measurable winner exists. Every maximizing choice has the same
joint limit, whose two components are strictly positive almost surely.
A positive cutoff beats the specified Laplace likelihood with
probability tending to one on every positive cube-root window.

## Deviations

The comparison is with the specified Laplace truth. The effective
scale and location are held fixed throughout this search.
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

variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem conditions (hT : 0 < T) : CubicGaussian.Conditions T (1/20) (covariance T) :=
  ⟨cov_psd hT,by simp [covariance,cov],by simp [covariance,cov],
    fun s ↦ cov_diag (width_bounds hT s).1,tilt_cont hT,tilt_strict hT,cov_vanish hT⟩

theorem penalty_eq (T : ℝ) : driftPath T = CubicGaussian.penalty T (1/20) := by
  ext s
  simp only [driftPath,CubicGaussian.penalty,ContinuousMap.coe_mk]
  ring

theorem fit_limit (hT : 0 < T) (sample : IIDSample P law) :
    let L := likelihood hT sample
    ∃ Q : ProbabilityMeasure Paths, Marginals T Q ∧
      (∀ᵐ f ∂(Q : Measure Paths), 0 < (CubicGaussian.solution T (1/20) f).1 ∧
        0 < (CubicGaussian.solution T (1/20) f).2) ∧
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (CubicGaussian.solution T (1/20)) (fun _ ↦ P) (Q : Measure Paths) := by
  intro L
  obtain ⟨Q,hm,hL⟩ := likelihood_limit hT sample
  rw [penalty_eq] at hL
  exact ⟨Q,hm,CubicGaussian.positive (conditions hT) hm hT (by norm_num),
    CubicGaussian.report_of_path_limit (conditions hT) (by norm_num) hT hm hL⟩

/-- Joint law of the cutoff in sixth-root units and the log gain. -/
theorem tuning_limit (hT : 0 < T) (sample : IIDSample P law) :
    let L := likelihood hT sample
    ∃ Q : ProbabilityMeasure Paths, Marginals T Q ∧
      TendstoInDistribution (fun n ω ↦ let g := L n ω
        (sqrt (width T (best g)),g (best g))) atTop
        (Prod.map sqrt id ∘ CubicGaussian.solution T (1/20)) (fun _ ↦ P)
        (Q : Measure Paths) := by
  intro L
  obtain ⟨Q,hm,_,ha,h⟩ := fit_limit hT sample
  have hl := h _ ha (by simp [best_max])
  exact ⟨Q,hm,hl.continuous_comp (continuous_sqrt.prodMap continuous_id)⟩

theorem beat_truth (hT : 0 < T) (sample : IIDSample P law) :
    Tendsto (fun n ↦ P {ω | ∀ ε : ℝ, 0 < ε → ε ^ 2 ≤ step n * T →
      (∑ i ∈ Finset.range n, HuberRegular.logDensity (sample.obs i ω)
        (WithLp.toLp 2 ![0,ε,ε])) ≤
        ∑ i ∈ Finset.range n, (-log 2 - |sample.obs i ω|)}) atTop (𝓝 0) := by
  obtain ⟨M,hm,hL⟩ := likelihood_limit hT sample
  let F := {f : Paths | ∀ s, f s ≤ 0}
  have hf : IsClosed F := by
    simp only [F,ofPred_forall]
    exact isClosed_iInter fun s ↦ isClosed_le (continuous_eval_const s) continuous_const
  have h0 : (M : Measure Paths).map (fun f ↦ f + driftPath T) F = 0 := by
    rw [Measure.map_apply_of_aemeasurable hL.aemeasurable_limit hf.measurableSet]
    apply measure_eq_zero_iff_ae_notMem.mpr
    rw [penalty_eq]
    filter_upwards [CubicGaussian.positive (conditions hT) hm hT (by norm_num)] with f hg
    exact fun h ↦ hg.2.not_ge (h _)
  have hl := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hL.tendsto hf
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro ε hε
  have he := eventually_lt_of_limsup_lt (hl.trans_lt (h0.trans_lt hε))
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (likelihood hT sample n)) F)
      from ⟨⊤,.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change (P.map (likelihood hT sample n)) F < ε at hn
  rw [Measure.map_apply_of_aemeasurable (hL.forall_aemeasurable n) hf.measurableSet] at hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  intro ω hw s
  rcases (scaled_width hT n s).eq_or_lt with hz|hp
  · simp [likelihood,D,← hz]
  rw [likelihood_eq hT sample n ω s (sqrt_pos.mpr hp) (sq_sqrt hp.le),
    Finset.sum_sub_distrib]
  exact sub_nonpos.mpr (hw _ (sqrt_pos.mpr hp) (by
    rw [sq_sqrt hp.le]
    exact mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg _)))

end
end Asymptotics.HuberCore
end
