module

public import Asymptotics.Families.GenBetaGammaMean
import Asymptotics.Local.BoundAttainment

set_option linter.style.header false

/-! # Measurable fits on compact neighborhoods of the gamma face

Integrable envelopes make the centered change and its log normalizer
continuous in the chart on a common neighborhood. Every nonempty
compact subset there admits a measurable maximizer for each sample size.

## Deviations

This establishes attainment on compact local sets. The sets can be
arbitrary and may impose holds. Global localization is a separate step.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaGammaScore (V score)
open GenBetaGammaFaceChart (correction correction_continuousOn)
variable {q r : ℝ}
local notation "μ" => gammaMeasure q r

theorem rem_continuous (q y : ℝ) : Continuous (rem q y) := by
  have hc : Continuous (fun h : V ↦ correction (√(h 2) * |y|)) :=
    correction_continuousOn.comp_continuous (by fun_prop) (fun _ ↦ by
      apply mem_Ici.mpr
      positivity)
  unfold rem
  fun_prop

theorem centered_continuousOn (hq : 0 < q) (hr : 0 < r) (y : ℝ) :
    ContinuousOn (centered q r y) (Metric.closedBall 0 1 ∩ space) := by
  have hi : ContinuousOn (fun h ↦ ∫ x, rem q x h ∂μ) (Metric.closedBall 0 1 ∩ space) := by
    refine continuousOn_of_dominated (F := fun h x ↦ rem q x h)
      (fun h _ ↦ (rem_meas q h).aestronglyMeasurable) ?_ (major_int hq hr)
      (ae_of_all _ fun x ↦ (rem_continuous q x).continuousOn)
    intro h hh
    have hb : ‖h‖ ≤ 1 := by simpa using hh.1
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_eq_abs]
    refine (rem_bound q x hh.2 hb).trans (mul_le_of_le_one_left ?_ ?_)
    · have := factor_pos q
      unfold major
      positivity
    simpa using pow_le_pow_left₀ (norm_nonneg h) hb 2
  have hd : Continuous (fun h : V ↦ ⟪score q r y, h⟫) := by fun_prop
  refine (hd.continuousOn.add ((rem_continuous q y).continuousOn.sub hi)).congr ?_
  exact fun h hh ↦ centered_eq hq hr hh.2 (by simpa using hh.1) y

theorem partition_local (hq : 0 < q) (hr : 0 < r) :
    ∃ R ∈ Ioc (0 : ℝ) 1, ContinuousOn (partition q r) (Metric.closedBall 0 R ∩ space) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  obtain ⟨c, hc, ρ, hρ, _, hb⟩ := envelope hq hr
  let D : Set V := Metric.closedBall 0 (min ρ 1) ∩ space
  let C := c + 1
  let B (x : ℝ) := (1 + exp (C + q / 2 * |log x| + r / 2 * |x|)) *
    (C * (1 + |log x| + x ^ 2)) ^ 2
  have hi : Integrable B μ := GenBetaGammaTilt.tilted hq hr C
  let F (h : V) (x : ℝ) := exp (centered q r x h)
  have hm (h : V) : AEStronglyMeasurable (F h) μ :=
    ((centered_joint hq hr).comp
      (measurable_id.prodMk (measurable_const (a := h)))).exp.aestronglyMeasurable
  have hu (h : V) (hh : h ∈ D) : ∀ᵐ x ∂μ, ‖F h x‖ ≤ B x := by
    refine ae_of_all _ fun x ↦ ?_
    have hρ' : ‖h‖ ≤ ρ := (show ‖h‖ ≤ min ρ 1 by simpa using hh.1).trans (min_le_left _ _)
    have hC : 1 ≤ C := by unfold C; linarith
    have he : centered q r x h ≤ C + q / 2 * |log x| + r / 2 * |x| := by
      unfold C
      linarith only [(hb h hh.2 hρ' x).2]
    have hp : 1 ≤ C * (1 + |log x| + x ^ 2) :=
      one_le_mul_of_one_le_of_one_le hC (by linarith [abs_nonneg (log x), sq_nonneg x])
    unfold F B
    rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
    refine (exp_le_exp.mpr he).trans ((le_add_of_nonneg_left zero_le_one).trans ?_)
    exact le_mul_of_one_le_right (by positivity) (one_le_pow₀ hp)
  have hs : D ⊆ Metric.closedBall 0 1 ∩ space :=
    fun _ hh ↦ ⟨Metric.closedBall_subset_closedBall (min_le_right _ _) hh.1, hh.2⟩
  have hf : ContinuousOn (fun h ↦ ∫ x, F h x ∂μ) D :=
    continuousOn_of_dominated (fun h _ ↦ hm h) hu hi
      (ae_of_all _ fun x ↦ continuous_exp.comp_continuousOn
        ((centered_continuousOn hq hr x).mono hs))
  refine ⟨min ρ 1, ⟨by positivity, min_le_right _ _⟩, hf.log ?_⟩
  intro h hh
  have hF : Integrable (F h) μ := hi.mono' (hm h) (hu h hh)
  apply ne_of_gt
  apply (integral_pos_iff_support_of_nonneg (fun x ↦ (exp_pos _).le) hF).mpr
  simp [Function.support, exp_ne_zero]

theorem ell_continuous_local (hq : 0 < q) (hr : 0 < r) :
    ∃ R > (0 : ℝ), ∀ y, ContinuousOn (ell q r y) (Metric.closedBall 0 R ∩ space) := by
  obtain ⟨R, hR, hp⟩ := partition_local hq hr
  refine ⟨R, hR.1, fun y ↦ ContinuousOn.sub ?_ hp⟩
  exact (centered_continuousOn hq hr y).mono fun _ hh ↦
    ⟨Metric.closedBall_subset_closedBall hR.2 hh.1, hh.2⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem exists_local_ae (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ) :
    ∃ R > (0 : ℝ), ∀ D : Set V, IsCompact D → D.Nonempty → D ⊆ Metric.closedBall 0 R ∩ space →
      ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P, m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood s (ell q r) n ω) D (m.estimate n ω) := by
  obtain ⟨R, hR, hc⟩ := ell_continuous_local hq hr
  refine ⟨R, hR, fun D hD hn hs ↦ LocalLikelihood.compact_rule s hD hn
    (fun y ↦ (hc y).mono hs) ?_⟩
  exact fun h _ ↦ (ell_joint hq hr).comp (measurable_id.prodMk (measurable_const (a := h)))

theorem exists_local (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ) :
    ∃ R > (0 : ℝ), ∀ D : Set V, IsCompact D → D.Nonempty → D ⊆ Metric.closedBall 0 R ∩ space →
      ∃ m, MaximizesInProbability s (ell q r) D m := by
  obtain ⟨R, hR, h⟩ := exists_local_ae hq hr s
  refine ⟨R, hR, ?_⟩
  intro D hD hn hs
  obtain ⟨m, hm⟩ := h D hD hn hs
  exact ⟨m, tendsto_const_nhds.congr (fun n ↦ (ae_iff.mp (hm n)).symm)⟩

end
end Asymptotics.GenBetaGamma
end
