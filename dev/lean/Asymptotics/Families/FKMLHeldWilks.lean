module

public import Asymptotics.Families.FKMLHeldFit
public import Asymptotics.Families.FKMLJointReportGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint limits and Wilks laws with location, scale or both held

The unrestricted and restricted optimizers share the same limiting
endpoint gains. Only the Gaussian projection loss survives.

## Deviations
Pointwise at fractional truth in normalized physical coordinates.
The fits need not be unique.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : Hold} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {T : ℕ → Ω → Chart}

theorem shape_pair (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (k.null t) T) :
    TendstoInDistribution (fun n w ↦ (fluctuation t r Q n w,fluctuation t r T n w)) atTop
      (fun x ↦ (x,project t r (k.direction t r) x)) (fun _ ↦ P)
        (multivariateGaussian 0 (info t r)⁻¹) := by
  have hc := (continuous_id (X := V)).prodMk (continuous_project t r (k.direction t r))
  refine limit_of_sub_tendstoInMeasure ((influence_clt s ht hr).continuous_comp hc)
    (fun n ↦ (fluctuation_measurable hm n).prodMk (fluctuation_measurable hn n)) ?_
  exact pair_small (asymptotic_linearity s ht hr hm h) (held_linear s ht hr hn hf)

theorem profile_limit (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (k.null t) T) :
    TendstoInDistribution (statistic s t r Q T) atTop (loss t r (k.direction t r))
      (fun _ ↦ P) (multivariateGaussian 0 (info t r)⁻¹) := by
  have hc : Continuous (fun x : V × V ↦ 2 * (quadratic t r x.1 - quadratic t r x.2)) := by
    unfold quadratic
    fun_prop
  have hl := (shape_pair s ht hr hm h hn hf).continuous_comp hc
  have hl' := hl.congr (fun n ↦ ae_of_all P fun _ ↦ rfl)
    (show _ =ᵐ[multivariateGaussian 0 (info t r)⁻¹] loss t r (k.direction t r) from
      ae_of_all _ fun x ↦ congrArg (fun a : ℝ ↦ 2 * a) (quadratic_loss ht hr (k.direction t r) x))
  refine limit_of_sub_tendstoInMeasure hl' (fun n ↦
    ((gain_measurable s t r hm n).sub (gain_measurable s t r hn n)).const_mul 2) ?_
  have h₁ := (mle s ht hr hm h).2
  have h₂ := held_gain s ht hr hn hf
  unfold GainExpansion at h₁ h₂
  have he := (h₁.sub h₂).const_mul 2
  rw [sub_zero,mul_zero] at he
  have hg : Tendsto (fun i ↦ statistic s t r Q T i.1 i.2 -
      2 * (quadratic t r (fluctuation t r Q i.1 i.2) - quadratic t r (fluctuation t r T i.1 i.2)))
      (highProbability P) (𝓝 0) := by
    refine he.congr fun i ↦ ?_
    unfold statistic gain
    ring
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  simpa only [Function.comp_apply, Metric.mem_ball, dist_zero_right, sub_zero, not_lt]
    using highProbability_iff.mp (hg.eventually (Metric.ball_mem_nhds _ hδ))

/-- Both restricted endpoints and both shape estimates on their natural scales. -/
theorem restricted_joint (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (k.null t) T) :
    TendstoInDistribution (fun n w ↦ (report t r T n w,fluctuation t r T n w)) atTop
      (fun z : Experiment ↦ ((poissonRoot (1 / t) z.1,poissonRoot (1 / r) z.2.1),
        project t r (k.direction t r) z.2.2)) (fun _ ↦ P) (experimentLaw t r) := by
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦
      ((x.1.1,x.2.1.1),project t r (k.direction t r) x.2.2)) :=
    (show Continuous (fun x : Pair × Pair × V ↦ (x.1.1,x.2.1.1)) by fun_prop).prodMk
      ((continuous_project t r (k.direction t r)).comp (continuous_snd.comp continuous_snd))
  have hm (n : ℕ) : AEMeasurable (report t r T n) P := by
    have hq := (measurable_toChart t r).comp_aemeasurable (hn n)
    unfold report scaledReport
    exact (hq.fst.fst.const_mul _).prodMk (hq.fst.snd.const_mul _)
  have hctrl := comparisons s ht hr (k.mem t r) hf (k.stable t)
  refine limit_of_sub_tendstoInMeasure (hp.continuous_comp hc)
    (fun n ↦ (hm n).prodMk (fluctuation_measurable hn n)) ?_
  exact pair_small (FKMLHeld.report_close s ht hr (Q := T) hctrl.1 hctrl.2)
    (held_linear s ht hr hn hf)

theorem wilks (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (k.null t) T) :
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw k.df) := by
  have hl := profile_limit s ht hr hm h hn hf
  refine ⟨hl.forall_aemeasurable, aemeasurable_id, ?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hd : (if k.direction t r = 0 then 2 else 1 : ℕ) = k.df := by
    cases k <;> simp [Hold.direction,Hold.df,ht0.ne']
  simpa only [Measure.map_id,loss_law ht hr (k.direction t r),hd] using hl.tendsto

theorem exists_profile (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (k : Hold) :
    ∃ m f : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ domain ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w) domain (m.estimate n w) ∧
        f.estimate n w ∈ domain ∩ k.null t ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w)
          (domain ∩ k.null t) (f.estimate n w)) ∧
      TendstoInDistribution (statistic s t r m.estimate f.estimate) atTop id (fun _ ↦ P)
        (chiSquareLaw k.df) := by
  obtain ⟨m,ha,h,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := selection s ht hr (k.closed t) (k.mem t r)
  refine ⟨m,f,?_,wilks (k := k) s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) h
    (fun n ↦ (f.measurable_estimate n).aemeasurable) ?_⟩
  · filter_upwards [ha,hf] with w hw hw' n hn
    exact ⟨(hw n hn).1,(hw n hn).2,hw' n hn⟩
  · apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw using hw n hn

end Asymptotics.FKMLHeld
