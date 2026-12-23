module

public import Asymptotics.Families.FKMLProfileFit
public import Asymptotics.Families.FKMLJointReportGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Profiling out both fractional endpoints

The two fits share a sample and therefore the same optimized endpoint
gains. Subtraction cancels these terms before taking the weak limit.
The resulting likelihood ratio depends only on the information distance
between the unrestricted shape vector and its projection.

## Deviations
The null set is the intersection of the fitted square with an affine
line through the true shapes, including a point for the zero direction.
Location and scale are free. Both true shapes are strictly fractional.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : Pair} {C : Set Pair} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {T : ℕ → Ω → Chart}

def statistic (s : IIDSample P unitLaw) (t r : ℝ) (Q T : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  2 * (gain s t r Q n w - gain s t r T n w)

def loss (t r : ℝ) (d : Pair) (x : V) := 2 * quadratic t r (x - project t r d x)

/-- Interpretation using the original extended log likelihood on the fitted square. -/
theorem restricted_gain_eq (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : (t, r) ∈ C) (h : Restricted s t r C T) :
    ∀ᶠ i in highProbability P,
      extendedTotal (leftGaps s t r) logE i.1 i.2 (T i.1 i.2) =
        extendedTotal (leftGaps s t r) logE i.1 i.2 (trueParam t r) +
        (gain s t r T i.1 i.2 : EReal) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [competitive s ht hr hc h,
    (chart_limit s ht hr hc h).eventually (localSet_mem ht hr)] with i hi hq
  rw [chart_sum s ht0 hr0 hq hi, chart_sum s ht0 hr0 (htq.symm ▸ hmem)
    (by rw [htq]), htq, ← EReal.coe_add]
  unfold gain totalGain
  rw [add_sub_cancel]

theorem shape_pair (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r (shapeLine t r d) T) :
    TendstoInDistribution (fun n w ↦ (fluctuation t r Q n w,fluctuation t r T n w)) atTop
      (fun x ↦ (x,project t r d x)) (fun _ ↦ P) (multivariateGaussian 0 (info t r)⁻¹) := by
  have hc := (continuous_id (X := V)).prodMk (continuous_project t r d)
  refine limit_of_sub_tendstoInMeasure ((influence_clt s ht hr).continuous_comp hc)
    (fun n ↦ (fluctuation_measurable hm n).prodMk (fluctuation_measurable hn n)) ?_
  exact pair_small (asymptotic_linearity s ht hr hm h) (line_linear s ht hr hn hf)

theorem profile_limit (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r (shapeLine t r d) T) :
    TendstoInDistribution (statistic s t r Q T) atTop (loss t r d)
      (fun _ ↦ P) (multivariateGaussian 0 (info t r)⁻¹) := by
  have hc : Continuous (fun x : V × V ↦ 2 * (quadratic t r x.1 - quadratic t r x.2)) := by
    unfold quadratic
    fun_prop
  have hl := (shape_pair s ht hr hm h hn hf).continuous_comp hc
  have hl' := hl.congr (fun n ↦ ae_of_all P fun _ ↦ rfl)
    (show _ =ᵐ[multivariateGaussian 0 (info t r)⁻¹] loss t r d from
      ae_of_all _ fun x ↦ congrArg (fun a : ℝ ↦ 2 * a) (quadratic_loss ht hr d x))
  refine limit_of_sub_tendstoInMeasure hl' (fun n ↦
    ((gain_measurable s t r hm n).sub (gain_measurable s t r hn n)).const_mul 2) ?_
  have h₁ := (mle s ht hr hm h).2
  have h₂ := line_gain s ht hr hn hf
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
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r (shapeLine t r d) T) :
    TendstoInDistribution (fun n w ↦ (report t r T n w,fluctuation t r T n w)) atTop
      (fun z : Experiment ↦ ((poissonRoot (1 / t) z.1,poissonRoot (1 / r) z.2.1),
        project t r d z.2.2)) (fun _ ↦ P) (experimentLaw t r) := by
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦
      ((x.1.1,x.2.1.1),project t r d x.2.2)) :=
    (show Continuous (fun x : Pair × Pair × V ↦ (x.1.1,x.2.1.1)) by fun_prop).prodMk
      ((continuous_project t r d).comp (continuous_snd.comp continuous_snd))
  have hm (n : ℕ) : AEMeasurable (report t r T n) P := by
    have hq := (measurable_toChart t r).comp_aemeasurable (hn n)
    unfold report scaledReport
    exact (hq.fst.fst.const_mul _).prodMk (hq.fst.snd.const_mul _)
  have hctrl := control s ht hr (line_mem t r d) hn hf
  refine limit_of_sub_tendstoInMeasure (hp.continuous_comp hc)
    (fun n ↦ (hm n).prodMk (fluctuation_measurable hn n)) ?_
  exact pair_small (report_close_of_local s ht hr (Q := T) hctrl.left hctrl.right)
    (line_linear s ht hr hn hf)

end Asymptotics.FKMLProfile
