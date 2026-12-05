module
public import Asymptotics.Families.SgedPositiveReportedChart
public import Asymptotics.Families.SgedFixedPullback
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
local notation "V" => SgedRegular.V
local notation "W" => EuclideanSpace ℝ (Fin 3)
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

def reportPoint (p : V) (hp : p∈reportedDomain) : InteriorPoint V :=
  ⟨reportedDomain,reportedDomain_open,p,hp⟩

noncomputable def reportedSlice (p : V) (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (t : F) : InteriorPoint F :=
  Held.point (Held.includeCoordinates e) (reportPoint p hp) t

noncomputable def reportedToRate (p : V) (e : Fin k ↪ Fin 4) (t : F) (z : F) : W :=
  fixedRateReport (SgedRegular.chart p) (SgedRegular.chart (Held.chart (Held.includeCoordinates e) p t z))

noncomputable def rateToReported (p : V) (e : Fin k ↪ Fin 4) (t : F) (u : W) : F :=
  t+(Held.includeCoordinates e).adjoint (SgedRegular.report (fixedRateChart (SgedRegular.chart p) u)-p)

theorem shape_held (p : V) (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e) (t z : F) :
    Held.chart (Held.includeCoordinates e) p t z 2=p 2 := by
  unfold Held.chart
  rw [PiLp.add_apply,Held.includeCoordinates_held e _ hν,add_zero]

theorem reportedToRate_truth (p : V) (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (t : F) :
    reportedToRate p e t t=fixedTruth (SgedRegular.chart p) := by
  unfold reportedToRate
  rw [show Held.chart (Held.includeCoordinates e) p t t=p by simp [Held.chart]]
  have h := fixedRateReport_chart (chart_mem hp) (fixedTruth_mem (SgedRegular.chart p))
  rwa [fixedRateChart_truth] at h

theorem reportedToRate_mem {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e)
    (t z : F) (hz : z∈(reportedSlice p hp e t).domain) :
    reportedToRate p e t z∈fixedRateDomain := by
  let q := Held.chart (Held.includeCoordinates e) p t z
  have hq : q∈reportedDomain := hz
  have h : SgedRegular.chart q∈fixedDomain (SgedRegular.chart p).1 := by
    refine ⟨chart_mem hq,?_⟩
    exact shape_held p e hν t z
  exact fixedRateReport_mem (chart_mem hp) h

theorem rateToReported_inverse {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4)
    (hν : (2:Fin 4)∉range e) (t z : F) (hz : z∈(reportedSlice p hp e t).domain) :
    rateToReported p e t (reportedToRate p e t z)=z := by
  let q := Held.chart (Held.includeCoordinates e) p t z
  have hq : q∈reportedDomain := hz
  have h : SgedRegular.chart q∈fixedDomain (SgedRegular.chart p).1 := ⟨chart_mem hq,shape_held p e hν t z⟩
  unfold rateToReported reportedToRate
  change t+(Held.includeCoordinates e).adjoint (SgedRegular.report (fixedRateChart (SgedRegular.chart p)
    (fixedRateReport (SgedRegular.chart p) (SgedRegular.chart q)))-p)=z
  rw [fixedRateChart_report (chart_mem hp) h,report_chart hq]
  have he : q-p=Held.includeCoordinates e (z-t) := by simp [q,Held.chart]
  rw [he]
  ext i
  rw [PiLp.add_apply,Held.includeCoordinates_adjoint_apply,Held.includeCoordinates_free,PiLp.sub_apply]
  ring

theorem reportedToRate_measurable (p : V) (e : Fin k ↪ Fin 4) (t : F) :
    Measurable (reportedToRate p e t) :=
  (fixedRateReport_measurable _).comp (SgedRegular.chart_measurable.comp (by unfold Held.chart;fun_prop))

theorem reportedToRate_contDiffAt {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (t : F) :
    ContDiffAt ℝ 2 (reportedToRate p e t) t := by
  have h : ContDiffAt ℝ 2 (Held.chart (Held.includeCoordinates e) p t) t := by unfold Held.chart;fun_prop
  have ht : Held.chart (Held.includeCoordinates e) p t t=p := by simp [Held.chart]
  have h' : ContDiffAt ℝ 2 SgedRegular.chart (Held.chart (Held.includeCoordinates e) p t t) := by rw [ht]; exact chart_contDiffAt hp
  have h'' : ContDiffAt ℝ 2 (fixedRateReport (SgedRegular.chart p))
      ((SgedRegular.chart ∘ Held.chart (Held.includeCoordinates e) p t) t) := by
    rw [Function.comp_apply,ht]
    exact fixedRateReport_contDiffAt (chart_mem hp) (chart_mem hp)
  exact h''.comp t (h'.comp t h)

theorem rateToReported_contDiffAt {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (t : F) :
    ContDiffAt ℝ 2 (rateToReported p e t) (fixedTruth (SgedRegular.chart p)) := by
  have h : ContDiffAt ℝ 2 (fixedRateChart (SgedRegular.chart p)) (fixedTruth (SgedRegular.chart p)) :=
    fixedRateChart_contDiffAt (fixedTruth_mem _)
  have h' : ContDiffAt ℝ 2 SgedRegular.report (fixedRateChart (SgedRegular.chart p) (fixedTruth (SgedRegular.chart p))) := by
    rw [fixedRateChart_truth]
    exact report_contDiffAt (chart_mem hp)
  have h'' := h'.comp _ h
  unfold rateToReported
  exact contDiffAt_const.add ((Held.includeCoordinates e).adjoint.contDiff.contDiffAt.comp _ (h''.sub contDiffAt_const))

theorem reportedToRate_derivative_injective {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4)
    (hν : (2:Fin 4)∉range e) (t : F) :
    Function.Injective (fderiv ℝ (reportedToRate p e t) t) := by
  have hf := (reportedToRate_contDiffAt hp e t).differentiableAt (by norm_num : (2:ℕ∞ω)≠0)
  have hg : DifferentiableAt ℝ (rateToReported p e t) (reportedToRate p e t t) := by
    rw [reportedToRate_truth p hp e t]
    exact (rateToReported_contDiffAt hp e t).differentiableAt (by norm_num : (2:ℕ∞ω)≠0)
  have hd := hg.hasFDerivAt.comp t hf.hasFDerivAt
  have he : rateToReported p e t ∘ reportedToRate p e t=ᶠ[𝓝 t] id := by
    filter_upwards [(reportedSlice p hp e t).isOpen_domain.mem_nhds (reportedSlice p hp e t).truth_mem] with z hz
    exact rateToReported_inverse hp e hν t z hz
  have h := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id t)
  intro x y hxy
  have hh := congrArg (fun L : F →L[ℝ] F ↦ L x-L y) h
  simp [hxy] at hh
  exact sub_eq_zero.mp hh.symm

theorem reportedCriterion_eq {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e)
    (t z : F) (hz : z∈(reportedSlice p hp e t).domain) (x : ℝ) :
    fixedCriterion (SgedRegular.chart p) x (reportedToRate p e t z)=
      SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z) := by
  let q := Held.chart (Held.includeCoordinates e) p t z
  have hq : q∈reportedDomain := hz
  have h : SgedRegular.chart q∈fixedDomain (SgedRegular.chart p).1 := ⟨chart_mem hq,shape_held p e hν t z⟩
  rw [fixedCriterion_eq (chart_mem hp) (reportedToRate_mem hp e hν t z hz)]
  unfold reportedToRate SgedRegular.logDensity
  exact congrArg (SgedKernel.logDensity x) (fixedRateChart_report (chart_mem hp) h)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Every nonempty free-coordinate subset of the reported mean, standard
deviation and skewness, with shape held anywhere in (1/2,1]. The exact
information is the Jacobian congruence of the explicit kernel information. -/
theorem held_fixed_shape_reported_mle_limit {p : V} (hp : p∈reportedDomain) (hv : 1/2<p 2) (hv1 : p 2≤1)
    (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e) (t : F)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z))
      (reportedSlice p hp e t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information (fderiv ℝ (reportedToRate p e t) t) (explicitInformation (SgedRegular.chart p))) := by
  let q := SgedRegular.chart p
  let θ := reportedSlice p hp e t
  let f := reportedToRate p e t
  let g := rateToReported p e t
  let A := fderiv ℝ f t
  have hq := chart_mem hp
  have hfit : MaximizesInProbability sample (fun x z ↦ fixedCriterion q x (f z)) θ.domain m := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨hgood.1,?_⟩
    intro z hz
    have he (u : F) (hu : u∈θ.domain) :
        sampleLogLikelihood sample (fun x z ↦ fixedCriterion q x (f z)) n w u =
        sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z)) n w u :=
      Finset.sum_congr rfl fun i _ ↦ reportedCriterion_eq hp e hν t u hu _
    change sampleLogLikelihood sample (fun x z ↦ fixedCriterion q x (f z)) n w z≤
      sampleLogLikelihood sample (fun x z ↦ fixedCriterion q x (f z)) n w (m.estimate n w)
    rw [he _ hz,he _ hgood.1]
    exact hgood.2 hz
  have h := fixed_pullback_mle_limit hq hv hv1 sample θ f g A
    (reportedToRate_measurable p e t) (fun z hz ↦ reportedToRate_mem hp e hν t z hz)
    (reportedToRate_truth p hp e t) (rateToReported_inverse hp e hν t)
    (rateToReported_contDiffAt hp e t).continuousAt
    ((reportedToRate_contDiffAt hp e t).differentiableAt (by norm_num : (2:ℕ∞ω)≠0)).hasFDerivAt
    (reportedToRate_derivative_injective hp e hν t) m hfit
  rw [fixedInformation_explicit hq (show 1/2<q.1 from hv)] at h
  exact h
end Asymptotics.SgedSubunit
end
