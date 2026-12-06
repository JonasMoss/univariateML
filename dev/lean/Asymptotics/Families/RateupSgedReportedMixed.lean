module

public import Asymptotics.Families.RateupSgedMixedChart
import all Asymptotics.Families.RateupSgedMixedChart
import all Asymptotics.Families.RateupSgedHeldFast
import all Asymptotics.Families.RateupSgedHeldGeometry
import all Asymptotics.Families.SgedPositiveReportedChart
import all Asymptotics.Families.SgedReportedChart
import all Asymptotics.Families.SgedFixedShapeJoint
import Mathlib.Analysis.Calculus.ContDiff.WithLp

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal ContDiff
namespace Asymptotics.RateupSgedReportedMixed
open SgedRegular (V chart report joinOffset chart_join_eq)
open SgedSubunit (domain reportedDomain fixedRateReport fixedRateChart fixedRateDomain fixedTruth fixedCriterion fixedRateReport_mem
  fixedRateChart_report fixedRateReport_contDiffAt fixedRateReport_measurable fixedRateChart_contDiffAt)
open SgedKernel (Parameter)
open RateupSgedMixedChart RateupSgedHeldGeometry RateupSgedHeldFast RateupGlobalWindows
local notation "W" => EuclideanSpace ℝ (Fin 3)
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]

noncomputable def kernelMixedChart {p : Parameter} (hp : p∈domain) {t₀ : E}
    (q : ℝ×E→Parameter) (D : Set (ℝ×E))
    (hq : Measurable q) (hqd : DifferentiableAt ℝ q (p.2.1,t₀))
    (htruth : q (p.2.1,t₀)=p) (hshape : ∀ z,(q z).1=p.1) (hjoin : ∀ z,(q z).2.1=z.1)
    (hvalid : ∀ z∈D,q z∈domain) (hnear : D∈𝓝 (p.2.1,t₀))
    (f : W→E) (hfd : DifferentiableAt ℝ f (fixedTruth p))
    (hinv : ∀ z∈D,f (fixedRateReport p (q z))=z.2) : MixedChart p t₀ := by
  have hdiff := ((fixedRateReport_contDiffAt hp (show q (p.2.1,t₀)∈domain by rwa [htruth])).differentiableAt (by norm_num)).comp _ hqd
  exact {
    map := fixedRateReport p ∘ q
    domain := D
    measurable_map := (fixedRateReport_measurable p).comp hq
    D := fderiv ℝ (fixedRateReport p ∘ q) (p.2.1,t₀)
    differentiable_map := hdiff.hasFDerivAt
    truth := by rw [Function.comp_apply,htruth]; simp [fixedRateReport,fixedTruth,hp.2.1.ne',hp.2.2.ne']
    join := hjoin
    valid := fun z hz ↦ fixedRateReport_mem hp ⟨hvalid z hz,hshape z⟩
    near := hnear
    inverse := f
    inverse_diff := hfd
    inverse_eq := hinv
  }

noncomputable def input (p : V) (μ σ ξ : ℝ) : V := WithLp.toLp 2 ![μ,σ,p 2,ξ]

theorem input_measurable (p : V) :
    Measurable (fun z : ℝ×ℝ×ℝ ↦ input p z.1 z.2.1 z.2.2) := by
  unfold input
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> simp <;> fun_prop

theorem input_contDiff (p : V) : ContDiff ℝ 2 (fun z : ℝ×ℝ×ℝ ↦ input p z.1 z.2.1 z.2.2) := by
  unfold input
  apply contDiff_piLp' 2
  intro i
  fin_cases i <;> simp <;> fun_prop

theorem input_truth (p : V) : input p (p 0) (p 1) (p 3)=p := by
  ext i; fin_cases i <;> rfl

noncomputable def meanCurve (p : V) (z : ℝ×ℝ) : Parameter := meanSdChart (p 2) (p 0) z.2 z.1
noncomputable def meanDomain (p : V) : Set (ℝ×ℝ) :=
  {z | 0<z.2 ∧ 0<widthProduct (p 2) z.2 ((p 0-z.1)/SgedRegular.halfMoment (p 2))}

theorem meanCurve_truth {p : V} (hp : p∈reportedDomain) : meanCurve p ((chart p).2.1,p 1)=chart p :=
  sdCurve_truth hp

theorem meanCurve_mem {p : V} (hp : p∈reportedDomain) {z : ℝ×ℝ} (hz : z∈meanDomain p) :
    meanCurve p z∈domain := sdChart_mem hp.2.1 hz.2

theorem meanCurve_report {p : V} (hp : p∈reportedDomain) {z : ℝ×ℝ} (hz : z∈meanDomain p) :
    report (meanCurve p z)=input p (p 0) z.2 (report (meanCurve p z) 3) := by
  have H := meanSdChart_report hp.2.1 hz.1 hz.2
  ext i
  fin_cases i
  · exact H.1
  · exact H.2
  · rfl
  · rfl

theorem meanCurve_differentiable {p : V} (hp : p∈reportedDomain) :
    DifferentiableAt ℝ (meanCurve p) ((chart p).2.1,p 1) := by
  let d (z : ℝ×ℝ) := (p 0-z.1)/SgedRegular.halfMoment (p 2)
  let g (z : ℝ×ℝ) := (d z)^2+4*widthProduct (p 2) z.2 (d z)
  have hd : DifferentiableAt ℝ d ((chart p).2.1,p 1) := by unfold d; fun_prop
  have hg : DifferentiableAt ℝ g ((chart p).2.1,p 1) := by unfold g widthProduct d; fun_prop
  have hpos : 0<g ((chart p).2.1,p 1) := add_pos_of_nonneg_of_pos (sq_nonneg _) (mul_pos (by norm_num) (sdDomain_truth hp))
  have hB : DifferentiableAt ℝ (fun z ↦ sqrt (g z)) ((chart p).2.1,p 1) := hg.sqrt hpos.ne'
  change DifferentiableAt ℝ (fun z : ℝ×ℝ ↦ (p 2,z.1,(sqrt (g z)-d z)/2,(sqrt (g z)+d z)/2)) ((chart p).2.1,p 1)
  have hl : DifferentiableAt ℝ (fun z : ℝ×ℝ ↦ (sqrt (g z)-d z)/2) ((chart p).2.1,p 1) := by simpa [div_eq_mul_inv] using (hB.sub hd).mul_const (2:ℝ)⁻¹
  have hr : DifferentiableAt ℝ (fun z : ℝ×ℝ ↦ (sqrt (g z)+d z)/2) ((chart p).2.1,p 1) := by simpa [div_eq_mul_inv] using (hB.add hd).mul_const (2:ℝ)⁻¹
  exact (differentiableAt_const (c:=p 2)).prodMk (differentiableAt_fst.prodMk (hl.prodMk hr))

theorem rateReport_diff {p : Parameter} (hp : p∈domain) :
    DifferentiableAt ℝ (report ∘ fixedRateChart p) (fixedTruth p) := by
  have hC := fixedRateChart_contDiffAt (p:=p) (SgedSubunit.fixedTruth_mem p)
  have hq : fixedRateChart p (fixedTruth p)∈domain := by rw [SgedSubunit.fixedRateChart_truth]; exact hp
  exact ((SgedSubunit.report_contDiffAt hq).differentiableAt (by norm_num)).comp _ (hC.differentiableAt (by norm_num))

noncomputable def meanMixedChart {p : V} (hp : p∈reportedDomain) : MixedChart (chart p) (p 1) := by
  have hq := SgedSubunit.chart_mem hp
  let f (u : W) := report (fixedRateChart (chart p) u) 1
  have h1 : ContDiffAt ℝ 2 (fun v : V ↦ v 1) (report (fixedRateChart (chart p) (fixedTruth (chart p)))) := contDiffAt_piLp_apply 2
  have hfd : DifferentiableAt ℝ f (fixedTruth (chart p)) := by
    have H := (h1.differentiableAt (by norm_num)).comp (fixedTruth (chart p)) (rateReport_diff hq)
    exact H
  refine kernelMixedChart hq (meanCurve p) (meanDomain p) ?_ (meanCurve_differentiable hp)
    (meanCurve_truth hp) (fun _ ↦ rfl) (fun _ ↦ rfl) (fun _ hz ↦ meanCurve_mem hp hz) ?_ f hfd ?_
  · unfold meanCurve meanSdChart sdChart totalWidth widthProduct
    fun_prop
  · have hF : Continuous (fun z : ℝ×ℝ ↦ widthProduct (p 2) z.2 ((p 0-z.1)/SgedRegular.halfMoment (p 2))) := by
      unfold widthProduct; fun_prop
    have h1 : (Prod.snd : ℝ×ℝ→ℝ) ⁻¹' Ioi 0∈𝓝 ((chart p).2.1,p 1) := continuous_snd.continuousAt (Ioi_mem_nhds hp.1)
    have h2 : (fun z : ℝ×ℝ ↦ widthProduct (p 2) z.2 ((p 0-z.1)/SgedRegular.halfMoment (p 2))) ⁻¹' Ioi 0∈𝓝 ((chart p).2.1,p 1) :=
      hF.continuousAt (Ioi_mem_nhds (sdDomain_truth hp))
    exact inter_mem h1 h2
  · intro z hz
    unfold f
    rw [fixedRateChart_report hq ⟨meanCurve_mem hp hz,rfl⟩,meanCurve_report hp hz]
    rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def meanEstimate (p : V) (m : EstimatorSequence Ω (ℝ×ℝ)) : EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n w ↦ ((chart (input p (p 0) (m.estimate n w).1 (m.estimate n w).2)).2.1,(m.estimate n w).1),
    fun n ↦ (measurable_fst.comp (measurable_snd.comp (SgedRegular.chart_measurable.comp
      ((input_measurable p).comp (measurable_const.prodMk (m.measurable_estimate n)))))).prodMk
      (m.measurable_estimate n).fst⟩

theorem mean_fit {p : V} (hp : p∈reportedDomain)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2))
      {z | 0<z.1 ∧ 0<z.2} m) :
    let u := meanMixedChart hp
    MaximizesInProbability sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) u.domain (meanEstimate p m) := by
  let u := meanMixedChart hp
  let a := meanEstimate p m
  have hq := SgedSubunit.chart_mem hp
  have he (z : ℝ×ℝ) (hz : z∈u.domain) (x : ℝ) :
      fixedCriterion (chart p) x (u.map z)=SgedRegular.logDensity x (input p (p 0) z.2 (report (meanCurve p z) 3)) := by
    change fixedCriterion (chart p) x (fixedRateReport (chart p) (meanCurve p z))=
      SgedKernel.logDensity x (chart (input p (p 0) z.2 (report (meanCurve p z) 3)))
    rw [curve_criterion hq (meanCurve_mem hp hz) rfl,← meanCurve_report hp hz,SgedSubunit.chart_report (meanCurve_mem hp hz)]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  let v := input p (p 0) (m.estimate n w).1 (m.estimate n w).2
  have hv : v∈reportedDomain := ⟨hfit.1.1,hp.2.1,hfit.1.2⟩
  have hV := meanCurve_truth hv
  have ha : a.estimate n w∈u.domain := ⟨hfit.1.1,sdDomain_truth hv⟩
  refine ⟨ha,?_⟩
  intro z hz
  have hξ : 0<report (meanCurve p z) 3 := (SgedSubunit.report_mem (meanCurve_mem hp hz)).2.2
  have H := hfit.2 (show (z.2,report (meanCurve p z) 3)∈{z : ℝ×ℝ | 0<z.1 ∧ 0<z.2} from ⟨hz.1,hξ⟩)
  change sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2)) n w
      (z.2,report (meanCurve p z) 3)≤
    sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2)) n w (m.estimate n w) at H
  change sampleLogLikelihood sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) n w z≤
    sampleLogLikelihood sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) n w (a.estimate n w)
  unfold sampleLogLikelihood at *
  simp_rw [he z hz,he _ ha]
  have hh : meanCurve p (a.estimate n w)=chart v := hV
  rw [hh,SgedSubunit.report_chart hv]
  exact H

theorem held_mean_critical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2))
      {z | 0<z.1 ∧ 0<z.2} m) :
    let u := meanMixedChart hp
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((chart (input p (p 0) (m.estimate n w).1 (m.estimate n w).2)).2.1-(chart p).2.1),
      sqrt (n:ℝ)*((m.estimate n w).1-p 1))) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/SgedSubunit.joinCriticalI (chart p) 1,z 1/information u 1))
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,information u 1])) := by
  exact scalar_critical_limit (SgedSubunit.chart_mem hp) (show (chart p).1=1/2 from hv)
    (meanMixedChart hp) sample (meanEstimate p m) (mean_fit hp sample m hm)

theorem held_mean_subcritical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2))
      {z | 0<z.1 ∧ 0<z.2} m) :
    let u := meanMixedChart hp
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((chart (input p (p 0) (m.estimate n w).1 (m.estimate n w).2)).2.1-(chart p).2.1),
        sqrt (n:ℝ)*((m.estimate n w).1-p 1))) atTop
        (fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1)) (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 (information u 1).toNNReal)) := by
  exact scalar_subcritical_limit (SgedSubunit.chart_mem hp) (show (chart p).1<1/2 from hv)
    (meanMixedChart hp) sample (meanEstimate p m) (mean_fit hp sample m hm)

section FreeMean

/-- Width coordinates for shape-held slices when the reported mean is
free. They may have one or both reported widths (*sd*, *skew*) free. -/
structure WidthCoords (p : V) (t₀ : E) where
  widths : E→ℝ×ℝ
  widths_measurable : Measurable widths
  widths_diff : DifferentiableAt ℝ widths t₀
  truth : widths t₀=(p 1,p 3)
  extract : V→E
  extract_diff : DifferentiableAt ℝ extract p
  extract_eq : ∀ t μ,0<(widths t).1→0<(widths t).2→extract (input p μ (widths t).1 (widths t).2)=t

def widthDomain {p : V} {t₀ : E} (v : WidthCoords p t₀) : Set (ℝ×E) :=
  {z | 0<(v.widths z.2).1 ∧ 0<(v.widths z.2).2}

noncomputable def freeInput {p : V} {t₀ : E} (v : WidthCoords p t₀) (z : ℝ×E) : V :=
  input p z.1 (v.widths z.2).1 (v.widths z.2).2

theorem freeInput_measurable {p : V} {t₀ : E} (v : WidthCoords p t₀) :
    Measurable (freeInput v) := (input_measurable p).comp
      (measurable_fst.prodMk (v.widths_measurable.comp measurable_snd))

noncomputable def freeCurve {p : V} {t₀ : E} (v : WidthCoords p t₀) (z : ℝ×E) : Parameter :=
  let q := chart (freeInput v (p 0,z.2))
  (q.1,z.1,q.2.2)

theorem freeCurve_truth {p : V} {t₀ : E} (v : WidthCoords p t₀) :
    freeCurve v ((chart p).2.1,t₀)=chart p := by
  unfold freeCurve freeInput
  dsimp only
  rw [v.truth,input_truth]

theorem freeCurve_mem {p : V} (hp : p∈reportedDomain) {t₀ : E} (v : WidthCoords p t₀)
    {z : ℝ×E} (hz : z∈widthDomain v) : freeCurve v z∈domain := by
  have hq : freeInput v (p 0,z.2)∈reportedDomain := ⟨hz.1,hp.2.1,hz.2⟩
  exact SgedSubunit.chart_mem hq

theorem freeCurve_report {p : V} (hp : p∈reportedDomain) {t₀ : E} (v : WidthCoords p t₀)
    {z : ℝ×E} (hz : z∈widthDomain v) :
    report (freeCurve v z)=freeInput v (report (freeCurve v z) 0,z.2) := by
  have H := SgedSubunit.report_chart (show freeInput v (p 0,z.2)∈reportedDomain from ⟨hz.1,hp.2.1,hz.2⟩)
  ext i
  fin_cases i
  · rfl
  · change report (chart (freeInput v (p 0,z.2))) 1=(v.widths z.2).1
    exact congrArg (fun b : V ↦ b 1) H
  · rfl
  · change report (chart (freeInput v (p 0,z.2))) 3=(v.widths z.2).2
    exact congrArg (fun b : V ↦ b 3) H

theorem freeCurve_diff {p : V} (hp : p∈reportedDomain) {t₀ : E} (v : WidthCoords p t₀) :
    DifferentiableAt ℝ (freeCurve v) ((chart p).2.1,t₀) := by
  let g (z : ℝ×E) := (p 0,v.widths z.2)
  have hg : DifferentiableAt ℝ g ((chart p).2.1,t₀) :=
    (differentiableAt_const (c:=p 0)).prodMk (v.widths_diff.comp _ differentiableAt_snd)
  have hC := ((input_contDiff p).contDiffAt.differentiableAt (by norm_num)).comp _ hg
  have hreport : freeInput v (p 0,t₀)∈reportedDomain := by
    unfold freeInput
    dsimp only
    rw [v.truth,input_truth]
    exact hp
  have hIn : DifferentiableAt ℝ (fun z : ℝ×E ↦ freeInput v (p 0,z.2)) ((chart p).2.1,t₀) := hC
  have H : DifferentiableAt ℝ (chart ∘ (fun z : ℝ×E ↦ freeInput v (p 0,z.2))) ((chart p).2.1,t₀) :=
    ((SgedSubunit.chart_contDiffAt hreport).differentiableAt (by norm_num)).comp ((chart p).2.1,t₀) hIn
  exact H.fst.prodMk (differentiableAt_fst.prodMk H.snd.snd)

noncomputable def freeMixedChart {p : V} (hp : p∈reportedDomain) {t₀ : E} (v : WidthCoords p t₀) :
    MixedChart (chart p) t₀ := by
  have hq := SgedSubunit.chart_mem hp
  let f (u : W) := v.extract (report (fixedRateChart (chart p) u))
  have he : (report ∘ fixedRateChart (chart p)) (fixedTruth (chart p))=p := by
    rw [Function.comp_apply,SgedSubunit.fixedRateChart_truth,SgedSubunit.report_chart hp]
  have hfd : DifferentiableAt ℝ f (fixedTruth (chart p)) := by
    have H : DifferentiableAt ℝ v.extract ((report ∘ fixedRateChart (chart p)) (fixedTruth (chart p))) := by rw [he]; exact v.extract_diff
    exact H.comp _ (rateReport_diff hq)
  refine kernelMixedChart hq (freeCurve v) (widthDomain v) ?_ (freeCurve_diff hp v)
    (freeCurve_truth v) (fun _ ↦ rfl) (fun _ ↦ rfl) (fun _ hz ↦ freeCurve_mem hp v hz) ?_ f hfd ?_
  · have H : Measurable (fun z : ℝ×E ↦ chart (freeInput v (p 0,z.2))) :=
      SgedRegular.chart_measurable.comp ((freeInput_measurable v).comp (measurable_const.prodMk measurable_snd))
    exact H.fst.prodMk (measurable_fst.prodMk H.snd.snd)
  · have H := v.widths_diff.continuousAt
    have h1 : 0<(v.widths t₀).1 := by rw [v.truth]; exact hp.1
    have h2 : 0<(v.widths t₀).2 := by rw [v.truth]; exact hp.2.2
    have hcont : ContinuousAt (v.widths ∘ (Prod.snd : ℝ×E→E)) ((chart p).2.1,t₀) := H.comp continuous_snd.continuousAt
    have hcont1 := hcont.fst
    have hcont2 := hcont.snd
    have he1 : {z : ℝ×E | 0<(v.widths z.2).1}∈𝓝 ((chart p).2.1,t₀) := hcont1 (Ioi_mem_nhds h1)
    have he2 : {z : ℝ×E | 0<(v.widths z.2).2}∈𝓝 ((chart p).2.1,t₀) := hcont2 (Ioi_mem_nhds h2)
    exact inter_mem he1 he2
  · intro z hz
    unfold f
    rw [fixedRateChart_report hq ⟨freeCurve_mem hp v hz,rfl⟩,freeCurve_report hp v hz]
    exact v.extract_eq z.2 _ hz.1 hz.2

noncomputable def freeEstimate {p : V} {t₀ : E} (v : WidthCoords p t₀)
    (m : EstimatorSequence Ω (ℝ×E)) : EstimatorSequence Ω (ℝ×E) :=
  ⟨fun n w ↦ ((chart (freeInput v (m.estimate n w))).2.1,(m.estimate n w).2),
    fun n ↦ ((measurable_fst.comp (measurable_snd.comp (SgedRegular.chart_measurable.comp
      (freeInput_measurable v)))).comp (m.measurable_estimate n)).prodMk (m.measurable_estimate n).snd⟩

theorem freeCurve_actual {p : V} {t₀ : E} (v : WidthCoords p t₀) (z : ℝ×E) :
    freeCurve v ((chart (freeInput v z)).2.1,z.2)=chart (freeInput v z) := by
  unfold freeCurve freeInput chart
  rfl

theorem free_fit {p : V} (hp : p∈reportedDomain) {t₀ : E} (v : WidthCoords p t₀)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (freeInput v z)) (widthDomain v) m) :
    let u := freeMixedChart hp v
    MaximizesInProbability sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) u.domain (freeEstimate v m) := by
  let u := freeMixedChart hp v
  let a := freeEstimate v m
  have hq := SgedSubunit.chart_mem hp
  have he (z : ℝ×E) (hz : z∈u.domain) (x : ℝ) :
      fixedCriterion (chart p) x (u.map z)=SgedKernel.logDensity x (freeCurve v z) :=
    curve_criterion hq (freeCurve_mem hp v hz) rfl x
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  have ha : a.estimate n w∈u.domain := hfit.1
  refine ⟨ha,?_⟩
  intro z hz
  let b := (report (freeCurve v z) 0,z.2)
  have hb : b∈widthDomain v := hz
  have H := hfit.2 hb
  change sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x (freeInput v z)) n w b≤
    sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x (freeInput v z)) n w (m.estimate n w) at H
  change sampleLogLikelihood sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) n w z≤
    sampleLogLikelihood sample (fun x z ↦ fixedCriterion (chart p) x (u.map z)) n w (a.estimate n w)
  unfold sampleLogLikelihood SgedRegular.logDensity at *
  simp_rw [he z hz,he _ ha]
  have h1 : chart (freeInput v b)=freeCurve v z := by rw [← freeCurve_report hp v hz,SgedSubunit.chart_report (freeCurve_mem hp v hz)]
  have h2 : freeCurve v (a.estimate n w)=chart (freeInput v (m.estimate n w)) := freeCurve_actual v _
  dsimp only at H
  rw [h1] at H
  rw [h2]
  exact H

end FreeMean

noncomputable def sdWidthCoords (p : V) : WidthCoords p (p 3) where
  widths := fun ξ ↦ (p 1,ξ)
  widths_measurable := measurable_const.prodMk measurable_id
  widths_diff := (differentiableAt_const (c:=p 1)).prodMk differentiableAt_id
  truth := rfl
  extract := fun v ↦ v 3
  extract_diff := (show ContDiffAt ℝ 2 (fun v : V ↦ v 3) p from contDiffAt_piLp_apply 2).differentiableAt (by norm_num)
  extract_eq := by intros; rfl

theorem held_sd_critical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (p 1) z.2))
      {z | 0<z.2} m) :
    let u := freeMixedChart hp (sdWidthCoords p)
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((chart (input p (m.estimate n w).1 (p 1) (m.estimate n w).2)).2.1-(chart p).2.1),
      sqrt (n:ℝ)*((m.estimate n w).2-p 3))) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/SgedSubunit.joinCriticalI (chart p) 1,z 1/information u 1))
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,information u 1])) := by
  let v := sdWidthCoords p
  have hD : widthDomain v={z : ℝ×ℝ | 0<z.2} := by
    ext z; simp [widthDomain,v,sdWidthCoords,hp.1]
  have hfit : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (freeInput v z)) (widthDomain v) m := by
    rw [hD]
    exact hm
  exact scalar_critical_limit (SgedSubunit.chart_mem hp) (show (chart p).1=1/2 from hv)
    (freeMixedChart hp v) sample (freeEstimate v m) (free_fit hp v sample m hfit)

theorem held_sd_subcritical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (p 1) z.2))
      {z | 0<z.2} m) :
    let u := freeMixedChart hp (sdWidthCoords p)
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((chart (input p (m.estimate n w).1 (p 1) (m.estimate n w).2)).2.1-(chart p).2.1),
        sqrt (n:ℝ)*((m.estimate n w).2-p 3))) atTop
        (fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1)) (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 (information u 1).toNNReal)) := by
  let v := sdWidthCoords p
  have hD : widthDomain v={z : ℝ×ℝ | 0<z.2} := by
    ext z; simp [widthDomain,v,sdWidthCoords,hp.1]
  have hfit : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (freeInput v z)) (widthDomain v) m := by
    rw [hD]
    exact hm
  exact scalar_subcritical_limit (SgedSubunit.chart_mem hp) (show (chart p).1<1/2 from hv)
    (freeMixedChart hp v) sample (freeEstimate v m) (free_fit hp v sample m hfit)

end Asymptotics.RateupSgedReportedMixed
end
