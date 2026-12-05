module

public import Asymptotics.Families.RateupSgedFastChart
public import Asymptotics.Families.RateupSgedHeldGeometry
import all Asymptotics.Families.RateupSgedFastChart
import all Asymptotics.Families.RateupSgedHeldGeometry
import all Asymptotics.Families.SgedPositiveReportedChart
import all Asymptotics.Families.SgedFixedShapeJoint
import all Asymptotics.Families.SgedReportedChart
import all Asymptotics.Families.SgedFixedSkewCuspReported
import Mathlib.Analysis.Calculus.ContDiff.WithLp

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal ContDiff
namespace Asymptotics.RateupSgedHeldFast
open SgedRegular (V chart report joinOffset chart_join_eq joinOffset_ne_zero)
open SgedSubunit (domain reportedDomain fixedRateReport fixedRateDomain fixedTruth fixedCriterion fixedRateReport_mem
  fixedRateChart_report fixedRateReport_contDiffAt fixedRateReport_measurable fixedCriterion_eq)
open SgedKernel (Parameter)
open RateupSgedFastChart RateupSgedHeldGeometry RateupGlobalWindows

/-- Build the fast-rate chart from a smooth kernel curve with the join
as coordinate. The local feasibility is verified separately for each
reported slice. -/
noncomputable def kernelJoinChart {p : Parameter} (hp : p∈domain)
    (q : ℝ→Parameter) (D : Set ℝ)
    (hq : Measurable q) (hqd : DifferentiableAt ℝ q p.2.1)
    (htruth : q p.2.1=p) (hshape : ∀ j,(q j).1=p.1) (hjoin : ∀ j,(q j).2.1=j)
    (hvalid : ∀ j∈D,q j∈domain) (hnear : D∈𝓝 p.2.1) : JoinChart p where
  map := fixedRateReport p ∘ q
  domain := D
  measurable_map := (fixedRateReport_measurable p).comp hq
  differentiable_map := ((fixedRateReport_contDiffAt hp (show q p.2.1∈domain by rwa [htruth])).differentiableAt (by norm_num)).comp _ hqd
  truth := by rw [Function.comp_apply,htruth]; simp [fixedRateReport,fixedTruth,hp.2.1.ne',hp.2.2.ne']
  join := hjoin
  valid := fun j hj ↦ fixedRateReport_mem hp ⟨hvalid j hj,hshape j⟩
  near := hnear

theorem curve_criterion {p : Parameter} (hp : p∈domain) {q : Parameter} (hq : q∈domain) (hv : q.1=p.1) (x : ℝ) :
    fixedCriterion p x (fixedRateReport p q)=SgedKernel.logDensity x q := by
  rw [fixedCriterion_eq hp (fixedRateReport_mem hp ⟨hq,hv⟩),fixedRateChart_report hp ⟨hq,hv⟩]

noncomputable def heldSkewReport (p : V) (s : ℝ) : V :=
  WithLp.toLp 2 ![p 0,s,p 2,p 3]

theorem heldSkewReport_measurable (p : V) : Measurable (heldSkewReport p) := by
  unfold heldSkewReport
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> simp <;> fun_prop

noncomputable def skewScale (p : V) (j : ℝ) := (p 0-j)/joinOffset (p 2) (p 3)
noncomputable def skewJoin (p : V) (s : ℝ) := p 0-joinOffset (p 2) (p 3)*s
noncomputable def skewCurve (p : V) (j : ℝ) := chart (heldSkewReport p (skewScale p j))

theorem skewScale_inverse {p : V} (hk : joinOffset (p 2) (p 3)≠0) (s : ℝ) :
    skewScale p (skewJoin p s)=s := by unfold skewScale skewJoin; field_simp [hk]; ring

theorem skewJoin_inverse {p : V} (hk : joinOffset (p 2) (p 3)≠0) (j : ℝ) :
    skewJoin p (skewScale p j)=j := by unfold skewScale skewJoin; field_simp [hk]; ring

theorem skewCurve_truth {p : V} (hp : p∈reportedDomain) (hk : joinOffset (p 2) (p 3)≠0) :
    skewCurve p (chart p).2.1=chart p := by
  have he : (chart p).2.1=skewJoin p (p 1) := chart_join_eq p
  rw [he,skewCurve,skewScale_inverse hk]
  congr 1
  ext i
  fin_cases i <;> rfl

noncomputable def skewJoinChart {p : V} (hp : p∈reportedDomain) (hk : joinOffset (p 2) (p 3)≠0) :
    JoinChart (chart p) := by
  have hq := SgedSubunit.chart_mem hp
  let D := {j : ℝ | 0<skewScale p j}
  have h0 : heldSkewReport p (skewScale p (chart p).2.1)=p := by
    rw [show (chart p).2.1=skewJoin p (p 1) from chart_join_eq p,skewScale_inverse hk]
    ext i; fin_cases i <;> rfl
  have hcont : Continuous (skewScale p) := (continuous_const.sub continuous_id).div_const _
  have hD : D∈𝓝 (chart p).2.1 := by
    change skewScale p ⁻¹' Ioi 0 ∈ 𝓝 (chart p).2.1
    apply hcont.continuousAt
    have H : 0<skewScale p (chart p).2.1 := by
      rw [show (chart p).2.1=skewJoin p (p 1) from chart_join_eq p,skewScale_inverse hk]
      exact hp.1
    exact Ioi_mem_nhds H
  have hdiff : DifferentiableAt ℝ (fun j ↦ heldSkewReport p (skewScale p j)) (chart p).2.1 := by
    unfold heldSkewReport
    apply ContDiffAt.differentiableAt (n:=2) _ (by norm_num)
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i <;> simp [skewScale] <;> fun_prop
  apply kernelJoinChart hq (skewCurve p) D
    (SgedRegular.chart_measurable.comp ((heldSkewReport_measurable p).comp hcont.measurable))
    (((SgedSubunit.chart_contDiffAt (by rw [h0]; exact hp)).differentiableAt (by norm_num)).comp _ hdiff)
    (skewCurve_truth hp hk)
  · intro j; rfl
  · intro j
    unfold skewCurve
    rw [chart_join_eq]
    exact skewJoin_inverse hk j
  · intro j hj
    exact SgedSubunit.chart_mem ⟨hj,hp.2.1,hp.2.2⟩
  · exact hD

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def skewJoinEstimate (p : V) (m : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ skewJoin p (m.estimate n w),fun n ↦ measurable_const.sub ((m.measurable_estimate n).const_mul _)⟩

theorem skew_fit {p : V} (hp : p∈reportedDomain) (hk : joinOffset (p 2) (p 3)≠0)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) (Ioi 0) m) :
    let u := skewJoinChart hp hk
    MaximizesInProbability sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) u.domain (skewJoinEstimate p m) := by
  let u := skewJoinChart hp hk
  let a := skewJoinEstimate p m
  have hq := SgedSubunit.chart_mem hp
  have he (j : ℝ) (hj : j∈u.domain) (x : ℝ) :
      fixedCriterion (chart p) x (u.map j)=SgedRegular.logDensity x (heldSkewReport p (skewScale p j)) := by
    change fixedCriterion (chart p) x (fixedRateReport (chart p) (skewCurve p j))=_
    have hvalid : heldSkewReport p (skewScale p j)∈reportedDomain := ⟨hj,hp.2.1,hp.2.2⟩
    exact curve_criterion hq (SgedSubunit.chart_mem hvalid) rfl x
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  have ha : a.estimate n w∈u.domain := by
    change 0<skewScale p (skewJoin p (m.estimate n w))
    rw [skewScale_inverse hk]
    exact hfit.1
  refine ⟨ha,?_⟩
  intro j hj
  have H := hfit.2 (show skewScale p j∈Ioi 0 from hj)
  change sampleLogLikelihood sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) n w (skewScale p j)≤
    sampleLogLikelihood sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) n w (m.estimate n w) at H
  change sampleLogLikelihood sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) n w j≤
    sampleLogLikelihood sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) n w (a.estimate n w)
  unfold sampleLogLikelihood at *
  simp_rw [he j hj,he _ ha]
  rw [show skewScale p (a.estimate n w)=m.estimate n w from skewScale_inverse hk _]
  exact H

/-- Held mean, shape and asymmetric skew: the reported sd itself
moves the cusp, and has the critical fast Gaussian law. -/
theorem held_mean_skew_critical_scale_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (hξ : p 3≠1) (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) (Ioi 0) m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 1)) atTop
      (fun z : ℝ ↦ -(z/SgedSubunit.joinCriticalI (chart p) 1)/joinOffset (p 2) (p 3)) (fun _ ↦ P)
      (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal) := by
  let k := joinOffset (p 2) (p 3)
  have hk := joinOffset_ne_zero hp.2.1 hp.2.2 hξ
  have H := fast_chart_critical_limit (SgedSubunit.chart_mem hp) (show (chart p).1=1/2 from hv)
    (skewJoinChart hp hk) sample (skewJoinEstimate p m) (skew_fit hp hk sample m hm)
  have H' := H.continuous_comp (g:=fun z : ℝ ↦ -z/k) (continuous_id.neg.div_const _)
  apply H'.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  dsimp [Function.comp_apply,skewJoinEstimate,skewJoin,k]
  rw [chart_join_eq]
  field_simp [hk]
  ring

/-- Subcritical counterpart for the same actual held-coordinate slice. -/
theorem held_mean_skew_subcritical_scale_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (hξ : p 3≠1) (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) (Ioi 0) m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 1)) atTop
        (fun z : ℝ ↦ -z/joinOffset (p 2) (p 3)) (fun _ ↦ P) (L:Measure ℝ) := by
  let k := joinOffset (p 2) (p 3)
  have hk := joinOffset_ne_zero hp.2.1 hp.2.2 hξ
  obtain ⟨L,hL,H⟩ := fast_chart_subcritical_limit (SgedSubunit.chart_mem hp) (show (chart p).1<1/2 from hv)
    (skewJoinChart hp hk) sample (skewJoinEstimate p m) (skew_fit hp hk sample m hm)
  refine ⟨L,hL,?_⟩
  have H' := H.continuous_comp (g:=fun z : ℝ ↦ -z/k) (continuous_id.neg.div_const _)
  apply H'.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  dsimp [Function.comp_apply,skewJoinEstimate,skewJoin,k]
  rw [chart_join_eq,show (chart p).1=p 2 from rfl]
  field_simp [hk]
  ring

noncomputable def heldSdReport (p : V) (ξ : ℝ) : V :=
  WithLp.toLp 2 ![p 0,p 1,p 2,ξ]

theorem heldSdReport_measurable (p : V) : Measurable (heldSdReport p) := by
  unfold heldSdReport
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> simp <;> fun_prop

noncomputable def sdCurve (p : V) (j : ℝ) : Parameter := meanSdChart (p 2) (p 0) (p 1) j
noncomputable def sdJoin (p : V) (ξ : ℝ) := (chart (heldSdReport p ξ)).2.1
noncomputable def sdSkew (p : V) (j : ℝ) := report (sdCurve p j) 3
noncomputable def sdDomain (p : V) : Set ℝ :=
  {j | 0<widthProduct (p 2) (p 1) ((p 0-j)/SgedRegular.halfMoment (p 2))}

theorem sdCurve_truth {p : V} (hp : p∈reportedDomain) : sdCurve p (chart p).2.1=chart p := by
  have h := meanSdChart_truth (SgedSubunit.chart_mem hp)
  rw [SgedSubunit.report_chart hp] at h
  exact h

theorem sdDomain_truth {p : V} (hp : p∈reportedDomain) : (chart p).2.1∈sdDomain p := by
  have hq := SgedSubunit.chart_mem hp
  have he : (p 0-(chart p).2.1)/SgedRegular.halfMoment (p 2)=(chart p).2.2.2-(chart p).2.2.1 := by
    have H := congrArg (fun q : V ↦ q 0) (SgedSubunit.report_chart hp)
    change (chart p).2.1+SgedRegular.halfMoment (p 2)*((chart p).2.2.2-(chart p).2.2.1)=p 0 at H
    rw [← H]
    field_simp [(SgedRegular.moment_pos hp.2.1).1.ne']
    <;> ring
  change 0<widthProduct (p 2) (p 1) _
  rw [he,← show (chart p).1=p 2 from rfl,← show report (chart p) 1=p 1 from congrArg (fun q : V ↦ q 1) (SgedSubunit.report_chart hp),
    widthProduct_truth hq]
  exact mul_pos hq.2.1 hq.2.2

theorem sdCurve_mem {p : V} (hp : p∈reportedDomain) {j : ℝ} (hj : j∈sdDomain p) :
    sdCurve p j∈domain := sdChart_mem hp.2.1 hj

theorem sdCurve_measurable (p : V) : Measurable (sdCurve p) := by
  unfold sdCurve meanSdChart sdChart totalWidth widthProduct
  fun_prop

theorem sdCurve_differentiable {p : V} (hp : p∈reportedDomain) :
    DifferentiableAt ℝ (sdCurve p) (chart p).2.1 := by
  let d (j : ℝ) := (p 0-j)/SgedRegular.halfMoment (p 2)
  let g (j : ℝ) := d j^2+4*widthProduct (p 2) (p 1) (d j)
  have hd : DifferentiableAt ℝ d (chart p).2.1 := by unfold d; fun_prop
  have hg : DifferentiableAt ℝ g (chart p).2.1 := by unfold g widthProduct d; fun_prop
  have hpos : 0<g (chart p).2.1 := add_pos_of_nonneg_of_pos (sq_nonneg _) (mul_pos (by norm_num) (sdDomain_truth hp))
  have hB : DifferentiableAt ℝ (fun j ↦ sqrt (g j)) (chart p).2.1 := hg.sqrt hpos.ne'
  change DifferentiableAt ℝ (fun j ↦ (p 2,j,(sqrt (g j)-d j)/2,(sqrt (g j)+d j)/2)) (chart p).2.1
  exact (differentiableAt_const (c:=p 2)).prodMk (differentiableAt_id.prodMk
    (((hB.sub hd).div_const _).prodMk ((hB.add hd).div_const _)))

noncomputable def sdJoinChart {p : V} (hp : p∈reportedDomain) : JoinChart (chart p) := by
  apply kernelJoinChart (SgedSubunit.chart_mem hp) (sdCurve p) (sdDomain p)
    (sdCurve_measurable p) (sdCurve_differentiable hp) (sdCurve_truth hp) (fun _ ↦ rfl) (fun _ ↦ rfl)
    (fun _ hj ↦ sdCurve_mem hp hj)
  let f (j : ℝ) := widthProduct (p 2) (p 1) ((p 0-j)/SgedRegular.halfMoment (p 2))
  have hf : Continuous f := by unfold f widthProduct; fun_prop
  change f ⁻¹' Ioi 0∈𝓝 (chart p).2.1
  exact hf.continuousAt (Ioi_mem_nhds (sdDomain_truth hp))

theorem sdCurve_report {p : V} (hp : p∈reportedDomain) {j : ℝ} (hj : j∈sdDomain p) :
    report (sdCurve p j)=heldSdReport p (sdSkew p j) := by
  have H := meanSdChart_report hp.2.1 hp.1 hj
  ext i
  fin_cases i
  · exact H.1
  · exact H.2
  · rfl
  · rfl

theorem sdCurve_inverse {p : V} (hp : p∈reportedDomain) {ξ : ℝ} (hξ : 0<ξ) :
    sdCurve p (sdJoin p ξ)=chart (heldSdReport p ξ) := by
  have h : heldSdReport p ξ∈reportedDomain := ⟨hp.1,hp.2.1,hξ⟩
  have hq := SgedSubunit.chart_mem h
  have H := meanSdChart_truth hq
  rw [SgedSubunit.report_chart h] at H
  exact H

theorem sdJoin_mem {p : V} (hp : p∈reportedDomain) {ξ : ℝ} (hξ : 0<ξ) : sdJoin p ξ∈sdDomain p := by
  have h : heldSdReport p ξ∈reportedDomain := ⟨hp.1,hp.2.1,hξ⟩
  exact sdDomain_truth h

theorem sdSkew_inverse {p : V} (hp : p∈reportedDomain) {ξ : ℝ} (hξ : 0<ξ) :
    sdSkew p (sdJoin p ξ)=ξ := by
  unfold sdSkew
  rw [sdCurve_inverse hp hξ,SgedSubunit.report_chart (show heldSdReport p ξ∈reportedDomain from ⟨hp.1,hp.2.1,hξ⟩)]
  rfl

theorem sdSkew_truth {p : V} (hp : p∈reportedDomain) : sdSkew p (chart p).2.1=p 3 := by
  unfold sdSkew
  rw [sdCurve_truth hp,SgedSubunit.report_chart hp]

theorem sdSkew_pos {p : V} (hp : p∈reportedDomain) {j : ℝ} (hj : j∈sdDomain p) :
    0<sdSkew p j := (SgedSubunit.report_mem (sdCurve_mem hp hj)).2.2

theorem sdSkew_differentiable {p : V} (hp : p∈reportedDomain) :
    DifferentiableAt ℝ (sdSkew p) (chart p).2.1 := by
  have H := ((SgedSubunit.report_contDiffAt (show sdCurve p (chart p).2.1∈domain by
    rw [sdCurve_truth hp]; exact SgedSubunit.chart_mem hp)).differentiableAt (by norm_num)).comp _ (sdCurve_differentiable hp)
  have h3 : ContDiffAt ℝ 2 (fun v : V ↦ v 3) (report (sdCurve p (chart p).2.1)) := contDiffAt_piLp_apply 2
  have hcomp : DifferentiableAt ℝ ((fun v : V ↦ v 3) ∘ (report ∘ sdCurve p)) (chart p).2.1 := (h3.differentiableAt (by norm_num)).comp (chart p).2.1 H
  exact hcomp

noncomputable def sdJoinEstimate (p : V) (m : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ sdJoin p (m.estimate n w),fun n ↦ (measurable_fst.comp (measurable_snd.comp
    (SgedRegular.chart_measurable.comp (heldSdReport_measurable p)))).comp (m.measurable_estimate n)⟩

theorem sd_fit {p : V} (hp : p∈reportedDomain)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m) :
    let u := sdJoinChart hp
    MaximizesInProbability sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) u.domain (sdJoinEstimate p m) := by
  let u := sdJoinChart hp
  let a := sdJoinEstimate p m
  have hq := SgedSubunit.chart_mem hp
  have he (j : ℝ) (hj : j∈u.domain) (x : ℝ) :
      fixedCriterion (chart p) x (u.map j)=SgedRegular.logDensity x (heldSdReport p (sdSkew p j)) := by
    change fixedCriterion (chart p) x (fixedRateReport (chart p) (sdCurve p j))=
      SgedKernel.logDensity x (chart (heldSdReport p (sdSkew p j)))
    rw [curve_criterion hq (sdCurve_mem hp hj) rfl,← sdCurve_report hp hj,SgedSubunit.chart_report (sdCurve_mem hp hj)]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  have ha : a.estimate n w∈u.domain := sdJoin_mem hp hfit.1
  refine ⟨ha,?_⟩
  intro j hj
  have H := hfit.2 (show sdSkew p j∈Ioi 0 from sdSkew_pos hp hj)
  change sampleLogLikelihood sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) n w (sdSkew p j)≤
    sampleLogLikelihood sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) n w (m.estimate n w) at H
  change sampleLogLikelihood sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) n w j≤
    sampleLogLikelihood sample (fun x j ↦ fixedCriterion (chart p) x (u.map j)) n w (a.estimate n w)
  unfold sampleLogLikelihood at *
  simp_rw [he j hj,he _ ha]
  rw [show sdSkew p (a.estimate n w)=m.estimate n w from sdSkew_inverse hp hfit.1]
  exact H

/-- Delta remainder at an arbitrary positive deterministic rate. -/
theorem fast_delta_error {θ d : ℝ} {f : ℝ→ℝ} (hf : HasDerivAt f d θ)
    (m : EstimatorSequence Ω ℝ) (hc : Consistent P m.estimate θ) (r : ℕ→ℝ)
    (hr : ∀ᶠ n in atTop,0≤r n) (ht : BoundedInProbability P (fun n w ↦ r n*(m.estimate n w-θ))) :
    TendstoInMeasure P (fun n w ↦ r n*(f (m.estimate n w)-f θ)-d*(r n*(m.estimate n w-θ))) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  have hsmall : 0<ε/(R+1) := by positivity
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp ((Asymptotics.isLittleO_iff.mp hf.isLittleO) hsmall)
  have hcons := (tendstoInMeasure_iff_dist.mp hc δ hδ).eventually (Iio_mem_nhds hη2)
  filter_upwards [hr,hRt,hcons] with n hn htail hnear
  have hsub : {w | ε≤‖r n*(f (m.estimate n w)-f θ)-d*(r n*(m.estimate n w-θ))-0‖}⊆
      {w | R<‖r n*(m.estimate n w-θ)‖}∪{w | δ≤dist (m.estimate n w) θ} := by
    intro w hw
    by_contra hh
    simp only [mem_union,mem_setOf_eq,not_or,not_lt,not_le] at hh
    have he := hδ' (show m.estimate n w∈Metric.ball θ δ from hh.2)
    change ‖f (m.estimate n w)-f θ-(m.estimate n w-θ)*d‖≤ε/(R+1)*‖m.estimate n w-θ‖ at he
    have hbound := mul_le_mul_of_nonneg_left he hn
    simp only [Real.norm_eq_abs] at hbound hh
    rw [abs_mul,abs_of_nonneg hn] at hh
    have H : ε/(R+1)*R<ε := by
      calc
        _< ε/(R+1)*(R+1) := mul_lt_mul_of_pos_left (by linarith) hsmall
        _=_ := div_mul_cancel₀ _ (by positivity)
    have hEq : r n*(f (m.estimate n w)-f θ)-d*(r n*(m.estimate n w-θ))=
        r n*(f (m.estimate n w)-f θ-(m.estimate n w-θ)*d) := by ring
    change ε≤‖r n*(f (m.estimate n w)-f θ)-d*(r n*(m.estimate n w-θ))-0‖ at hw
    rw [sub_zero,hEq,Real.norm_eq_abs,abs_mul,abs_of_nonneg hn] at hw
    nlinarith [mul_le_mul_of_nonneg_left hh.1 hsmall.le]
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add htail hnear).trans_eq (ENNReal.add_halves η)))

theorem held_sd_delta {p : V} (hp : p∈reportedDomain)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m)
    (r : ℕ→ℝ) (hr : ∀ᶠ n in atTop,0≤r n)
    (ht : BoundedInProbability P (fun n w ↦ r n*((sdJoinEstimate p m).estimate n w-(chart p).2.1))) :
    TendstoInMeasure P (fun n w ↦ r n*(m.estimate n w-p 3)-
      deriv (sdSkew p) (chart p).2.1*(r n*((sdJoinEstimate p m).estimate n w-(chart p).2.1))) atTop (fun _ ↦ 0) := by
  let a := sdJoinEstimate p m
  have hc := join_consistency (SgedSubunit.chart_mem hp) (sdJoinChart hp) sample a (sd_fit hp sample m hm)
  have H := fast_delta_error (sdSkew_differentiable hp).hasDerivAt a hc r hr ht
  rw [tendstoInMeasure_iff_norm] at H ⊢
  intro ε hε
  have hsum := (H ε hε).add hm
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞))) hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_cases hf : m.estimate n w∈Ioi 0 ∧ IsMaxOn (sampleLogLikelihood sample
      (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) n w) (Ioi 0) (m.estimate n w)
  · left
    have he : sdSkew p (a.estimate n w)=m.estimate n w := sdSkew_inverse hp hf.1
    change ε≤‖r n*(sdSkew p (a.estimate n w)-sdSkew p (chart p).2.1)-deriv (sdSkew p) (chart p).2.1*(r n*(a.estimate n w-(chart p).2.1))-0‖
    rw [he,sdSkew_truth hp]
    exact hw
  · exact Or.inr hf

theorem held_mean_sd_critical_skew_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 3)) atTop
      (fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*(z/SgedSubunit.joinCriticalI (chart p) 1)) (fun _ ↦ P)
      (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal) := by
  let a := sdJoinEstimate p m
  let u := sdJoinChart hp
  have hq := SgedSubunit.chart_mem hp
  have H := fast_chart_critical_limit hq (show (chart p).1=1/2 from hv) u sample a (sd_fit hp sample m hm)
  have H' := H.continuous_comp (g:=fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*z) (continuous_const.mul continuous_id)
  apply limit_of_sub_tendstoInMeasure H' (fun n ↦ (((m.measurable_estimate n).sub_const _).const_mul _).aemeasurable)
  exact held_sd_delta hp sample m hm Endpoint.criticalRate
    (Eventually.of_forall fun n ↦ sqrt_nonneg _) (boundedInProbability_of_limit H)

theorem held_mean_sd_subcritical_skew_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 3)) atTop
        (fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*z) (fun _ ↦ P) (L:Measure ℝ) := by
  let a := sdJoinEstimate p m
  let u := sdJoinChart hp
  have hq := SgedSubunit.chart_mem hp
  obtain ⟨L,hL,H⟩ := fast_chart_subcritical_limit hq (show (chart p).1<1/2 from hv) u sample a (sd_fit hp sample m hm)
  refine ⟨L,hL,?_⟩
  have H' := H.continuous_comp (g:=fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*z) (continuous_const.mul continuous_id)
  apply limit_of_sub_tendstoInMeasure H' (fun n ↦ (((m.measurable_estimate n).sub_const _).const_mul _).aemeasurable)
  exact held_sd_delta hp sample m hm (fun n ↦ (n:ℝ)^((2*p 2+1)⁻¹))
    (Eventually.of_forall fun n ↦ rpow_nonneg (Nat.cast_nonneg _) _) (boundedInProbability_of_limit H)

theorem sdJoin_truth (p : V) : sdJoin p (p 3)=(chart p).2.1 := by
  have he : heldSdReport p (p 3)=p := by ext i; fin_cases i <;> rfl
  unfold sdJoin
  rw [he]

/-- Nonzero derivative of the inverse join coordinate. In particular,
the fast reported-skew law is not degenerate, including at symmetry. -/
theorem sdSkew_deriv_ne_zero {p : V} (hp : p∈reportedDomain) :
    deriv (sdSkew p) (chart p).2.1≠0 := by
  have hdiff : DifferentiableAt ℝ (heldSdReport p) (p 3) := by
    unfold heldSdReport
    apply ContDiffAt.differentiableAt (n:=2) _ (by norm_num)
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i <;> simp <;> fun_prop
  have hq : heldSdReport p (p 3)∈reportedDomain := ⟨hp.1,hp.2.1,hp.2.2⟩
  have hchart := ((SgedSubunit.chart_contDiffAt hq).differentiableAt (by norm_num)).comp _ hdiff
  have hJ : DifferentiableAt ℝ (sdJoin p) (p 3) := hchart.snd.fst
  have hS := (sdSkew_differentiable hp).hasDerivAt
  rw [← sdJoin_truth p] at hS
  have H := hS.comp (p 3) hJ.hasDerivAt
  have he : (sdSkew p ∘ sdJoin p) =ᶠ[𝓝 (p 3)] id := by
    filter_upwards [Ioi_mem_nhds hp.2.2] with x hx
    exact sdSkew_inverse hp hx
  have H' := H.congr_of_eventuallyEq he.symm
  have h := H'.unique (hasDerivAt_id (p 3))
  rw [sdJoin_truth p] at h
  exact fun hzero ↦ by rw [hzero,zero_mul] at h; norm_num at h

end Asymptotics.RateupSgedHeldFast
end
