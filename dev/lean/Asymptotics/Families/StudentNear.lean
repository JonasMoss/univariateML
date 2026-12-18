module

public import Asymptotics.Families.StudentHeavyReported
public import Asymptotics.Local.Near

set_option linter.style.header false

/-! # Student near-maximizers in the common chart and reported coordinates -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.StudentNear

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin 3)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

open Matrix
open Asymptotics.NearLocal
open Asymptotics.StudentCommon
open Asymptotics.Face.StudentT (logDensity domain)

theorem near_consistency {p : E} (hp : p ∈ heavyDomain) {D : Set E}
    (hpD : p ∈ D) (hD : D ⊆ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hf : NearMaximizes sample logDensity D m) :
    Consistent P m.estimate p := by
  apply consistent_heavy_near hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hf 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨hD h.1,?_⟩
    have hh := h.2 p hpD
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

theorem std_chart_near {p : E} (hp : p ∈ regularDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hfit : NearMaximizes sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hpH : p ∈ heavyDomain := ⟨hp.1,by linarith [hp.2]⟩
  have hcons := near_consistency hpH hp (fun q hq ↦ ⟨hq.1.le,by linarith [hq.2]⟩) sample m hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact ⟨hcons,(efficient_near hl m (information_posDef hp) (mean_hessian hp)
    (gradient_measurable hp.1) (score_projection_memLp hp) (score_projection_mean hp)
    (score_variance hp) hcons hfit).2⟩

theorem lst_chart_near {p : E} (hp : p ∈ heavyDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hfit : NearMaximizes sample logDensity lstChartDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_consistency (D := lstChartDomain) hp ⟨hp.1,hp.2.le⟩ (fun q hq ↦ ⟨hq.1.le,hq.2⟩) sample m hfit
  have hfit' := near_restrict (D := lstChartDomain) heavyDomain_open hp (fun q hq ↦ ⟨hq.1,hq.2.le⟩) sample m hcons hfit
  obtain ⟨hl⟩ := StudentHeavy.localLikelihood hp
  exact ⟨hcons,(efficient_near hl m (StudentHeavy.information_posDef hp) (StudentHeavy.mean_hessian hp)
    (gradient_measurable hp.1) (StudentHeavy.score_projection_memLp hp) (StudentHeavy.score_projection_mean hp)
    (StudentHeavy.score_variance hp) hcons hfit').2⟩

private theorem transfer_near_reported {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {R D : Set V} {chart report : V → V}
    (hmC : Measurable chart) (hmR : Measurable report)
    (hmap : MapsTo chart R D) (hsurj : SurjOn chart R D)
    (hinv : ∀ p ∈ R, report (chart p) = p)
    {p : V} (hp : p ∈ R)
    {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt report (operator A) (chart p)) (hA : IsUnit A)
    (sample : IIDSample P (law (chart p))) (m : EstimatorSequence Ω V)
    (hlimChart : ∀ (u : EstimatorSequence Ω V), NearMaximizes sample logDensity D u →
      Consistent P u.estimate (chart p) ∧ Efficient P u.estimate (chart p) (information (chart p)))
    (hmax : NearMaximizes sample (fun x q ↦ logDensity x (chart q)) R m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Reparam.targetInformation A (information (chart p))) := by
  let u : EstimatorSequence Ω V :=
    ⟨fun n ↦ chart ∘ m.estimate n, fun n ↦ hmC.comp (m.measurable_estimate n)⟩
  have hu : NearMaximizes sample logDensity D u := by
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    apply hw
    refine ⟨hmap hh.1,?_⟩
    intro q hq
    obtain ⟨z,hz,rfl⟩ := hsurj hq
    exact hh.2 z hz
  have hlim := hlimChart u hu
  have hmaplim := Reparam.efficient_map (m := u) hder hmR hA hlim.2
  rw [hinv p hp] at hmaplim
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w ∉ R}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hh ↦ hw hh.1)
  have hdiff : TendstoInMeasure P
      (fun n w ↦ rootNError m.estimate p n w -
        rootNError (fun n ↦ report ∘ u.estimate n) p n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    have he : report (u.estimate n w) = m.estimate n w := hinv _ hh
    change ε ≤ ‖rootNError m.estimate p n w -
      rootNError (fun n ↦ report ∘ u.estimate n) p n w-0‖ at hw
    simp only [rootNError,Function.comp_apply,he,sub_self,norm_zero] at hw
    exact not_le_of_gt hε hw
  have hdist := tendstoInDistribution_of_tendstoInMeasure_sub _ _ hmaplim.2 hdiff
    (fun n ↦ by
      change AEMeasurable (fun w ↦ Real.sqrt (n:ℝ) • (m.estimate n w-p)) P
      exact ((measurable_const (a := Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable)
  exact ⟨consistent_of_rootN_limit hdist,⟨hmaplim.1,hdist⟩⟩

/-- Full all-free std MLE theorem at every interior truth in reported
mean, SD, df order. The normal and df-two faces were excluded in the
common closed chart. -/
theorem std_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample stdLogDensity stdDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))) := by
  apply transfer_near_reported (chart := stdChart) (report := stdReport) (R := stdDomain)
    (D := regularDomain) stdChart_measurable stdReport_measurable
    (fun _ h ↦ stdChart_mem h) _ (fun _ h ↦ stdReport_chart h) hp
    (stdReport_hasFDerivAt (stdChart_mem hp)) (stdJacobian_isUnit (stdChart_mem hp)) sample m (std_chart_near (stdChart_mem hp) sample) hmax
  intro q hq
  exact ⟨stdReport q,stdReport_mem hq,stdChart_report hq⟩

/-- The same result for ordinary-scale Student fits with df greater than
one at the truth. The fit still allows the entire df≥1 domain. -/
theorem lst_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))) := by
  have hpreg : lstChart p ∈ heavyDomain := ⟨(lstChart_mem hp).1,inv_lt_one_of_one_lt₀ hdf⟩
  apply transfer_near_reported (chart := lstChart) (report := lstReport) (R := lstDomain)
    (D := lstChartDomain) lstChart_measurable lstReport_measurable
    (fun _ h ↦ lstChart_mem h) _ (fun _ h ↦ lstReport_chart h) hp
    (lstReport_hasFDerivAt hpreg.1) (lstJacobian_isUnit hpreg.1) sample m (lst_chart_near hpreg sample) hmax
  intro q hq
  exact ⟨lstReport q,lstReport_mem hq,lstChart_report q⟩

end Asymptotics.StudentNear
