module

public import Asymptotics.Families.GEVSeamComparison
public import Asymptotics.Reparam.Delta
public import Asymptotics.Inference.Variance

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix
namespace Asymptotics.GEVRegular.Seam
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "p₀" => (!₂[0,1,0] : V)

@[expose] def scaleFactor (σ : ℝ) (i : Fin 3) : ℝ := if i=2 then 1 else σ
@[expose] def shiftFactor (μ : ℝ) (i : Fin 3) : ℝ := if i=0 then μ else 0

variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

@[expose] noncomputable def reportMatrix (e : Fin d ↪ Fin 3) (σ : ℝ) : Matrix (Fin d) (Fin d) ℝ :=
  Matrix.diagonal (fun j ↦ scaleFactor σ (e j))

@[expose] noncomputable def freeReport (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) : F :=
  op (reportMatrix e σ) z+WithLp.toLp 2 (fun j ↦ shiftFactor μ (e j))

@[expose] noncomputable def freeBack (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) : F :=
  WithLp.toLp 2 (fun j ↦ (z j-shiftFactor μ (e j))/scaleFactor σ (e j))

theorem freeReport_apply (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) (j : Fin d) :
    freeReport e μ σ z j=scaleFactor σ (e j)*z j+shiftFactor μ (e j) := by
  unfold freeReport
  rw [PiLp.add_apply,show (op (reportMatrix e σ) z) j=(reportMatrix e σ *ᵥ z.ofLp) j from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [reportMatrix,Matrix.mulVec_diagonal]

theorem freeBack_apply (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) (j : Fin d) :
    freeBack e μ σ z j=(z j-shiftFactor μ (e j))/scaleFactor σ (e j) := rfl

theorem scaleFactor_pos {σ : ℝ} (hs : 0<σ) (i : Fin 3) : 0<scaleFactor σ i := by
  unfold scaleFactor
  split <;> positivity

theorem freeReport_back (e : Fin d ↪ Fin 3) (μ : ℝ) {σ : ℝ} (hs : 0<σ) (z : F) :
    freeReport e μ σ (freeBack e μ σ z)=z := by
  ext j
  rw [freeReport_apply,freeBack_apply]
  field_simp [(scaleFactor_pos hs (e j)).ne'] <;> ring

theorem freeBack_report (e : Fin d ↪ Fin 3) (μ : ℝ) {σ : ℝ} (hs : 0<σ) (z : F) :
    freeBack e μ σ (freeReport e μ σ z)=z := by
  ext j
  rw [freeBack_apply,freeReport_apply]
  field_simp [(scaleFactor_pos hs (e j)).ne'] <;> ring

theorem measurable_freeReport (e : Fin d ↪ Fin 3) (μ σ : ℝ) :
    Measurable (freeReport e μ σ) :=
  ((op (reportMatrix e σ)).continuous.add continuous_const).measurable

theorem measurable_freeBack (e : Fin d ↪ Fin 3) (μ σ : ℝ) :
    Measurable (freeBack e μ σ) := by
  unfold freeBack
  fun_prop

theorem continuous_freeReport (e : Fin d ↪ Fin 3) (μ σ : ℝ) :
    Continuous (freeReport e μ σ) := (op (reportMatrix e σ)).continuous.add continuous_const

theorem freeReport_derivative (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) :
    HasFDerivAt (freeReport e μ σ) (op (reportMatrix e σ)) z :=
  (op (reportMatrix e σ)).hasFDerivAt.add_const _

theorem reportMatrix_isUnit (e : Fin d ↪ Fin 3) {σ : ℝ} (hs : 0<σ) :
    IsUnit (reportMatrix e σ) := by
  rw [reportMatrix,Matrix.isUnit_diagonal,Pi.isUnit_iff]
  exact fun j ↦ isUnit_iff_ne_zero.mpr (scaleFactor_pos hs (e j)).ne'

@[expose] noncomputable def report (μ σ : ℝ) (q : V) : V :=
  freeReport (Function.Embedding.refl (Fin 3)) μ σ q

theorem report_apply (μ σ : ℝ) (q : V) (i : Fin 3) :
    report μ σ q i=scaleFactor σ i*q i+shiftFactor μ i :=
  freeReport_apply _ _ _ _ _

theorem report_domain (μ : ℝ) {σ : ℝ} (hs : 0<σ) (q : V) :
    report μ σ q∈seamFitDomain ↔ q∈seamFitDomain := by
  change 0<report μ σ q 1 ∧ -1≤report μ σ q 2 ∧ report μ σ q 2≤1 ↔
    0<q 1 ∧ -1≤q 2 ∧ q 2≤1
  simp only [report_apply,scaleFactor,shiftFactor]
  norm_num
  intro _ _
  exact ⟨fun h ↦ pos_of_mul_pos_right h hs.le,fun h ↦ mul_pos hs h⟩

theorem report_chart (e : Fin d ↪ Fin 3) (μ σ : ℝ) (z : F) :
    Held.chart (Held.includeCoordinates e) (report μ σ p₀)
      (Held.freeTruth e (report μ σ p₀)) (freeReport e μ σ z) =
    report μ σ (Held.chart (Held.includeCoordinates e) p₀ (Held.freeTruth e p₀) z) := by
  ext i
  by_cases hi : i∈range e
  · obtain ⟨j,rfl⟩ := hi
    rw [Held.chart_free,report_apply,Held.chart_free,freeReport_apply]
  · rw [Held.chart_held e _ _ hi,report_apply,report_apply,Held.chart_held e _ _ hi]

/-- Actual likelihood on the original observation scale, expressed on the
standard Gumbel sample. -/
@[expose] noncomputable def reportedLog (μ σ x : ℝ) (q : V) : EReal :=
  Endpoint.GEV.logDensity (-(μ+σ*x)) (Frechet.physicalV q)

theorem density_report (μ : ℝ) {σ : ℝ} (hs : 0<σ) (x : ℝ) {q : V}
    (hq : q∈seamFitDomain) :
    Endpoint.GEV.density (-(μ+σ*x)) (Frechet.physicalV (report μ σ q)) =
      Endpoint.GEV.density (-x) (Frechet.physicalV q)/σ := by
  have hq1 : 0<q 1 := hq.1
  have h0 : report μ σ q 0=σ*q 0+μ := by rw [report_apply]; norm_num [scaleFactor,shiftFactor]
  have h1 : report μ σ q 1=σ*q 1 := by rw [report_apply]; norm_num [scaleFactor,shiftFactor]
  have h2 : report μ σ q 2=q 2 := by rw [report_apply]; norm_num [scaleFactor,shiftFactor]
  unfold Endpoint.GEV.density Frechet.physicalV
  dsimp only
  rw [h0,h1,h2]
  have hz : (-(-(μ+σ*x))-(σ*q 0+μ))/(σ*q 1)=(-(-x)-q 0)/(q 1) := by
    field_simp [hs.ne',hq1.ne']
    ring
  simp only [hz]
  split_ifs <;> field_simp [hs.ne',hq1.ne'] <;> ring

theorem log_report (μ : ℝ) {σ : ℝ} (hs : 0<σ) (x : ℝ) {q : V}
    (hq : q∈seamFitDomain) :
    reportedLog μ σ x (report μ σ q)=seamVectorLog x q+((-Real.log σ:ℝ):EReal) := by
  unfold reportedLog seamVectorLog Endpoint.GEV.logDensity
  rw [density_report μ hs x hq]
  by_cases h : 0<Endpoint.GEV.density (-x) (Frechet.physicalV q)
  · rw [ite_eq_left h,ite_eq_left (div_pos h hs),Real.log_div h.ne' hs.ne',sub_eq_add_neg,EReal.coe_add]
  · rw [ite_eq_right h,ite_eq_right (not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (le_of_not_gt h) hs.le))]
    simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Full fit-domain Gaussian theorem at every Gumbel truth, with any
coordinate slice, in the physical free coordinates. -/
theorem reported_held_mle_limit_near (μ : ℝ) {σ : ℝ} (hsσ : 0<σ)
    (s : IIDSample P Frechet.standardLaw) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ reportedLog μ σ x (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) z))
      (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) ⁻¹' seamFitDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (report μ σ p₀)) ∧
      Efficient P m.estimate (Held.freeTruth e (report μ σ p₀))
        (Reparam.targetInformation (reportMatrix e σ) (seamInformation.submatrix e e)) := by
  let m₀ : EstimatorSequence Ω F := ⟨fun n w ↦ freeBack e μ σ (m.estimate n w),
    fun n ↦ (measurable_freeBack e μ σ).comp (m.measurable_estimate n)⟩
  let f := Held.chart (Held.includeCoordinates e) p₀ (Held.freeTruth e p₀)
  let g := Held.chart (Held.includeCoordinates e) (report μ σ p₀)
    (Held.freeTruth e (report μ σ p₀))
  have hfg (z : F) : g (freeReport e μ σ z)=report μ σ (f z) := report_chart e μ σ z
  have hmem (z : F) : g (freeReport e μ σ z)∈seamFitDomain ↔ f z∈seamFitDomain := by
    rw [hfg,report_domain μ hsσ]
  have h₀ : Frechet.ExtendedNearMaximizes s (fun x z ↦ seamVectorLog x (f z))
      (f ⁻¹' seamFitDomain) m₀ slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      have he : freeReport e μ σ (m₀.estimate n w)=m.estimate n w := freeReport_back e μ hsσ _
      have hmD : f (m₀.estimate n w)∈seamFitDomain := (hmem _).mp (he ▸ hgood.1)
      refine ⟨hmD,?_⟩
      intro z hz
      have hzD : f z∈seamFitDomain := hz
      have H := hgood.2 (freeReport e μ σ z) ((hmem z).mpr hzD)
      change (∑ i∈Finset.range n,reportedLog μ σ (s.obs i w) (g (freeReport e μ σ z)))≤
        (∑ i∈Finset.range n,reportedLog μ σ (s.obs i w) (g (m.estimate n w)))+(slack n w:EReal) at H
      rw [← he] at H
      simp_rw [hfg,log_report μ hsσ _ hzD,log_report μ hsσ _ hmD] at H
      simp only [Finset.sum_add_distrib] at H
      rw [add_assoc,add_comm (∑ _i∈Finset.range n,((-Real.log σ:ℝ):EReal)) (slack n w:EReal),← add_assoc] at H
      rw [← Frechet.coe_sum_ereal] at H
      exact (EReal.addLECancellable_coe _).add_le_add_iff_right.mp H)
  have H := held_mle_limit_near s e m₀ slack hs0 hs h₀
  have ht : freeReport e μ σ (Held.freeTruth e p₀)=Held.freeTruth e (report μ σ p₀) := by
    ext j
    rw [freeReport_apply]
    exact (report_apply μ σ p₀ (e j)).symm
  have he : (fun n ↦ freeReport e μ σ ∘ m₀.estimate n)=m.estimate := by
    funext n w
    exact freeReport_back e μ hsσ _
  have hc := consistent_map H.1 (continuous_freeReport e μ σ).continuousAt
  have hC : Consistent P m.estimate (Held.freeTruth e (report μ σ p₀)) := by
    change Consistent P (fun n ↦ freeReport e μ σ ∘ m₀.estimate n)
      (freeReport e μ σ (Held.freeTruth e p₀)) at hc
    rwa [he,ht] at hc
  have hE := Reparam.efficient_map (freeReport_derivative e μ σ _) (measurable_freeReport e μ σ)
    (reportMatrix_isUnit e hsσ) H.2
  rw [he,ht] at hE
  exact ⟨hC,hE⟩

theorem reported_mle_limit_near (μ : ℝ) {σ : ℝ} (hsσ : 0<σ)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (reportedLog μ σ) seamFitDomain m slack) :
    Consistent P m.estimate (report μ σ p₀) ∧
      Efficient P m.estimate (report μ σ p₀)
        (Reparam.targetInformation (reportMatrix (Function.Embedding.refl (Fin 3)) σ) seamInformation) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e (report μ σ p₀)=report μ σ p₀ := rfl
  have hc : Held.chart (Held.includeCoordinates e) (report μ σ p₀)
      (Held.freeTruth e (report μ σ p₀))=id := by
    funext z; ext i; exact Held.chart_free e (report μ σ p₀) z i
  have hm' : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ reportedLog μ σ x (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) z))
      (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) ⁻¹' seamFitDomain) m slack := by
    simpa only [hc,id_eq,preimage_id] using hm
  have H := reported_held_mle_limit_near μ hsσ s e m slack hs0 hs hm'
  simpa only [ht,show seamInformation.submatrix e e=seamInformation from rfl] using H

theorem reported_mle_limit (μ : ℝ) {σ : ℝ} (hsσ : 0<σ)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s (reportedLog μ σ) seamFitDomain m) :
    Consistent P m.estimate (report μ σ p₀) ∧
      Efficient P m.estimate (report μ σ p₀)
        (Reparam.targetInformation (reportMatrix (Function.Embedding.refl (Fin 3)) σ) seamInformation) :=
  reported_mle_limit_near μ hsσ s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

end Asymptotics.GEVRegular.Seam
end
