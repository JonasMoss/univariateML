module

public import Asymptotics.Families.StudentRegular
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.StudentCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.LinearAlgebra.Matrix.Determinant.Basic
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.LinearAlgebra.Matrix.NonsingularInverse

set_option linter.style.header false

/-! # Student t in public coordinates

The public order in these statements is location, scale (SD for std),
degrees of freedom. This module transports the interior finite-variance
chart theorem without dropping any fitted competitors.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StudentCommon

open Real
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def stdDomain : Set V := {p | 0 < p 1 ∧ 2 < p 2}
def lstDomain : Set V := {p | 0 < p 1 ∧ 1 ≤ p 2}
def lstChartDomain : Set V := {p | 0 < p 2 ∧ p 2 ≤ 1}

noncomputable def stdChart (p : V) : V :=
  WithLp.toLp 2 ![p 0, log (UnivariateML.TDist.ordinaryScale (p 2) (p 1)), (p 2)⁻¹]
noncomputable def stdReport (q : V) : V :=
  WithLp.toLp 2 ![q 0, exp (q 1)/sqrt (1-2*q 2), (q 2)⁻¹]

noncomputable def lstChart (p : V) : V := WithLp.toLp 2 ![p 0,log (p 1),(p 2)⁻¹]
noncomputable def lstReport (q : V) : V := WithLp.toLp 2 ![q 0,exp (q 1),(q 2)⁻¹]

private theorem ordinaryScale_pos {p : V} (hp : p ∈ stdDomain) :
    0 < UnivariateML.TDist.ordinaryScale (p 2) (p 1) := by
  unfold UnivariateML.TDist.ordinaryScale
  exact mul_pos hp.1 (sqrt_pos_of_pos (div_pos (sub_pos.mpr hp.2) (by linarith [hp.2])))

theorem stdChart_mem {p : V} (hp : p ∈ stdDomain) : stdChart p ∈ regularDomain := by
  have hv : 0 < p 2 := by linarith [hp.2]
  refine ⟨inv_pos.mpr hv,?_⟩
  change (p 2)⁻¹ < 1/2
  rw [← one_div]
  exact (div_lt_iff₀ hv).2 (by linarith [hp.2])

theorem stdReport_mem {q : V} (hq : q ∈ regularDomain) : stdReport q ∈ stdDomain := by
  have hs : 0 < 1-2*q 2 := by linarith [hq.2]
  refine ⟨div_pos (exp_pos _) (sqrt_pos_of_pos hs),?_⟩
  change 2 < (q 2)⁻¹
  rw [← one_div]
  exact (lt_div_iff₀ hq.1).2 (by linarith [hq.2])

theorem lstChart_mem {p : V} (hp : p ∈ lstDomain) : lstChart p ∈ lstChartDomain := by
  have hv : 0 < p 2 := zero_lt_one.trans_le hp.2
  exact ⟨inv_pos.mpr hv,inv_le_one_of_one_le₀ hp.2⟩

theorem lstReport_mem {q : V} (hq : q ∈ lstChartDomain) : lstReport q ∈ lstDomain :=
  ⟨exp_pos _,one_le_inv₀ hq.1 |>.2 hq.2⟩

theorem stdReport_chart {p : V} (hp : p ∈ stdDomain) : stdReport (stdChart p) = p := by
  have hv : 0 < p 2 := by linarith [hp.2]
  have ha := ordinaryScale_pos hp
  have hF : 1-2*(p 2)⁻¹ = (p 2-2)/p 2 := by field_simp
  have hf : 0 < sqrt ((p 2-2)/p 2) := sqrt_pos_of_pos (div_pos (sub_pos.mpr hp.2) hv)
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · change exp (log (UnivariateML.TDist.ordinaryScale (p 2) (p 1))) /
      sqrt (1-2*(p 2)⁻¹) = p 1
    rw [exp_log ha,hF,UnivariateML.TDist.ordinaryScale,mul_div_cancel_right₀ _ hf.ne']
  · change (p 2)⁻¹⁻¹ = p 2
    exact inv_inv _

theorem stdChart_report {q : V} (hq : q ∈ regularDomain) : stdChart (stdReport q) = q := by
  have hf : 0 < sqrt (1-2*q 2) := sqrt_pos_of_pos (by linarith [hq.2])
  have hν : 0 < (q 2)⁻¹ := inv_pos.mpr hq.1
  have hF : ((q 2)⁻¹-2)/(q 2)⁻¹ = 1-2*q 2 := by field_simp [hq.1.ne'] <;> ring
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · change log (UnivariateML.TDist.ordinaryScale (q 2)⁻¹ (exp (q 1)/sqrt (1-2*q 2))) = q 1
    rw [UnivariateML.TDist.ordinaryScale,hF,div_mul_cancel₀ _ hf.ne',log_exp]
  · change (q 2)⁻¹⁻¹ = q 2
    exact inv_inv _

theorem lstReport_chart {p : V} (hp : p ∈ lstDomain) : lstReport (lstChart p) = p := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · change exp (log (p 1)) = p 1
    exact exp_log hp.1
  · exact inv_inv _

theorem lstChart_report (q : V) : lstChart (lstReport q) = q := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · exact log_exp _
  · exact inv_inv _

theorem stdChart_measurable : Measurable stdChart := by
  unfold stdChart UnivariateML.TDist.ordinaryScale
  fun_prop

theorem stdReport_measurable : Measurable stdReport := by
  unfold stdReport
  fun_prop

theorem lstChart_measurable : Measurable lstChart := by unfold lstChart; fun_prop
theorem lstReport_measurable : Measurable lstReport := by unfold lstReport; fun_prop

noncomputable def stdLogDensity (x : ℝ) (p : V) : ℝ := logDensity x (stdChart p)
noncomputable def lstLogDensity (x : ℝ) (p : V) : ℝ := logDensity x (lstChart p)
noncomputable def stdLaw (p : V) := law (stdChart p)
noncomputable def lstLaw (p : V) := law (lstChart p)

/-- The common chart likelihood is exactly the existing ordinary-scale
Student likelihood, with the public scale and df recovered by the chart. -/
theorem finLogLikelihood_eq_tdist (x : Fin n → ℝ) {q : V} (ht : 0 < q 2) :
    finLogLikelihood logDensity x q =
      UnivariateML.TDist.logLik x (q 0) ((q 2)⁻¹) (exp (q 1)) := by
  unfold finLogLikelihood UnivariateML.TDist.logLik
  apply Finset.sum_congr rfl
  intro i _
  rw [← finiteLogDensity_eq _ ht]
  unfold finiteLogDensity normalizer UnivariateML.TDist.logNormalizer
  dsimp only
  have h1 : log ((q 2)⁻¹*Real.pi)/2 =
      log (2*Real.pi)/2+log ((q 2)⁻¹/2)/2 := by
    have hh : (q 2)⁻¹*Real.pi = (2*Real.pi)*((q 2)⁻¹/2) := by ring
    rw [hh,log_mul (by positivity) (by positivity)]
    ring
  rw [h1,log_exp]
  have h2 : (q 2)*((x i-q 0)*exp (-q 1))^2 =
      (x i-q 0)^2/((q 2)⁻¹*(exp (q 1))^2) := by
    rw [exp_neg,mul_pow]
    field_simp [(exp_pos (q 1)).ne',ht.ne']
  rw [h2]
  ring

theorem std_finLogLikelihood_eq {p : V} (hp : p ∈ stdDomain) (x : Fin n → ℝ) :
    finLogLikelihood stdLogDensity x p = UnivariateML.TDist.stdLogLik x (p 0) (p 2) (p 1) := by
  change finLogLikelihood logDensity x (stdChart p) = _
  rw [finLogLikelihood_eq_tdist x (stdChart_mem hp).1,
    UnivariateML.TDist.stdLogLik_eq x (p 0) hp.2 hp.1]
  change UnivariateML.TDist.logLik x (p 0) ((p 2)⁻¹⁻¹)
    (exp (log (UnivariateML.TDist.ordinaryScale (p 2) (p 1)))) = _
  rw [inv_inv,exp_log (ordinaryScale_pos hp)]

theorem lst_finLogLikelihood_eq {p : V} (hp : p ∈ lstDomain) (x : Fin n → ℝ) :
    finLogLikelihood lstLogDensity x p = UnivariateML.TDist.logLik x (p 0) (p 2) (p 1) := by
  change finLogLikelihood logDensity x (lstChart p) = _
  rw [finLogLikelihood_eq_tdist x (lstChart_mem hp).1]
  change UnivariateML.TDist.logLik x (p 0) ((p 2)⁻¹⁻¹) (exp (log (p 1))) = _
  rw [inv_inv,exp_log hp.1]

noncomputable def stdJacobian (q : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![1,0,0; 0,exp (q 1)/sqrt (1-2*q 2),
    exp (q 1)/(sqrt (1-2*q 2))^3; 0,0,-((q 2)^2)⁻¹]

noncomputable def lstJacobian (q : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![1,0,0; 0,exp (q 1),0; 0,0,-((q 2)^2)⁻¹]

private theorem op_apply (A : Matrix (Fin 3) (Fin 3) ℝ) (v : V) (i : Fin 3) :
    (op A v) i = ∑ j : Fin 3, A i j*v j := by
  rw [show (op A v) i = (A*ᵥv.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem stdReport_hasFDerivAt {q : V} (hq : q ∈ regularDomain) :
    HasFDerivAt stdReport (op (stdJacobian q)) q := by
  have hpos : 0 < 1-2*q 2 := by linarith [hq.2]
  have hs := (sqrt_pos_of_pos hpos).ne'
  have harg := ((coord_deriv 2 q).const_mul (2:ℝ)).const_sub 1
  have hsqrt := (hasDerivAt_sqrt hpos.ne').comp_hasFDerivAt q harg
  have hinv := (hasDerivAt_inv hs).comp_hasFDerivAt q hsqrt
  have he := (coord_deriv 1 q).exp
  have hν := (hasDerivAt_inv hq.1.ne').comp_hasFDerivAt q (coord_deriv 2 q)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  fin_cases i
  · change HasFDerivAt (fun q : V ↦ q 0) _ q
    apply (coord_deriv 0 q).congr_fderiv
    ext v
    simp [op_apply,stdJacobian,Fin.sum_univ_three,coord_apply]
  · change HasFDerivAt (fun q : V ↦ exp (q 1)/sqrt (1-2*q 2)) _ q
    have hh := he.mul hinv
    convert hh using 1
    · funext w
      simp only [Function.comp_apply,Pi.mul_apply]
      congr 1
    · ext v
      change (op (stdJacobian q) v) 1 = _
      simp [op_apply,stdJacobian,Fin.sum_univ_three,Function.comp_apply,smul_apply,smul_eq_mul,coord_apply]
      field_simp [hs]
      ring
  · change HasFDerivAt (fun q : V ↦ (q 2)⁻¹) _ q
    apply hν.congr_fderiv
    ext v
    simp [op_apply,lstJacobian,stdJacobian,Fin.sum_univ_three,coord_apply,smul_apply]

theorem lstReport_hasFDerivAt {q : V} (ht : 0 < q 2) :
    HasFDerivAt lstReport (op (lstJacobian q)) q := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  fin_cases i
  · change HasFDerivAt (fun q : V ↦ q 0) _ q
    apply (coord_deriv 0 q).congr_fderiv
    ext v
    simp [op_apply,lstJacobian,Fin.sum_univ_three,coord_apply]
  · change HasFDerivAt (fun q : V ↦ exp (q 1)) _ q
    apply ((coord_deriv 1 q).exp).congr_fderiv
    ext v
    simp [op_apply,lstJacobian,Fin.sum_univ_three,coord_apply,smul_apply]
  · change HasFDerivAt (fun q : V ↦ (q 2)⁻¹) _ q
    apply ((hasDerivAt_inv ht.ne').comp_hasFDerivAt q (coord_deriv 2 q)).congr_fderiv
    ext v
    simp [op_apply,lstJacobian,Fin.sum_univ_three,coord_apply,smul_apply]

theorem stdJacobian_isUnit {q : V} (hq : q ∈ regularDomain) : IsUnit (stdJacobian q) := by
  apply (Matrix.isUnit_iff_isUnit_det _).mpr
  rw [isUnit_iff_ne_zero, stdJacobian,Matrix.det_fin_three]
  have hs := (sqrt_pos_of_pos (show 0 < 1-2*q 2 by linarith [hq.2])).ne'
  simp [hs,hq.1.ne']

theorem lstJacobian_isUnit {q : V} (ht : 0 < q 2) : IsUnit (lstJacobian q) := by
  apply (Matrix.isUnit_iff_isUnit_det _).mpr
  rw [isUnit_iff_ne_zero,lstJacobian,Matrix.det_fin_three]
  simp [exp_pos _,ht.ne']

/-- Delta-method transfer of an efficient chart estimator `chart ∘ m` to the
reported estimator `m`, once `m` lies in the chart domain `R` with
probability tending to one. -/
theorem reported_of_chart {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {R : Set V} {chart report : V → V}
    (hmC : Measurable chart) (hmR : Measurable report) (hinv : ∀ p ∈ R, report (chart p) = p)
    {p : V} (hp : p ∈ R) {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt report (op A) (chart p)) (hA : IsUnit A) (m : EstimatorSequence Ω V)
    (hbad : Tendsto (fun n ↦ P {w | m.estimate n w ∉ R}) atTop (𝓝 0))
    (hlim : Efficient P (fun n ↦ chart ∘ m.estimate n) (chart p) (information (chart p))) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Reparam.targetInformation A (information (chart p))) := by
  let u : EstimatorSequence Ω V :=
    ⟨fun n ↦ chart ∘ m.estimate n, fun n ↦ hmC.comp (m.measurable_estimate n)⟩
  have hmaplim := Reparam.efficient_map (m := u) hder hmR hA hlim
  rw [hinv p hp] at hmaplim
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

/-- Exact reported fits over `R` from exact chart fits over `D`. -/
theorem transfer_reported {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {R D : Set V} {chart report : V → V}
    (hmC : Measurable chart) (hmR : Measurable report)
    (hmap : MapsTo chart R D) (hsurj : SurjOn chart R D)
    (hinv : ∀ p ∈ R, report (chart p) = p) {p : V} (hp : p ∈ R)
    {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt report (op A) (chart p)) (hA : IsUnit A)
    (sample : IIDSample P (law (chart p))) (m : EstimatorSequence Ω V)
    (hlimChart : ∀ u : EstimatorSequence Ω V, MaximizesInProbability sample logDensity D u →
      Consistent P u.estimate (chart p) ∧ Efficient P u.estimate (chart p) (information (chart p)))
    (hmax : MaximizesInProbability sample (fun x q ↦ logDensity x (chart q)) R m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Reparam.targetInformation A (information (chart p))) := by
  refine reported_of_chart hmC hmR hinv hp hder hA m
    (tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_mono fun _ hw hh ↦ hw hh.1)) (hlimChart
      ⟨fun n ↦ chart ∘ m.estimate n, fun n ↦ hmC.comp (m.measurable_estimate n)⟩ ?_).2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hh
  apply hw
  refine ⟨hmap hh.1,?_⟩
  intro q hq
  obtain ⟨z,hz,rfl⟩ := hsurj hq
  exact hh.2 hz

/-- Full all-free std MLE theorem at every interior truth in reported
mean, SD, df order. The normal and df-two faces were excluded in the
common closed chart. -/
theorem std_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample stdLogDensity stdDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))) := by
  apply transfer_reported (chart := stdChart) (report := stdReport) (R := stdDomain)
    (D := regularDomain) stdChart_measurable stdReport_measurable
    (fun _ h ↦ stdChart_mem h) _ (fun _ h ↦ stdReport_chart h) hp
    (stdReport_hasFDerivAt (stdChart_mem hp)) (stdJacobian_isUnit (stdChart_mem hp)) sample m
    (mle_limit_chart (stdChart_mem hp) Subset.rfl (fun q h ↦ ⟨h.1.le,by linarith [h.2]⟩) sample)
    hmax
  intro q hq
  exact ⟨stdReport q,stdReport_mem hq,stdChart_report hq⟩

/-- The same result for ordinary-scale Student fits with df greater than
two at the truth. The fit still allows the entire df≥1 domain. -/
theorem lst_mle_limit_finite_variance {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 2 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))) := by
  have hpreg : lstChart p ∈ regularDomain := by
    have hv : 0 < p 2 := by linarith
    refine ⟨inv_pos.mpr hv,?_⟩
    change (p 2)⁻¹ < 1/2
    rw [← one_div]
    exact (div_lt_iff₀ hv).mpr (by linarith)
  apply transfer_reported (chart := lstChart) (report := lstReport) (R := lstDomain)
    (D := lstChartDomain) lstChart_measurable lstReport_measurable
    (fun _ h ↦ lstChart_mem h) _ (fun _ h ↦ lstReport_chart h) hp
    (lstReport_hasFDerivAt hpreg.1) (lstJacobian_isUnit hpreg.1) sample m
    (mle_limit_chart (D := lstChartDomain) hpreg (fun q h ↦ ⟨h.1,by linarith [h.2]⟩)
      (fun q h ↦ ⟨h.1.le,h.2⟩) sample)
    hmax
  intro q hq
  exact ⟨lstReport q,lstReport_mem hq,lstChart_report q⟩

/-- Positive-margin exclusion outside every neighborhood of a
finite-variance Student truth, including both limiting shape faces. -/
theorem excludes_outside_ball {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ regularDomain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      (domain \ Metric.ball p r) δ := by
  have hpD : p ∈ domain := ⟨hp.1.le,by linarith [hp.2]⟩
  letI := law_isProbabilityMeasure hpD
  obtain ⟨R,hR,hE⟩ := compact_exclusion_at_truth hp.1 hp.2 sample
  let K := domain ∩ Metric.closedBall (0 : V) R
  let A := K ∩ {q : V | r ≤ dist q p}
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left Face.StudentT.domain_closed
  have hA : IsCompact A := hK.inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro h
    have hh : r ≤ dist p p := h.2
    simp at hh
    linarith
  have hKD : K ⊆ domain := inter_subset_left
  obtain ⟨δ,hδ,hsep⟩ := compact_excludes_of_continuous sample hA inter_subset_left hpA
    (measurable_logDensity p) (logarithm_integrable hp.1 hp.2 hpD)
    (fun q _ ↦ measurable_logDensity q) (fun q hq ↦ logarithm_integrable hp.1 hp.2 (hKD hq))
    (fun x ↦ (Face.StudentT.logDensity_continuousOn x).mono hKD) (by
      intro q hq
      obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
      refine ⟨univ,fun _ ↦ B+R,isOpen_univ,mem_univ q,integrable_const _,?_⟩
      filter_upwards [] with x
      intro u hu
      have h := hB x u (hKD hu.1)
      have hnr : ‖u‖ ≤ R := by simpa [Metric.mem_closedBall] using hu.1.2
      have hs := (PiLp.norm_apply_le u 1).trans hnr
      have hn : 0 ≤ log (1+((x-u 0)*exp (-u 1))^2/2) := by
        exact log_nonneg (le_add_of_nonneg_right (div_nonneg (sq_nonneg _) (by norm_num)))
      linarith only [h,hn,(abs_le.mp hs).1])
    (fun q hq hn ↦ population_strict hp.1 hp.2 (hKD hq) hn)
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ Metric.closedBall (0:V) R
  · exact Or.inr ⟨⟨hq.1,h⟩,show r ≤ dist q p from le_of_not_gt hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

/-- Compact confinement in the public std domain, ready for held slices. -/
theorem std_reported_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ stdDomain ∧
      ∃ δ > (0:ℝ), Excludes P (meanGap sample stdLogDensity p) (stdDomain \ K) δ := by
  have hpreg := stdChart_mem hp
  obtain ⟨r,hr,hsub,_,_,_⟩ := compact_hessian_envelope hpreg
  let L := Metric.closedBall (stdChart p) r
  have hL : IsCompact L := isCompact_closedBall _ _
  have hcont : ContinuousOn stdReport L := by
    intro q hq
    exact (stdReport_hasFDerivAt (hsub hq)).continuousAt.continuousWithinAt
  obtain ⟨δ,hδ,hE⟩ := excludes_outside_ball hpreg sample hr
  obtain ⟨G,hG,hbound⟩ := hE
  refine ⟨stdReport '' L,hL.image_of_continuousOn hcont,?_,δ,hδ,G,hG,?_⟩
  · rintro q ⟨u,hu,rfl⟩
    exact stdReport_mem (hsub hu)
  · intro n w hw q hq
    have hc : stdChart q ∈ domain := ⟨(stdChart_mem hq.1).1.le,by linarith [(stdChart_mem hq.1).2]⟩
    apply hbound n w hw (stdChart q)
    refine ⟨hc,?_⟩
    intro hh
    exact hq.2 ⟨stdChart q,Metric.ball_subset_closedBall hh,stdReport_chart hq.1⟩

theorem stdDomain_open : IsOpen stdDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem stdChart_continuousAt {p : V} (hp : p ∈ stdDomain) :
    ContinuousAt stdChart p := by
  have hv : 0 < p 2 := by linarith [hp.2]
  have hscale := ordinaryScale_pos hp
  have hc (i : Fin 3) : ContinuousAt (fun q : V ↦ q i) p :=
    (PiLp.continuous_apply 2 _ i).continuousAt
  have hS : ContinuousAt (fun q : V ↦ UnivariateML.TDist.ordinaryScale (q 2) (q 1)) p := by
    unfold UnivariateML.TDist.ordinaryScale
    exact (hc 1).mul (((hc 2).sub continuousAt_const).div (hc 2) hv.ne').sqrt
  have hlog := hS.log hscale.ne'
  unfold stdChart
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact hc 0
  · exact hlog
  · exact (hc 2).inv₀ hv.ne'

/-- A continuous local right inverse `c` of a report map whose derivative is
an invertible matrix `A` has derivative `A⁻¹`. -/
theorem chart_hasFDerivAt_of_report {c r : V → V} {p : V} {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hA : IsUnit A) (hc : ContinuousAt c p) (hr : HasFDerivAt r (op A) (c p))
    (hrc : ∀ᶠ q in 𝓝 p, r (c q) = q) : HasFDerivAt c (op A⁻¹) p := by
  have hA := (Matrix.isUnit_iff_isUnit_det A).mp hA
  have hmid (x : V) : op A (op A⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv A hA,map_one]
    rfl
  have hleft (x : V) : op A⁻¹ (op A x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul A hA,map_one]
    rfl
  let T : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op A) (op A⁻¹) hleft hmid
  exact HasFDerivAt.of_local_left_inverse (f' := T) hc hr hrc

theorem stdChart_hasFDerivAt {p : V} (hp : p ∈ stdDomain) :
    HasFDerivAt stdChart (op (stdJacobian (stdChart p))⁻¹) p :=
  chart_hasFDerivAt_of_report (stdJacobian_isUnit (stdChart_mem hp)) (stdChart_continuousAt hp)
    (stdReport_hasFDerivAt (stdChart_mem hp))
    (by filter_upwards [stdDomain_open.mem_nhds hp] with q hq; exact stdReport_chart hq)

/-- The information used by the reported MLE theorem is the variance of
the actual reported score, rather than just an inverse-delta covariance. -/
theorem std_fisher_information {p : V} (hp : p ∈ stdDomain) :
    (∀ x, HasFDerivAt (stdLogDensity x)
      (innerSL ℝ ((op (stdJacobian (stdChart p))⁻¹).adjoint
        (gradient x (stdChart p)))) p) ∧
    ∀ h : V, Var[fun x ↦ ⟪(op (stdJacobian (stdChart p))⁻¹).adjoint
      (gradient x (stdChart p)),h⟫;stdLaw p] =
        ⟪h,op (Reparam.targetInformation (stdJacobian (stdChart p))
          (information (stdChart p))) h⟫ := by
  exact Reparam.fisher_chain_rule (stdChart_hasFDerivAt hp)
    (fun x ↦ hasFDerivAt_logDensity x (stdChart_mem hp).1)
    (fun h ↦ (score_variance (stdChart_mem hp) h).trans (real_inner_comm _ _))

end Asymptotics.StudentCommon
