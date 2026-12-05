module

public import Asymptotics.Families.GPDConfinement
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint

abbrev V := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def positiveDomain : Set (ℝ × ℝ) := {q | 0 < q.1 ∧ 0 < q.2}

theorem positiveDomain_open : IsOpen positiveDomain :=
  (isOpen_lt continuous_const continuous_fst).inter (isOpen_lt continuous_const continuous_snd)

noncomputable def toLomax (q : ℝ × ℝ) : V := by
  classical
  exact if q ∈ positiveDomain then Lomax.report (1/q.2,q.2/q.1) else Lomax.report q

noncomputable def fromLomax (q : V) : V := by
  classical
  exact if q ∈ Lomax.reportedDomain then Lomax.report (1/(q 0*q 1),1/q 0) else q

theorem toLomax_measurable : Measurable toLomax := by
  unfold toLomax
  have h : Measurable (fun q : ℝ × ℝ ↦ Lomax.report (1/q.2,q.2/q.1)) :=
    Lomax.continuous_report.measurable.comp (by fun_prop)
  exact h.ite positiveDomain_open.measurableSet Lomax.continuous_report.measurable

theorem fromLomax_measurable : Measurable fromLomax := by
  unfold fromLomax
  have h : Measurable (fun q : V ↦ Lomax.report (1/(q 0*q 1),1/q 0)) :=
    Lomax.continuous_report.measurable.comp (by fun_prop)
  exact h.ite Lomax.reportedDomain_open.measurableSet measurable_id

theorem toLomax_mem {q : ℝ × ℝ} (hq : q ∈ positiveDomain) :
    toLomax q ∈ Lomax.reportedDomain := by
  rw [toLomax,ite_eq_left hq]
  exact ⟨one_div_pos.mpr hq.2,div_pos hq.2 hq.1⟩

theorem from_toLomax (q : ℝ × ℝ) : fromLomax (toLomax q) = Lomax.report q := by
  by_cases hq : q ∈ positiveDomain
  · rw [fromLomax,ite_eq_left (toLomax_mem hq),toLomax,ite_eq_left hq]
    congr 1
    change (1/((1/q.2)*(q.2/q.1)),1/(1/q.2))=q
    apply Prod.ext
    · simp only [Prod.fst]; field_simp [hq.1.ne',hq.2.ne']
    · simp
  · rw [toLomax,ite_eq_right hq,fromLomax,ite_eq_right]
    exact hq

theorem to_fromLomax {q : V} (hq : q ∈ Lomax.reportedDomain) :
    toLomax (Lomax.toPair (fromLomax q)) = q := by
  rw [fromLomax,ite_eq_left hq,Lomax.toPair_report,toLomax,ite_eq_left]
  · have h : (1/(1/q 0),(1/q 0)/(1/(q 0*q 1))) = Lomax.toPair q := by
      apply Prod.ext
      · simp [Lomax.toPair]
      · change (1/q 0)/(1/(q 0*q 1))=q 1
        field_simp [hq.1.ne',hq.2.ne']
    rw [h,Lomax.report_toPair]
  · exact ⟨one_div_pos.mpr (mul_pos hq.1 hq.2),one_div_pos.mpr hq.1⟩

noncomputable def gpdJacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-1/((q 0)^2*q 1),-1/(q 0*(q 1)^2);-1/(q 0)^2,0]

private theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : V) (i : Fin 2) :
    (op A v) i = ∑ j : Fin 2, A i j*v j := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem gpdJacobian_unit {q : V} (hq : q ∈ Lomax.reportedDomain) : IsUnit (gpdJacobian q) := by
  apply (Matrix.isUnit_iff_isUnit_det _).mpr
  rw [isUnit_iff_ne_zero,gpdJacobian,Matrix.det_fin_two]
  have h0 : 0 < q 0 := hq.1
  have h1 : 0 < q 1 := hq.2
  simp [h0.ne',h1.ne']

theorem fromLomax_deriv {q : V} (hq : q ∈ Lomax.reportedDomain) :
    HasFDerivAt fromLomax (op (gpdJacobian q)) q := by
  have h0 : 0 < q 0 := hq.1
  have h1 : 0 < q 1 := hq.2
  have hF : HasFDerivAt (fun z : V ↦ Lomax.report (1/(z 0*z 1),1/z 0)) (op (gpdJacobian q)) q := by
    rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
    intro i
    apply HasFDerivAt.hasFDerivWithinAt
    fin_cases i
    · change HasFDerivAt (fun z : V ↦ 1/(z 0*z 1)) _ q
      have hf := (hasDerivAt_inv (mul_pos h0 h1).ne').comp_hasFDerivAt q
        (((pr 0).hasFDerivAt (x := q)).mul ((pr 1).hasFDerivAt (x:=q)))
      convert hf using 1
      · funext z
        exact one_div _
      · ext v
        simp [op_apply,gpdJacobian,Fin.sum_univ_two]
        field_simp
        ring
    · change HasFDerivAt (fun z : V ↦ 1/z 0) _ q
      have hf := (hasDerivAt_inv h0.ne').comp_hasFDerivAt q ((pr 0).hasFDerivAt (x:=q))
      convert hf using 1
      · funext z; exact one_div _
      · ext v
        simp [op_apply,gpdJacobian,Fin.sum_univ_two,div_eq_mul_inv]
  apply hF.congr_of_eventuallyEq
  filter_upwards [Lomax.reportedDomain_open.mem_nhds hq] with z hz
  rw [fromLomax,ite_eq_left hz]

noncomputable def positiveInformation (p : ℝ × ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (gpdJacobian (toLomax p)) (Lomax.information (toLomax p))

noncomputable def reportedInformation (σ ξ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![1/(σ^2*(1+2*ξ)),1/(σ*(1+ξ)*(1+2*ξ));
     1/(σ*(1+ξ)*(1+2*ξ)),2/((1+ξ)*(1+2*ξ))]

theorem positiveInformation_eq {p : ℝ × ℝ} (hp : p ∈ positiveDomain) :
    positiveInformation p = reportedInformation p.1 p.2 := by
  let B : Matrix (Fin 2) (Fin 2) ℝ := !![0,-1/p.2^2;-p.2/p.1^2,1/p.1]
  let A := gpdJacobian (toLomax p)
  have hs : 0 < p.1 := hp.1
  have hx : 0 < p.2 := hp.2
  have hA : IsUnit A := gpdJacobian_unit (toLomax_mem hp)
  have hAB : A*B=1 := by
    ext i j
    fin_cases i <;> fin_cases j <;>
      simp [A,B,gpdJacobian,toLomax,hp,Lomax.report,Matrix.mul_apply,Fin.sum_univ_two] <;>
      field_simp [hs.ne',hx.ne'] <;> ring
  have hInv : A⁻¹=B := by
    calc
      A⁻¹ = A⁻¹*(A*B) := by rw [hAB,mul_one]
      _ = B := by rw [← mul_assoc,Matrix.nonsing_inv_mul _ ((Matrix.isUnit_iff_isUnit_det _).mp hA),one_mul]
  unfold positiveInformation Reparam.targetInformation
  change (A⁻¹)ᵀ*Lomax.information (toLomax p)*A⁻¹ = _
  rw [hInv]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B,Lomax.information,toLomax,hp,Lomax.report,reportedInformation,Matrix.mul_apply,
      Fin.sum_univ_two] <;>
    field_simp [hs.ne',hx.ne',show 1+p.2≠0 by positivity,show 1+2*p.2≠0 by positivity] <;> ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private noncomputable def etaEstimator (m : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω V :=
  ⟨fun n ω ↦ toLomax (m.estimate n ω),fun n ↦ toLomax_measurable.comp (m.measurable_estimate n)⟩

private theorem positive_event {p : ℝ × ℝ} (hp : p ∈ positiveDomain) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hc : Consistent P m.estimate p) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω ∉ positiveDomain}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (positiveDomain_open.mem_nhds hp)
  have ht := (tendstoInMeasure_iff_dist.mp hc) r hr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono fun ω hω ↦ by
    change r ≤ dist (m.estimate n ω) p
    exact le_of_not_gt fun h ↦ hω (hsub h)

private theorem fitted_positive_to_lomax {p : ℝ × ℝ} (hp : p ∈ positiveDomain)
    (s : IIDSample P (fittedLaw p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    let s' : IIDSample P (Lomax.reportedLaw (toLomax p)) :=
      ⟨s.obs,s.independent,fun i ↦ by
        have he : Lomax.reportedLaw (toLomax p)=fittedLaw p := by
          rw [toLomax,ite_eq_left hp,Lomax.reportedLaw,Lomax.toPair_report]
          exact positiveLaw_density hp.1 hp.2
        rw [he]
        exact s.law i⟩
    MaximizesInProbability s' Lomax.reportedLogDensity Lomax.reportedDomain (etaEstimator m) := by
  let hp' : p ∈ fitDomain := ⟨hp.1,by linarith [hp.2]⟩
  have hcons := fitted_consistent hp' s m hm
  have hpos := positive_event hp m hcons
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x : ℝ ↦ 0<x) (by fun_prop)).mpr
      ((fittedLaw_support hp').mono fun x hx ↦ hx.1)
  let E : Set Ω := {ω | ∀ i, 0 < s.obs i ω}
  have hE : P Eᶜ = 0 := mem_ae_iff.mp hsupp
  dsimp only [MaximizesInProbability]
  unfold ProductFitsInProbability at hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hm.add hpos) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    ({ω | ¬ (m.estimate n ω ∈ fitDomain ∧ IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain
      (m.estimate n ω))} ∪ {ω | m.estimate n ω ∉ positiveDomain}) ∪ Eᶜ) ?_).trans
    ((measure_union_le (μ := P) _ _).trans (by rw [hE,add_zero]; exact measure_union_le (μ := P) _ _))
  intro ω hω
  by_contra h
  simp only [mem_union,mem_compl_iff,not_or,not_not,mem_ofPred_eq] at h
  apply hω
  let q := m.estimate n ω
  have hq : q ∈ positiveDomain := h.1.2
  have hfit := h.1.1.2
  refine ⟨toLomax_mem hq,fun z hz ↦ ?_⟩
  let r := Lomax.toPair (fromLomax z)
  have hr : r ∈ positiveDomain := by
    dsimp [r,fromLomax]
    rw [ite_eq_left hz,Lomax.toPair_report]
    exact ⟨one_div_pos.mpr (mul_pos hz.1 hz.2),one_div_pos.mpr hz.1⟩
  have hh := hfit (show r ∈ fitDomain from ⟨hr.1,by linarith [hr.2]⟩)
  change fitLikelihood _ r ≤ fitLikelihood _ q at hh
  have hqpos (i : Fin n) := positive_density_pos hq.1 hq.2 (h.2 i)
  have hrpos (i : Fin n) := positive_density_pos hr.1 hr.2 (h.2 i)
  have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hrpos i)) hh
  change log (∏ i : Fin n, density (s.obs i ω) r.1 r.2) ≤
    log (∏ i : Fin n, density (s.obs i ω) q.1 q.2) at hlog
  rw [log_prod (fun i _ ↦ (hrpos i).ne'),log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  have he (i : Fin n) (t : ℝ × ℝ) (ht : t ∈ positiveDomain) :
      log (density (s.obs i ω) t.1 t.2)=Lomax.reportedLogDensity (s.obs i ω) (toLomax t) := by
    rw [positive_logDensity_eq ht.1 ht.2 (h.2 i),toLomax,ite_eq_left ht,
      Lomax.reportedLogDensity,Lomax.toPair_report,Lomax.safeLogDensity,Lomax.positiveObs,ite_eq_left (h.2 i)]
  have hR : (∑ i : Fin n, log (density (s.obs i ω) r.1 r.2)) =
      ∑ i : Fin n, Lomax.reportedLogDensity (s.obs i ω) z := by
    apply Finset.sum_congr rfl
    intro i _
    rw [he i r hr,show toLomax r = z from to_fromLomax hz]
  have hQ : (∑ i : Fin n, log (density (s.obs i ω) q.1 q.2)) =
      ∑ i : Fin n, Lomax.reportedLogDensity (s.obs i ω) (toLomax q) :=
    Finset.sum_congr rfl fun i _ ↦ he i q hq
  rw [hR,hQ] at hlog
  change (∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) z) ≤
    (∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) (toLomax q))
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  exact hlog

/-- Joint Gaussian limit at positive GPD shape, while the maximizing
sequence is allowed the whole fitted domain including negative shapes. -/
theorem positive_joint_mle_limit {p : ℝ × ℝ} (hp : p ∈ positiveDomain)
    (s : IIDSample P (fittedLaw p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate p ∧
      Efficient P (fun n ω ↦ Lomax.report (m.estimate n ω)) (Lomax.report p) (positiveInformation p) := by
  let hp' : p ∈ fitDomain := ⟨hp.1,by linarith [hp.2]⟩
  have hc := fitted_consistent hp' s m hm
  let q := toLomax p
  have hq := toLomax_mem hp
  have he : Lomax.reportedLaw q = fittedLaw p := by
    dsimp [q,toLomax]
    rw [ite_eq_left hp,Lomax.reportedLaw,Lomax.toPair_report]
    exact positiveLaw_density hp.1 hp.2
  let t : IIDSample P (Lomax.reportedLaw q) := ⟨s.obs,s.independent,fun i ↦ by rw [he]; exact s.law i⟩
  have hfit : MaximizesInProbability t Lomax.reportedLogDensity Lomax.reportedDomain (etaEstimator m) :=
    fitted_positive_to_lomax hp s m hm
  have h := Lomax.mle_limit hq t (etaEstimator m) hfit
  have hf := Reparam.efficient_map (fromLomax_deriv hq) fromLomax_measurable (gpdJacobian_unit hq) h.2
  refine ⟨hc,?_⟩
  have hf' : (fun n ↦ fromLomax ∘ (etaEstimator m).estimate n) =
      fun n ω ↦ Lomax.report (m.estimate n ω) := by
    funext n ω
    exact from_toLomax _
  rw [hf',from_toLomax] at hf
  exact hf

end Asymptotics.Endpoint.GPDJoint
