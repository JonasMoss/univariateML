module

public import Asymptotics.Families.GPDConfinement
public import Asymptotics.Reparam.Delta
import Asymptotics.Face.BoundProbability
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Positive GPD fits in Lomax coordinates

## Deviations

Positivity is assumed at the truth. The original product fit can cross shape zero.
-/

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

open Asymptotics.Face

/-- Localize a product fit on any slice containing the positive truth.
Only the comparison set is restricted to positive shapes after consistency. -/
theorem positive_lomax_slice {p : ℝ × ℝ} (hp : p ∈ positiveDomain)
    (s : IIDSample P (fittedLaw p)) {S : Set (ℝ × ℝ)} (hS : S ⊆ fitDomain) (hpS : p ∈ S)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : ProductFitsInProbability s S m) :
    MaximizesInProbability s (fun x q ↦ Lomax.reportedLogDensity x (toLomax q))
      (S ∩ positiveDomain) m := by
  let hp' : p ∈ fitDomain := ⟨hp.1,by linarith [hp.2]⟩
  have hcons := fitted_consistent_slice hp' s hS hpS m hm
  have hpos := (highProbability_tendsto hcons).eventually (positiveDomain_open.mem_nhds hp)
  have hsupp := s.highProbability_obs (p := fun x ↦ 0 < x) measurableSet_Ioi
    ((fittedLaw_support hp').mono fun x hx ↦ hx.1)
  change ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ S ∧
    IsMaxOn (fitLikelihood (fun j : Fin i.1 ↦ s.obs j i.2)) S (m.estimate i.1 i.2) at hm
  change ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ S ∩ positiveDomain ∧
    IsMaxOn (sampleLogLikelihood s (fun x q ↦ Lomax.reportedLogDensity x (toLomax q)) i.1 i.2)
      (S ∩ positiveDomain) (m.estimate i.1 i.2)
  filter_upwards [hm,hpos,hsupp] with ⟨n,ω⟩ hfit hq hx
  let q := m.estimate n ω
  change q ∈ positiveDomain at hq
  refine ⟨⟨hfit.1,hq⟩,fun r hmem ↦ ?_⟩
  have hr : r ∈ positiveDomain := hmem.2
  have hh : fitLikelihood (fun i : Fin n ↦ s.obs i ω) r ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) q := hfit.2 hmem.1
  have hqpos (i : Fin n) := positive_density_pos hq.1 hq.2 (hx i)
  have hrpos (i : Fin n) := positive_density_pos hr.1 hr.2 (hx i)
  have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hrpos i)) hh
  change log (∏ i : Fin n, density (s.obs i ω) r.1 r.2) ≤
    log (∏ i : Fin n, density (s.obs i ω) q.1 q.2) at hlog
  rw [log_prod (fun i _ ↦ (hrpos i).ne'),log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  have he (i : Fin n) (t : ℝ × ℝ) (ht : t ∈ positiveDomain) :
      log (density (s.obs i ω) t.1 t.2)=Lomax.reportedLogDensity (s.obs i ω) (toLomax t) := by
    rw [positive_logDensity_eq ht.1 ht.2 (hx i),toLomax,ite_eq_left ht,
      Lomax.reportedLogDensity,Lomax.toPair_report,Lomax.safeLogDensity,Lomax.positiveObs,ite_eq_left (hx i)]
  change (∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) (toLomax r)) ≤
    ∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) (toLomax q)
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  simpa only [he _ r hr,he _ q hq] using hlog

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
  have hfit : MaximizesInProbability t Lomax.reportedLogDensity Lomax.reportedDomain (etaEstimator m) := by
    have H := positive_lomax_slice hp s (S := fitDomain) (fun _ h ↦ h)
      ⟨hp.1,by linarith [hp.2]⟩ m hm
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hω h
    apply hω
    refine ⟨toLomax_mem h.1.2,fun z hz ↦ ?_⟩
    let r := Lomax.toPair (fromLomax z)
    have hr : r ∈ positiveDomain := by
      dsimp [r,fromLomax]
      rw [ite_eq_left hz,Lomax.toPair_report]
      exact ⟨one_div_pos.mpr (mul_pos hz.1 hz.2),one_div_pos.mpr hz.1⟩
    have hh := h.2 (show r ∈ fitDomain ∩ positiveDomain from ⟨⟨hr.1,by linarith [hr.2]⟩,hr⟩)
    -- Compare the sums on the common observations.
    change (∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) (toLomax r)) ≤
      ∑ i ∈ Finset.range n, Lomax.reportedLogDensity (s.obs i ω) (toLomax (m.estimate n ω)) at hh
    rw [show toLomax r = z from to_fromLomax hz] at hh
    exact hh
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
