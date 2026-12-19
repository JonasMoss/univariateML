module

public import Asymptotics.Families.StudentHeavy
public import Asymptotics.Families.StudentReported
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.StudentCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.LinearAlgebra.Matrix.Determinant.Basic
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.LinearAlgebra.Matrix.NonsingularInverse

set_option linter.style.header false

/-! # Ordinary-scale Student t in public coordinates

The public order in these statements is location, ordinary scale,
degrees of freedom. This module transports the df>1 interior
chart theorem without dropping any fitted competitors.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StudentHeavy

open Asymptotics.StudentCommon

open Real
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem lst_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))) := by
  have hpreg : lstChart p ∈ heavyDomain := by
    have hv : 0 < p 2 := by linarith
    refine ⟨inv_pos.mpr hv,?_⟩
    change (p 2)⁻¹ < 1
    exact inv_lt_one_of_one_lt₀ hdf
  apply transfer_reported (chart := lstChart) (report := lstReport) (R := lstDomain)
    (D := lstChartDomain) lstChart_measurable lstReport_measurable
    (fun _ h ↦ lstChart_mem h) _ (fun _ h ↦ lstReport_chart h) hp
    (lstReport_hasFDerivAt hpreg.1) (lstJacobian_isUnit hpreg.1) sample m
    (mle_limit_chart (D := lstChartDomain) hpreg (fun q h ↦ ⟨h.1,by linarith [h.2]⟩)
      (fun q h ↦ ⟨h.1.le,h.2⟩) sample)
    hmax
  intro q hq
  exact ⟨lstReport q,lstReport_mem hq,lstChart_report q⟩

theorem excludes_outside_ball {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ heavyDomain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      (domain \ Metric.ball p r) δ := by
  have hpD : p ∈ domain := ⟨hp.1.le,by linarith [hp.2]⟩
  letI := law_isProbabilityMeasure hpD
  obtain ⟨R,hR,hE⟩ := compact_exclusion_first hp.1 hp.2 sample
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
  obtain ⟨δ,hδ,hsep⟩ := compact_excludes_heavy hp sample hK hA inter_subset_left hKD hpA
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ Metric.closedBall (0:V) R
  · exact Or.inr ⟨⟨hq.1,h⟩,show r ≤ dist q p from le_of_not_gt hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem lst_reported_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ lstDomain ∧
      ∃ δ > (0:ℝ), Excludes P (meanGap sample lstLogDensity p) (lstDomain \ K) δ := by
  have hpreg : lstChart p ∈ heavyDomain := ⟨(lstChart_mem hp).1, inv_lt_one_of_one_lt₀ hdf⟩
  obtain ⟨r,hr,hsub,_,_,_⟩ := compact_hessian_envelope hpreg
  let L := Metric.closedBall (lstChart p) r
  have hL : IsCompact L := isCompact_closedBall _ _
  have hcont : ContinuousOn lstReport L := by
    intro q hq
    exact (lstReport_hasFDerivAt (hsub hq).1).continuousAt.continuousWithinAt
  obtain ⟨δ,hδ,hE⟩ := excludes_outside_ball hpreg sample hr
  obtain ⟨G,hG,hbound⟩ := hE
  refine ⟨lstReport '' L,hL.image_of_continuousOn hcont,?_,δ,hδ,G,hG,?_⟩
  · rintro q ⟨u,hu,rfl⟩
    exact lstReport_mem ⟨(hsub hu).1,(hsub hu).2.le⟩
  · intro n w hw q hq
    have hc : lstChart q ∈ domain := ⟨(lstChart_mem hq.1).1.le,by linarith [(lstChart_mem hq.1).2]⟩
    apply hbound n w hw (lstChart q)
    refine ⟨hc,?_⟩
    intro hh
    exact hq.2 ⟨lstChart q,Metric.ball_subset_closedBall hh,lstReport_chart hq.1⟩

theorem lstChart_continuousAt {p : V} (hp : p ∈ lstDomain) :
    ContinuousAt lstChart p := by
  have hv : 0 < p 2 := zero_lt_one.trans_le hp.2
  have hc (i : Fin 3) : ContinuousAt (fun q : V ↦ q i) p :=
    (PiLp.continuous_apply 2 _ i).continuousAt
  unfold lstChart
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact hc 0
  · exact (hc 1).log hp.1.ne'
  · exact (hc 2).inv₀ hv.ne'

theorem lstChart_hasFDerivAt {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2) :
    HasFDerivAt lstChart (op (lstJacobian (lstChart p))⁻¹) p :=
  chart_hasFDerivAt_of_report (lstJacobian_isUnit (lstChart_mem hp).1) (lstChart_continuousAt hp)
    (lstReport_hasFDerivAt (lstChart_mem hp).1)
    (by
      have hO : IsOpen {q : V | 0 < q 1 ∧ 1 < q 2} :=
        (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
          (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))
      filter_upwards [hO.mem_nhds (show p ∈ {q : V | 0 < q 1 ∧ 1 < q 2} from ⟨hp.1,hdf⟩)] with q hq
      exact lstReport_chart ⟨hq.1,hq.2.le⟩)

theorem lst_fisher_information {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2) :
    (∀ x, HasFDerivAt (lstLogDensity x)
      (innerSL ℝ ((op (lstJacobian (lstChart p))⁻¹).adjoint
        (gradient x (lstChart p)))) p) ∧
    ∀ h : V, Var[fun x ↦ ⟪(op (lstJacobian (lstChart p))⁻¹).adjoint
      (gradient x (lstChart p)),h⟫;lstLaw p] =
        ⟪h,op (Reparam.targetInformation (lstJacobian (lstChart p))
          (information (lstChart p))) h⟫ := by
  exact Reparam.fisher_chain_rule (lstChart_hasFDerivAt hp hdf)
    (fun x ↦ hasFDerivAt_logDensity x (lstChart_mem hp).1)
    (fun h ↦ (score_variance (show lstChart p ∈ heavyDomain from ⟨(lstChart_mem hp).1,inv_lt_one_of_one_lt₀ hdf⟩) h).trans (real_inner_comm _ _))

end Asymptotics.StudentHeavy
