module

public import Asymptotics.Families.GEVUniversalConfine
public import Asymptotics.Families.FrechetLimit
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] noncomputable def gevReport (p : V) : V :=
  !₂[p 1+p 2,p 2/p 0,(p 0)⁻¹]

@[expose] noncomputable def gevBack (q : V) : V :=
  !₂[(q 2)⁻¹,q 0-q 1/q 2,q 1/q 2]

@[expose] def gevVectorDomain : Set V := physicalV ⁻¹' Endpoint.GEV.fitDomain

@[expose] noncomputable def gevVectorLog (x : ℝ) (q : V) : EReal :=
  Endpoint.GEV.logDensity (-x) (physicalV q)

theorem physicalV_report (p : V) : physicalV (gevReport p)=toGEV (physicalV p) := rfl
theorem physicalV_back (p : V) : physicalV (gevBack p)=fromGEV (physicalV p) := rfl

theorem physicalV_injective : Function.Injective physicalV := by
  intro p q h
  ext i
  fin_cases i
  · exact congrArg Prod.fst h
  · exact congrArg (fun q : Param ↦ q.2.1) h
  · exact congrArg (fun q : Param ↦ q.2.2) h

theorem gevReport_mem {p : V} (hp : p∈vectorDomain) : gevReport p∈gevVectorDomain := by
  change physicalV (gevReport p)∈Endpoint.GEV.fitDomain
  rw [physicalV_report]
  exact toGEV_mem_full (physicalV_mem.mpr hp)

theorem gevBack_mem {q : V} (hq : q∈gevVectorDomain) (hξ : 0<q 2) :
    gevBack q∈vectorDomain := by
  apply physicalV_mem.mp
  rw [physicalV_back]
  exact fromGEV_mem ⟨hq.1,hξ,hq.2.2⟩

theorem gevReport_back {q : V} (hq : q∈gevVectorDomain) (hξ : 0<q 2) :
    gevReport (gevBack q)=q := by
  apply physicalV_injective
  rw [physicalV_report,physicalV_back]
  exact toGEV_fromGEV ⟨hq.1,hξ,hq.2.2⟩

theorem gevVectorLog_report {p : V} (hp : p∈vectorDomain) (x : ℝ) :
    gevVectorLog x (gevReport p)=VLogE x p := by
  unfold gevVectorLog VLogE
  rw [physicalV_report]
  exact (extended_logDensity_eq_gev (physicalV_mem.mpr hp) x).symm

theorem measurable_gevReport : Measurable gevReport := by
  unfold gevReport
  fun_prop

theorem measurable_gevBack : Measurable gevBack := by
  unfold gevBack
  fun_prop

@[expose] noncomputable def gevJacobian (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![0,1,1;-(p 2)/(p 0)^2,0,(p 0)⁻¹;-(p 0)⁻¹^2,0,0]

theorem gevJacobian_isUnit {p : V} (hp : p∈vectorDomain) :
    IsUnit (gevJacobian p) := by
  have hk : p 0≠0 := ne_of_gt (zero_lt_one.trans_le hp.1)
  rw [Matrix.isUnit_iff_isUnit_det,gevJacobian,Matrix.det_fin_three,isUnit_iff_ne_zero]
  simp [hk]

private noncomputable def pr (i : Fin 3) : V →L[ℝ] ℝ :=
  PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i

theorem gevReport_derivative {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt gevReport (op (gevJacobian p)) p := by
  have hk : p 0≠0 := ne_of_gt (zero_lt_one.trans_le hp.1)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 1).hasFDerivAt (x:=p)).add ((pr 2).hasFDerivAt (x:=p))
    convert h using 1
    · rfl
    · ext v
      change (op (gevJacobian p) v) 0 = _
      rw [show (op (gevJacobian p) v) 0 = (gevJacobian p *ᵥ v.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [gevJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,pr]
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 2).hasFDerivAt (x:=p)).mul
      ((hasDerivAt_inv hk).comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p)))
    convert h using 1
    · funext v; simp [gevReport,div_eq_mul_inv,pr]
    · ext v
      change (op (gevJacobian p) v) 1 = _
      rw [show (op (gevJacobian p) v) 1 = (gevJacobian p *ᵥ v.ofLp) 1 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [gevJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,pr]
      field_simp [hk] <;> ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (hasDerivAt_inv hk).comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
    convert h using 1
    · rfl
    · ext v
      change (op (gevJacobian p) v) 2 = _
      rw [show (op (gevJacobian p) v) 2 = (gevJacobian p *ᵥ v.ofLp) 2 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [gevJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,pr]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem gev_vector_full_excludes {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (extendedMeanGap s (truthLog (physicalV p)) gevVectorLog)
      (gevVectorDomain ∩ {q | ε≤dist q (gevReport p)}) δ := by
  let sr : IIDSample P (reflectedLaw (physicalV p)) := s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg)
  obtain ⟨δ,hδ,G,hG,h⟩ := reflected_full_gev_excludes (physicalV_mem.mpr hp) sr (ε/3)
    (by positivity)
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  have hT : P Tᶜ=0 := mem_ae_iff.mp (all_above_truth_ae p s)
  refine ⟨δ,hδ,fun n ↦ G n∩T,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [hT] using hG.add (tendsto_const_nhds (x:=P Tᶜ)))
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; simpa [hT] using measure_union_le (μ:=P) (G n)ᶜ Tᶜ
  · intro n w hw q hq
    have hh := h n w hw.1 (physicalV q) ⟨hq.1,by
      have hd := physicalV_dist_bound q (gevReport p)
      rw [physicalV_report] at hd
      have he : ε≤dist q (gevReport p) := hq.2
      change ε/3≤dist (physicalV q) (toGEV (physicalV p))
      linarith⟩
    have he (i : ℕ) : Real.log (Endpoint.GEV.density (-s.obs i w) (toGEV (physicalV p))) =
        truthLog (physicalV p) (s.obs i w) := by
      have h' := (truthLog_eq (physicalV_mem.mpr hp) (hw.2 i)).symm.trans
        (extended_logDensity_eq_gev (physicalV_mem.mpr hp) (s.obs i w))
      rw [Endpoint.GEV.logDensity] at h'
      split at h'
      · exact (congrArg EReal.toReal h').symm
      · simp at h'
    unfold extendedMeanGap at hh ⊢
    have hmean : empiricalMean sr (fun d ↦ Real.log (Endpoint.GEV.density d (toGEV (physicalV p)))) n w =
        empiricalMean s (truthLog (physicalV p)) n w := by
      unfold empiricalMean
      congr 1
      exact Finset.sum_congr rfl fun i _ ↦ he i
    rw [hmean] at hh
    exact hh

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le (μ:=P) _ _

/-- Positive shape GEV, with all three reported coordinates free and
competitors allowed *all* shapes in the library domain. -/
theorem gev_positive_mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s gevVectorLog gevVectorDomain m) :
    Consistent P m.estimate (gevReport p) ∧ Efficient P m.estimate (gevReport p)
      (Reparam.targetInformation (gevJacobian p) (information (p 0) (p 2))) := by
  have hpD := vectorInterior_subset hp
  let C := extendedMeanGap s (truthLog (physicalV p)) gevVectorLog
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈gevVectorDomain ∧
    IsMaxOn (fun q ↦ ∑ i∈Finset.range n,gevVectorLog (s.obs i w) q) gevVectorDomain (m.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae p s)]
    exact tendsto_const_nhds
  have hcons : Consistent P m.estimate (gevReport p) := by
    apply consistent_of_positive_excludes m (K:=gevVectorDomain) (C:=C)
      (domain:=gevVectorDomain) (slack:=fun _ _ ↦ 0) ?_ ?_ ?_ ?_
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · exact fun ε hε ↦ gev_vector_full_excludes hpD s hε
    · rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (good_inter hF hT) (Eventually.of_forall fun _ ↦ bot_le)
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      apply measure_mono
      intro w hw hgood
      have hfit := hgood.1
      have hobs := hgood.2
      have he := hfit.2 (gevReport_mem hpD)
      have hsum : (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p)) =
          ((∑ i∈Finset.range n,truthLog (physicalV p) (s.obs i w)):ℝ) := by
        rw [coe_sum_ereal]
        apply Finset.sum_congr rfl
        intro i hi
        rw [gevVectorLog_report hpD]
        exact truthLog_eq (physicalV_mem.mpr hpD) (hobs i)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p))≤_ at he
      rw [hsum] at he
      apply hw
      refine ⟨hfit.1,?_⟩
      apply extendedMeanGap_le_of_competitive s hn (by norm_num : (0:ℝ)≤0)
      simpa using he
  let H (n : ℕ) : Set Ω := {w | 0<(m.estimate n w) 2}
  have hξ : 0<(gevReport p) 2 := inv_pos.mpr (zero_lt_one.trans hp.1)
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcons) ((gevReport p) 2) hξ)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      have hh : (m.estimate n w) 2≤0 := le_of_not_gt hw
      change (gevReport p) 2≤dist (m.estimate n w) (gevReport p)
      rw [dist_eq_norm]
      have he := PiLp.norm_apply_le (m.estimate n w-gevReport p) (2:Fin 3)
      change |(m.estimate n w) 2-(gevReport p) 2|≤_ at he
      exact (show (gevReport p) 2≤|(m.estimate n w) 2-(gevReport p) 2| by
        rw [abs_of_nonpos (by linarith)]; linarith).trans he)
  let mF : EstimatorSequence Ω V := ⟨fun n w ↦ gevBack (m.estimate n w),
    fun n ↦ measurable_gevBack.comp (m.measurable_estimate n)⟩
  have hmf : ExtendedMaximizes s VLogE vectorDomain mF := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_inter hF hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      have hf := hgood.1
      have hshape := hgood.2
      have hmem := gevBack_mem hf.1 hshape
      apply hw
      refine ⟨hmem,?_⟩
      intro q hq
      have hcomp := hf.2 (gevReport_mem hq)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport q))≤
        ∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w) at hcomp
      rw [← gevReport_back hf.1 hshape] at hcomp
      simp_rw [gevVectorLog_report hq,gevVectorLog_report hmem] at hcomp
      exact hcomp)
  have hlim := mle_limit hp s mF hmf
  have he := Reparam.efficient_map (m:=mF) (gevReport_derivative hpD)
    measurable_gevReport (gevJacobian_isUnit hpD) hlim.2
  refine ⟨hcons,he.1,?_⟩
  apply limit_of_sub_tendstoInMeasure he.2 (fun n ↦ (((m.measurable_estimate n).sub_const
    (gevReport p)).const_smul (Real.sqrt (n:ℝ))).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (good_inter hF hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
    have h := gevReport_back hgood.1.1 hgood.2
    have hz : gevReport (mF.estimate n w)=m.estimate n w := h
    have hw' : ε≤‖rootNError m.estimate (gevReport p) n w -
      rootNError (fun n ↦ gevReport ∘ mF.estimate n) (gevReport p) n w - 0‖ := hw
    simp [rootNError,Function.comp_def,hz,hε.not_ge] at hw')

end Asymptotics.Frechet
end
