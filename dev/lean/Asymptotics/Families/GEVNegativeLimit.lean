module

public import Asymptotics.Families.GEVNegativeComparison
public import Asymptotics.Families.GEVRegularConfine
public import Asymptotics.Reparam.Delta
public import Asymptotics.Inference.Variance
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] noncomputable def gevReport (p : V) : V :=
  !₂[-p 1-p 2,-p 2/p 0,(p 0)⁻¹]

@[expose] noncomputable def gevBack (q : V) : V :=
  !₂[(q 2)⁻¹,-q 0+q 1/q 2,-q 1/q 2]

@[expose] def gevVectorDomain : Set V := physicalV ⁻¹' Endpoint.GEV.fitDomain

@[expose] noncomputable def gevVectorLog (d : ℝ) (q : V) : EReal :=
  Endpoint.GEV.logDensity d (physicalV q)

theorem gevReport_mem {p : V} (hp : p∈vectorDomain) : gevReport p∈gevVectorDomain := by
  have hk : p 0< -2 := hp.1
  have hk0 : p 0<0 := by linarith
  have hσ : 0< -p 2/p 0 := div_pos_of_neg_of_neg (neg_neg_of_pos hp.2) hk0
  have hξ : (p 0)⁻¹<0 := inv_lt_zero.mpr hk0
  have hlow : -1/2<(p 0)⁻¹ := by linarith [neg_tilt_threshold hk]
  exact ⟨hσ,by change -1≤(p 0)⁻¹; linarith,by change (p 0)⁻¹≤1; linarith⟩

theorem gevBack_mem {q : V} (hq : q∈gevVectorDomain) (hξ : q 2<0) (hξ' : -1/2<q 2) :
    gevBack q∈vectorDomain := by
  constructor
  · change (q 2)⁻¹< -2
    rw [← one_div]
    exact (div_lt_iff_of_neg hξ).mpr (by linarith)
  · exact div_pos_of_neg_of_neg (neg_neg_of_pos hq.1) hξ

theorem gevReport_back {q : V} (hξ : q 2≠0) : gevReport (gevBack q)=q := by
  ext i
  fin_cases i <;> simp [gevReport,gevBack,hξ] <;> ring

theorem gevBack_report {p : V} (hp : p∈vectorDomain) : gevBack (gevReport p)=p := by
  have hk : p 0≠0 := by linarith [hp.1]
  ext i
  fin_cases i <;> simp [gevReport,gevBack,hk] <;> field_simp [hk] <;> ring

theorem gevReport_truth {p : V} (hp : p∈vectorDomain) (hzero : p 1=0) :
    physicalV (gevReport p)=Endpoint.GEV.unchart (0,p 2,-p 0) := by
  unfold physicalV gevReport Endpoint.GEV.unchart
  simp [hzero]
  ring

theorem gevVectorLog_report {p : V} (hp : p∈vectorDomain) (x : ℝ) :
    gevVectorLog x (gevReport p)=VLogE x p := by
  let q := physicalV (gevReport p)
  have hq : q∈Endpoint.GEV.fitDomain := gevReport_mem hp
  have hk : p 0<0 := by linarith [hp.1]
  have hξ : q.2.2<0 := inv_lt_zero.mpr hk
  have hξ' : -1/2<q.2.2 := by change -1/2<(p 0)⁻¹; linarith [neg_tilt_threshold hp.1]
  have he : endpoint q=p 1 := by
    unfold q physicalV gevReport endpoint
    simp
    field_simp [hk.ne]
    ring
  have hs : negativeScale q=p 2 := by
    unfold q physicalV gevReport negativeScale
    simp
    field_simp [hk.ne]
  have hshape : negativeShape q= -p 0 := by
    unfold q physicalV gevReport negativeShape
    simp
  have hA := negative_supportArg_eq hq hξ x
  rw [he,hs] at hA
  by_cases hx : p 1<x
  · have harg : 0<supportArg x q := by rw [hA]; exact div_pos (sub_pos.mpr hx) hp.2
    change Endpoint.GEV.logDensity x q=_
    rw [finiteLog_eq hq hξ.ne harg,negative_log_eq_weibull hq hξ (by rwa [he]),
      hshape,hs,he,VLogE,ite_eq_left hx]
  · have harg : ¬0<supportArg x q := by
      rw [hA]; exact not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (le_of_not_gt hx)) hp.2.le)
    change Endpoint.GEV.logDensity x q=_
    have hd : Endpoint.GEV.density x q=0 := by
      unfold Endpoint.GEV.density
      dsimp only
      rw [ite_eq_right hξ.ne]
      change (if 0<supportArg x q then _ else _)=0
      rw [ite_eq_right harg,ite_eq_right (show ¬(q.2.2= -1 ∧ 1+q.2.2*((-x-q.1)/q.2.1)=0) by
        intro h; linarith [h.1])]
    simp [Endpoint.GEV.logDensity,hd,VLogE,hx]

theorem measurable_gevReport : Measurable gevReport := by unfold gevReport; fun_prop
theorem measurable_gevBack : Measurable gevBack := by unfold gevBack; fun_prop

theorem gevBack_continuousAt {q : V} (hξ : q 2≠0) : ContinuousAt gevBack q := by
  unfold gevBack
  fun_prop (disch := assumption)

@[expose] noncomputable def gevJacobian (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![0,-1,-1;p 2/(p 0)^2,0,-(p 0)⁻¹;-(p 0)⁻¹^2,0,0]

theorem gevJacobian_isUnit {p : V} (hp : p∈vectorDomain) :
    IsUnit (gevJacobian p) := by
  have hk : p 0≠0 := by linarith [hp.1]
  rw [Matrix.isUnit_iff_isUnit_det,gevJacobian,Matrix.det_fin_three,isUnit_iff_ne_zero]
  simp [hk]

private noncomputable def pr (i : Fin 3) : V →L[ℝ] ℝ :=
  PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i

theorem gevReport_derivative {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt gevReport (op (gevJacobian p)) p := by
  have hk : p 0≠0 := by linarith [hp.1]
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 1).hasFDerivAt (x:=p)).neg.sub ((pr 2).hasFDerivAt (x:=p))
    convert h using 1
    · rfl
    · ext v
      change (op (gevJacobian p) v) 0 = _
      rw [show (op (gevJacobian p) v) 0 = (gevJacobian p *ᵥ v.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [gevJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,pr] <;> ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 2).hasFDerivAt (x:=p)).neg.mul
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

theorem gev_vector_full_excludes {p : V} (hp : p∈vectorDomain) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun d ↦ Real.log
      (Endpoint.GEV.distanceDensity (p 2) (-p 0) d)) gevVectorLog)
      (gevVectorDomain ∩ {q | ε≤dist q (gevReport p)}) δ := by
  have hα : 1< -p 0 := by linarith [hp.1]
  obtain ⟨δ,hδ,G,hG,h⟩ := Endpoint.GEV.negative_full_domain_excludes hp.2 hα s (ε/3) (by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  have hh := h n w hw (physicalV q) ⟨hq.1,by
    have hd := Frechet.physicalV_dist_bound q (gevReport p)
    -- the physical product map is literally the same map
    change dist q (gevReport p)≤3*dist (physicalV q) (physicalV (gevReport p)) at hd
    rw [gevReport_truth hp hzero] at hd
    have he : ε≤dist q (gevReport p) := hq.2
    change ε/3≤dist (physicalV q) (Endpoint.GEV.unchart (0,p 2,-p 0))
    linarith⟩
  exact hh

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Full-domain negative regular GEV limit, on distances from the true
upper endpoint (zero in this centered presentation). -/
theorem gev_negative_mle_limit_near {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s gevVectorLog gevVectorDomain m slack) :
    Consistent P m.estimate (gevReport p) ∧ Efficient P m.estimate (gevReport p)
      (Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))) := by
  have hpD := vectorInterior_subset hp
  let C := extendedMeanGap s (fun d ↦ Real.log (Endpoint.GEV.distanceDensity (p 2) (-p 0) d)) gevVectorLog
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈gevVectorDomain ∧ ∀ q∈gevVectorDomain,
    (∑ i∈Finset.range n,gevVectorLog (s.obs i w) q)≤
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w))+(slack n w:EReal)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae hpD hzero s)]
    exact tendsto_const_nhds
  have hcons : Consistent P m.estimate (gevReport p) := by
    apply consistent_of_positive_excludes m (K:=gevVectorDomain) (C:=C)
      (domain:=gevVectorDomain) (slack:=slack) ?_ ?_ hs ?_
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · exact fun ε hε ↦ gev_vector_full_excludes hpD hzero s hε
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (good_inter hF hT) (Eventually.of_forall fun _ ↦ bot_le)
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      apply measure_mono
      intro w hw hgood
      have hfit := hgood.1
      have hobs := hgood.2
      have he := hfit.2 (gevReport p) (gevReport_mem hpD)
      have hsum : (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p)) =
          ((∑ i∈Finset.range n,Real.log (Endpoint.GEV.distanceDensity (p 2) (-p 0) (s.obs i w))):ℝ) := by
        rw [Frechet.coe_sum_ereal]
        apply Finset.sum_congr rfl
        intro i hi
        have hd : 0<s.obs i w := by simpa [hzero] using hobs i
        have hα : 1< -p 0 := by linarith [hp.1]
        have hpos : 0<Endpoint.GEV.distanceDensity (p 2) (-p 0) (s.obs i w) := by
          rw [Endpoint.GEV.distanceDensity,ite_eq_left hd]
          unfold Endpoint.GEV.coefficient
          have hs := hp.2
          have hα' : 0< -p 0 := by linarith
          positivity
        unfold gevVectorLog
        rw [gevReport_truth hpD hzero,Endpoint.GEV.logDensity,
          Endpoint.GEV.density_chart hp.2 hα (by simpa using hd),zero_add,
          ite_eq_left hpos]
      rw [hsum] at he
      apply hw
      refine ⟨hfit.1,?_⟩
      apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
      apply he.trans
      apply add_le_add_right
      apply EReal.coe_le_coe_iff.mpr
      have hnR : (1:ℝ)≤n := by exact_mod_cast hn
      nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]
  let H (n : ℕ) : Set Ω := {w | -1/2<(m.estimate n w) 2 ∧ (m.estimate n w) 2<0}
  have hξ : (gevReport p) 2<0 := inv_lt_zero.mpr (by linarith [hp.1])
  have hξ' : -1/2<(gevReport p) 2 := by change -1/2<(p 0)⁻¹; linarith [neg_tilt_threshold hp.1]
  let r := min (-(gevReport p) 2) ((gevReport p) 2+1/2)
  have hr : 0<r := lt_min (neg_pos.mpr hξ) (by linarith)
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcons) r hr) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      change r≤dist (m.estimate n w) (gevReport p)
      rw [dist_eq_norm]
      have he := PiLp.norm_apply_le (m.estimate n w-gevReport p) (2:Fin 3)
      change |(m.estimate n w) 2-(gevReport p) 2|≤_ at he
      apply le_trans _ he
      by_cases h : (m.estimate n w) 2<0
      · have hh : (m.estimate n w) 2≤ -1/2 := le_of_not_gt (fun h' ↦ hw ⟨h',h⟩)
        exact (min_le_right _ _).trans (by rw [abs_of_nonpos (by linarith)]; linarith)
      · exact (min_le_left _ _).trans (by rw [abs_of_nonneg (by linarith [le_of_not_gt h])]; linarith [le_of_not_gt h]))
  let mF : EstimatorSequence Ω V := ⟨fun n w ↦ gevBack (m.estimate n w),
    fun n ↦ measurable_gevBack.comp (m.measurable_estimate n)⟩
  have hconsF : Consistent P mF.estimate p := by
    have H := consistent_map hcons (gevBack_continuousAt hξ.ne)
    change TendstoInMeasure P (fun n w ↦ gevBack (m.estimate n w)) atTop (fun _ ↦ p)
    simpa only [gevBack_report hpD] using H
  have hmf : Frechet.ExtendedNearMaximizes s VLogE vectorDomain mF slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_inter hF hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      have hf := hgood.1
      have hshape := hgood.2
      have hmem := gevBack_mem hf.1 hshape.2 hshape.1
      apply hw
      refine ⟨hmem,?_⟩
      intro q hq
      have hcomp := hf.2 (gevReport q) (gevReport_mem hq)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport q))≤
        (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w))+(slack n w:EReal) at hcomp
      rw [← gevReport_back hshape.2.ne] at hcomp
      simp_rw [gevVectorLog_report hq,gevVectorLog_report hmem] at hcomp
      exact hcomp)
  have hlim := signed_mle_limit_near_of_consistent hp hzero s mF slack hs0 hs hconsF hmf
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
    have hz : gevReport (mF.estimate n w)=m.estimate n w := gevReport_back hgood.2.2.ne
    have hw' : ε≤‖rootNError m.estimate (gevReport p) n w -
      rootNError (fun n ↦ gevReport ∘ mF.estimate n) (gevReport p) n w - 0‖ := hw
    simp [rootNError,hz,hε.not_ge] at hw')

/-- Location translation in the reported coordinate vector. -/
@[expose] noncomputable def locationShift (e : ℝ) : V := !₂[e,0,0]

theorem shift_domain (e : ℝ) (q : V) :
    q+locationShift e∈gevVectorDomain ↔ q∈gevVectorDomain := by
  simp [gevVectorDomain,physicalV,locationShift,Endpoint.GEV.fitDomain]

theorem shift_log (e x : ℝ) (q : V) :
    gevVectorLog (x-e) (q+locationShift e)=gevVectorLog x q := by
  unfold gevVectorLog
  have h : physicalV q=Endpoint.GEV.shiftLocation e (physicalV (q+locationShift e)) := by
    unfold Endpoint.GEV.shiftLocation physicalV locationShift
    simp
  unfold Endpoint.GEV.logDensity
  rw [h,Endpoint.GEV.density_shift]

/-- At an arbitrary true upper endpoint e, the observed values are
e-d with d distributed as the Weibull distance law. The centered data
convention is translated back to the library's reported coordinates. -/
theorem gev_negative_mle_limit_near_at {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (e : ℝ) (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun d q ↦ gevVectorLog (d-e) q)
      gevVectorDomain m slack) :
    Consistent P m.estimate (gevReport p+locationShift e) ∧ Efficient P m.estimate
      (gevReport p+locationShift e)
      (Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))) := by
  let m₀ : EstimatorSequence Ω V := ⟨fun n w ↦ m.estimate n w-locationShift e,
    fun n ↦ (m.measurable_estimate n).sub_const _⟩
  have h₀ : Frechet.ExtendedNearMaximizes s gevVectorLog gevVectorDomain m₀ slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      have he : m₀.estimate n w+locationShift e=m.estimate n w := sub_add_cancel _ _
      have hmem : m₀.estimate n w∈gevVectorDomain := (shift_domain e _).mp (he ▸ hgood.1)
      refine ⟨hmem,?_⟩
      intro q hq
      have h := hgood.2 (q+locationShift e) ((shift_domain e _).mpr hq)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w-e) (q+locationShift e))≤
        (∑ i∈Finset.range n,gevVectorLog (s.obs i w-e) (m.estimate n w))+(slack n w:EReal) at h
      rw [← he] at h
      simp_rw [shift_log] at h
      exact h)
  have H := gev_negative_mle_limit_near hp hzero s m₀ slack hs0 hs h₀
  refine ⟨?_,H.2.1,?_⟩
  · have h := consistent_map H.1 (f:=fun q : V ↦ q+locationShift e)
      (continuous_id.add continuous_const).continuousAt
    change TendstoInMeasure P m.estimate atTop (fun _ ↦ gevReport p+locationShift e)
    simpa [m₀] using h
  · have he : rootNError m.estimate (gevReport p+locationShift e)=
        rootNError m₀.estimate (gevReport p) := by
      funext n w
      unfold rootNError m₀
      congr 1
      change m.estimate n w-(gevReport p+locationShift e) = m.estimate n w-locationShift e-gevReport p
      abel
    unfold AsymptoticallyNormal
    rw [he]
    exact H.2.2

theorem gev_negative_mle_limit_at {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (e : ℝ) (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s (fun d q ↦ gevVectorLog (d-e) q)
      gevVectorDomain m) :
    Consistent P m.estimate (gevReport p+locationShift e) ∧ Efficient P m.estimate
      (gevReport p+locationShift e)
      (Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))) :=
  gev_negative_mle_limit_near_at hp hzero e s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

end Asymptotics.GEVRegular.Negative
end
