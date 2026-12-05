module

public import Asymptotics.Families.GPDLogMajorant
public import Asymptotics.Families.GPDSeamMajorant
public import Asymptotics.Held.Coordinates
import all Asymptotics.Endpoint.GPDJointLimit
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Product likelihood maxima on an affine slice, without a support
condition on fitted competitors. -/
def MajorantSliceFits {ν : Measure ℝ} (s : IIDSample P ν) (D : Set V)
    (f : F → V) (dens : ℝ → V → ℝ) (m : EstimatorSequence Ω F) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (f (m.estimate n w) ∈ D ∧
    IsMaxOn (fun z : F ↦ ∏ i : Fin n, dens (s.obs i w) (f z))
      (f ⁻¹' D) (m.estimate n w))}) atTop (𝓝 0)

private theorem slice_good_inter {G H : ℕ→Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n∩H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Common moving-support comparison on affine slices. The majorant's
quadratic expansion holds on a fixed neighborhood; only its tight oracle
needs clearance. The family-specific oracle gap may tend to zero rather
than be exactly zero. -/
theorem majorant_slice_limit {ν : Measure ℝ} (s : IIDSample P ν)
    (p : V) (A : F →L[ℝ] V) (ha : Isometry A) (t : F)
    {I : Matrix (Fin 2) (Fin 2) ℝ} {score : ℝ → V}
    (M : ScoreMoments ν score I) (upper dens : ℝ → V → ℝ) (D : Set V)
    (m : EstimatorSequence Ω F) (hc : Consistent P m.estimate t)
    (hm : MajorantSliceFits s D (Held.chart A p t) dens m)
    (hnon : ∀ x q, 0≤dens x q)
    (hExpand : ∀ ε>0, ∃ r>0, ∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r,
        let a := Real.sqrt (n:ℝ) • (q-p)
        |sampleLogLikelihood s upper n w p-sampleLogLikelihood s upper n w q-
          (⟪op I a,a⟫_ℝ/2-⟪normalizedScore s score n w,a⟫_ℝ)|≤ε*‖a‖^2)
    (hMajor : ∃ r>0, ∀ᵐ w ∂P, ∀ i : ℕ, ∀ q∈Metric.closedBall p r,
      0<dens (s.obs i w) q → log (dens (s.obs i w) q)≤upper (s.obs i w) q)
    (hOracle : ∀ {b : ℕ→Ω→V}, BoundedInProbability P b → ∀ ε>0,
      Tendsto (fun n : ℕ ↦ P {w | ¬ let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
        q∈D ∧ (∀ i : Fin n, 0<dens (s.obs i w) q) ∧
        ∑ i : Fin n, |upper (s.obs i w) q-log (dens (s.obs i w) q)|≤ε})
        atTop (𝓝 0)) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (Held.information A I) := by
  let f := Held.chart A p t
  let J := Held.information A I
  have hM := Held.scoreMoments_restrict M A ha.injective
  let u := normalizedScore s (fun x ↦ A.adjoint (score x))
  let a := rootNError m.estimate t
  let b (n : ℕ) (w : Ω) := op J⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) :=
    hM.inverse_information_clt s
  have hsym (x y : F) : ⟪op J x,y⟫_ℝ=⟪op J y,x⟫_ℝ :=
    (information_inner_comm hM.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : F) (hx : x≠0) : 0<⟪op J x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using hM.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op J) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det J).mp hM.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op J (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv J hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := t+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let C (n : ℕ) (w : Ω) (z : F) :=
    sampleLogLikelihood s upper n w p-sampleLogLikelihood s upper n w (f z)
  let q (n : ℕ) (w : Ω) (v : F) := ⟪op J v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  have hf := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  refine ⟨hc,hM.posDef,(MovingSupport.limit_of_local_comparison_slack
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ C n w (m.estimate n w)) (Ab:=fun n w ↦ C n w (θb n w)) ?_).2⟩
  intro ε hε
  obtain ⟨r,hr,G,hG,hcurv⟩ := hExpand ε hε
  obtain ⟨r₀,hr₀,hObs⟩ := hMajor
  let ρ := min r r₀
  have hρ : 0<ρ := lt_min hr hr₀
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) t<ρ}
  let L (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*ρ}
  let K (n : ℕ) : Set Ω := {w | f (m.estimate n w)∈D ∧
    IsMaxOn (fun z : F ↦ ∏ i : Fin n, dens (s.obs i w) (f z)) (f ⁻¹' D) (m.estimate n w)}
  let T : Set Ω := {w | ∀ i : ℕ, ∀ q∈Metric.closedBall p r₀,
      0<dens (s.obs i w) q → log (dens (s.obs i w) q)≤upper (s.obs i w) q}
  let O (n : ℕ) : Set Ω := {w | f (θb n w)∈D ∧
    (∀ i : Fin n, 0<dens (s.obs i w) (f (θb n w))) ∧
    ∑ i : Fin n, |upper (s.obs i w) (f (θb n w))-log (dens (s.obs i w) (f (θb n w)))|≤ε}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hc) ρ hρ
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) (r:=fun _ ↦ ρ)
      ((Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hρ)
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp hObs]
    exact tendsto_const_nhds
  have hb : BoundedInProbability P (fun n w ↦ A (b n w)) := by
    intro η hη
    obtain ⟨R,hR,hRt⟩ := boundedInProbability_of_limit hCLT η hη
    refine ⟨R,hR,?_⟩
    simpa only [ha.norm_map_of_map_zero (map_zero A)] using hRt
  have hO : Tendsto (fun n ↦ P (O n)ᶜ) atTop (𝓝 0) := by
    have he (n : ℕ) (w : Ω) : f (θb n w)=p+(Real.sqrt (n:ℝ))⁻¹ • A (b n w) := by
      simp [f,θb,Held.chart,map_smul]
    simpa only [O,he,compl_ofPred] using hOracle hb ε hε
  refine ⟨fun n ↦ ((((G n∩H n)∩L n)∩K n)∩T)∩O n,
    slice_good_inter (slice_good_inter (slice_good_inter
      (slice_good_inter (slice_good_inter hG hH) hL) hK) hT) hO,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨hwG,hwH⟩,hwL⟩,hwK⟩,hwT⟩,hwO⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hθb : f (θb n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq,dist_eq_norm,
      show θb n w-t=(Real.sqrt (n:ℝ))⁻¹ • b n w by unfold θb; abel,
      norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact ((div_le_iff₀ hs).mpr (by rw [mul_comm]; exact hwL.le)).trans (min_le_left _ _)
  have hθa : f (m.estimate n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hwH.le.trans (min_le_left _ _)
  have hθa₀ : f (m.estimate n w)∈Metric.closedBall p r₀ := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hwH.le.trans (min_le_right _ _)
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-t)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hproj (z : F) : Real.sqrt (n:ℝ) • (f z-p)=A (Real.sqrt (n:ℝ) • (z-t)) := by
    simp [f,Held.chart,map_smul]
  have hu : u n w=A.adjoint (normalizedScore s score n w) := by
    simp [u,normalizedScore,map_smul,map_sum]
  have hexp (z : F) (hz : f z∈Metric.closedBall p r) :
      |C n w z-q n w (Real.sqrt (n:ℝ) • (z-t))|≤ε*‖Real.sqrt (n:ℝ) • (z-t)‖^2 := by
    have h := hcurv' _ hz
    dsimp only at h
    rw [hproj,← Held.information_quadratic,← ContinuousLinearMap.adjoint_inner_left,← hu,
      ha.norm_map_of_map_zero (map_zero A)] at h
    exact h
  have haexp := hexp _ hθa
  have hbexp := hexp _ hθb
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op J) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · have hprod := hwK.2 hwO.1
    have hprodpos := (Finset.prod_pos (fun i _ ↦ hwO.2.1 i)).trans_le hprod
    have hap (i : Fin n) : 0<dens (s.obs i w) (f (m.estimate n w)) :=
      lt_of_le_of_ne (hnon _ _) (Ne.symm fun he ↦ hprodpos.ne'
        (Finset.prod_eq_zero (Finset.mem_univ i) he))
    have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hwO.2.1 i)) hprod
    rw [log_prod (fun i _ ↦ (hwO.2.1 i).ne'),log_prod (fun i _ ↦ (hap i).ne')] at hlog
    have hh := hlog.trans (Finset.sum_le_sum (fun i _ ↦ hwT i _ hθa₀ (hap i)))
    have hgap := (Finset.sum_le_sum (fun i : Fin n ↦ fun (_ : i∈Finset.univ) ↦ le_abs_self
      (upper (s.obs i w) (f (θb n w))-log (dens (s.obs i w) (f (θb n w)))))).trans hwO.2.2
    rw [Finset.sum_sub_distrib] at hgap
    unfold C sampleLogLikelihood
    rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    linarith

theorem seam_slice_mle_limit {p : V} (hp : p 0>0 ∧ p 1=0)
    (s : IIDSample P (expMeasure (1/p 0))) (A : F →L[ℝ] V) (ha : Isometry A) (t : F)
    (m : EstimatorSequence Ω F) (hc : Consistent P m.estimate t)
    (hm : MajorantSliceFits s seamFitDomain (Held.chart A p t)
      (fun x q ↦ density x (q 0) (q 1)) m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (reportedInformation (p 0) 0)) := by
  apply majorant_slice_limit s p A ha t (seamScoreMoments hp.1) seamUpper
    (fun x q ↦ density x (q 0) (q 1)) seamFitDomain m hc hm (fun x q ↦ density_nonneg _ _ _)
  · intro ε hε
    obtain ⟨r,hr,hrsub,G,hG,hcurv⟩ := seam_vector_curvature_lln hp s hε
    exact ⟨r,hr,G,hG,fun n w hw ↦
      ⟨(hcurv n w hw).1,fun q hq ↦
        seam_vector_relative_expansion hp s hr hε.le hrsub (hcurv n w hw).1 w
          (hcurv n w hw).2 q hq⟩⟩
  · obtain ⟨r,hr,hsub,_,_,_⟩ := seamUpperDD_local_envelope hp
    refine ⟨r,hr,?_⟩
    have ha : ∀ᵐ x ∂expMeasure (1/p 0), 0≤x := by
      rw [ae_iff,show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp]
      rw [expMeasure,gammaMeasure,withDensity_apply _ measurableSet_Iio]
      exact lintegral_exponentialPDF_of_nonpos (r:=1/p 0) le_rfl
    have ht : ∀ᵐ w ∂P,∀ i : ℕ,0≤s.obs i w := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0≤x) (by fun_prop)).mpr ha
    filter_upwards [ht] with w hw i q hq hpos
    exact seamUpper_majorizes (hsub hq).1 (hw i) (hsub hq).2
      (seam_density_pos_clear (hsub hq) hpos)
  · intro b hb ε hε
    have h := seamOracle_good hp s hb hε
    let T : Set Ω := {w | ∀ i : ℕ,0≤s.obs i w}
    have hT : P Tᶜ=0 := by
      have ha : ∀ᵐ x ∂expMeasure (1/p 0), 0≤x := by
        rw [ae_iff,show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp]
        rw [expMeasure,gammaMeasure,withDensity_apply _ measurableSet_Iio]
        exact lintegral_exponentialPDF_of_nonpos (r:=1/p 0) le_rfl
      have ht : ∀ᵐ w ∂P,w∈T := ae_all_iff.mpr fun i ↦
        ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0≤x) (by fun_prop)).mpr ha
      exact mem_ae_iff.mp ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ (measure_mono (t:=
      {w | ¬let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
        q∈seamDomain ∧ (∀ i : Fin n, |q 1*(s.obs i w/q 0)|≤1/2) ∧
        ∑ i : Fin n, |seamUpper (s.obs i w) q-log (density (s.obs i w) (q 0) (q 1))|≤ε}
        ∪ Tᶜ) ?_).trans ((measure_union_le (μ:=P) _ _).trans_eq (by rw [hT,add_zero]))
    intro w hw
    by_contra hh
    simp only [mem_union,mem_compl_iff,not_or,not_not,mem_ofPred_eq] at hh
    apply hw
    exact ⟨⟨hh.1.1.1,hh.1.1.2.le⟩,fun i ↦
      seam_density_pos_of_clear hh.1.1 (hh.2 i) (hh.1.2.1 i),hh.1.2.2⟩

theorem negative_slice_mle_limit {p : V} (hp : p 0=1 ∧ 2<p 1)
    (s : IIDSample P (powerBetaLaw (p 1))) (A : F →L[ℝ] V) (ha : Isometry A) (t : F)
    (m : EstimatorSequence Ω F) (hc : Consistent P m.estimate t)
    (hm : MajorantSliceFits s negativeVectorDomain (Held.chart A p t) negativeVectorDensity m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (negativeInformation (p 1))) := by
  have ht : ∀ᵐ w ∂P,∀ i : ℕ,0<s.obs i w ∧ s.obs i w<1 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (show 0<p 1 by linarith [hp.2]))
  apply majorant_slice_limit s p A ha t (negativeScoreMoments hp.2) (negativeVUpper p)
    negativeVectorDensity negativeVectorDomain m hc hm (fun x q ↦ density_nonneg _ _ _)
  · intro ε hε
    obtain ⟨r,hr,hrsub,G,hG,hcurv⟩ := negative_vector_curvature_lln hp s hε
    let T : Set Ω := {w | ∀ i : ℕ,0<s.obs i w ∧ s.obs i w<1}
    have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
      rw [show P Tᶜ=0 from mem_ae_iff.mp ht]; exact tendsto_const_nhds
    refine ⟨r,hr,fun n ↦ G n∩T,slice_good_inter hG hT,fun n w hw ↦ ?_⟩
    exact ⟨(hcurv n w hw.1).1,fun q hq ↦
      negative_vector_relative_expansion hp s hr hε.le hrsub (hcurv n w hw.1).1 w
        (fun i _ ↦ (hw.2 i).2) (hcurv n w hw.1).2 q hq⟩
  · obtain ⟨r,hr,hsub,_,_,_⟩ := negativeVH_local_envelope hp
    refine ⟨r,hr,?_⟩
    filter_upwards [ht] with w hw i q hq hpos
    exact negativeUpper_majorizes (hw i).1.le (hw i).2 (hsub hq).1 (hsub hq).2
      (negativeVectorDensity_feasible (hsub hq) hpos)
  · intro b hb ε hε
    have h := negative_oracle_clearance hp.2 s hb
    let T : Set Ω := {w | ∀ i : ℕ,0<s.obs i w ∧ s.obs i w<1}
    have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
      rw [show P Tᶜ=0 from mem_ae_iff.mp ht]; exact tendsto_const_nhds
    obtain ⟨r,hr,hsub,_,_,_⟩ := negativeVH_local_envelope hp
    let L (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*r ∧ 0<n}
    have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
      apply (MovingSupport.tight_shrinking_window hb (r:=fun _ ↦ r)
        ((Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hr)).congr'
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      congr 1
      ext w
      simp [L,hn,not_lt]
    let K (n : ℕ) : Set Ω := {w | ∀ i : Fin n,
      (1-s.obs i w)/2 ≤ 1+(Real.sqrt (n:ℝ))⁻¹*b n w 0-s.obs i w}
    have hk : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (slice_good_inter (slice_good_inter hk hL) hT) (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra hh
    have hh' : w∈K n∩L n∩T := by simpa only [mem_compl_iff,not_not] using hh
    obtain ⟨⟨hwK,hwL⟩,hwT⟩ := hh'
    let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
    have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hwL.2)
    have hq : q∈negativeVectorDomain := hsub (by
      rw [Metric.mem_closedBall,dist_eq_norm,show q-p=(Real.sqrt (n:ℝ))⁻¹ • b n w by unfold q; abel,
        norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
      exact (div_le_iff₀ hs).mpr (by rw [mul_comm]; exact hwL.1.le))
    have hclear (i : Fin n) : (1-s.obs i w)/2≤q 0-s.obs i w := by
      simpa [q,hp.1,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] using hwK i
    have he (i : Fin n) : negativeVUpper p (s.obs i w) q =
        log (negativeVectorDensity (s.obs i w) q) :=
      negativeUpper_eq (hwT i).1.le (hwT i).2 hq.1 hq.2 (hclear i)
    apply hw
    refine ⟨hq,fun i ↦ negativeVectorDensity_pos hq (hwT i).1.le (by linarith [hclear i,(hwT i).2]),?_⟩
    change (∑ i : Fin n, |negativeVUpper p (s.obs i w) q-log (negativeVectorDensity (s.obs i w) q)|)≤ε
    simp [he,hε.le]

local notation "U" => EuclideanSpace ℝ (Fin 1)

def shapeOnlyDomain (σ : ℝ) : Set (ℝ×ℝ) := {q | q∈fitDomain ∧ q.1=σ}

noncomputable def shapeOnlyPairEstimator (σ : ℝ) (m : EstimatorSequence Ω ℝ) :
    EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n w ↦ (σ,m.estimate n w),fun n ↦ measurable_const.prodMk (m.measurable_estimate n)⟩

set_option maxHeartbeats 500000 in
theorem shapeOnly_consistent {σ ξ : ℝ} (hs : 0<σ) (hξ : -1≤ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain σ) (shapeOnlyPairEstimator σ m)) :
    Consistent P m.estimate ξ := by
  have hp : (σ,ξ)∈fitDomain := ⟨hs,hξ⟩
  have hsub : shapeOnlyDomain σ⊆fitDomain := fun q hq ↦ hq.1
  have hpt : (σ,ξ)∈shapeOnlyDomain σ := ⟨hp,rfl⟩
  have hc : Consistent P (shapeOnlyPairEstimator σ m).estimate (σ,ξ) :=
    fitted_consistent_slice hp s (S:=shapeOnlyDomain σ) hsub hpt (shapeOnlyPairEstimator σ m) hm
  exact consistent_map_real (f:=Prod.snd) hc continuous_snd.continuousAt


theorem seam_held_scale_mle_limit {σ : ℝ} (hs : 0<σ)
    (s : IIDSample P (fittedLaw (σ,0))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain σ) (shapeOnlyPairEstimator σ m)) :
    Consistent P m.estimate 0 ∧ Efficient P (fun n w ↦ Held.scalar (m.estimate n w))
      (Held.scalar 0) (!![2] : Matrix (Fin 1) (Fin 1) ℝ) := by
  have hc := shapeOnly_consistent hs (by norm_num : (-1:ℝ)≤0) s m hm
  let p := Lomax.report (σ,0)
  let A := Held.coordinate (1:Fin 2)
  let t := Held.scalar 0
  let f := Held.chart A p t
  let z : EstimatorSequence Ω U := ⟨fun n w ↦ Held.scalar (m.estimate n w),
    fun n ↦ Held.measurable_scalar.comp (m.measurable_estimate n)⟩
  have he : expMeasure (1/σ)=fittedLaw (σ,0) := zeroShapeLaw_density hs
  let s' : IIDSample P (expMeasure (1/σ)) := ⟨s.obs,s.independent,fun i ↦ he.symm ▸ s.law i⟩
  have hf (w : U) : f w=Lomax.report (σ,w 0) := by
    ext i
    fin_cases i <;> simp [f,Held.chart,A,Held.coordinate,Held.line_apply,t,Held.scalar,p,Lomax.report]
  have hcz : Consistent P z.estimate t := by
    rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    have hd (x y : ℝ) : dist (Held.scalar x) (Held.scalar y)=dist x y := by
      rw [dist_eq_norm,dist_eq_norm]
      change ‖Held.scalar (x-y)‖=‖x-y‖
      apply (sq_eq_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
      rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,Real.norm_eq_abs,sq_abs]
      rfl
    simpa only [z,t,hd] using hc ε hε
  have hfit : MajorantSliceFits s' seamFitDomain f (fun x q ↦ density x (q 0) (q 1)) z := by
    unfold MajorantSliceFits ProductFitsInProbability at *
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra h
    have H : (shapeOnlyPairEstimator σ m).estimate n w∈shapeOnlyDomain σ ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w)) (shapeOnlyDomain σ)
        ((shapeOnlyPairEstimator σ m).estimate n w) := not_not.mp h
    apply hw
    refine ⟨?_,?_⟩
    · rw [hf]
      exact H.1.1
    · intro y hy
      have hy' : (σ,y 0)∈shapeOnlyDomain σ := by
        change f y∈seamFitDomain at hy
        rw [hf] at hy
        exact ⟨hy,rfl⟩
      have hh := H.2 hy'
      change (∏ i : Fin n, density (s'.obs i w) (f y 0) (f y 1)) ≤
        ∏ i : Fin n, density (s'.obs i w) (f (z.estimate n w) 0) (f (z.estimate n w) 1)
      rw [hf,hf]
      exact hh
  have H := seam_slice_mle_limit (p:=p) ⟨hs,rfl⟩ s' A (Held.coordinate_isometry _) t z hcz hfit
  have hi : Held.information A (reportedInformation σ 0)=(!![2] : Matrix (Fin 1) (Fin 1) ℝ) := by
    rw [Held.coordinate_information]
    ext i j
    fin_cases i
    fin_cases j
    simp [reportedInformation]
  exact ⟨hc,hi ▸ H.2⟩

private theorem scalar_dist (x y : ℝ) : dist (Held.scalar x) (Held.scalar y)=dist x y := by
  rw [dist_eq_norm,dist_eq_norm]
  change ‖Held.scalar (x-y)‖=‖x-y‖
  apply (sq_eq_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,Real.norm_eq_abs,sq_abs]
  rfl

private theorem scalar_consistent {m : ℕ→Ω→ℝ} {a : ℝ} (h : Consistent P m a) :
    Consistent P (fun n w ↦ Held.scalar (m n w)) (Held.scalar a) := by
  rw [Consistent,tendstoInMeasure_iff_dist] at h ⊢
  intro ε hε
  simpa only [scalar_dist] using h ε hε

private theorem line_isometry {v : V} (hv : ‖v‖=1) : Isometry (Held.line v) := by
  apply AddMonoidHomClass.isometry_of_norm
  intro x
  rw [Held.line_apply,norm_smul,hv,mul_one]
  apply (sq_eq_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,Real.norm_eq_abs,sq_abs]

private noncomputable def reciprocalScalar (B : ℝ) (z : U) : U := Held.scalar (-B/z 0)

private theorem reciprocalScalar_measurable (B : ℝ) : Measurable (reciprocalScalar B) :=
  Held.measurable_scalar.comp (measurable_const.div (PiLp.continuous_apply 2 _ 0).measurable)

private theorem reciprocalScalar_deriv {B : ℝ} {z : U} (hz : z 0≠0) :
    HasFDerivAt (reciprocalScalar B) (op (!![B/(z 0)^2] : Matrix (Fin 1) (Fin 1) ℝ)) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  change HasFDerivAt (fun x : U ↦ -B/x 0) _ z
  have h := ((hasDerivAt_inv hz).comp_hasFDerivAt z
    ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0).hasFDerivAt (x:=z))).const_mul (-B)
  convert h using 1
  · funext x; simp [div_eq_mul_inv]
  · ext x
    change (op (!![B/(z 0)^2] : Matrix (Fin 1) (Fin 1) ℝ) x) 0 = _
    rw [show (op (!![B/(z 0)^2] : Matrix (Fin 1) (Fin 1) ℝ) x) 0 =
      ((!![B/(z 0)^2] : Matrix (Fin 1) (Fin 1) ℝ) *ᵥ x.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [Matrix.mulVec,dotProduct,Fin.sum_univ_one,div_eq_mul_inv]
    ring

theorem negative_held_scale_mle_limit {c α : ℝ} (hc : 0<c) (hα : 2<α)
    (s : IIDSample P (fittedLaw (unchart c α))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain (c/α)) (shapeOnlyPairEstimator (c/α) m)) :
    Consistent P m.estimate (-1/α) ∧
      Efficient P (fun n w ↦ Held.scalar (m.estimate n w)) (Held.scalar (-1/α))
        ((reportedInformation (c/α) (-1/α)).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  have hαp : 0<α := by linarith
  have hs : 0<c/α := div_pos hc hαp
  have hξ : -1≤-1/α := (unchart_mem hc (show 1<α by linarith)).2
  have hcons : Consistent P m.estimate (-1/α) := shapeOnly_consistent hs hξ s m hm
  let v : V := Lomax.report (1/α,1)
  have hv : v≠0 := by intro h; have hh := congrArg (fun z : V ↦ z 1) h; norm_num [v,Lomax.report] at hh
  let B := ‖v‖
  have hB : 0<B := norm_pos_iff.mpr hv
  let u := B⁻¹ • v
  have hu : ‖u‖=1 := by
    unfold u
    rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hB.le)]
    exact inv_mul_cancel₀ hB.ne'
  let A := Held.line u
  let p := Lomax.report (1,α)
  let t := Held.scalar (B*α)
  let f := Held.chart A p t
  let z : EstimatorSequence Ω U := ⟨fun n w ↦ Held.scalar (B*(-1/m.estimate n w)),
    fun n ↦ Held.measurable_scalar.comp (measurable_const.mul
      (measurable_const.div (m.measurable_estimate n)))⟩
  have hf (y : U) : f y=Lomax.report ((y 0/B)/α,y 0/B) := by
    ext i
    fin_cases i <;> simp [f,Held.chart,A,Held.line_apply,u,t,Held.scalar,p,v,Lomax.report,
      PiLp.smul_apply,smul_eq_mul] <;> field_simp [hB.ne',hαp.ne'] <;> ring
  have hcz : Consistent P z.estimate t := by
    apply scalar_consistent
    have hh := consistent_map_real (f:=fun ξ : ℝ ↦ B*(-1/ξ)) hcons
      (continuousAt_const.mul (continuousAt_const.div continuous_id.continuousAt
        (div_ne_zero (by norm_num) hαp.ne')))
    have he : B*(-1/(-1/α))=B*α := by simp
    rwa [he] at hh
  have he : scaledTruthLaw c α=fittedLaw (unchart c α) := scaledTruthLaw_density hc (by linarith)
  let s' : IIDSample P (scaledTruthLaw c α) := ⟨s.obs,s.independent,fun i ↦ he.symm ▸ s.law i⟩
  let sn := normalizeSample hc s'
  let r := α-1
  have hr : 0<r := by linarith
  have hdom (y : U) (hy : dist y t < B*r/2) : f y∈negativeVectorDomain := by
    rw [hf]
    have hb := (PiLp.norm_apply_le (y-t) 0).trans_lt (by simpa [dist_eq_norm] using hy)
    change |y 0-B*α|<B*r/2 at hb
    have hl : 1<y 0/B := by
      apply (lt_div_iff₀ hB).mpr
      dsimp [r] at hb
      nlinarith [(abs_lt.mp hb).1,mul_pos hB (show 0<α-1 by linarith)]
    exact ⟨div_pos (zero_lt_one.trans hl) hαp,hl⟩
  have hbad : Tendsto (fun n ↦ P {w | f (z.estimate n w)∉negativeVectorDomain}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcz) (B*r/2) (by positivity)) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ le_of_not_gt fun h ↦ hw (hdom _ h))
  have hfit : MajorantSliceFits sn negativeVectorDomain f negativeVectorDensity z := by
    unfold MajorantSliceFits ProductFitsInProbability at *
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero,bot_eq_zero] using hm.add hbad) (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ (measure_mono (t:=
      {w | ¬ ((shapeOnlyPairEstimator (c/α) m).estimate n w∈shapeOnlyDomain (c/α) ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w)) (shapeOnlyDomain (c/α))
          ((shapeOnlyPairEstimator (c/α) m).estimate n w))} ∪
        {w | f (z.estimate n w)∉negativeVectorDomain}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_not] at hh
    apply hw
    refine ⟨hh.2,?_⟩
    intro y hy
    let a := y 0/B
    have ha : 1<a := by
      change f y∈negativeVectorDomain at hy
      rw [hf] at hy
      exact hy.2
    have hq : (c/α,-1/a)∈shapeOnlyDomain (c/α) :=
      ⟨⟨hs,(unchart_mem (a:=c) hc ha).2⟩,rfl⟩
    have hmax := hh.1.2 hq
    let x (i : Fin n) := s.obs i w/c
    have hobs : (fun i : Fin n ↦ c*x i)=fun i : Fin n ↦ s.obs i w := by
      funext i; dsimp [x]; field_simp
    have hmax' : fitLikelihood (fun i : Fin n ↦ c*x i) (c*(1/α),-1/a)≤
        fitLikelihood (fun i : Fin n ↦ c*x i) (c*(1/α),m.estimate n w) := by
      rw [hobs,mul_one_div]
      exact hmax
    rw [likelihood_scale_equiv x hc (1/α,-1/a),likelihood_scale_equiv x hc (1/α,m.estimate n w)] at hmax'
    have hn : (z.estimate n w) 0/B=-1/m.estimate n w := by
      change B*(-1/m.estimate n w)/B=_
      field_simp [hB.ne']
    have ha' : 1< -1/m.estimate n w := by
      have h := hh.2
      rw [hf,hn] at h
      exact h.2
    have hmne : m.estimate n w≠0 := by intro hh; simp [hh] at ha'; linarith
    change (∏ i : Fin n,negativeVectorDensity (sn.obs i w) (f y))≤
      ∏ i : Fin n,negativeVectorDensity (sn.obs i w) (f (z.estimate n w))
    rw [hf,hf,hn]
    change fitLikelihood x ((a/α)/a,-1/a) ≤
      fitLikelihood x ((-1/m.estimate n w/α)/(-1/m.estimate n w),-1/(-1/m.estimate n w))
    rw [show (a/α)/a=1/α by field_simp [show a≠0 by linarith,hαp.ne'],
      show (-1/m.estimate n w/α)/(-1/m.estimate n w)=1/α by field_simp [show -1/m.estimate n w≠0 by linarith,hαp.ne',hmne],
      show -1/(-1/m.estimate n w)=m.estimate n w by simp]
    exact (div_le_div_iff_of_pos_right (pow_pos hc n)).mp hmax'
  have H := negative_slice_mle_limit (p:=p) ⟨rfl,hα⟩ sn A (line_isometry hu) t z hcz hfit
  let J := Held.information A (negativeInformation α)
  let D : Matrix (Fin 1) (Fin 1) ℝ := !![B/(B*α)^2]
  have hD : IsUnit D := by
    apply (Matrix.isUnit_iff_isUnit_det _).mpr
    rw [isUnit_iff_ne_zero,Matrix.det_fin_one]
    exact div_ne_zero hB.ne' (pow_ne_zero _ (mul_ne_zero hB.ne' hαp.ne'))
  have H' := Reparam.efficient_map (m:=z) (reciprocalScalar_deriv (B:=B) (z:=t)
      (mul_ne_zero hB.ne' hαp.ne')) (reciprocalScalar_measurable B) hD H.2
  have h1 : reciprocalScalar B t=Held.scalar (-1/α) := by
    unfold reciprocalScalar t
    congr 1
    change -B/(B*α)=-1/α
    field_simp [hB.ne',hαp.ne']
  have h2 (n : ℕ) (w : Ω) : reciprocalScalar B (z.estimate n w)=Held.scalar (m.estimate n w) := by
    unfold reciprocalScalar z
    congr 1
    change -B/(B*(-1/m.estimate n w))=m.estimate n w
    by_cases h : m.estimate n w=0
    · simp [h]
    · field_simp [hB.ne',h]
  have hJ : J 0 0=2/(B^2*α^2*(α-1)*(α-2)) := by
    unfold J A
    rw [Held.line_information]
    rw [← Matrix.inner_toEuclideanCLM,real_inner_comm,negativeInformation_quadratic]
    change α/(α-2)*(u 0)^2-2/(α-1)*u 0*u 1+(α⁻¹)^2*(u 1)^2=_
    dsimp [u,v,Lomax.report]
    field_simp [hB.ne',hαp.ne',show α-1≠0 by linarith,show α-2≠0 by linarith]
    ring
  have hDinv : D⁻¹=(!![(B*α)^2/B] : Matrix (Fin 1) (Fin 1) ℝ) := by
    apply Matrix.inv_eq_left_inv
    ext i j
    fin_cases i; fin_cases j
    simp [D,Matrix.mul_apply,Fin.sum_univ_one]
    field_simp [hB.ne',hαp.ne']
  have hInfo : Reparam.targetInformation D J=
      (reportedInformation (c/α) (-1/α)).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1) := by
    unfold Reparam.targetInformation
    rw [hDinv]
    ext i j
    fin_cases i; fin_cases j
    simp [Matrix.mul_apply,Fin.sum_univ_one,hJ,reportedInformation]
    field_simp [hB.ne',hαp.ne',show α-1≠0 by linarith,show α-2≠0 by linarith]
    ring_nf
    field_simp [show 2-α*3+α^2≠0 by
      have h := mul_pos (show 0<α-1 by linarith) (show 0<α-2 by linarith)
      nlinarith]
    ring
  rw [h1] at H'
  change Efficient P _ _ (Reparam.targetInformation D J) at H'
  rw [hInfo] at H'
  exact ⟨hcons,by simpa only [Function.comp_def,h2] using H'⟩

end Asymptotics.Endpoint.GPDJoint
