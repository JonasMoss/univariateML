module

public import Asymptotics.Families.NSBetaJointLaw
public import Asymptotics.Families.LocalRootMovingLimit
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.NSBetaJoint

local notation "W" => EuclideanSpace ℝ (Fin 4)

theorem betaPDF_reflect {a b : ℝ} (ha : 0<a) (hb : 0<b) (x : ℝ) :
    betaPDF a b (1-x)=betaPDF b a x := by
  have hB : ProbabilityTheory.beta a b=ProbabilityTheory.beta b a := by
    have h := NSBetaOneEdge.logBeta_swap ha hb
    unfold UnivariateML.Beta.logBeta at h
    rw [GB2LogLaw.beta_normalizer,GB2LogLaw.beta_normalizer] at h
    have h := congrArg exp h
    rwa [exp_log (beta_pos ha hb),exp_log (beta_pos hb ha)] at h
  unfold betaPDF betaPDFReal
  have he : (0<1-x ∧ 1-x<1) ↔ (0<x ∧ x<1) := by
    constructor <;> intro h <;> exact ⟨by linarith [h.2],by linarith [h.1]⟩
  by_cases hx : 0<x ∧ x<1
  · rw [ite_eq_left (he.mpr hx),ite_eq_left hx,hB,sub_sub_cancel]
    congr 1
    ring
  · rw [ite_eq_right (fun h ↦ hx (he.mp h)),ite_eq_right hx]

theorem betaMeasure_reflect {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    (betaMeasure a b).map (fun x ↦ 1-x)=betaMeasure b a := by
  let e : ℝ→ℝ := fun x ↦ 1-x
  have hm : Measurable e := by unfold e; fun_prop
  have hi : Function.Injective e := fun x y h ↦ by dsimp [e] at h; linarith
  have hr : range e=univ := by
    ext x
    constructor
    · intro; trivial
    · intro; refine ⟨1-x,?_⟩; simp [e]
  ext A hA
  rw [Measure.map_apply hm hA,betaMeasure,betaMeasure,withDensity_apply _ (hm hA),withDensity_apply _ hA]
  have he : e '' (e ⁻¹' A)=A := by rw [image_preimage_eq_inter_range,hr,inter_univ]
  have H := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun y _ ↦ ((hasDerivAt_id y).const_sub 1).hasDerivWithinAt) hi.injOn (betaPDF b a)
  change (∫⁻ x in e '' (e ⁻¹' A),betaPDF b a x)=
    ∫⁻ x in e ⁻¹' A,ENNReal.ofReal |-(1:ℝ)| * betaPDF b a (e x) at H
  rw [he] at H
  rw [H]
  apply lintegral_congr
  intro x
  rw [abs_neg,abs_one,ENNReal.ofReal_one,one_mul]
  have h := betaPDF_reflect hb ha x
  exact h.symm

theorem beta_edge_bound {a b : ℝ} (ha : 2<a) (hb : 2<b) {r : ℝ} (hr : 0<r) :
    betaMeasure a b (Iic r)≤ENNReal.ofReal ((ProbabilityTheory.beta a b)⁻¹*r^a) := by
  let C := (ProbabilityTheory.beta a b)⁻¹
  have hC : 0<C := inv_pos.mpr (beta_pos (by linarith) (by linarith))
  rw [betaMeasure,withDensity_apply _ measurableSet_Iic,← lintegral_indicator measurableSet_Iic]
  have he : (Iic r).indicator (betaPDF a b)=(Ioc 0 r).indicator (betaPDF a b) := by
    funext x
    by_cases hx : 0<x
    · by_cases hr' : x≤r <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_Iic,Set.mem_Ioc,hx,hr']
    · simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_Ioc,hx,betaPDF_eq_zero_of_nonpos (le_of_not_gt hx)]
  rw [he,lintegral_indicator measurableSet_Ioc]
  calc
    _ ≤ ∫⁻ _ : ℝ in Ioc 0 r,ENNReal.ofReal (C*r^(a-1)) := by
      apply lintegral_mono_ae
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      unfold betaPDF betaPDFReal
      apply ENNReal.ofReal_le_ofReal
      by_cases h : x<1
      · rw [ite_eq_left ⟨hx.1,h⟩,one_div]
        have hpow : (1-x)^(b-1)≤1 := Real.rpow_le_one (by linarith) (by linarith [hx.1]) (by linarith)
        have hxpow := Real.rpow_le_rpow hx.1.le hx.2 (by linarith : 0≤a-1)
        exact (mul_le_mul_of_nonneg_left hpow (mul_nonneg hC.le (Real.rpow_nonneg hx.1.le _))).trans
          (by rw [mul_one]; exact mul_le_mul_of_nonneg_left hxpow hC.le)
      · rw [ite_eq_right (fun h' : 0<x ∧ x<1 ↦ h h'.2)]
        positivity
    _ = _ := by
      rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc,sub_zero,
        ← ENNReal.ofReal_mul (by positivity)]
      apply congrArg ENNReal.ofReal
      rw [mul_assoc,← Real.rpow_add_one hr.ne']
      congr 2
      ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def betaSample {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (law a b)) :
    IIDSample P (betaMeasure a b) := by
  let r := s.mapObservations continuous_sigmoid.measurable
  have he := sigmoid_pushforward a b (by linarith) (by linarith)
  exact ⟨r.obs,r.independent,fun i ↦ he ▸ r.law i⟩

theorem betaSample_obs {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (law a b))
    (i : ℕ) (w : Ω) : (betaSample ha hb s).obs i w=sigmoid (s.obs i w) := rfl

noncomputable def reflectedSample {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (law a b)) :
    IIDSample P (betaMeasure b a) := by
  let r := (betaSample ha hb s).mapObservations (show Measurable (fun x : ℝ ↦ 1-x) by fun_prop)
  have he := betaMeasure_reflect (by linarith : 0<a) (by linarith : 0<b)
  exact ⟨r.obs,r.independent,fun i ↦ he ▸ r.law i⟩

theorem reflectedSample_obs {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (law a b))
    (i : ℕ) (w : Ω) : (reflectedSample ha hb s).obs i w=1-sigmoid (s.obs i w) := rfl

theorem beta_clearance {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (betaMeasure a b)) :
    ∃ r : ℕ→ℝ, (∀ n,0<r n) ∧ Tendsto r atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n,s.obs i w≤r n}) atTop (𝓝 0) := by
  have h := (div_lt_iff₀ (show 0<a by linarith)).mpr (show 1<(1/2:ℝ)*a by linarith)
  obtain ⟨β,hβ,hβ'⟩ := exists_between h
  have hC : 0≤(ProbabilityTheory.beta a b)⁻¹ := inv_nonneg.mpr (beta_pos (by linarith) (by linarith)).le
  obtain ⟨r,hr,hrt,hrr,hrc⟩ := LocalRootExtended.polynomial_clearance s (p:=0) (α:=a) (β:=β)
    hC ((div_pos one_pos (by linarith : 0<a)).trans hβ)
    ((div_lt_iff₀ (by linarith : 0<a)).mp hβ) hβ'
    (fun r hr ↦ by simpa only [zero_add] using beta_edge_bound ha hb hr)
  exact ⟨r,hr,hrt,hrr,by simpa only [zero_add] using hrc⟩

theorem clearance {a b : ℝ} (ha : 2<a) (hb : 2<b) (s : IIDSample P (law a b)) :
    ∃ r : ℕ→ℝ, (∀ n,0<r n) ∧ Tendsto r atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n,
        sigmoid (s.obs i w)≤r n ∨ 1-sigmoid (s.obs i w)≤r n}) atTop (𝓝 0) := by
  obtain ⟨l,hl,hlt,hlr,hlc⟩ := beta_clearance ha hb (betaSample ha hb s)
  obtain ⟨u,hu,hut,hur,huc⟩ := beta_clearance hb ha (reflectedSample ha hb s)
  let r (n : ℕ) := min (l n) (u n)
  refine ⟨r,fun n ↦ lt_min (hl n) (hu n),?_,?_,?_⟩
  · exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlt
      (Eventually.of_forall fun n ↦ (lt_min (hl n) (hu n)).le)
      (Eventually.of_forall fun n ↦ min_le_left _ _)
  · apply tendsto_atTop.2
    intro M
    filter_upwards [tendsto_atTop.1 hlr M,tendsto_atTop.1 hur M] with n hn hn'
    unfold r
    rw [mul_min_of_nonneg _ _ (Real.sqrt_nonneg _)]
    exact le_min hn hn'
  · have H := hlc.add huc
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ (show (0:ℝ≥0∞)≤_ from zero_le))
    refine Eventually.of_forall fun n ↦ ?_
    refine (measure_mono (t:= {w | ∃ i : Fin n,(betaSample ha hb s).obs i w≤l n} ∪
      {w | ∃ i : Fin n,(reflectedSample ha hb s).obs i w≤u n}) ?_).trans (measure_union_le _ _)
    rintro w ⟨i,hi|hi⟩
    · exact Or.inl ⟨i,by rw [betaSample_obs]; exact hi.trans (min_le_left _ _)⟩
    · exact Or.inr ⟨i,by rw [reflectedSample_obs]; exact hi.trans (min_le_right _ _)⟩

noncomputable def fitLog (y : ℝ) (z : W) : EReal :=
  LocalRootExtended.densityLog (density (sigmoid y) z)

theorem fitLog_feasible (y : ℝ) (z : W) :
    fitLog y z=if z 0<sigmoid y ∧ sigmoid y<z 1 then (kernel (sigmoid y) z:EReal) else ⊥ := by
  by_cases h : z 0<sigmoid y ∧ sigmoid y<z 1
  · rw [fitLog,density,ite_eq_left h,LocalRootExtended.densityLog,ite_eq_left (exp_pos _),log_exp,ite_eq_left h]
  · simp [fitLog,density,LocalRootExtended.densityLog,h]

theorem upper_dom {z : W} (hz : z∈domain) (y : ℝ) : fitLog y z≤(upper y z:EReal) := by
  rw [fitLog_feasible]
  split_ifs with h
  · apply EReal.coe_le_coe_iff.mpr
    have hL : log (sigmoid y-z 0)≤log (L0 y z) :=
      log_le_log (sub_pos.mpr h.1) (Frechet.smoothGap_ge (half_pos (sigmoid_pos y)) _)
    have hU : log (z 1-sigmoid y)≤log (U0 y z) :=
      log_le_log (sub_pos.mpr h.2) (Frechet.smoothGap_ge (half_pos (sub_pos.mpr (sigmoid_lt_one y))) _)
    unfold upper kernel
    linarith [mul_le_mul_of_nonneg_left hL (show 0≤z 2-1 by linarith [hz.2.1]),
      mul_le_mul_of_nonneg_left hU (show 0≤z 3-1 by linarith [hz.2.2])]
  · exact bot_le

theorem upper_agrees (a b y r : ℝ) (z : W)
    (hL : r<sigmoid y) (hU : r<1-sigmoid y) (hr : 0<r)
    (hz : dist z (truth a b)<r/2) : fitLog y z=(upper y z:EReal) := by
  have h0 : |z 0|≤dist z (truth a b) := by
    rw [dist_eq_norm]
    simpa [truth,Real.norm_eq_abs] using PiLp.norm_apply_le (z-truth a b) 0
  have h1 : |z 1-1|≤dist z (truth a b) := by
    rw [dist_eq_norm]
    simpa [truth,Real.norm_eq_abs] using PiLp.norm_apply_le (z-truth a b) 1
  have hl : sigmoid y/2≤sigmoid y-z 0 := by linarith [le_abs_self (z 0)]
  have hu : (1-sigmoid y)/2≤z 1-sigmoid y := by linarith [neg_le_abs (z 1-1)]
  have hc : z 0<sigmoid y ∧ sigmoid y<z 1 := ⟨by linarith [sigmoid_pos y],by linarith [sigmoid_lt_one y]⟩
  rw [fitLog_feasible,ite_eq_left hc,upper,kernel,L0,U0]
  simp only [G0]
  rw [Frechet.smoothGap_eq (half_pos (sigmoid_pos y)) hl,
    Frechet.smoothGap_eq (half_pos (sub_pos.mpr (sigmoid_lt_one y))) hu]

theorem exists_radius {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    ∃ ρ>0, Metric.closedBall (truth a b) ρ⊆domain := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds (truth_mem ha hb))
  exact ⟨r/2,half_pos hr,fun z hz ↦ hsub (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hz).trans_lt (half_lt_self hr)))⟩

noncomputable def regularRadius {a b : ℝ} (ha : 2<a) (hb : 2<b) :=
  Classical.choose (exists_radius ha hb)

theorem regularRadius_spec {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    0<regularRadius ha hb ∧ Metric.closedBall (truth a b) (regularRadius ha hb)⊆domain :=
  Classical.choose_spec (exists_radius ha hb)

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def freeChart (a b : ℝ) (e : Fin k ↪ Fin 4) : F→W :=
  Held.chart (Held.includeCoordinates e) (truth a b) (Held.freeTruth e (truth a b))

theorem chart_truth (a b : ℝ) (e : Fin k ↪ Fin 4) :
    freeChart a b e (Held.freeTruth e (truth a b))=truth a b := by simp [freeChart,Held.chart]

theorem chart_isometry (a b : ℝ) (e : Fin k ↪ Fin 4) : Isometry (freeChart a b e) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem exists_compact_slice {a b : ℝ} (ha : 2<a) (hb : 2<b) (e : Fin k ↪ Fin 4) :
    ∃ K : Set F, IsCompact K ∧ K⊆Metric.closedBall (Held.freeTruth e (truth a b))
      (regularRadius ha hb) ∧ Held.freeTruth e (truth a b)∈interior K := by
  have hr := (regularRadius_spec ha hb).1
  let u := Held.freeTruth e (truth a b)
  refine ⟨Metric.closedBall u (regularRadius ha hb/2),isCompact_closedBall _ _,
    Metric.closedBall_subset_closedBall (by linarith),?_⟩
  apply interior_mono (Metric.ball_subset_closedBall (x:=u) (ε:=regularRadius ha hb/2))
  rw [Metric.isOpen_ball.interior_eq]
  exact Metric.mem_ball_self (half_pos hr)

noncomputable def physicalSliceSample {a b : ℝ} (ha : 2<a) (hb : 2<b) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (law a b)) :
    IIDSample P (sliceLaw (freeChart a b e) (Held.freeTruth e (truth a b))) := by
  let r := s.mapObservations continuous_sigmoid.measurable
  have he : (law a b).map sigmoid=sliceLaw (freeChart a b e) (Held.freeTruth e (truth a b)) := by
    rw [sliceLaw,chart_truth,truthLaw_map ha hb]
  exact ⟨r.obs,r.independent,fun i ↦ he ▸ r.law i⟩

theorem physicalSliceSample_obs {a b : ℝ} (ha : 2<a) (hb : 2<b) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (law a b)) (i : ℕ) (w : Ω) :
    (physicalSliceSample ha hb e s).obs i w=sigmoid (s.obs i w) := rfl

/-- All four regular rows with both endpoints free. The truth endpoints
are standardized to zero and one; the reported-coordinate transfer below
undoes this fixed affine chart. -/
theorem compact_slice_limit {a b : ℝ} (ha : 2<a) (hb : 2<b)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (law a b))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (truth a b)) (regularRadius ha hb))
    (ht : Held.freeTruth e (truth a b)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ→Ω→ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog y (freeChart a b e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (truth a b)) ∧
    Efficient P m.estimate (Held.freeTruth e (truth a b)) ((information a b).submatrix e e) ∧
    Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  let A := Held.includeCoordinates e
  let u := Held.freeTruth e (truth a b)
  let f := freeChart a b e
  have hA := Held.includeCoordinates_isometry e
  have hf := chart_isometry a b e
  have hft : f u=truth a b := chart_truth a b e
  have hball (q : F) (hq : q∈K) : f q∈Metric.closedBall (truth a b) (regularRadius ha hb) := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact Metric.mem_closedBall.mp (hKD hq)
  have hd (q : F) (hq : q∈K) : f q∈domain := (regularRadius_spec ha hb).2 (hball q hq)
  have hc : Consistent P m.estimate u := by
    apply compact_consistent_slice f hf.continuous hf.injective hK hd (interior_subset ht)
      ha hb hft (physicalSliceSample ha hb e s) m slack hs0 hs
    simpa only [Frechet.ExtendedNearMaximizes,physicalSliceSample_obs,sliceLog,fitLog] using hm
  refine ⟨hc,?_,LocalRoot.interior_event ht m hc⟩
  let h := localData ha hb
  let hrel := Held.relative_restrict h A hA u
  have mom := Held.scoreMoments_restrict (upperScoreMoments ha hb) A hA.injective
  have mom' : ScoreMoments (law a b) (fun y ↦ A.adjoint (upperScore y (f u)))
      (Held.information A (information a b)) := by rw [hft]; exact mom
  have hmean := Held.relative_mean_hessian_restrict h A (upperMeanHessian ha hb)
  obtain ⟨r,hr,hrt,hrr,hrc⟩ := clearance ha hb s
  have hrRoot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(r n/2)) atTop atTop := by
    have h := hrr.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h
  have hl : Efficient P m.estimate u (Held.information A (information a b)) := by
    apply LocalRootExtended.compact_limit_of_majorant s ht hrel mom' hmean
      (fun y q hq ↦ upper_dom (hd q hq) y)
      (fun n ↦ r n/2) (by simpa using hrt.div_const 2) hrRoot ?_ m slack hs0 hs hc hm
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrc (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra hbad
    apply hw
    intro i hi q hq
    have hL : r n<sigmoid (s.obs i w) := lt_of_not_ge fun H ↦ hbad ⟨⟨i,Finset.mem_range.mp hi⟩,Or.inl H⟩
    have hU : r n<1-sigmoid (s.obs i w) := lt_of_not_ge fun H ↦ hbad ⟨⟨i,Finset.mem_range.mp hi⟩,Or.inr H⟩
    apply upper_agrees a b _ _ (f q) hL hU (hr n)
    rwa [← hft,hf.dist_eq]
  simpa only [A,Held.includeCoordinates_information] using hl

/-- Undo the fixed truth interval affine chart, in reported-coordinate
order (min,max,shape1,shape2). -/
noncomputable def reportedMap (l w : ℝ) (e : Fin k ↪ Fin 4) (u : F) : F :=
  WithLp.toLp 2 (fun i ↦ if (e i).val<2 then l+w*u i else u i)

noncomputable def reportedJacobian (w : ℝ) (e : Fin k ↪ Fin 4) :
    Matrix (Fin k) (Fin k) ℝ :=
  Matrix.diagonal (fun i ↦ if (e i).val<2 then w else 1)

theorem reportedMap_continuous (l w : ℝ) (e : Fin k ↪ Fin 4) : Continuous (reportedMap l w e) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  by_cases hi : (e i).val<2
  · simp only [hi,ite_eq_left]
    exact continuous_const.add ((PiLp.continuous_apply 2 _ i).const_mul _)
  · simp only [hi,ite_eq_right]
    exact PiLp.continuous_apply 2 _ i

theorem reportedJacobian_isUnit {w : ℝ} (hw : 0<w) (e : Fin k ↪ Fin 4) :
    IsUnit (reportedJacobian w e) := by
  rw [reportedJacobian,Matrix.isUnit_diagonal,Pi.isUnit_iff]
  intro i
  split_ifs
  · exact isUnit_iff_ne_zero.mpr hw.ne'
  · exact isUnit_one

theorem reportedMap_deriv (l w : ℝ) (e : Fin k ↪ Fin 4) (u : F) :
    HasFDerivAt (reportedMap l w e) (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian w e)) u := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  have h := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin k ↦ ℝ) i).hasFDerivAt (x:=u)
  have hApp (v : F) : (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian w e) v) i =
      (if (e i).val<2 then w else 1)*v i := by
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian w e) v) i =
      (reportedJacobian w e *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i,
      reportedJacobian,Matrix.mulVec_diagonal]
  apply HasFDerivAt.hasFDerivWithinAt
  change HasFDerivAt (fun v : F ↦ if (e i).val<2 then l+w*v i else v i) _ u
  by_cases hi : (e i).val<2
  · simp only [hi,ite_eq_left]
    refine (h.const_mul w |>.const_add l).congr_fderiv ?_
    ext v
    change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian w e) v) i
    rw [hApp]
    simp [hi]
  · simp only [hi,ite_eq_right]
    refine h.congr_fderiv ?_
    ext v
    change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian w e) v) i
    rw [hApp]
    simp [hi]

noncomputable def dossierLog (l w y : ℝ) (z : W) : EReal :=
  if z 0<sigmoid y ∧ sigmoid y<z 1 then
    (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ l+w*sigmoid y)
      (l+w*z 0) (l+w*z 1) (z 2,z 3):EReal)
  else ⊥

theorem dossier_fitLog {z : W} (hz : z∈domain) (l w y : ℝ) (hw : 0<w) :
    dossierLog l w y z=fitLog y z+((-log w:ℝ):EReal) := by
  rw [dossierLog,fitLog_feasible]
  by_cases hx : z 0<sigmoid y ∧ sigmoid y<z 1
  · rw [ite_eq_left hx,ite_eq_left hx,← EReal.coe_add]
    apply EReal.coe_eq_coe_iff.mpr
    have hL : l+w*sigmoid y-(l+w*z 0)=w*(sigmoid y-z 0) := by ring
    have hU : l+w*z 1-(l+w*sigmoid y)=w*(z 1-sigmoid y) := by ring
    have hW : l+w*z 1-(l+w*z 0)=w*(z 1-z 0) := by ring
    have hp := sub_pos.mpr hz.1
    unfold UnivariateML.NonstandardBeta.logLik
    simp only [Fin.sum_univ_one,hL,hU,hW]
    rw [mul_div_mul_left _ _ hw.ne',mul_div_mul_left _ _ hw.ne',
      log_div (sub_pos.mpr hx.1).ne' hp.ne',log_div (sub_pos.mpr hx.2).ne' hp.ne',
      log_mul hw.ne' hp.ne']
    unfold kernel
    ring
  · rw [ite_eq_right hx,ite_eq_right hx,EReal.bot_add]

theorem reported_dossier_limit {a b : ℝ} (ha : 2<a) (hb : 2<b)
    (l w : ℝ) (hw : 0<w) (e : Fin k ↪ Fin 4) (s : IIDSample P (law a b))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (truth a b)) (regularRadius ha hb))
    (ht : Held.freeTruth e (truth a b)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ→Ω→ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog l w y (freeChart a b e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (truth a b)) ∧
    Efficient P (fun n ↦ reportedMap l w e ∘ m.estimate n)
      (reportedMap l w e (Held.freeTruth e (truth a b)))
      (Reparam.targetInformation (reportedJacobian w e) ((information a b).submatrix e e)) := by
  have hd (q : F) (hq : q∈K) : freeChart a b e q∈domain := by
    apply (regularRadius_spec ha hb).2
    rw [Metric.mem_closedBall,← chart_truth a b e,(chart_isometry a b e).dist_eq]
    exact Metric.mem_closedBall.mp (hKD hq)
  have hfit : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog y (freeChart a b e q)) K m slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun ω hbad hgood ↦ by
      apply hbad
      refine ⟨hgood.1,fun q hq ↦ ?_⟩
      have H := hgood.2 q hq
      simp_rw [dossier_fitLog (hd q hq) l w _ hw,dossier_fitLog (hd (m.estimate n ω) hgood.1) l w _ hw] at H
      simp only [Finset.sum_add_distrib] at H
      rw [add_assoc,add_comm (∑ _i∈Finset.range n,((-log w:ℝ):EReal)) (slack n ω:EReal),← add_assoc] at H
      rw [← Frechet.coe_sum_ereal] at H
      exact (EReal.addLECancellable_coe _).add_le_add_iff_right.mp H
  have H := compact_slice_limit ha hb e s hK hKD ht m slack hs0 hs hfit
  exact ⟨H.1,Reparam.efficient_map (reportedMap_deriv l w e _)
    (reportedMap_continuous l w e).measurable (reportedJacobian_isUnit hw e) H.2.1⟩

end Asymptotics.NSBetaJoint
end
