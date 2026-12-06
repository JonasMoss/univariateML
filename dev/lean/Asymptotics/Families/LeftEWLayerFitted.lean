module
public import Asymptotics.Families.LeftEWLayerWindow

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerFitted
open LeftLayerKernel LayerKernel
open LeftEWLayerLaw LeftEWLayerSample LeftEWLayerProcess LeftEWPowerClosedRate LeftEWPowerSelect LeftEWPowerTight
open LeftEWLayerWindow LeftEWLayerCondition Twopiece4GedProfilePath WeibullClan
open scoped LeftEWLayerWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a d R S : ℝ}

noncomputable def ratio (m : EstimatorSequence Ω ExpWeibull.Param) (a : ℝ) (n : ℕ) (w : Ω) :=
  rate (m.estimate n w)/a

theorem ratio_meas (m : EstimatorSequence Ω ExpWeibull.Param) (a : ℝ) (n : ℕ) :
    Measurable (ratio m a n) := (rate_measurable.comp (m.measurable_estimate n)).div_const _

theorem ratio_consistent (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (ratio m a) atTop (fun _ ↦ 1) := by
  have h := boundedInProbability_of_limit (closed_bulk_limit ha s m hm)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨B,_,hB⟩ := h η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hB,hs.eventually (eventually_gt_atTop (B/(ε*a)))] with n hn hsn
  refine (measure_mono (t:={w | B<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖}) ?_).trans_lt hn
  intro w hw
  change ε≤‖ratio m a n w-1‖ at hw
  rw [ratio,show rate (m.estimate n w)/a-1=(rate (m.estimate n w)-a)/a by field_simp [ha.ne'],
    Real.norm_eq_abs,abs_div,abs_of_pos ha] at hw
  have he := (le_div_iff₀ ha).mp hw
  change B<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖
  rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _),Real.norm_eq_abs]
  exact ((div_lt_iff₀ (mul_pos hε ha)).mp hsn).trans_le
    (by simpa [mul_comm,mul_assoc] using mul_le_mul_of_nonneg_left he (sqrt_nonneg (n:ℝ)))

noncomputable def data (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Fin n→ℝ :=
  fun i ↦ -s.obs i w

theorem data_meas (s : IIDSample P (expMeasure a)) (n : ℕ) : AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable.neg

noncomputable def fitCoords (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param)
    (n : ℕ) (w : Ω) : ℝ×ℝ :=
  let q := m.estimate n w
  if q.1=0 then (0,0) else ((n:ℝ)*a/q.1,q.1*(contact (data s n w)-q.2.1))

theorem fitCoords_meas (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) :
    AEMeasurable (fitCoords s m n) P := by
  have hq : AEMeasurable (m.estimate n) P := (m.measurable_estimate n).aemeasurable
  have hc := (maxObs_measurable n).comp_aemeasurable (data_meas s n)
  let f (z : ExpWeibull.Param×ℝ) : ℝ×ℝ :=
    if z.1.1=0 then (0,0) else ((n:ℝ)*a/z.1.1,z.1.1*(z.2-z.1.2.1))
  have hf : Measurable f := measurable_const.ite (measurableSet_eq_fun measurable_fst.fst measurable_const)
    ((measurable_const.div measurable_fst.fst).prodMk
      (measurable_fst.fst.mul (measurable_snd.sub measurable_fst.snd.fst)))
  exact hf.comp_aemeasurable (hq.prodMk hc)

section Generic
variable [LayerKernel]

noncomputable def ratePath (hd : 0<d) (n : ℕ) (x : Fin n→ℝ) (r : ℝ) : C(Window d R S,ℝ) :=
  if hn : 0<n then ⟨fun p ↦ markGain hn x r (p.1,p.2),by
    unfold markGain
    have h1 : Continuous (fun p : Window d R S ↦ (p.1:ℝ)) :=
      continuous_subtype_val.comp continuous_fst
    have h2 : Continuous (fun p : Window d R S ↦ (p.2:ℝ)) :=
      continuous_subtype_val.comp continuous_snd
    exact (((h1.const_mul r).mul h2).sub ((markSum_cont loss_continuous hn hd).comp
      (continuous_const.prodMk continuous_id))).add
      (((h1.const_mul r).div_const _).mul ((markSum_cont err_continuous hn hd).comp
        (continuous_const.prodMk continuous_id)))⟩
  else 0

theorem ratePath_meas (hd : 0<d) (n : ℕ) :
    Measurable (fun z : (Fin n→ℝ)×ℝ ↦ ratePath (R:=R) (S:=S) hd n z.1 z.2) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  by_cases hn : 0<n
  · simp only [ratePath,dite_eq_left hn,ContinuousMap.coe_mk,markGain]
    have hL : Measurable (fun z : (Fin n→ℝ)×ℝ ↦ markSum loss hn z.1 (p.1,p.2)) :=
      ((markSum_cont loss_continuous hn hd).comp (continuous_fst.prodMk continuous_const)).measurable
    have hE : Measurable (fun z : (Fin n→ℝ)×ℝ ↦ markSum err hn z.1 (p.1,p.2)) :=
      ((markSum_cont err_continuous hn hd).comp (continuous_fst.prodMk continuous_const)).measurable
    exact (((measurable_snd.mul_const (p.1:ℝ)).mul_const (p.2:ℝ)).sub hL).add
      (((measurable_snd.mul_const (p.1:ℝ)).div_const (n:ℝ)).mul hE)
  · simp [ratePath,hn]

theorem ratePath_one (hd : 0<d) (n : ℕ) (x : Fin n→ℝ) :
    ratePath (R:=R) (S:=S) hd n x 1=LeftEWLayerLaw.markPath d R S hd n x := by
  by_cases hn : 0<n <;> simp [ratePath,LeftEWLayerLaw.markPath,hn]

theorem ratePath_diff (hd : 0<d) (hR : 0<R) (hS : 0≤S) (n : ℕ)
    (x : Fin n→ℝ) (r : ℝ) :
    ‖ratePath (R:=R) (S:=S) hd n x r-LeftEWLayerLaw.markPath d R S hd n x‖≤
      (R*S+R*exp S)*|r-1| := by
  have hnB : 0≤(R*S+R*exp S)*|r-1| := by positivity
  rw [ContinuousMap.norm_le _ hnB]
  intro p
  by_cases hn : 0<n
  · simp only [ratePath,LeftEWLayerLaw.markPath,dite_eq_left hn,ContinuousMap.sub_apply,
      ContinuousMap.coe_mk,markGain,Real.norm_eq_abs]
    let q : ℝ×ℝ := (p.1,p.2)
    change |r*q.1*q.2-markSum loss hn x q+(r*q.1/n)*markSum err hn x q-
      (1*q.1*q.2-markSum loss hn x q+(1*q.1/n)*markSum err hn x q)|≤_
    rw [show r*q.1*q.2-markSum loss hn x q+(r*q.1/n)*markSum err hn x q-
      (1*q.1*q.2-markSum loss hn x q+(1*q.1/n)*markSum err hn x q)=
        (q.1*q.2+(q.1/n)*markSum err hn x q)*(r-1) by ring,abs_mul]
    apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
    have hq1 : 0≤q.1 := hd.le.trans p.1.prop.1
    have hq2 : 0≤q.2 := p.2.prop.1
    have hE : |markSum err hn x q|≤(n:ℝ)*exp S := by
      unfold markSum
      apply (Finset.abs_sum_le_sum_abs _ _).trans
      calc
        _ ≤ ∑ _ : Fin n,exp S := Finset.sum_le_sum fun i _ ↦ by
          have h := err_norm _ (exp_pos (q.2+(first hn x-x i)/q.1)).le
          rw [Real.norm_eq_abs] at h
          apply h.trans
          apply exp_le_exp.mpr
          have H := div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (first_le hn x i)) hq1
          linarith [p.2.prop.2]
        _ = _ := by simp
    have hprod : q.1*q.2≤R*S := mul_le_mul p.1.prop.2 p.2.prop.2 hq2 hR.le
    have hdiv : 0≤q.1/n := div_nonneg hq1 (Nat.cast_nonneg _)
    have hmul := mul_le_mul_of_nonneg_left hE hdiv
    have hh : q.1/n*((n:ℝ)*exp S)=q.1*exp S := by field_simp [Nat.cast_ne_zero.mpr hn.ne']
    rw [hh] at hmul
    apply (abs_add_le _ _).trans
    rw [abs_of_nonneg (mul_nonneg hq1 hq2),abs_mul,abs_of_nonneg hdiv]
    linarith only [hprod,hmul,mul_le_mul_of_nonneg_right p.1.prop.2 (exp_pos S).le]
  · simpa [ratePath,LeftEWLayerLaw.markPath,hn] using hnB

/-- Shared fitted-rate functional limit. The fitted nuisance only
needs to be measurable and consistent; the path is affine in that
ratio with a deterministic compact-window error bound. -/
theorem rate_path_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (r : ℕ→Ω→ℝ) (hrm : ∀ n,AEMeasurable (r n) P)
    (hr : TendstoInMeasure P r atTop (fun _ ↦ 1))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ ((ratePath (R:=R) (S:=S) hd n
      (LeftGammaRace.marks s n w) (r n w),
      LeftEWLayerJoint.markFirst (LeftGammaRace.marks s n w)),LeftGammaJointRace.unitBulk s n w))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (LeftEWLayerJoint.limitJointPath hd hR hS z.1,z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let rPath (n : ℕ) (w : Ω) := ratePath (R:=R) (S:=S) hd n (LeftGammaRace.marks s n w) (r n w)
  have rPath_meas (n : ℕ) : AEMeasurable (rPath n) P :=
    (ratePath_meas hd n).comp_aemeasurable ((LeftGammaRace.marks_measurable s n).prodMk (hrm n))
  have h := LeftEWLayerJoint.sample_joint_limit ha s hd hR hS
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    exact ((rPath_meas n).prodMk
      ((LeftEWLayerJoint.markFirst_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))).prodMk
      ((LeftGammaJointRace.markBulk_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let C := R*S+R*exp S
  have hC : 0<C := add_pos_of_nonneg_of_pos (mul_nonneg hR.le hS) (mul_pos hR (exp_pos S))
  have H := tendstoInMeasure_iff_norm.mp (hr) (ε/C) (div_pos hε hC)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw
  have he : ‖rPath n w-
      LeftEWLayerLaw.markPath d R S hd n (LeftGammaRace.marks s n w)‖≤C*|r n w-1| :=
    ratePath_diff hd hR hS n _ _
  change ε≤‖((rPath n w,LeftEWLayerJoint.markFirst (LeftGammaRace.marks s n w)),
      LeftGammaJointRace.unitBulk s n w)-LeftEWLayerJoint.sampleJoint hd s n w-0‖ at hw
  simp only [LeftEWLayerJoint.sampleJoint,LeftEWLayerJoint.markJoint,LeftGammaJointRace.unitBulk,
    Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,max_eq_left (norm_nonneg _)] at hw
  change ε/C≤‖r n w-1‖
  rw [Real.norm_eq_abs]
  apply (div_le_iff₀ hC).2
  exact hw.trans (by simpa [mul_comm] using he)


end Generic

open scoped LeftLayerKernel.EW

noncomputable def fittedPath (hd : 0<d) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) (w : Ω) :=
  ratePath (R:=R) (S:=S) hd n (LeftGammaRace.marks s n w) (ratio m a n w)

theorem fittedPath_meas (hd : 0<d) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) :
    AEMeasurable (fittedPath (R:=R) (S:=S) hd s m n) P :=
  (ratePath_meas hd n).comp_aemeasurable ((LeftGammaRace.marks_measurable s n).prodMk
    (ratio_meas m a n).aemeasurable)

theorem fitted_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ ((fittedPath hd s m n w,
      LeftEWLayerJoint.markFirst (LeftGammaRace.marks s n w)),LeftGammaJointRace.unitBulk s n w))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (LeftEWLayerJoint.limitJointPath hd hR hS z.1,z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  exact rate_path_joint ha s (ratio m a) (fun n ↦ (ratio_meas m a n).aemeasurable)
    (ratio_consistent ha s m hm) hd hR hS

#print axioms fitted_joint
#print axioms ratePath_diff
#print axioms ratio_consistent
end Asymptotics.LeftEWLayerFitted
