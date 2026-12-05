module

public import Asymptotics.Families.GenBetaMovingConsistency
public import Asymptotics.Families.LocalRootMovingLimit
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GenBetaMoving

open GenBetaPowerLocal
local notation "V" => GenBetaPowerLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 4)

noncomputable def fitLog (t y : ℝ) (z : W) : EReal :=
  if 0<gap t y (z 0) then (logKernel (tail z) (gap t y (z 0)):EReal) else ⊥

theorem fitLog_eq (t y : ℝ) (z : W) :
    fitLog t y z = LocalRootExtended.densityLog (density (z 0) (tail z) (t+exp y)) := by
  by_cases h : z 0<t+exp y
  · rw [density_eq_kernel h,LocalRootExtended.densityLog,ite_eq_left (exp_pos _),log_exp]
    exact ite_eq_left (sub_pos.mpr h)
  · have h' : ¬0<gap t y (z 0) := fun hh ↦ h (sub_pos.mp hh)
    simp [fitLog,density,LocalRootExtended.densityLog,h,h']

theorem kernel_deriv {p : V} (hp : p∈positiveDomain) {d : ℝ} (hd : 0<d) :
    HasDerivAt (logKernel p)
      (-(p 0*p 1)+(p 2-1)*p 0/(exp (p 0*d)-1)) d := by
  have h := (hasDerivAt_id d).const_mul (p 0)
  have hb := (h.neg.exp).const_sub 1
  have hpos : 0<1-exp (-(p 0*d)) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hp.1 hd)))
  have H := (((hasDerivAt_id d).const_mul (p 0*p 1)).neg.add
    ((hb.log hpos.ne').const_mul (p 2-1))).const_add (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))
  convert H using 1
  · funext x; simp [logKernel]; ring
  · simp
    rw [exp_neg]
    have he : 0<exp (p 0*d)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hd))
    field_simp [he.ne',(exp_pos _).ne',hpos.ne']

theorem compact_cutoff {S : Set V} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S⊆{p | p∈positiveDomain ∧ 2<p 2}) :
    ∃ R>0, ∀ p∈S, MonotoneOn (logKernel p) (Ioc 0 R) := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨u,hu,hu'⟩ := hS.exists_isMaxOn hne (hc 0).continuousOn
  obtain ⟨v,hv,hv'⟩ := hS.exists_isMaxOn hne (hc 1).continuousOn
  let R := log (1+(v 1)⁻¹)/(u 0)
  have hu0 : 0<u 0 := (hSD hu).1.1
  have hv0 : 0<v 1 := (hSD hv).1.2.1
  have hlog : 0<log (1+(v 1)⁻¹) := log_pos (by linarith [inv_pos.mpr hv0])
  have hR : 0<R := div_pos hlog hu0
  refine ⟨R,hR,fun p hp ↦ ?_⟩
  have hpD := (hSD hp).1
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro d hd
    exact (kernel_deriv hpD hd.1).continuousAt.continuousWithinAt
  · intro d hd
    exact (kernel_deriv hpD (interior_subset hd).1).differentiableAt.differentiableWithinAt
  · intro d hd
    have hd' : d∈Ioc 0 R := interior_subset hd
    rw [(kernel_deriv hpD hd'.1).deriv]
    have h1 : p 0*d≤log (1+(v 1)⁻¹) := by
      calc
        _ ≤ u 0*R := mul_le_mul (hu' hp) hd'.2 hd'.1.le hu0.le
        _ = _ := by dsimp [R]; field_simp
    have h2 := exp_le_exp.mpr h1
    rw [exp_log (by positivity)] at h2
    have h3 : 0<exp (p 0*d)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hpD.1 hd'.1))
    have h4 : p 1*(exp (p 0*d)-1)≤1 := by
      calc
        _ ≤ v 1*(v 1)⁻¹ := mul_le_mul (hv' hp) (by linarith) h3.le hv0.le
        _ = 1 := mul_inv_cancel₀ hv0.ne'
    have h5 : p 1*(exp (p 0*d)-1)≤p 2-1 := by linarith [(hSD hp).2]
    have H := (le_div_iff₀ h3).mpr (show p 0*p 1*(exp (p 0*d)-1)≤(p 2-1)*p 0 by
      nlinarith [mul_le_mul_of_nonneg_left h5 hpD.1.le])
    linarith

theorem upper_dom {R : ℝ} (hR : 0<R) (t y : ℝ) (z : W)
    (hm : |z 0-t|≤R)
    (hmono : MonotoneOn (logKernel (tail z)) (Ioc 0 R)) :
    fitLog t y z≤(upper t y z:EReal) := by
  unfold fitLog
  split_ifs with hd
  · apply EReal.coe_le_coe_iff.mpr
    rw [upper,logDensity,obs,exp_log (G0_pos t y (z 0)),add_sub_cancel_right]
    unfold logKernel Kumar.base
    rw [exp_log (G0_pos t y (z 0))]
    change logKernel (tail z) (gap t y (z 0))≤
      logKernel (tail z) (G0 t y (z 0))
    by_cases h : exp y/2≤gap t y (z 0)
    · rw [G0,Frechet.smoothGap_eq (half_pos (exp_pos y)) h]
    · have h' : gap t y (z 0)<exp y/2 := lt_of_not_ge h
      have hc : exp y/2≤R := by
        have hh : gap t y (z 0)=t+exp y-z 0 := rfl
        linarith [hh,(abs_le.mp hm).2]
      exact hmono ⟨hd,h'.le.trans hc⟩
        ⟨G0_pos t y (z 0),(Frechet.smoothGap_le_cutoff (half_pos (exp_pos y)) hd.le h'.le).trans hc⟩
        (Frechet.smoothGap_ge (half_pos (exp_pos y)) _)
  · exact bot_le

theorem exists_radius {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    ∃ ρ>0, Metric.closedBall (report t p) ρ⊆jointDomain ∧
      ∀ y z, z∈Metric.closedBall (report t p) ρ → fitLog t y z≤(upper t y z:EReal) := by
  let w := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_jointDomain.mem_nhds (report_mem hp hreg t))
  let a := r/2
  have ha : 0<a := half_pos hr
  have hD : Metric.closedBall w a⊆jointDomain := by
    intro z hz
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hz).trans_lt (by dsimp [a]; linarith)))
  let S := tail '' Metric.closedBall w a
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hne : S.Nonempty := ⟨tail w,⟨w,Metric.mem_closedBall_self ha.le,rfl⟩⟩
  have hSD : S⊆{p | p∈positiveDomain ∧ 2<p 2} := by rintro _ ⟨z,hz,rfl⟩; exact hD hz
  obtain ⟨R,hR,hmono⟩ := compact_cutoff hS hne hSD
  let ρ := min a R
  have hρ : 0<ρ := lt_min ha hR
  refine ⟨ρ,hρ,fun z hz ↦ hD (Metric.closedBall_subset_closedBall (min_le_left _ _) hz),?_⟩
  intro y z hz
  apply upper_dom hR t y z
  · have h := PiLp.norm_apply_le (z-w) 0
    have hh : |z 0-t|≤‖z-w‖ := by simpa [w,report_zero,Real.norm_eq_abs] using h
    exact hh.trans ((Metric.mem_closedBall.mp hz).trans (min_le_right _ _))
  · exact hmono _ ⟨z,Metric.closedBall_subset_closedBall (min_le_left _ _) hz,rfl⟩

noncomputable def regularRadius {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :=
  Classical.choose (exists_radius hp hreg t)

theorem regularRadius_spec {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    0<regularRadius hp hreg t ∧ Metric.closedBall (report t p) (regularRadius hp hreg t)⊆jointDomain ∧
      ∀ y z, z∈Metric.closedBall (report t p) (regularRadius hp hreg t) → fitLog t y z≤(upper t y z:EReal) :=
  Classical.choose_spec (exists_radius hp hreg t)

theorem upper_agrees (t y a : ℝ) (z : W) {p : V} (ha : a<exp y)
    (hz : dist z (report t p)<a/2) :
    fitLog t y z=(upper t y z:EReal) := by
  have hcoord : z 0-t≤dist z (report t p) := by
    rw [dist_eq_norm]
    exact (le_abs_self _).trans (by simpa [Real.norm_eq_abs,report_zero] using
      (PiLp.norm_apply_le (z-report t p) 0))
  have hd : exp y/2≤gap t y (z 0) := by
    change exp y/2≤t+exp y-z 0
    linarith
  unfold fitLog upper obs G0
  rw [ite_eq_left ((half_pos (exp_pos y)).trans_le hd),
    Frechet.smoothGap_eq (half_pos (exp_pos y)) hd,logDensity,exp_log ((half_pos (exp_pos y)).trans_le hd),add_sub_cancel_right]
  unfold logKernel Kumar.base
  rw [exp_log ((half_pos (exp_pos y)).trans_le hd)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def freeChart (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) : F→W :=
  Held.chart (Held.includeCoordinates e) (report t p) (Held.freeTruth e (report t p))

theorem freeChart_truth (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    freeChart t p e (Held.freeTruth e (report t p))=report t p := by
  simp [freeChart,Held.chart]

theorem freeChart_isometry (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    Isometry (freeChart t p e) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem exists_compact_slice {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) :
    ∃ K : Set F, IsCompact K ∧ K⊆Metric.closedBall (Held.freeTruth e (report t p))
      (regularRadius hp hreg t) ∧ Held.freeTruth e (report t p)∈interior K := by
  have hr := (regularRadius_spec hp hreg t).1
  let u := Held.freeTruth e (report t p)
  refine ⟨Metric.closedBall u (regularRadius hp hreg t/2),isCompact_closedBall _ _,
    Metric.closedBall_subset_closedBall (by linarith),?_⟩
  apply interior_mono (Metric.ball_subset_closedBall (x:=u) (ε:=regularRadius hp hreg t/2))
  rw [Metric.isOpen_ball.interior_eq]
  exact Metric.mem_ball_self (half_pos hr)

noncomputable def physicalSample (t : ℝ) (p : V) (s : IIDSample P (law p)) :
    IIDSample P (physicalLaw t p) := by
  let f (y : ℝ) := t+exp y
  have hm : Measurable f := by fun_prop
  let r := s.mapObservations hm
  exact ⟨r.obs,r.independent,fun i ↦ (physicalLaw_map t p).symm ▸ r.law i⟩

theorem physicalSample_obs (t : ℝ) (p : V) (s : IIDSample P (law p)) (i : ℕ) (w : Ω) :
    (physicalSample t p s).obs i w=t+exp (s.obs i w) := rfl

noncomputable def physicalSliceSample (t : ℝ) (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (law p)) :
    IIDSample P (sliceLaw (freeChart t p e) (Held.freeTruth e (report t p))) := by
  have he : sliceLaw (freeChart t p e) (Held.freeTruth e (report t p))=physicalLaw t p := by
    rw [sliceLaw,freeChart_truth,report_zero,report_tail]
  let r := physicalSample t p s
  exact ⟨r.obs,r.independent,fun i ↦ he.symm ▸ r.law i⟩

theorem physicalSliceSample_obs (t : ℝ) (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (law p)) (i : ℕ) (w : Ω) :
    (physicalSliceSample t p e s).obs i w=t+exp (s.obs i w) := rfl

/-- Joint Gaussian local-root theorem for every held-coordinate slice
of the regular four-parameter generalized beta model, including free log endpoint, power and both beta shapes. The local compact neighbourhood stays in the
regular stratum; nothing is asserted about the global MLE. -/
theorem compact_slice_limit {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p)) ((jointInformation p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  let A := Held.includeCoordinates e
  let u := Held.freeTruth e (report t p)
  let f := freeChart t p e
  have ha := Held.includeCoordinates_isometry e
  have hf := freeChart_isometry t p e
  have hft : f u=report t p := freeChart_truth t p e
  have hball (q : F) (hq : q∈K) : f q∈Metric.closedBall (report t p) (regularRadius hp hreg t) := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact Metric.mem_closedBall.mp (hKD hq)
  have hd (q : F) (hq : q∈K) : f q∈jointDomain :=
    (regularRadius_spec hp hreg t).2.1 (hball q hq)
  have hcons : Consistent P m.estimate u := by
    apply compact_consistent_slice f hf.continuous hf.injective hK
      hd (interior_subset ht)
      (physicalSliceSample t p e s) m slack hs0 hs
    simpa only [Frechet.ExtendedNearMaximizes,physicalSliceSample_obs,sliceLog,
      ← fitLog_eq] using hm
  refine ⟨hcons,?_,LocalRoot.interior_event ht m hcons⟩
  let h := localData hp hreg t
  let hrel := Held.relative_restrict h A ha u
  have mom := Held.scoreMoments_restrict (upperScoreMoments hp hreg t) A ha.injective
  have mom' : ScoreMoments (law p) (fun y ↦ A.adjoint (upperScore t y (f u)))
      (Held.information A (jointInformation p)) := by rw [hft]; exact mom
  have hmean := Held.relative_mean_hessian_restrict h A (upperMeanHessian hp hreg t)
  let sp := physicalSample t p s
  obtain ⟨a,ha',hat,har,hac⟩ := clearance hp hreg t sp
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(a n/2)) atTop atTop := by
    have h' := har.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h'
  have hl : Efficient P m.estimate u (Held.information A (jointInformation p)) := by
    apply LocalRootExtended.compact_limit_of_majorant s ht hrel mom' hmean
      (fun y q hq ↦ (regularRadius_spec hp hreg t).2.2 y (f q) (hball q hq))
      (fun n ↦ a n/2) (by simpa using hat.div_const 2) hroot ?_ m slack hs0 hs hcons hm
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hac
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra hbad
    apply hw
    intro i hi q hq
    have hi' : a n<exp (s.obs i w) := by
      have hh : ¬sp.obs i w≤t+a n := fun h' ↦ hbad ⟨⟨i,Finset.mem_range.mp hi⟩,h'⟩
      rw [physicalSample_obs] at hh
      linarith [lt_of_not_ge hh]
    apply upper_agrees t _ _ (f q) hi'
    rwa [← hft,hf.dist_eq]
  simpa only [A,Held.includeCoordinates_information] using hl

/-- Reported scale is exp(-t); held shape coordinates are unchanged. -/
noncomputable def reportedMap (e : Fin k ↪ Fin 4) (u : F) : F :=
  WithLp.toLp 2 (fun i ↦ if e i=0 then exp (-(u i)) else u i)

noncomputable def reportedJacobian (e : Fin k ↪ Fin 4) (u : F) :
    Matrix (Fin k) (Fin k) ℝ :=
  Matrix.diagonal (fun i ↦ if e i=0 then -exp (-(u i)) else 1)

theorem reportedMap_continuous (e : Fin k ↪ Fin 4) : Continuous (reportedMap e) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  by_cases hi : e i=0
  · simp only [hi,ite_eq_left]
    exact continuous_exp.comp (PiLp.continuous_apply 2 _ i).neg
  · simp only [hi,ite_eq_right]
    exact PiLp.continuous_apply 2 _ i

theorem reportedJacobian_isUnit (e : Fin k ↪ Fin 4) (u : F) :
    IsUnit (reportedJacobian e u) := by
  rw [reportedJacobian,Matrix.isUnit_diagonal,Pi.isUnit_iff]
  intro i
  split_ifs
  · exact isUnit_iff_ne_zero.mpr (neg_ne_zero.mpr (exp_ne_zero _))
  · exact isUnit_one

theorem reportedMap_deriv (e : Fin k ↪ Fin 4) (u : F) :
    HasFDerivAt (reportedMap e) (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian e u)) u := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  have h := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin k ↦ ℝ) i).hasFDerivAt (x:=u)
  have hApp (v : F) : (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian e u) v) i =
      (if e i=0 then -exp (-(u i)) else 1)*v i := by
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian e u) v) i =
      (reportedJacobian e u *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i,
      reportedJacobian,Matrix.mulVec_diagonal]
  apply HasFDerivAt.hasFDerivWithinAt
  change HasFDerivAt (fun v : F ↦ if e i=0 then exp (-(v i)) else v i) _ u
  by_cases hi : e i=0
  · simp only [hi,ite_eq_left]
    refine h.neg.exp.congr_fderiv ?_
    ext v
    change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian e u) v) i
    rw [hApp]
    simp [hi]
  · simp only [hi,ite_eq_right]
    refine h.congr_fderiv ?_
    ext v
    change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian e u) v) i
    rw [hApp]
    simp [hi]

theorem reported_compact_slice_limit {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack) :
    Efficient P (fun n ↦ reportedMap e ∘ m.estimate n)
      (reportedMap e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e)) :=
  Reparam.efficient_map (reportedMap_deriv e _) (reportedMap_continuous e).measurable
    (reportedJacobian_isUnit e _) (compact_slice_limit hp hreg t e s hK hKD ht m slack hs0 hs hm).2.1

/-- Equality to the dossier extended likelihood after the fixed data
transformation X=exp(-Y). The added Y is independent of the candidate. -/
theorem dossier_fitLog (t y : ℝ) (z : W) :
    fitLog t y z + ((t+exp y:ℝ):EReal) =
      if exp (-(t+exp y))<exp (-(z 0)) then
        (UnivariateML.Endpoint2GeneralizedBeta.logLik
          (fun _ : Fin 1 ↦ exp (-(t+exp y))) (exp (-(z 0))) (z 2) (z 3) (z 1):EReal)
      else ⊥ := by
  have he : exp (-(t+exp y))<exp (-(z 0)) ↔ 0<gap t y (z 0) := by
    rw [exp_lt_exp]
    change -(t+exp y)< -z 0 ↔ 0<t+exp y-z 0
    constructor <;> intro h <;> linarith
  by_cases h : 0<gap t y (z 0)
  · rw [ite_eq_left (he.mpr h),fitLog,ite_eq_left h,← EReal.coe_add]
    congr 1
    unfold logKernel UnivariateML.Endpoint2GeneralizedBeta.logLik
      UnivariateML.Endpoint2GeneralizedBeta.unitData
    simp only [Fin.sum_univ_one,log_exp]
    rw [← exp_sub,Real.rpow_def_of_pos (exp_pos _),log_exp,log_exp]
    have hm : (-(t+exp y)- -z 0)*z 1= -((tail z) 0*gap t y (z 0)) := by
      change _= -(z 1*(t+exp y-z 0))
      ring
    rw [hm]
    simp [tail,gap]
    ring
  · rw [ite_eq_right (fun h' ↦ h (he.mp h')),fitLog,ite_eq_right h,EReal.bot_add]

noncomputable def dossierLog (t y : ℝ) (z : W) : EReal :=
  if exp (-(t+exp y))<exp (-(z 0)) then
    (UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ exp (-(t+exp y))) (exp (-(z 0))) (z 2) (z 3) (z 1):EReal)
  else ⊥

theorem dossier_near_iff (t : ℝ) (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (law p)) (K : Set F)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ) :
    Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog t y (freeChart t p e q)) K m slack ↔
      Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack := by
  unfold Frechet.ExtendedNearMaximizes
  have he (y : ℝ) (z : W) : dossierLog t y z=fitLog t y z+(t+exp y:ℝ) :=
    (dossier_fitLog t y z).symm
  simp_rw [he,Finset.sum_add_distrib]
  have h (n : ℕ) (w : Ω) (a b : EReal) :
      a+(∑ i∈Finset.range n,((t+exp (s.obs i w):ℝ):EReal))≤
        b+(∑ i∈Finset.range n,((t+exp (s.obs i w):ℝ):EReal))+(slack n w:EReal) ↔
      a≤b+(slack n w:EReal) := by
    rw [← Frechet.coe_sum_ereal,add_assoc,add_comm (((∑ i∈Finset.range n,(t+exp (s.obs i w)):ℝ):EReal))
      (slack n w:EReal),← add_assoc]
    exact (EReal.addLECancellable_coe _).add_le_add_iff_right
  simp_rw [h]

theorem reported_dossier_limit {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog t y (freeChart t p e q)) K m slack) :
    Efficient P (fun n ↦ reportedMap e ∘ m.estimate n)
      (reportedMap e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e)) :=
  reported_compact_slice_limit hp hreg t e s hK hKD ht m slack hs0 hs
    ((dossier_near_iff t p e s K m slack).mp hm)

end Asymptotics.GenBetaMoving
end
