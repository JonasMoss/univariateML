module

public import Asymptotics.Families.ParetoClanJointLocal
public import Asymptotics.Families.ParetoClanThresholdLimit
public import Asymptotics.Families.LocalRootMovingLimit
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "W" => EuclideanSpace ℝ (Fin 5)

noncomputable def fitLog (t y : ℝ) (z : W) : EReal :=
  if 0<gap t y (z 0) then (ParetoClanThreshold.logKernel (tail z) (gap t y (z 0)):EReal) else ⊥

theorem fitLog_eq (t y : ℝ) (z : W) :
    fitLog t y z = LocalRootExtended.densityLog (ParetoClanMoving.D (t+exp y) (param z)) := by
  unfold fitLog LocalRootExtended.densityLog ParetoClanMoving.D param
  rw [ParetoClanMoving.density]
  change _ = if 0 < (if z 0<t+exp y then
      exp (GB2LogLaw.logDensity (log ((tail z) 3)) ((tail z) 0) ((tail z) 1) ((tail z) 2)
        (log (t+exp y-z 0))-log (t+exp y-z 0)) else 0) then _ else ⊥
  by_cases h : z 0<t+exp y
  · have h' : 0<gap t y (z 0) := sub_pos.mpr h
    rw [ite_eq_left h,ite_eq_left h',ite_eq_left (exp_pos _),log_exp]
    rfl
  · have h' : ¬0<gap t y (z 0) := fun hh ↦ h (sub_pos.mp hh)
    simp [h,h']

theorem compact_cutoff {S : Set V} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S⊆GB2.domain) (hreg : ∀ p∈S, 2<p 0*p 1) :
    ∃ R>0, ∀ p∈S, MonotoneOn (ParetoClanThreshold.logKernel p) (Ioc 0 R) := by
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨u,hu,hu'⟩ := hS.exists_isMinOn hne
    (((hc 1).mul (hc 0)).sub continuous_const).continuousOn
  obtain ⟨v,hv,hv'⟩ := hS.exists_isMinOn hne (hc 0).continuousOn
  have huPos : 0<u 1*u 0-1 := by linarith [hreg u hu]
  have hvPos : 0<v 0 := (hSD hv).1
  have hs : ContinuousOn (fun p : V ↦ (p 3)^(-p 0)) S :=
    (hc 3).continuousOn.rpow (hc 0).neg.continuousOn
      (fun p hp ↦ Or.inl (hSD hp).2.2.2.ne')
  have hb : ContinuousOn (fun p : V ↦ (p 1+p 2)*(p 3)^(-p 0)*p 0) S :=
    (((hc 1).add (hc 2)).continuousOn.mul hs).mul (hc 0).continuousOn
  obtain ⟨B,hB⟩ := hS.bddAbove_image hb
  obtain ⟨R,hR,_,hcut⟩ := LocalRootClip.uniform_cutoff huPos hvPos (le_max_right B 0)
  refine ⟨R,hR,?_⟩
  intro p hp x hx y hy hxy
  have hpD := hSD hp
  rw [ParetoClanThreshold.kernel_eq hpD hx.1,ParetoClanThreshold.kernel_eq hpD hy.1]
  have hcoef : 0≤(p 1+p 2)*(p 3)^(-p 0)*p 0 :=
    mul_nonneg (mul_nonneg (add_nonneg hpD.2.1.le hpD.2.2.1.le)
      (Real.rpow_nonneg hpD.2.2.2.le _)) hpD.1.le
  exact LocalRootClip.paretoKernel_monotone (add_nonneg hpD.2.1.le hpD.2.2.1.le)
    (Real.rpow_nonneg hpD.2.2.2.le _) hpD.1.le
    (hcut _ _ _ _ (hu' hp) (hv' hp) hcoef ((hB (mem_image_of_mem _ hp)).trans (le_max_left _ _)))
    hx hy hxy

theorem upper_dom {R : ℝ} (hR : 0<R) (t y : ℝ) (z : W)
    (hm : |z 0-t|≤R)
    (hmono : MonotoneOn (ParetoClanThreshold.logKernel (tail z)) (Ioc 0 R)) :
    fitLog t y z≤(upper t y z:EReal) := by
  unfold fitLog
  split_ifs with hd
  · apply EReal.coe_le_coe_iff.mpr
    change ParetoClanThreshold.logKernel (tail z) (gap t y (z 0))≤
      ParetoClanThreshold.logKernel (tail z) (G0 t y (z 0))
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

theorem exists_radius {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    ∃ ρ>0, Metric.closedBall (report t p) ρ⊆domain ∧
      ∀ y z, z∈Metric.closedBall (report t p) ρ → fitLog t y z≤(upper t y z:EReal) := by
  let w := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds (report_mem hp hreg t))
  let a := r/2
  have ha : 0<a := half_pos hr
  have hD : Metric.closedBall w a⊆domain := by
    intro z hz
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hz).trans_lt (by dsimp [a]; linarith)))
  let S := tail '' Metric.closedBall w a
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hne : S.Nonempty := ⟨tail w,⟨w,Metric.mem_closedBall_self ha.le,rfl⟩⟩
  have hSD : S⊆GB2.domain := by rintro _ ⟨z,hz,rfl⟩; exact (hD hz).1
  have hSreg : ∀ q∈S,2<q 0*q 1 := by rintro _ ⟨z,hz,rfl⟩; exact (hD hz).2
  obtain ⟨R,hR,hmono⟩ := compact_cutoff hS hne hSD hSreg
  let ρ := min a R
  have hρ : 0<ρ := lt_min ha hR
  refine ⟨ρ,hρ,fun z hz ↦ hD (Metric.closedBall_subset_closedBall (min_le_left _ _) hz),?_⟩
  intro y z hz
  apply upper_dom hR t y z
  · have h := PiLp.norm_apply_le (z-w) 0
    have hh : |z 0-t|≤‖z-w‖ := by simpa [w,report_zero,Real.norm_eq_abs] using h
    exact hh.trans ((Metric.mem_closedBall.mp hz).trans (min_le_right _ _))
  · exact hmono _ ⟨z,Metric.closedBall_subset_closedBall (min_le_left _ _) hz,rfl⟩

noncomputable def regularRadius {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :=
  Classical.choose (exists_radius hp hreg t)

theorem regularRadius_spec {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    0<regularRadius hp hreg t ∧ Metric.closedBall (report t p) (regularRadius hp hreg t)⊆domain ∧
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
    Frechet.smoothGap_eq (half_pos (exp_pos y)) hd]
  rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def freeChart (t : ℝ) (p : V) (e : Fin k ↪ Fin 5) : F→W :=
  Held.chart (Held.includeCoordinates e) (report t p) (Held.freeTruth e (report t p))

theorem freeChart_truth (t : ℝ) (p : V) (e : Fin k ↪ Fin 5) :
    freeChart t p e (Held.freeTruth e (report t p))=report t p := by
  simp [freeChart,Held.chart]

theorem freeChart_isometry (t : ℝ) (p : V) (e : Fin k ↪ Fin 5) :
    Isometry (freeChart t p e) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem exists_compact_slice {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (e : Fin k ↪ Fin 5) :
    ∃ K : Set F, IsCompact K ∧ K⊆Metric.closedBall (Held.freeTruth e (report t p))
      (regularRadius hp hreg t) ∧ Held.freeTruth e (report t p)∈interior K := by
  have hr := (regularRadius_spec hp hreg t).1
  let u := Held.freeTruth e (report t p)
  refine ⟨Metric.closedBall u (regularRadius hp hreg t/2),isCompact_closedBall _ _,
    Metric.closedBall_subset_closedBall (by linarith),?_⟩
  apply interior_mono (Metric.ball_subset_closedBall (x:=u) (ε:=regularRadius hp hreg t/2))
  rw [Metric.isOpen_ball.interior_eq]
  exact Metric.mem_ball_self (half_pos hr)

noncomputable def physicalSliceSample (t : ℝ) (p : V) (e : Fin k ↪ Fin 5)
    (s : IIDSample P (GB2.law p)) :
    IIDSample P (ParetoClanMoving.sliceLaw (param ∘ freeChart t p e)
      (Held.freeTruth e (report t p))) := by
  let f (y : ℝ) := t+exp y
  have hm : Measurable f := measurable_const.add Real.measurable_exp
  let r := s.mapObservations hm
  have he : (GB2.law p).map f = ParetoClanMoving.sliceLaw (param ∘ freeChart t p e)
      (Held.freeTruth e (report t p)) := by
    unfold ParetoClanMoving.sliceLaw
    simp only [Function.comp_apply,freeChart_truth,param,report_zero,report_tail]
    rw [ParetoClanMoving.law_eq_map]
    rfl
  exact ⟨r.obs,r.independent,fun i ↦ he ▸ r.law i⟩

theorem physicalSliceSample_obs (t : ℝ) (p : V) (e : Fin k ↪ Fin 5)
    (s : IIDSample P (GB2.law p)) (i : ℕ) (w : Ω) :
    (physicalSliceSample t p e s).obs i w=t+exp (s.obs i w) := rfl

/-- Joint Gaussian local-root theorem for every held-coordinate slice
of the regular Feller--Pareto clan, including free threshold/power/rates
and physical scale. The local compact neighbourhood stays in the
regular stratum; nothing is asserted about the global MLE. -/
theorem compact_slice_limit {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (e : Fin k ↪ Fin 5) (s : IIDSample P (GB2.law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p)) ((information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  let := GB2.law_isProbabilityMeasure hp
  let A := Held.includeCoordinates e
  let u := Held.freeTruth e (report t p)
  let f := freeChart t p e
  have ha := Held.includeCoordinates_isometry e
  have hf := freeChart_isometry t p e
  have hft : f u=report t p := freeChart_truth t p e
  have hball (q : F) (hq : q∈K) : f q∈Metric.closedBall (report t p) (regularRadius hp hreg t) := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact Metric.mem_closedBall.mp (hKD hq)
  have hd (q : F) (hq : q∈K) : f q∈domain :=
    (regularRadius_spec hp hreg t).2.1 (hball q hq)
  have hcons : Consistent P m.estimate u := by
    apply ParetoClanMoving.compact_consistent_slice (param ∘ f)
      (param_continuous.comp hf.continuous) (param_injective.comp hf.injective) hK
      (fun q hq ↦ param_domain (hd q hq)) (interior_subset ht)
      (physicalSliceSample t p e s) m slack hs0 hs
    simpa only [Frechet.ExtendedNearMaximizes,physicalSliceSample_obs,ParetoClanMoving.sliceLog,
      Function.comp_apply,← fitLog_eq] using hm
  refine ⟨hcons,?_,LocalRoot.interior_event ht m hcons⟩
  let h := localData hp hreg t
  let hrel := Held.relative_restrict h A ha u
  have mom := Held.scoreMoments_restrict (upperScoreMoments hp hreg t) A ha.injective
  have mom' : ScoreMoments (GB2.law p) (fun y ↦ A.adjoint (upperScore t y (f u)))
      (Held.information A (information p)) := by rw [hft]; exact mom
  have hmean := Held.relative_mean_hessian_restrict h A (upperMeanHessian hp hreg t)
  let sp : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)) :=
    ParetoClanThreshold.physicalSample t p s
  obtain ⟨a,ha',hat,har,hac⟩ := ParetoClanMoving.clearance hp.2.1 hp.2.2.1
    (by linarith [hreg] : 2<p 1*p 0) sp
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(a n/2)) atTop atTop := by
    have h' := har.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h'
  have hl : Efficient P m.estimate u (Held.information A (information p)) := by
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
      change ¬t+exp (s.obs i w)≤t+a n at hh
      linarith [lt_of_not_ge hh]
    apply upper_agrees t _ _ (f q) hi'
    rwa [← hft,hf.dist_eq]
  simpa only [A,Held.includeCoordinates_information] using hl

end Asymptotics.ParetoClanJoint
end
