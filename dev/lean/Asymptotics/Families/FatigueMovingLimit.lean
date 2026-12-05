module

public import Asymptotics.Families.FatigueMovingConsistency
public import Asymptotics.Families.LocalRootMovingLimit
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.FatigueMoving

open FatigueFixedThresholdLocal
local notation "V" => FatigueFixedThresholdLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 3)

noncomputable def fitLog (t y : ℝ) (z : W) : EReal :=
  if 0<gap t y (z 0) then
    (UnivariateML.Fatigue.logDensity (z 1) (z 2) (gap t y (z 0)):EReal) else ⊥

theorem fitLog_eq (t y : ℝ) (z : W) :
    fitLog t y z = LocalRootExtended.densityLog (density (z 0) (tail z) (t+exp y)) := by
  by_cases h : z 0<t+exp y
  · rw [density_eq_kernel h,LocalRootExtended.densityLog,ite_eq_left (exp_pos _),log_exp]
    exact if_pos (sub_pos.mpr h)
  · have h' : ¬0<gap t y (z 0) := fun hh ↦ h (sub_pos.mp hh)
    simp [fitLog,density,LocalRootExtended.densityLog,h,h']

theorem compact_cutoff {S : Set V} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S⊆domain) :
    ∃ R>0, ∀ p∈S, MonotoneOn (UnivariateML.Fatigue.logDensity (p 0) (p 1)) (Ioc 0 R) := by
  have hc (i : Fin 2) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨u,hu,hu'⟩ := hS.exists_isMaxOn hne ((hc 0).pow 2).continuousOn
  obtain ⟨v,hv,hv'⟩ := hS.exists_isMinOn hne (hc 1).continuousOn
  have hvPos : 0<v 1 := (hSD hv).2
  have hcont : Continuous (fun R : ℝ ↦ 3*(u 0)^2*R+R^2/(v 1)) := by fun_prop
  have hN : {R : ℝ | 3*(u 0)^2*R+R^2/(v 1)<v 1}∈𝓝 0 := by
    have h : (fun R : ℝ ↦ 3*(u 0)^2*R+R^2/(v 1)) 0 < v 1 := by simp [hvPos]
    exact hcont.continuousAt.eventually (Iio_mem_nhds h)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hN
  let R := r/2
  have hR : 0<R := half_pos hr
  have hR' : 3*(u 0)^2*R+R^2/(v 1)<v 1 := hsub (Metric.mem_ball.mpr (by
    rw [Real.dist_eq,sub_zero,abs_of_pos hR]; exact half_lt_self hr))
  refine ⟨R,hR,fun p hp ↦ LocalRootClip.fatigue_monotone (hSD hp).1 (hSD hp).2 ?_⟩
  have h1 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (hu' hp)
    (by norm_num : 0≤(3:ℝ))) hR.le
  have h2 := div_le_div_of_nonneg_left (sq_nonneg R) hvPos (hv' hp)
  change 3*(p 0)^2*R≤3*(u 0)^2*R at h1
  change R^2/(p 1)≤R^2/(v 1) at h2
  have hh : v 1≤p 1 := hv' hp
  linarith

theorem upper_dom {R : ℝ} (hR : 0<R) (t y : ℝ) (z : W)
    (hm : |z 0-t|≤R)
    (hmono : MonotoneOn (UnivariateML.Fatigue.logDensity (z 1) (z 2)) (Ioc 0 R)) :
    fitLog t y z≤(upper t y z:EReal) := by
  unfold fitLog
  split_ifs with hd
  · apply EReal.coe_le_coe_iff.mpr
    rw [upper,logDensity,obs,exp_log (G0_pos t y (z 0)),add_sub_cancel_right]
    change UnivariateML.Fatigue.logDensity (z 1) (z 2) (gap t y (z 0))≤
      UnivariateML.Fatigue.logDensity (z 1) (z 2) (G0 t y (z 0))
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

theorem exists_radius {p : V} (hp : p∈domain) (t : ℝ) :
    ∃ ρ>0, Metric.closedBall (report t p) ρ⊆jointDomain ∧
      ∀ y z, z∈Metric.closedBall (report t p) ρ → fitLog t y z≤(upper t y z:EReal) := by
  let w := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_jointDomain.mem_nhds (report_mem hp t))
  let a := r/2
  have ha : 0<a := half_pos hr
  have hD : Metric.closedBall w a⊆jointDomain := by
    intro z hz
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hz).trans_lt (by dsimp [a]; linarith)))
  let S := tail '' Metric.closedBall w a
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hne : S.Nonempty := ⟨tail w,⟨w,Metric.mem_closedBall_self ha.le,rfl⟩⟩
  have hSD : S⊆domain := by rintro _ ⟨z,hz,rfl⟩; exact hD hz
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

noncomputable def regularRadius {p : V} (hp : p∈domain) (t : ℝ) :=
  Classical.choose (exists_radius hp t)

theorem regularRadius_spec {p : V} (hp : p∈domain) (t : ℝ) :
    0<regularRadius hp t ∧ Metric.closedBall (report t p) (regularRadius hp t)⊆jointDomain ∧
      ∀ y z, z∈Metric.closedBall (report t p) (regularRadius hp t) → fitLog t y z≤(upper t y z:EReal) :=
  Classical.choose_spec (exists_radius hp t)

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
  rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def freeChart (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) : F→W :=
  Held.chart (Held.includeCoordinates e) (report t p) (Held.freeTruth e (report t p))

theorem freeChart_truth (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    freeChart t p e (Held.freeTruth e (report t p))=report t p := by
  simp [freeChart,Held.chart]

theorem freeChart_isometry (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    Isometry (freeChart t p e) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem exists_compact_slice {p : V} (hp : p∈domain)
    (t : ℝ) (e : Fin k ↪ Fin 3) :
    ∃ K : Set F, IsCompact K ∧ K⊆Metric.closedBall (Held.freeTruth e (report t p))
      (regularRadius hp t) ∧ Held.freeTruth e (report t p)∈interior K := by
  have hr := (regularRadius_spec hp t).1
  let u := Held.freeTruth e (report t p)
  refine ⟨Metric.closedBall u (regularRadius hp t/2),isCompact_closedBall _ _,
    Metric.closedBall_subset_closedBall (by linarith),?_⟩
  apply interior_mono (Metric.ball_subset_closedBall (x:=u) (ε:=regularRadius hp t/2))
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

noncomputable def physicalSliceSample (t : ℝ) (p : V) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (law p)) :
    IIDSample P (sliceLaw (freeChart t p e) (Held.freeTruth e (report t p))) := by
  have he : sliceLaw (freeChart t p e) (Held.freeTruth e (report t p))=physicalLaw t p := by
    rw [sliceLaw,freeChart_truth,report_zero,report_tail]
  let r := physicalSample t p s
  exact ⟨r.obs,r.independent,fun i ↦ he.symm ▸ r.law i⟩

theorem physicalSliceSample_obs (t : ℝ) (p : V) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (law p)) (i : ℕ) (w : Ω) :
    (physicalSliceSample t p e s).obs i w=t+exp (s.obs i w) := rfl

/-- Joint Gaussian local-root theorem for every held-coordinate slice
of the regular three-parameter fatigue model, including free threshold, shape and physical scale. The local compact neighbourhood stays in the
regular stratum; nothing is asserted about the global MLE. -/
theorem compact_slice_limit {p : V} (hp : p∈domain)
    (t : ℝ) (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp t))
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
  have hball (q : F) (hq : q∈K) : f q∈Metric.closedBall (report t p) (regularRadius hp t) := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact Metric.mem_closedBall.mp (hKD hq)
  have hd (q : F) (hq : q∈K) : f q∈jointDomain :=
    (regularRadius_spec hp t).2.1 (hball q hq)
  have hcons : Consistent P m.estimate u := by
    apply compact_consistent_slice f hf.continuous hf.injective hK
      hd (interior_subset ht)
      (physicalSliceSample t p e s) m slack hs0 hs
    simpa only [Frechet.ExtendedNearMaximizes,physicalSliceSample_obs,sliceLog,
      ← fitLog_eq] using hm
  refine ⟨hcons,?_,LocalRoot.interior_event ht m hcons⟩
  let h := localData hp t
  let hrel := Held.relative_restrict h A ha u
  have mom := Held.scoreMoments_restrict (upperScoreMoments hp t) A ha.injective
  have mom' : ScoreMoments (law p) (fun y ↦ A.adjoint (upperScore t y (f u)))
      (Held.information A (jointInformation p)) := by rw [hft]; exact mom
  have hmean := Held.relative_mean_hessian_restrict h A (upperMeanHessian hp t)
  let sp := physicalSample t p s
  obtain ⟨a,ha',hat,har,hac⟩ := clearance hp t sp
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(a n/2)) atTop atTop := by
    have h' := har.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h'
  have hl : Efficient P m.estimate u (Held.information A (jointInformation p)) := by
    apply LocalRootExtended.compact_limit_of_majorant s ht hrel mom' hmean
      (fun y q hq ↦ (regularRadius_spec hp t).2.2 y (f q) (hball q hq))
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

end Asymptotics.FatigueMoving
end
