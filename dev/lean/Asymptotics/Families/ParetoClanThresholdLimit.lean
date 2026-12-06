module

public import Asymptotics.Families.ParetoClanThresholdMajorant
public import Asymptotics.Families.LocalRootMovingLimit
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanThreshold

local notation "V" => GB2.Parameter
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def chart (p : V) (m : U) : ParetoClanMoving.Param := (m 0,p)

theorem chart_continuous (p : V) : Continuous (chart p) :=
  (PiLp.continuous_apply 2 _ 0).prodMk continuous_const

theorem chart_injective (p : V) : Function.Injective (chart p) := by
  intro u v h
  ext i
  fin_cases i
  exact congrArg Prod.fst h

theorem chart_domain {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (m : U) :
    chart p m∈ParetoClanMoving.domain := ⟨hp,by
      change 2<p 1*p 0
      simpa [mul_comm] using hreg⟩

noncomputable def fitLog (t : ℝ) (p : V) (y : ℝ) (m : U) : EReal :=
  if 0<gap t y (m 0) then (logKernel p (gap t y (m 0)):EReal) else ⊥

theorem fitLog_eq (t : ℝ) (p : V) (y : ℝ) (m : U) :
    fitLog t p y m = ParetoClanMoving.sliceLog (chart p) (t+exp y) m := by
  unfold fitLog ParetoClanMoving.sliceLog LocalRootExtended.densityLog ParetoClanMoving.D chart
  change _ = if 0<ParetoClanMoving.density (m 0) (p 3) (p 0) (p 1) (p 2) (t+exp y) then _ else ⊥
  rw [ParetoClanMoving.density]
  unfold gap
  by_cases h : m 0<t+exp y
  · have h' := sub_pos.mpr h
    rw [ite_eq_left h,ite_eq_left h',ite_eq_left (exp_pos _),log_exp]
    rfl
  · have h' : ¬0<t+exp y-m 0 := by exact fun hh ↦ h (sub_pos.mp hh)
    simp [h,h']

/-- The physical observation sample has exactly the normalized clan law
with truth threshold t. This is a change of data, not of parameters. -/
noncomputable def physicalSample (t : ℝ) (p : V) (s : IIDSample P (GB2.law p)) :
    IIDSample P (ParetoClanMoving.sliceLaw (chart p) (truth t).truth) := by
  let e (y : ℝ) := t+exp y
  have hm : Measurable e := measurable_const.add Real.measurable_exp
  let r := s.mapObservations hm
  have he : (GB2.law p).map e = ParetoClanMoving.sliceLaw (chart p) (truth t).truth := by
    unfold ParetoClanMoving.sliceLaw chart
    rw [truth_coord,ParetoClanMoving.law_eq_map]
    rfl
  exact ⟨r.obs,r.independent,fun i ↦ he ▸ r.law i⟩

theorem physicalSample_obs (t : ℝ) (p : V) (s : IIDSample P (GB2.law p)) (i : ℕ) (w : Ω) :
    (physicalSample t p s).obs i w=t+exp (s.obs i w) := rfl

theorem compact_consistent {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (s : IIDSample P (GB2.law p)) {K : Set U} (hK : IsCompact K)
    (ht : (truth t).truth∈K) (m : EstimatorSequence Ω U) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fitLog t p) K m slack) :
    Consistent P m.estimate (truth t).truth := by
  apply ParetoClanMoving.compact_consistent_slice (chart p) (chart_continuous p)
    (chart_injective p) hK (fun q _ ↦ chart_domain hp hreg q) ht
    (physicalSample t p s) m slack hs0 hs
  simpa only [Frechet.ExtendedNearMaximizes,physicalSample_obs,← fitLog_eq] using hm

theorem upper_dom {p : V} {R : ℝ} (hR : 0<R) (hmono : MonotoneOn (logKernel p) (Ioc 0 R))
    (t y : ℝ) (m : U) : fitLog t p y m≤(upper R t p y m:EReal) :=
  LocalRootClip.smooth_majorizes (cutoff_pos hR y) (min_le_right _ _) hmono

theorem upper_agrees {p : V} {R : ℝ} (hR : 0<R) (t y a : ℝ) (m : U)
    (ha : a<exp y) (hm : dist m (truth t).truth<a/2) :
    fitLog t p y m=(upper R t p y m:EReal) := by
  have hcoord : m 0-t≤dist m (truth t).truth := by
    rw [dist_eq_norm]
    exact (le_abs_self _).trans (by
      simpa [Real.norm_eq_abs,truth_coord] using PiLp.norm_apply_le (m-(truth t).truth) 0)
  have hd : exp y/2≤gap t y (m 0) := by unfold gap; linarith
  have hdpos : 0<gap t y (m 0) := (half_pos (exp_pos y)).trans_le hd
  unfold fitLog upper upperScalar g0
  rw [ite_eq_left hdpos,Frechet.smoothGap_eq (cutoff_pos hR y) ((min_le_left _ _).trans hd)]

/-- Final compact-neighbourhood Gaussian theorem for the three
threshold-only Pareto-clan rows, including total-slack near maxima.
The information is in the reported physical threshold coordinate.
No global MLE theorem is used or asserted. -/
theorem compact_limit {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (s : IIDSample P (GB2.law p)) {K : Set U} (hK : IsCompact K)
    (ht : (truth t).truth∈interior K) (m : EstimatorSequence Ω U) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fitLog t p) K m slack) :
    Consistent P m.estimate (truth t).truth ∧ Efficient P m.estimate (truth t).truth (information p) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  let := GB2.law_isProbabilityMeasure hp
  have hcons := compact_consistent hp hreg t s hK (interior_subset ht) m slack hs0 hs hm
  refine ⟨hcons,?_,LocalRoot.interior_event ht m hcons⟩
  obtain ⟨R,hR,hmono⟩ := exists_cutoff hp hreg
  let hloc := localLikelihood hp hreg hR t
  obtain ⟨hrel⟩ := LocalRoot.relativeData_of_local hloc (fun q _ ↦ upperScore_measurable hR t p q)
  have hreg' : 2<p 1*p 0 := by linarith [hreg]
  let sp := physicalSample t p s
  let hsp : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)) := sp
  obtain ⟨a,ha,hat,har,hac⟩ := ParetoClanMoving.clearance hp.2.1 hp.2.2.1 hreg' hsp
  have har' : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(a n/2)) atTop atTop := by
    have h := har.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h
  apply LocalRootExtended.compact_limit_of_majorant s ht hrel
    (upperScoreMoments hp hreg hR t) (upperMeanHessian hp hreg hR t)
    (fun y q _ ↦ upper_dom hR hmono t y q) (fun n ↦ a n/2)
    (by simpa using hat.div_const 2) har' ?_ m slack hs0 hs hcons hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hac
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hw
  by_contra h
  apply hw
  intro i hi q hq
  have hi' : a n<exp (s.obs i w) := by
    have hh : ¬hsp.obs i w≤t+a n := fun h' ↦ h ⟨⟨i,Finset.mem_range.mp hi⟩,h'⟩
    change ¬t+exp (s.obs i w)≤t+a n at hh
    linarith [lt_of_not_ge hh]
  exact upper_agrees hR t _ _ q hi' hq


/-- Physical threshold score and Hessian, evaluated at the fitted
threshold in the log-excess chart of the truth. Only positive candidate
gaps are used in the local-root result. -/
noncomputable def rawScore (t : ℝ) (p : V) (y : ℝ) (m : U) : U :=
  WithLp.toLp 2 ![(1-GB2.obsDerivative (log (gap t y (m 0))) p)/gap t y (m 0)]

noncomputable def rawHessian (t : ℝ) (p : V) (y : ℝ) (m : U) : U →L[ℝ] U :=
  ((1-GB2.obsDerivative (log (gap t y (m 0))) p-k (log (gap t y (m 0))) p)/
    (gap t y (m 0))^2) • ContinuousLinearMap.id ℝ U

theorem raw_eq_upper {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y : ℝ) (m : U)
    (hgap : cutoff R y<gap t y (m 0)) :
    rawScore t p y m=upperScore R t p y m ∧ rawHessian t p y m=upperHessian R t p y m := by
  have h₀ := Frechet.smoothGap_eq (cutoff_pos hR y) hgap.le
  have hz : 1-gap t y (m 0)/cutoff R y<0 := by
    rw [sub_neg,lt_div_iff₀ (cutoff_pos hR y),one_mul]
    exact hgap
  have h₁ : g1 R t y (m 0)=1 := by
    unfold g1
    rw [(Frechet.smoothGap_hasDerivAt (cutoff_pos hR y) _).deriv,Frechet.threeHalf_neg hz,mul_zero,sub_zero]
  have h₂ : g2 R t y (m 0)=0 := by
    unfold g2
    rw [(Frechet.smoothGap_deriv_hasDerivAt (cutoff_pos hR y) _).deriv,Frechet.oneHalf_neg hz,mul_zero]
  have h₀' : g0 R t y (m 0)=gap t y (m 0) := h₀
  constructor
  · unfold rawScore upperScore upperScoreScalar
    rw [h₀',h₁]
    simp [div_eq_mul_inv]
  · unfold rawHessian upperHessian upperHessianScalar
    rw [h₀',h₁,h₂]
    simp [div_eq_mul_inv,← inv_pow]

theorem gap_clear {R : ℝ} (_hR : 0<R) (t y a : ℝ) (m : U)
    (ha : a<exp y) (hm : dist m (truth t).truth<a/2) :
    cutoff R y<gap t y (m 0) := by
  have hcoord : m 0-t≤dist m (truth t).truth := by
    rw [dist_eq_norm]
    exact (le_abs_self _).trans (by
      simpa [Real.norm_eq_abs,truth_coord] using PiLp.norm_apply_le (m-(truth t).truth) 0)
  have hd : exp y/2<gap t y (m 0) := by unfold gap; linarith
  exact (min_le_left _ _).trans_lt hd

/-- The same clearance is valid at every root-n tight pilot or estimator,
without requiring independence between that sequence and the sample. -/
theorem tight_clearance {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {R : ℝ} (hR : 0<R) (t : ℝ) (s : IIDSample P (GB2.law p)) (m : EstimatorSequence Ω U)
    (hm : BoundedInProbability P (rootNError m.estimate (truth t).truth)) :
    Tendsto (fun n ↦ P {w | ¬∀ i∈Finset.range n,
      cutoff R (s.obs i w)<gap t (s.obs i w) (m.estimate n w 0)}) atTop (𝓝 0) := by
  let sp : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)) := physicalSample t p s
  obtain ⟨a,ha,hat,har,hac⟩ := ParetoClanMoving.clearance hp.2.1 hp.2.2.1
    (by linarith [hreg] : 2<p 1*p 0) sp
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(a n/2)) atTop atTop := by
    have h := har.const_mul_atTop (show (0:ℝ)<1/2 by norm_num)
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using h
  have htight := MovingSupport.tight_shrinking_window hm hroot
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hac.add htight) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono (t := {w | ∃ i : Fin n, sp.obs i w≤t+a n} ∪
    {w | Real.sqrt (n:ℝ)*(a n/2)≤‖rootNError m.estimate (truth t).truth n w‖}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra h
  apply hw
  intro i hi
  have hi' : a n<exp (s.obs i w) := by
    have hh : ¬sp.obs i w≤t+a n := fun h' ↦ h (Or.inl ⟨⟨i,Finset.mem_range.mp hi⟩,h'⟩)
    change ¬t+exp (s.obs i w)≤t+a n at hh
    linarith [lt_of_not_ge hh]
  have hh : ‖rootNError m.estimate (truth t).truth n w‖<
      Real.sqrt (n:ℝ)*(a n/2) := lt_of_not_ge fun h' ↦ h (Or.inr h')
  rw [rootNError,norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _),← dist_eq_norm] at hh
  exact gap_clear hR t _ _ _ hi'
    (lt_of_mul_lt_mul_left hh (Real.sqrt_nonneg _))

/-- Exact compact maxima satisfy the score equation of the physical
moving-threshold likelihood with asymptotically full probability. -/
theorem exact_root_event {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (s : IIDSample P (GB2.law p)) {K : Set U} (hK : IsCompact K)
    (ht : (truth t).truth∈interior K) (m : EstimatorSequence Ω U)
    (hm : Frechet.ExtendedMaximizes s (fitLog t p) K m) :
    Tendsto (fun n ↦ P {w | ¬ ((∀ i∈Finset.range n,
        0<gap t (s.obs i w) (m.estimate n w 0)) ∧
      ∑ i∈Finset.range n,rawScore t p (s.obs i w) (m.estimate n w)=0)}) atTop (𝓝 0) := by
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hn : ¬ ε≤0 := not_le.mpr hε
    simp [hn]
  have hlim := compact_limit hp hreg t s hK ht m _ (fun _ _ ↦ le_rfl) hs hm.near_zero
  have hI := hlim.2.2
  obtain ⟨R,hR,hmono⟩ := exists_cutoff hp hreg
  have htight := boundedInProbability_of_limit hlim.2.1.2
  have hclear := tight_clearance hp hreg hR t s m htight
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hI.add hm).add hclear) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ ?_
  refine (measure_mono (t := ({w | m.estimate n w∉interior K} ∪
    {w | ¬ (m.estimate n w∈K ∧ IsMaxOn
      (fun q ↦ ∑ i∈Finset.range n,fitLog t p (s.obs i w) q) K (m.estimate n w))}) ∪
    {w | ¬∀ i∈Finset.range n,cutoff R (s.obs i w)<gap t (s.obs i w) (m.estimate n w 0)}) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra h
  let q := m.estimate n w
  have hi : q∈interior K := by by_contra h'; exact h (Or.inl (Or.inl h'))
  have hf : q∈K ∧ IsMaxOn (fun z ↦ ∑ i∈Finset.range n,fitLog t p (s.obs i w) z) K q :=
    not_not.mp fun h' ↦ h (Or.inl (Or.inr h'))
  have hc : ∀ i∈Finset.range n,cutoff R (s.obs i w)<gap t (s.obs i w) (q 0) :=
    not_not.mp fun h' ↦ h (Or.inr h')
  have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<gap t (s.obs i w) (q 0) :=
    (cutoff_pos hR _).trans (hc i hi)
  have hlocal : IsLocalMax (sampleLogLikelihood s (upper R t p) n w) q := by
    have hN : K∈𝓝 q := mem_interior_iff_mem_nhds.mp hi
    have hG (i : ℕ) (hi : i∈Finset.range n) : ∀ᶠ z in 𝓝 q,
        cutoff R (s.obs i w)<gap t (s.obs i w) (z 0) := by
      have hcont : Continuous (fun z : U ↦ gap t (s.obs i w) (z 0)) := by
        unfold gap
        exact continuous_const.sub (PiLp.continuous_apply 2 _ 0)
      exact hcont.continuousAt.eventually (Ioi_mem_nhds (hc i hi))
    have hAll := (Finset.eventually_all (Finset.range n)).mpr hG
    have he (z : U) (hz : ∀ i∈Finset.range n,
        cutoff R (s.obs i w)<gap t (s.obs i w) (z 0)) :
        (∑ i∈Finset.range n,fitLog t p (s.obs i w) z)=
          (sampleLogLikelihood s (upper R t p) n w z:EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      unfold fitLog upper upperScalar g0
      rw [ite_eq_left ((cutoff_pos hR _).trans (hz i hi)),
        Frechet.smoothGap_eq (cutoff_pos hR _) (hz i hi).le]
    filter_upwards [hN,hAll] with z hz hz'
    have hcomp : (∑ i∈Finset.range n,fitLog t p (s.obs i w) z)≤
        (∑ i∈Finset.range n,fitLog t p (s.obs i w) q) := hf.2 hz
    rw [he z hz',he q hc] at hcomp
    exact EReal.coe_le_coe_iff.mp hcomp
  have hd : HasFDerivAt (sampleLogLikelihood s (upper R t p) n w)
      (innerSL ℝ (∑ i∈Finset.range n,upperScore R t p (s.obs i w) q)) q := by
    rw [map_sum]
    exact HasFDerivAt.fun_sum fun i _ ↦ upper_deriv hR t p (s.obs i w) q
  have hz := hlocal.hasFDerivAt_eq_zero hd
  have hzero : (∑ i∈Finset.range n,upperScore R t p (s.obs i w) q)=0 := by
    let v := ∑ i∈Finset.range n,upperScore R t p (s.obs i w) q
    have he : ⟪v,v⟫_ℝ=0 := congrArg (fun f : U →L[ℝ] ℝ ↦ f v) hz
    exact (inner_self_eq_zero (𝕜:=ℝ)).mp he
  apply hw
  refine ⟨hpos,?_⟩
  rw [← hzero]
  exact Finset.sum_congr rfl fun i hi ↦ (raw_eq_upper hR t p (s.obs i w) q (hc i hi)).1


theorem nearest_tight (t : ℝ) (pilot reference selected : EstimatorSequence Ω U)
    (hp : BoundedInProbability P (rootNError pilot.estimate (truth t).truth))
    (hr : BoundedInProbability P (rootNError reference.estimate (truth t).truth))
    (hn : Tendsto (fun n ↦ P {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w)≤
      dist (reference.estimate n w) (pilot.estimate n w))}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError selected.estimate (truth t).truth) := by
  intro η hη
  have hη' : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨A,hA,hAt⟩ := hp (η/3) hη'
  obtain ⟨B,hB,hBt⟩ := hr (η/3) hη'
  refine ⟨2*A+B,by positivity,?_⟩
  filter_upwards [hAt,hBt,hn.eventually (Iio_mem_nhds hη')] with n hna hnb hnc
  let C := {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w)≤
      dist (reference.estimate n w) (pilot.estimate n w))}
  let D := {w | A<‖rootNError pilot.estimate (truth t).truth n w‖}
  let E := {w | B<‖rootNError reference.estimate (truth t).truth n w‖}
  have hsub : {w | 2*A+B<‖rootNError selected.estimate (truth t).truth n w‖}⊆(D∪E)∪C := by
    intro w hw
    by_contra h
    have ha : ‖rootNError pilot.estimate (truth t).truth n w‖≤A :=
      le_of_not_gt fun h' ↦ h (Or.inl (Or.inl h'))
    have hb : ‖rootNError reference.estimate (truth t).truth n w‖≤B :=
      le_of_not_gt fun h' ↦ h (Or.inl (Or.inr h'))
    have hc : dist (selected.estimate n w) (pilot.estimate n w)≤
        dist (reference.estimate n w) (pilot.estimate n w) :=
      not_not.mp fun h' ↦ h (Or.inr h')
    have ht₁ := dist_triangle (selected.estimate n w) (pilot.estimate n w) (truth t).truth
    have ht₂ := dist_triangle (reference.estimate n w) (truth t).truth (pilot.estimate n w)
    rw [dist_comm (truth t).truth (pilot.estimate n w)] at ht₂
    have ht : dist (selected.estimate n w) (truth t).truth≤
        2*dist (pilot.estimate n w) (truth t).truth+dist (reference.estimate n w) (truth t).truth := by linarith
    have ht' := mul_le_mul_of_nonneg_left ht (Real.sqrt_nonneg (n:ℝ))
    simp only [rootNError,norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _),← dist_eq_norm] at ha hb hw
    change 2*A+B<Real.sqrt (n:ℝ)*dist (selected.estimate n w) (truth t).truth at hw
    nlinarith only [ha,hb,ht',hw]
  calc
    _ ≤ P ((D∪E)∪C) := measure_mono hsub
    _ ≤ P D+P E+P C := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η := by
      have H := ENNReal.add_lt_add (ENNReal.add_lt_add hna hnb) hnc
      have he : η/3+η/3+η/3=η := by
        calc
          _ = (η/3)*3 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact he ▸ H

/-- A measurable pilot-selected physical score root has the same Gaussian
limit as an exact compact local maximum. The reference exact fit can be
any measurable sequence satisfying the compact maximization event. -/
theorem pilot_root_limit {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (s : IIDSample P (GB2.law p)) {K : Set U} (hK : IsCompact K)
    (ht : (truth t).truth∈interior K) (pilot reference selected : EstimatorSequence Ω U)
    (hpilot : BoundedInProbability P (rootNError pilot.estimate (truth t).truth))
    (href : Frechet.ExtendedMaximizes s (fitLog t p) K reference)
    (hnear : Tendsto (fun n ↦ P {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w)≤
      dist (reference.estimate n w) (pilot.estimate n w))}) atTop (𝓝 0))
    (hroot : Tendsto (fun n ↦ P {w | ∑ i∈Finset.range n,
      rawScore t p (s.obs i w) (selected.estimate n w)≠0}) atTop (𝓝 0)) :
    Consistent P selected.estimate (truth t).truth ∧
      Efficient P selected.estimate (truth t).truth (information p) := by
  let := GB2.law_isProbabilityMeasure hp
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hn : ¬ ε≤0 := not_le.mpr hε
    simp [hn]
  have hlim := compact_limit hp hreg t s hK ht reference _ (fun _ _ ↦ le_rfl) hs href.near_zero
  have hrt := boundedInProbability_of_limit hlim.2.1.2
  have hst := nearest_tight t pilot reference selected hpilot hrt hnear
  obtain ⟨R,hR,_⟩ := exists_cutoff hp hreg
  have hclear := tight_clearance hp hreg hR t s selected hst
  have hzero : Tendsto (fun n ↦ P {w | ∑ i∈Finset.range n,
      upperScore R t p (s.obs i w) (selected.estimate n w)≠0}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using hroot.add hclear) (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ (measure_mono (t:=_∪_) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra h
    have hr : ∑ i∈Finset.range n,rawScore t p (s.obs i w) (selected.estimate n w)=0 := by
      by_contra h'; exact h (Or.inl h')
    have hc : ∀ i∈Finset.range n,cutoff R (s.obs i w)<gap t (s.obs i w) (selected.estimate n w 0) :=
      not_not.mp fun h' ↦ h (Or.inr h')
    apply hw
    rw [← hr]
    exact Finset.sum_congr rfl fun i hi ↦ (raw_eq_upper hR t p (s.obs i w) _ (hc i hi)).1.symm
  let I := information p
  have mom := upperScoreMoments hp hreg hR t
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp mom.posDef.isUnit
  have hmid (x : U) : op I (op I⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  have hleft (x : U) : op I⁻¹ (op I x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul I hunit,map_one]
    rfl
  let J : U ≃L[ℝ] U := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  have hJ : (J : U→L[ℝ] U)=op I := by
    simp [J,ContinuousLinearEquiv.toContinuousLinearMap_equivOfInverse]
  have hJi : (J.symm : U→L[ℝ] U)=op I⁻¹ := by
    simp [J,ContinuousLinearEquiv.symm_equivOfInverse,ContinuousLinearEquiv.toContinuousLinearMap_equivOfInverse]
  have hCLT : TendstoInDistribution (fun n w ↦ J.symm
      (normalizedScore s (fun x ↦ upperScore R t p x (truth t).truth) n w))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) := by
    change TendstoInDistribution (fun n w ↦ (J.symm : U→L[ℝ] U) _) _ _ _ _
    rw [hJi]
    exact mom.inverse_information_clt s
  have hl := LocalRoot.pilot_root_limit s (localLikelihood hp hreg hR t) J
    (by rw [hJ]; exact upperMeanHessian hp hreg hR t) pilot reference selected hpilot
    hlim.1 hnear hzero hCLT
  exact ⟨hl.1,mom.posDef,hl.2⟩


/-- The actual observed-information one-step formula inherits the
smooth comparison's limit. Auxiliary estimates are measurable versions
of the displayed upper-score/upper-Hessian formulas. -/
theorem observed_one_step_limit_of_auxiliary {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {R : ℝ} (hR : 0<R) (t : ℝ) (s : IIDSample P (GB2.law p))
    (pilot oracle aux step : EstimatorSequence Ω U)
    (hpilot : BoundedInProbability P (rootNError pilot.estimate (truth t).truth))
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w+
      op (information p)⁻¹ (empiricalMean s (fun x ↦ upperScore R t p x (pilot.estimate n w)) n w))
    (haux : ∀ n w, aux.estimate n w = pilot.estimate n w+
      op (((op).symm (observedInformation s (upperHessian R t p) pilot.estimate n w))⁻¹)
        (empiricalMean s (fun x ↦ upperScore R t p x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w+
      op (((op).symm (observedInformation s (rawHessian t p) pilot.estimate n w))⁻¹)
        (empiricalMean s (fun x ↦ rawScore t p x (pilot.estimate n w)) n w)) :
    Efficient P step.estimate (truth t).truth (information p) := by
  let := GB2.law_isProbabilityMeasure hp
  have hlim := LocalRoot.observed_one_step_limit s (localLikelihood hp hreg hR t)
    (fun q _ ↦ upperScore_measurable hR t p q) (upperScoreMoments hp hreg hR t)
    (upperMeanHessian hp hreg hR t) pilot oracle aux hpilot horacle haux
  have hclear := tight_clearance hp hreg hR t s pilot hpilot
  have heq : TendstoInMeasure P
      (fun n w ↦ rootNError step.estimate (truth t).truth n w -
        rootNError aux.estimate (truth t).truth n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hclear
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra h
    have hc : ∀ i∈Finset.range n,cutoff R (s.obs i w)<gap t (s.obs i w) (pilot.estimate n w 0) :=
      not_not.mp h
    have hs : empiricalMean s (fun x ↦ rawScore t p x (pilot.estimate n w)) n w=
        empiricalMean s (fun x ↦ upperScore R t p x (pilot.estimate n w)) n w := by
      unfold empiricalMean
      congr 1
      exact Finset.sum_congr rfl fun i hi ↦ (raw_eq_upper hR t p (s.obs i w) _ (hc i hi)).1
    have hh : observedInformation s (rawHessian t p) pilot.estimate n w=
        observedInformation s (upperHessian R t p) pilot.estimate n w := by
      unfold observedInformation empiricalMean
      congr 2
      exact Finset.sum_congr rfl fun i hi ↦ (raw_eq_upper hR t p (s.obs i w) _ (hc i hi)).2
    have hEq : step.estimate n w=aux.estimate n w := by rw [hstep,hs,hh,haux]
    change ε≤‖rootNError step.estimate (truth t).truth n w-
      rootNError aux.estimate (truth t).truth n w-0‖ at hw
    rw [rootNError,rootNError,hEq,sub_self,sub_zero,norm_zero] at hw
    linarith
  exact ⟨hlim.1,limit_of_sub_tendstoInMeasure hlim.2
    (fun n ↦ (((step.measurable_estimate n).sub_const (truth t).truth).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) heq⟩

end Asymptotics.ParetoClanThreshold
end
