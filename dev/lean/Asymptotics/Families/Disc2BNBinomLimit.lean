module

public import Asymptotics.Families.Disc2BNBinomAffine
public import Asymptotics.Families.RateupMeshTransfer
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.PoissonCornerCellConsistency
import all Asymptotics.Families.Disc2BNBinomAffine
import all Asymptotics.Families.BNBinomOrdered
import all Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.BNBinomSingularChart
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2BNBinomLimit
open Disc2BNBinomAffine
open Face
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
open BNBinomLocal (axis)

def orderedDomain (held : Bool) (a : ℝ) : Set BNBinomOrdered.Parameter :=
  {p | p∈BNBinomOrdered.domain ∧ (held=true → p.2.1=a)}

noncomputable def domain (held : Bool) (a : ℝ) : Set E := fromOrdered '' orderedDomain held a

noncomputable def estimate {Ω : Type*} [MeasurableSpace Ω]
    (z : EstimatorSequence Ω BNBinomOrdered.Parameter) : EstimatorSequence Ω E :=
  ⟨fun n w ↦ fromOrdered (z.estimate n w),fun n ↦ by
    have h : Continuous fromOrdered := by
      unfold fromOrdered
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      apply continuous_pi
      intro i; fin_cases i <;> simp <;> fun_prop
    exact h.measurable.comp (z.measurable_estimate n)⟩

theorem ordered_truth {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool) :
    (m,a,m)∈orderedDomain held a := ⟨⟨hm,ha,le_rfl⟩,fun _ ↦ rfl⟩

theorem domain_truth {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool) :
    fromOrdered (m,a,m)∈domain held a :=
  ⟨(m,a,m),ordered_truth hm ha held,rfl⟩

theorem fromOrdered_continuous : Continuous fromOrdered := by
  unfold fromOrdered
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i; fin_cases i <;> simp <;> fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem ordered_consistent {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    Consistent P z.estimate (m,a,m) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have hp : (m,a,m)∈BNBinomOrdered.domain := ⟨hm,ha,le_rfl⟩
  obtain ⟨δ,hδ,G,hG,hgap⟩ := BNBinomOrdered.excludes_away hp s ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hG.add hz) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=(G n)ᶜ∪
    {w | ¬(z.estimate n w∈orderedDomain held a ∧
      IsMaxOn (sampleLogLikelihood s BNBinomOrdered.logDensity n w) (orderedDomain held a) (z.estimate n w))}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_contra hnot
  simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not] at hnot
  have hg := hgap n w hnot.1 (z.estimate n w) ⟨hnot.2.1.1,hw⟩
  have hfit := hnot.2.2 (ordered_truth hm ha held)
  unfold meanGap empiricalMean at hg
  have hh : (n:ℝ)⁻¹*sampleLogLikelihood s BNBinomOrdered.logDensity n w (m,a,m)-
      (n:ℝ)⁻¹*sampleLogLikelihood s BNBinomOrdered.logDensity n w (z.estimate n w)≤0 :=
    sub_nonpos.mpr (mul_le_mul_of_nonneg_left hfit (by positivity))
  exact (not_lt_of_ge (hh.trans hδ.le)) hg

theorem affine_consistent {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    Consistent P (estimate z).estimate (fromOrdered (m,a,m)) :=
  PoissonCornerCellConsistency.continuous_consistent (f:=fromOrdered) fromOrdered_continuous.continuousAt
    (ordered_consistent hm ha held s z hz)

theorem affine_maximizes {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    MaximizesInProbability s (logDensity (reference m a)) (domain held a) (estimate z) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  apply hw
  refine ⟨⟨z.estimate n w,h.1,rfl⟩,?_⟩
  rintro q ⟨p,hp,rfl⟩
  have H := h.2 hp
  change sampleLogLikelihood s (logDensity (reference m a)) n w (fromOrdered p)≤
    sampleLogLikelihood s (logDensity (reference m a)) n w (fromOrdered (z.estimate n w))
  unfold sampleLogLikelihood
  simp_rw [log_actual (reference_mem hm ha) hp.1,log_actual (reference_mem hm ha) h.1.1]
  exact H

/-- The affine tangent cone has one halfspace constraint. Holding
alpha additionally intersects it with an exact linear hyperplane. -/
def cone (held : Bool) (m : ℝ) : Set E :=
  {h | h 2≤m*h 0 ∧ (held=true → h 1=h 0)}

theorem cone_closed (held : Bool) (m : ℝ) : IsClosed (cone held m) := by
  have h : IsClosed {x : E | x 2≤m*x 0} := isClosed_le (pr 2).continuous (continuous_const.mul (pr 0).continuous)
  cases held
  · simpa [cone] using h
  · have he : cone true m={x : E | x 2≤m*x 0}∩{x : E | x 1=x 0} := by ext x; simp [cone]
    rw [he]
    exact h.inter (isClosed_eq (pr 1).continuous (pr 0).continuous)

theorem cone_convex (held : Bool) (m : ℝ) : Convex ℝ (cone held m) := by
  intro x hx y hy α β hα hβ hab
  have hx' : x 2≤m*x 0 := hx.1
  have hy' : y 2≤m*y 0 := hy.1
  refine ⟨?_,?_⟩
  · simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
    nlinarith [mul_le_mul_of_nonneg_left hx' hα,mul_le_mul_of_nonneg_left hy' hβ]
  · intro h
    simp [PiLp.add_apply,PiLp.smul_apply,hx.2 h,hy.2 h]

theorem zero_mem_cone (held : Bool) (m : ℝ) : (0:E)∈cone held m := by simp [cone]

theorem domain_ineq {held : Bool} {a : ℝ} {q : E} (hq : q∈domain held a) :
    0<q 0 ∧ 0<q 1-q 0 ∧ 0<q 2 ∧ q 2≤(q 0)^2/4 ∧
      (held=true → q 1-q 0=a) := by
  obtain ⟨p,hp,rfl⟩ := hq
  have hr : 0<p.1 := hp.1.1
  have ha : 0<p.2.1 := hp.1.2.1
  have hb : 0<p.2.2 := hr.trans_le hp.1.2.2
  unfold fromOrdered
  simp
  refine ⟨by positivity,by linarith,by positivity,by nlinarith [sq_nonneg (p.2.2-p.1)],?_⟩
  intro h
  linarith [hp.2 h]

theorem domain_of_ineq {held : Bool} {a : ℝ} {q : E}
    (h0 : 0<q 0) (h1 : 0<q 1-q 0) (h2 : 0<q 2) (hdisc : q 2≤(q 0)^2/4)
    (hh : held=true → q 1-q 0=a) : q∈domain held a := by
  let m := q 0/2
  let t := m^2-q 2
  have ht : 0≤t := by dsimp [t,m]; nlinarith
  have htm : t<m^2 := by unfold t; linarith
  have hp := (BNBinomSingularChart.chart_domain m (q 1-q 0) t ht).mpr ⟨h1,by unfold m; positivity,htm⟩
  refine ⟨(m-sqrt t,q 1-q 0,m+sqrt t),⟨hp,hh⟩,?_⟩
  ext i
  fin_cases i
  · simp [fromOrdered,m]
  · simp [fromOrdered,m]; ring
  · simp [fromOrdered]; nlinarith [sq_sqrt ht]

theorem cone_window_feasible {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool) {R : ℝ} (hR : 0<R) :
    ∀ᶠ n : ℕ in atTop,∀ h∈cone held m,‖h‖≤R →
      h∈localDomain (domain held a) (fromOrdered (m,a,m)) n := by
  have hs : Tendsto Face.scale atTop atTop := by
    refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  let δ := min m (min (a/4) (m^2/2))
  have hδ : 0<δ := lt_min hm (lt_min (by positivity) (by positivity))
  filter_upwards [hs.eventually (eventually_gt_atTop (R/δ))] with n hn h hh hnorm
  let s := Face.scale n
  have hs0 : 0<s := Face.scale_pos n
  have hsmall : R/s<δ := by
    apply (div_lt_iff₀ hs0).mpr
    have H := (div_lt_iff₀ hδ).mp hn
    nlinarith
  have hb (i : Fin 3) : |h i/s|≤R/s := by
    rw [abs_div,abs_of_pos hs0]
    exact div_le_div_of_nonneg_right ((by rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le h i : |h i|≤‖h‖).trans hnorm) hs0.le
  let q := localMap (fromOrdered (m,a,m)) n h
  have hq0 : q 0=2*m+h 0/s := by simp [q,localMap_apply,fromOrdered,s,PiLp.smul_apply,smul_eq_mul,div_eq_inv_mul]; ring
  have hq1 : q 1=a+2*m+h 1/s := by simp [q,localMap_apply,fromOrdered,s,PiLp.smul_apply,smul_eq_mul,div_eq_inv_mul] <;> ring
  have hq2 : q 2=m^2+h 2/s := by simp [q,localMap_apply,fromOrdered,s,PiLp.smul_apply,smul_eq_mul,div_eq_inv_mul,pow_two] <;> ring
  change q∈domain held a
  apply domain_of_ineq
  · rw [hq0]; linarith [(abs_le.mp (hb 0)).1,min_le_left m (min (a/4) (m^2/2))]
  · rw [hq0,hq1]
    linarith [(abs_le.mp (hb 0)).2,(abs_le.mp (hb 1)).1,(min_le_right m (min (a/4) (m^2/2))).trans (min_le_left _ _)]
  · rw [hq2]; linarith [(abs_le.mp (hb 2)).1,(min_le_right m (min (a/4) (m^2/2))).trans (min_le_right _ _),sq_pos_of_pos hm]
  · rw [hq0,hq2]
    have H := div_le_div_of_nonneg_right hh.1 hs0.le
    rw [mul_div_assoc] at H
    nlinarith [sq_nonneg (h 0/s)]
  · intro hheld
    rw [hq0,hq1,hh.2 hheld]
    ring

noncomputable def correct (m : ℝ) (h : E) : E :=
  h-max 0 (h 2-m*h 0) • axis 2

theorem correct_continuous (m : ℝ) : Continuous (correct m) := by
  unfold correct
  fun_prop

theorem correct_mem {m : ℝ} {held : Bool} (h : E) (hh : held=true → h 1=h 0) :
    correct m h∈cone held m := by
  unfold correct cone
  simp [axis,PiLp.sub_apply,PiLp.smul_apply,smul_eq_mul]
  exact ⟨by linarith [le_max_right 0 (h 2-m*h 0)],hh⟩

theorem correct_error (m : ℝ) (h : E) :
    ‖correct m h-h‖=max 0 (h 2-m*h 0) := by
  unfold correct
  rw [show h-max 0 (h 2-m*h 0) • axis 2-h= -(max 0 (h 2-m*h 0) • axis 2) by abel,
    norm_neg,norm_smul,Real.norm_of_nonneg (le_max_left _ _),axis_norm,mul_one]

theorem correction_bound {m a : ℝ} {held : Bool} {q : E} (hq : q∈domain held a) {s : ℝ} (hs : 0<s)
    {R : ℝ} (hnorm : ‖s • (q-fromOrdered (m,a,m))‖≤R) :
    ‖correct m (s • (q-fromOrdered (m,a,m)))-s • (q-fromOrdered (m,a,m))‖≤R^2/(4*s) := by
  let h := s • (q-fromOrdered (m,a,m))
  have h0 : h 0=s*(q 0-2*m) := by change s*(q 0-(m+m))=_; ring
  have h2 : h 2=s*(q 2-m^2) := by simp [h,fromOrdered,PiLp.smul_apply,PiLp.sub_apply,smul_eq_mul,pow_two]
  have hdisc := (domain_ineq hq).2.2.2.1
  have H : h 2-m*h 0≤(h 0)^2/(4*s) := by
    rw [h0,h2,mul_pow]
    have He : s^2*(q 0-2*m)^2/(4*s)=s*(q 0-2*m)^2/4 := by field_simp [hs.ne'] <;> simp
    rw [He]
    nlinarith [mul_le_mul_of_nonneg_left hdisc hs.le]
  rw [correct_error]
  apply max_le (by positivity)
  apply H.trans
  apply div_le_div_of_nonneg_right _ (by positivity)
  have hn : |h 0|≤R := (by rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le h 0 : |h 0|≤‖h‖).trans hnorm
  rw [← sq_abs]
  exact pow_le_pow_left₀ (abs_nonneg _) hn 2


theorem correct_scaled_mem {m a : ℝ} {held : Bool} {q : E} (hq : q∈domain held a)
    (s : ℝ) : correct m (s • (q-fromOrdered (m,a,m)))∈cone held m := by
  apply correct_mem
  intro hh
  have he := (domain_ineq hq).2.2.2.2 hh
  change s*(q 1-(m+a+m))=s*(q 0-(m+m))
  congr 1
  linarith

theorem correct_norm (m : ℝ) (h : E) : ‖correct m h‖≤(2+|m|)*‖h‖ := by
  have h0 : |h 0|≤‖h‖ := by rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le h 0
  have h2 : |h 2|≤‖h‖ := by rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le h 2
  have hB : max 0 (h 2-m*h 0)≤(1+|m|)*‖h‖ := by
    apply max_le (by positivity)
    have H := (le_abs_self (h 2-m*h 0)).trans (abs_sub _ _)
    rw [abs_mul] at H
    nlinarith [mul_le_mul_of_nonneg_left h0 (abs_nonneg m)]
  calc
    _≤‖h‖+‖max 0 (h 2-m*h 0) • axis 2‖ := norm_sub_le _ _
    _≤_ := by rw [norm_smul,Real.norm_of_nonneg (le_max_left _ _),axis_norm,mul_one]; linarith

theorem corrected_tight {X : ℕ→Ω→E} (ht : BoundedInProbability P X) (m : ℝ) :
    BoundedInProbability P (fun n w ↦ correct m (X n w)) := by
  intro η hη
  obtain ⟨R,hR,hRt⟩ := ht η hη
  refine ⟨(2+|m|)*R,by positivity,?_⟩
  filter_upwards [hRt] with n hn
  apply (measure_mono (t:={w | R<‖X n w‖}) ?_).trans_lt hn
  intro w hw
  have H := correct_norm m (X n w)
  by_contra! hh
  have hh' := mul_le_mul_of_nonneg_left (le_of_not_gt (show ¬ R<‖X n w‖ from hh)) (by positivity : 0≤2+|m|)
  exact (not_lt_of_ge (H.trans hh')) hw

theorem corrected_error {m a : ℝ} {held : Bool} (z : EstimatorSequence Ω E)
    (hz : ∀ n w,z.estimate n w∈domain held a)
    (ht : BoundedInProbability P (rootNError z.estimate (fromOrdered (m,a,m)))) :
    TendstoInMeasure P (fun n w ↦ rootNError z.estimate (fromOrdered (m,a,m)) n w-
      correct m (rootNError z.estimate (fromOrdered (m,a,m)) n w)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := ht η hη
  have hs : Tendsto (fun n : ℕ ↦ R^2/(4*sqrt (n:ℝ))) atTop (𝓝 0) := by
    have H := tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    convert H.const_mul (R^2/4) using 1
    · ext n; simp only [Function.comp_apply]; ring
    · ring
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hs.eventually (Iio_mem_nhds hε)] with n hn hn0 hsmall
  apply (measure_mono (t:={w | R<‖rootNError z.estimate (fromOrdered (m,a,m)) n w‖}) ?_).trans_lt hn
  intro w hw
  by_contra hnot
  have hh : ‖rootNError z.estimate (fromOrdered (m,a,m)) n w‖≤R := le_of_not_gt hnot
  have H := correction_bound (hz n w) (sqrt_pos_of_pos (show (0:ℝ)<n by exact_mod_cast hn0)) hh
  change ‖correct m (rootNError z.estimate (fromOrdered (m,a,m)) n w)-
    rootNError z.estimate (fromOrdered (m,a,m)) n w‖≤_ at H
  rw [norm_sub_rev] at H
  exact (not_lt_of_ge (show ε≤‖rootNError z.estimate (fromOrdered (m,a,m)) n w-
    correct m (rootNError z.estimate (fromOrdered (m,a,m)) n w)‖ from by simpa using hw)) (H.trans_lt hsmall)

theorem local_map_estimate {p : E} (z : EstimatorSequence Ω E) {n : ℕ} (hn : 0<n) (w : Ω) :
    localMap p n (rootNError z.estimate p n w)=z.estimate n w := by
  rw [localMap_apply,rootNError,← scale_eq hn,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',
    one_smul,add_comm,sub_add_cancel]

/-- On fixed windows the limiting cone consists of actual likelihood
competitors, while the fitted point has only a second-order excursion
outside the cone. The criterion correction is uniform on score windows. -/
theorem approximate_cone_fit {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω E)
    (hz : ∀ n w,z.estimate n w∈domain held a)
    (hfit : MaximizesInProbability s (logDensity (reference m a)) (domain held a) z)
    (J : E→L[ℝ]E) (Z : ℕ→Ω→E) (hZ : BoundedInProbability P Z)
    (ht : BoundedInProbability P (rootNError z.estimate (fromOrdered (m,a,m))))
    (hLAN : UniformExpansion P (localDomain univ (fromOrdered (m,a,m)))
      (contrast s (logDensity (reference m a)) (fromOrdered (m,a,m))) J (fun n w ↦ J (Z n w))) :
    let X := rootNError z.estimate (fromOrdered (m,a,m))
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(correct m (X n w)∈cone held m ∧
      ∀ v∈cone held m,‖v‖≤S → criterion J (J (Z n w)) (correct m (X n w))≤
        criterion J (J (Z n w)) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let p := fromOrdered (m,a,m)
  let X := rootNError z.estimate p
  let Y (n : ℕ) (w : Ω) := correct m (X n w)
  let F (w : E×E) := criterion J (J w.1) w.2
  have hF : Continuous F := (continuous_criterion J).comp ((J.continuous.comp continuous_fst).prodMk continuous_snd)
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/4) hη4
  obtain ⟨V,hV,hVt⟩ := hZ (η/4) hη4
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  let K := Metric.closedBall (0:E) V ×ˢ Metric.closedBall (0:E) T
  have hK : IsCompact K := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  obtain ⟨δ,hδ,hδF⟩ := Metric.uniformContinuousOn_iff.mp (hK.uniformContinuousOn_of_continuous hF.continuousOn)
    (ε/3) (by positivity)
  have hs : Tendsto (fun n : ℕ ↦ R^2/(4*sqrt (n:ℝ))) atTop (𝓝 0) := by
    have H := tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    convert H.const_mul (R^2/4) using 1
    · ext n; simp only [Function.comp_apply]; ring
    · ring
  let A (n : ℕ) := {w | R<‖X n w‖}
  let B (n : ℕ) := {w | V<‖Z n w‖}
  let C (n : ℕ) := {w | ∃ h∈localDomain (univ:Set E) p n,‖h‖≤T ∧ ε/3≤
      |contrast s (logDensity (reference m a)) p n w h-criterion J (J (Z n w)) h|}
  let D (n : ℕ) := {w | ¬(z.estimate n w∈domain held a ∧
    IsMaxOn (sampleLogLikelihood s (logDensity (reference m a)) n w) (domain held a) (z.estimate n w))}
  have hlan := hLAN T (ε/3) (by positivity)
  filter_upwards [hRt,hVt,hlan.eventually (Iio_mem_nhds hη4),hfit.eventually (Iio_mem_nhds hη4),
    eventually_gt_atTop (0:ℕ),hs.eventually (Iio_mem_nhds (lt_min zero_lt_one hδ)),
    cone_window_feasible hm ha held hS] with n hA hB hC hD hn hsmall hwindow
  have hU : P (A n∪B n∪C n∪D n)<η := by
    calc
      _≤P (A n)+P (B n)+P (C n)+P (D n) :=
        (measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
      _<η/4+η/4+η/4+η/4 := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hA hB) hC) hD
      _=η := by
        calc
          _=(η/4)*4 := by ring
          _=η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
  refine (measure_mono (t:=A n∪B n∪C n∪D n) ?_).trans_lt hU
  intro w hfail
  by_contra hnot
  simp only [mem_union,A,B,C,D,mem_setOf_eq,not_or,not_lt,not_not] at hnot
  have hX : ‖X n w‖≤R := hnot.1.1.1
  have hZ' : ‖Z n w‖≤V := hnot.1.1.2
  have hc := correction_bound (hz n w) (sqrt_pos_of_pos (show (0:ℝ)<n by exact_mod_cast hn)) hX
  change ‖Y n w-X n w‖≤_ at hc
  have hY : ‖Y n w‖≤T := by
    have H := norm_le_norm_sub_add (Y n w) (X n w)
    dsimp [T]
    linarith [hc.trans_lt (hsmall.trans_le (min_le_left _ _)),le_max_left R S]
  have hKX : (Z n w,X n w)∈K := ⟨by simpa [Metric.mem_closedBall,dist_eq_norm] using hZ',
    by simpa [Metric.mem_closedBall,dist_eq_norm] using hX.trans (show R≤T by dsimp [T]; linarith [le_max_left R S])⟩
  have hKY : (Z n w,Y n w)∈K := ⟨by simpa [Metric.mem_closedBall,dist_eq_norm] using hZ',
    by simpa [Metric.mem_closedBall,dist_eq_norm] using hY⟩
  have hdist : dist (Z n w,Y n w) (Z n w,X n w)<δ := by
    rw [Prod.dist_eq,dist_self,max_lt_iff,dist_eq_norm]
    exact ⟨hδ,hc.trans_lt (hsmall.trans_le (min_le_right _ _))⟩
  have hF' := hδF (Z n w,Y n w) hKY (Z n w,X n w) hKX hdist
  rw [Real.dist_eq] at hF'
  have hLAN' (h : E) (hh : ‖h‖≤T) :
      |contrast s (logDensity (reference m a)) p n w h-criterion J (J (Z n w)) h|<ε/3 :=
    lt_of_not_ge (fun H ↦ hnot.1.2 ⟨h,by simp [localDomain],hh,H⟩)
  have hXLAN := abs_lt.mp (hLAN' (X n w) (hX.trans (by dsimp [T]; linarith [le_max_left R S])))
  apply hfail
  refine ⟨correct_scaled_mem (hz n w) _,?_⟩
  intro v hv hvnorm
  have hVLAN := abs_lt.mp (hLAN' v (hvnorm.trans (by dsimp [T]; linarith [le_max_right R S])))
  have hopt := hnot.2.2 (hwindow v hv hvnorm)
  have hcmp : contrast s (logDensity (reference m a)) p n w (X n w)≤
      contrast s (logDensity (reference m a)) p n w v := by
    unfold contrast
    rw [show localMap p n (X n w)=z.estimate n w from local_map_estimate z hn w]
    exact sub_le_sub_left hopt _
  change |criterion J (J (Z n w)) (Y n w)-criterion J (J (Z n w)) (X n w)|<ε/3 at hF'
  change criterion J (J (Z n w)) (Y n w)≤criterion J (J (Z n w)) v+ε
  linarith [(abs_lt.mp hF').2]


noncomputable def Jmat (m a : ℝ) := information (reference m a) (m,a,m)

theorem Jmat_pos {m a : ℝ} (hm : 0<m) (ha : 0<a) : (Jmat m a).PosDef := by
  obtain ⟨κ,hκ,hκ1,hq⟩ := truth_window hm ha
  exact information_posDef hm ha (reference_mem hm ha) hκ hκ1 hq

/-- Actual global fits, in the identified affine quotient, have a
root-n information-cone limit, including the alpha-held slice. -/
theorem affine_mle_limit {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : ∀ n w,z.estimate n w∈orderedDomain held a)
    (hfit : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    ∃ b : E→E,Continuous b ∧
      (∀ g,b g∈cone held m ∧ IsMinOn (criterion (op (Jmat m a)) (op (Jmat m a) g)) (cone held m) (b g)) ∧
      TendstoInDistribution (rootNError (estimate z).estimate (fromOrdered (m,a,m))) atTop b
        (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) := by
  obtain ⟨κ,hκ,hκ1,hq⟩ := truth_window hm ha
  let p := fromOrdered (m,a,m)
  let ref := reference m a
  let J := op (Jmat m a)
  let X := rootNError (estimate z).estimate p
  let U := normalizedScore s (fun k ↦ score ref k p)
  let Z (n : ℕ) (w : Ω) := op (Jmat m a)⁻¹ (U n w)
  let I := matrixInformation (Jmat_pos hm ha)
  have hpar : (m,a,m)∈BNBinomOrdered.domain := ⟨hm,ha,le_rfl⟩
  have href := reference_mem hm ha
  have SM := scoreMoments hm ha href hκ hκ1 hq
  have CLT : TendstoInDistribution Z atTop id (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) :=
    SM.inverse_information_clt s
  have hUZ (n : ℕ) (w : Ω) : J (Z n w)=U n w := by
    unfold J Z
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv (Jmat m a) ((Matrix.isUnit_iff_isUnit_det _).mp (Jmat_pos hm ha).isUnit),map_one]
    rfl
  have hUCLT := FaceHessianCommon.score_clt SM s
  obtain ⟨L⟩ := localLikelihood_exists hpar href hκ hκ1 hq
  have hmean := mean_hessian hpar href hκ hκ1 hq
  have hlocal := FaceHessianCommon.joint_expansions L hmean I s (D:=domain held a)
  have hLAN := (FaceHessianCommon.joint_expansions L hmean I s (D:=univ)).1
  have hf := affine_maximizes hm ha held s z hfit
  have hcons := affine_consistent hm ha held s z hfit
  have ht := Face.bounded_of_consistent (domain_truth hm ha held) I
    (boundedInProbability_of_limit hUCLT) hlocal.2 (estimate z) hf hcons
  have hmem (n : ℕ) (w : Ω) : (estimate z).estimate n w∈domain held a :=
    ⟨z.estimate n w,hz n w,rfl⟩
  let b (g : E) := argmax (cone_closed held m) (zero_mem_cone held m) I (J g)
  have hb : Continuous b :=
    (argmax_lipschitz (cone_closed held m) (cone_convex held m) (zero_mem_cone held m) I).continuous.comp J.continuous
  have hbm (g : E) := argmax_spec (cone_closed held m) (zero_mem_cone held m) I (J g)
  refine ⟨b,hb,hbm,?_⟩
  have hLAN' : UniformExpansion P (localDomain univ p) (contrast s (logDensity ref) p) J
      (fun n w ↦ J (Z n w)) := by
    simp_rw [hUZ]
    exact hLAN
  have hlim : TendstoInDistribution (fun n w ↦ correct m (X n w)) atTop b
      (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) := by
    apply RateupMeshTransfer.mesh_limit (cone_closed held m) (fun _ ↦ cone held m)
      (Eventually.of_forall fun _ ↦ subset_rfl)
      (fun y hy ε hε ↦ Eventually.of_forall fun _ ↦ ⟨y,hy,by simpa using hε⟩)
      (F:=fun g h ↦ criterion J (J g) h)
      ((continuous_criterion J).comp ((J.continuous.comp continuous_fst).prodMk continuous_snd))
      Z _ CLT
    · intro n
      exact (correct_continuous m).measurable.comp
        (((estimate z).measurable_estimate n).sub_const p |>.const_smul (sqrt (n:ℝ))) |>.aemeasurable
    · exact corrected_tight ht m
    · exact approximate_cone_fit hm ha held s (estimate z) hmem hf J Z (boundedInProbability_of_limit CLT) ht hLAN'
    · exact hb.measurable
    · exact ae_of_all _ fun g x hx hmin ↦
        (argmax_unique (cone_convex held m) I (hbm g).1 hx (hbm g).2 hmin).symm
  apply limit_of_sub_tendstoInMeasure hlim
  · intro n
    exact (((estimate z).measurable_estimate n).sub_const p |>.const_smul (sqrt (n:ℝ))).aemeasurable
  · exact corrected_error (estimate z) hmem ht

noncomputable def report (q : E) : ℝ×ℝ×ℝ := (q 0/2,q 1-q 0,(q 0)^2/4-q 2)
noncomputable def reportD (m : ℝ) : E→L[ℝ](ℝ×ℝ×ℝ) :=
  ((1/2:ℝ) • pr 0).prod ((pr 1-pr 0).prod (m • pr 0-pr 2))

theorem report_continuous : Continuous report := by unfold report; fun_prop

theorem report_actual (p : BNBinomOrdered.Parameter) :
    report (fromOrdered p)=((p.1+p.2.2)/2,p.2.1,((p.2.2-p.1)/2)^2) := by
  ext <;> simp [report,fromOrdered] <;> ring

theorem report_deriv (m a : ℝ) :
    HasFDerivAt report (reportD m) (fromOrdered (m,a,m)) := by
  have h0 := ((pr 0).hasFDerivAt (x:=fromOrdered (m,a,m))).const_mul (1/2:ℝ)
  have h1 := ((pr 1).hasFDerivAt (x:=fromOrdered (m,a,m))).sub (pr 0).hasFDerivAt
  have h2 := (((pr 0).hasFDerivAt (x:=fromOrdered (m,a,m))).pow 2 |>.const_mul (1/4:ℝ)).sub (pr 2).hasFDerivAt
  have H := h0.prodMk (h1.prodMk h2)
  convert H using 1
  · funext q
    ext <;> simp [report] <;> ring
  · ext v <;> simp [reportD,fromOrdered] <;> ring

/-- Joint root-n quotient law and fourth-root ordered label magnitude.
The bool selects alpha held (true) or all free (false). -/
theorem quotient_limit {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : ∀ n w,z.estimate n w∈orderedDomain held a)
    (hfit : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    ∃ b : E→E,Continuous b ∧
      (∀ g,b g∈cone held m ∧ IsMinOn (criterion (op (Jmat m a)) (op (Jmat m a) g)) (cone held m) (b g)) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ) •
        (((z.estimate n w).1+(z.estimate n w).2.2)/2-m,(z.estimate n w).2.1-a,
          (((z.estimate n w).2.2-(z.estimate n w).1)/2)^2))
        atTop (reportD m ∘ b) (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦
        (sqrt (n:ℝ)*(((z.estimate n w).1+(z.estimate n w).2.2)/2-m),
          sqrt (n:ℝ)*((z.estimate n w).2.1-a),
          sqrt (sqrt (n:ℝ))*|((z.estimate n w).2.2-(z.estimate n w).1)/2|))
        atTop (fun g ↦ ((reportD m (b g)).1,(reportD m (b g)).2.1,sqrt (reportD m (b g)).2.2))
        (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) := by
  obtain ⟨b,hb,hbm,H⟩ := affine_mle_limit hm ha held s z hz hfit
  refine ⟨b,hb,hbm,?_⟩
  have HD := Reparam.delta_method (report_deriv m a) report_continuous.measurable H
  have he : report (fromOrdered (m,a,m))=(m,a,0) := by rw [report_actual]; ext <;> simp <;> ring
  have H' : TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ) •
        (((z.estimate n w).1+(z.estimate n w).2.2)/2-m,(z.estimate n w).2.1-a,
          (((z.estimate n w).2.2-(z.estimate n w).1)/2)^2))
        atTop (reportD m ∘ b) (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) := by
    convert HD using 1
    funext n w
    rw [rootNError,he]
    change _ = sqrt (n:ℝ) • (report (fromOrdered (z.estimate n w))-(m,a,0))
    rw [report_actual]
    congr 1
    ext <;> simp
  refine ⟨H',?_⟩
  have HC := H'.continuous_comp (g:=fun q : ℝ×ℝ×ℝ ↦ (q.1,q.2.1,sqrt q.2.2))
    (continuous_fst.prodMk (continuous_snd.fst.prodMk (continuous_sqrt.comp continuous_snd.snd)))
  convert HC using 1
  · funext n w
    ext <;> simp [Function.comp_apply,smul_eq_mul,sqrt_mul (sqrt_nonneg (n:ℝ)),sqrt_sq_eq_abs]
  · rfl

#print axioms affine_mle_limit
#print axioms quotient_limit
end Asymptotics.Disc2BNBinomLimit
end
