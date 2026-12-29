module

public import Asymptotics.Families.FKMLContactPin
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # The FKML scale score after profiling location at a contact

Issue #142. Vary log-scale along the curve keeping the left endpoint
fixed. Each observation at the sample minimum contributes exactly −1.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
open Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def locScale : Free := ⟨true,true,false,false⟩

private def curve (t : ℝ) : ScoreSpace :=
  (exp t - 1) • WithLp.toLp 2 ![1,0,0,0] + t • WithLp.toLp 2 ![0,1,0,0]

private theorem curve_deriv :
    HasDerivAt curve (WithLp.toLp 2 ![1,1,0,0]) 0 := by
  let e : ScoreSpace := WithLp.toLp 2 ![1,0,0,0]
  let f : ScoreSpace := WithLp.toLp 2 ![0,1,0,0]
  have h := (((hasDerivAt_exp 0).sub_const 1).smul_const e).add
    ((hasDerivAt_id' (0:ℝ)).smul_const f)
  rw [exp_zero,one_smul,one_smul] at h
  have he : e + f = WithLp.toLp 2 ![1,1,0,0] := by
    ext i
    fin_cases i <;> simp [e,f]
  rw [he] at h
  exact h

private theorem curve_zero : curve 0 = 0 := by simp [curve]

private theorem curve_move (q : Chart) (t : ℝ) : move q (curve t) =
    ((q.1.1+q.1.2*(exp t-1),q.1.2*exp t),q.2) := by
  simp [move,curve]

variable {q : Chart} {p : ℝ}

private theorem curve_log (hq : q ∈ domain) (ha : q.2.1 = 1) (hp : p ∈ Ico (0:ℝ) 1) :
    (∀ᶠ t in 𝓝 0, 0 < density (physical q p) (move q (curve t))) ∧
    HasDerivAt (fun t ↦ logAt q p (curve t))
      (locationScore q.2.1 q.2.2 p + scaleScore q.2.1 q.2.2 p) 0 := by
  rcases hp.1.eq_or_lt with h|h
  · subst p
    have he (t : ℝ) : density (physical q 0) (move q (curve t)) = (2*q.1.2*exp t)⁻¹ := by
      rw [curve_move,contact_eq (q:=((q.1.1+q.1.2*(exp t-1),q.1.2*exp t),q.2))
        ⟨mul_pos hq.1 (exp_pos t),hq.2⟩ (.inl ⟨ha,?_⟩),mul_assoc]
      simp [physical,ha,tail]
      ring
    have hs := hq.1
    constructor
    · exact Eventually.of_forall fun t ↦ by rw [he]; positivity
    have hd := ((hasDerivAt_id' (0:ℝ)).const_add (log (2*q.1.2))).neg
    have hz : locationScore q.2.1 q.2.2 0 + scaleScore q.2.1 q.2.2 0 = -1 := by
      simp [scaleScore,quantile,ha,tail]
      ring
    rw [hz]
    apply hd.congr_of_eventuallyEq
    exact Eventually.of_forall fun t ↦ by
      simp only [logAt,he,log_inv,Pi.neg_apply]
      rw [log_mul (by positivity) (exp_pos t).ne',log_exp]
  have hp' : p ∈ Ioo (0:ℝ) 1 := ⟨h,hp.2⟩
  obtain ⟨_,_,_,he⟩ := local_formula hq.1 hp'
  have ht := curve_deriv.continuousAt.tendsto
  rw [curve_zero] at ht
  refine ⟨(ht.eventually he).mono fun _ hh ↦ hh.2.1,?_⟩
  have hd := (logAt_analytic hq.1 hp').differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 curve_deriv curve_zero.symm
  rw [logAt_fderiv hq.1 hp',vector_inner] at hd
  simpa [Function.comp_def,fullScore,projection] using hd

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

include hr in
theorem loc_scale_stationary {n : ℕ} (hn : 0 < n) {w : Ω}
    (hq : q ∈ holds r locScale) (hm : IsMaxOn (logTotal s r n w) (holds r locScale) q) :
    q.1.1 - q.1.2 = sampleMin (leftGaps s 1 r) n w ∧
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧ physical q (v j) = (leftGaps s 1 r).obs j w) ∧
      ∑ j ∈ Finset.range n, (locationScore 1 r (v j) + scaleScore 1 r (v j)) = 0 := by
  let g := leftGaps s 1 r
  have ha := hq.2.2.2.1 rfl
  have hb := hq.2.2.2.2 rfl
  have hr' : r ∈ Icc (-1:ℝ) 1 := ⟨hr.1,hr.2.le⟩
  refine ⟨pin_location s hr' hn rfl hq hm ha (hb.trans_lt hr.2),?_⟩
  have hp := fit_positive s hr' hq hm
  have hx (j) (hj : j < n) : ∃ u ∈ Ico (0:ℝ) 1, physical q u = g.obs j w := by
    have h : 0 < density (g.obs j w) q := hp j hj
    unfold density at h
    split at h
    · rename_i he
      obtain ⟨u,hu,hx⟩ := he
      exact ⟨u,⟨hu.1.le,hu.2⟩,hx⟩
    refine ⟨0,⟨le_rfl,one_pos⟩,?_⟩
    by_contra hne
    have h0 : physical q 0 = q.1.1-q.1.2 := by simp [physical,ha,tail]; ring
    rw [h0] at hne
    simp [contact,hb,hr.2.ne,Ne.symm hne] at h
  choose! v hv using hx
  refine ⟨v,hv,?_⟩
  have hd (j) (hj : j ∈ Finset.range n) :=
    curve_log hq.1 ha (hv j (Finset.mem_range.mp hj)).1
  have he : ∀ᶠ t in 𝓝 0, ∀ j < n, 0 < density (g.obs j w) (move q (curve t)) := by
    filter_upwards [(eventually_all_finset (Finset.range n)).mpr fun j hj ↦ (hd j hj).1]
      with t ht j hj
    rw [← (hv j hj).2]
    exact ht j (Finset.mem_range.mpr hj)
  have hf (t : ℝ) (ht : ∀ j < n, 0 < density (g.obs j w) (move q (curve t))) :
      logTotal s r n w (move q (curve t)) =
        ((∑ j ∈ Finset.range n, logAt q (v j) (curve t) : ℝ) : EReal) := by
    rw [logTotal,total_real _ _ _ _ ht]
    congr 1
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    rw [logAt,(hv j (Finset.mem_range.mp hj)).2]
  have hz := hf 0 he.self_of_nhds
  rw [show move q (curve 0) = q by rw [curve_zero,move_zero]] at hz
  have hmax : IsLocalMax (fun t ↦ ∑ j ∈ Finset.range n, logAt q (v j) (curve t)) 0 := by
    filter_upwards [he] with t ht
    have hm' : move q (curve t) ∈ holds r locScale := by
      rw [curve_move]
      exact ⟨⟨mul_pos hq.1.1 (exp_pos t),hq.1.2⟩,by simp [locScale],by simp [locScale],
        fun _ ↦ ha,fun _ ↦ hb⟩
    have h := isMaxOn_iff.mp hm _ hm'
    rwa [hf t ht,hz,EReal.coe_le_coe_iff] at h
  have h := hmax.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦ (hd j hj).2)
  simpa only [ha,hb] using h

end Asymptotics.FKMLContact
