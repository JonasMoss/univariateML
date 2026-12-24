module

public import Asymptotics.Families.FKMLJointMixedBound
public import Asymptotics.Families.FKMLJointClearance
public import Asymptotics.Families.FKMLJointLimit
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing fitted endpoints from the empirical shape score

Bound the total inverse distances by a constant times sample size. This
also controls every log distance by a logarithmic factor. The endpoint
rates absorb this factor uniformly along the whole fitted shape segment.

## Deviations
The pointwise estimate is an input. The argument is for fractional truths
on both sides and global maximizing selections.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r h k K L C R x y z : ℝ} {n : ℕ} {w : Ω}

namespace Mixed

def weight (y h : ℝ) := y⁻¹ + (y+h)⁻¹

private theorem sum_control (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) {H : ℕ → Ω → ℝ}
    (hf : LocalFits t r s (fun n w ↦ (n : ℝ) ^ t * H n w)) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2) ∧
      (∑ j ∈ Finset.range i.1, weight (gap t r (s.obs j i.2)) (H i.1 i.2)) ≤ K * i.1 := by
  let m := ∫ x, x⁻¹ ∂gapLaw t r
  have hm := hf.inverse_mean ht hr
  have hc := hf.inverse_change ht hr
  obtain ⟨_,_,_,_,_,_,_,_,_,_,hf'⟩ := hf
  refine ⟨2 * |m| + 3,by positivity,?_⟩
  filter_upwards [hf', hm.eventually (gt_mem_nhds (show m < |m|+1 by linarith [le_abs_self m])),
    hc.eventually (gt_mem_nhds zero_lt_one),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hi' hd hn
  have hn' : 0 < (i.1:ℝ) := by exact_mod_cast hn
  simp only [mul_div_cancel_left₀ _ (Real.rpow_pos_of_pos hn' t).ne'] at hi hi' hd
  obtain ⟨fit,_⟩ := hi
  refine ⟨fit.hi,?_⟩
  let d (j : ℕ) := gap t r (s.obs j i.2)
  let h := H i.1 i.2
  have hp (j : ℕ) : weight (d j) h ≤ 2 * (d j + h)⁻¹ + |(d j+h)⁻¹ - (d j)⁻¹| := by
    unfold weight
    linarith [neg_abs_le ((d j+h)⁻¹ - (d j)⁻¹)]
  apply (Finset.sum_le_sum (s := Finset.range i.1) (fun j _ ↦ hp j)).trans
  rw [Finset.sum_add_distrib,← Finset.mul_sum]
  change (∑ j ∈ Finset.range i.1, (d j + h)⁻¹) / (i.1:ℝ) < |m| + 1 at hi'
  change (∑ j ∈ Finset.range i.1, |(d j+h)⁻¹ - (d j)⁻¹|) / (i.1:ℝ) < 1 at hd
  linarith [(div_lt_iff₀ hn').mp hi',(div_lt_iff₀ hn').mp hd]

def logCap (K : ℝ) (n : ℕ) := 4 + |log K| + |log (n:ℝ)|

private theorem log_bound (hK : 0 < K) (hn : 0 < (n : ℝ)) (hy : 0 < y)
    (hy' : y ≤ 4) (hi : y⁻¹ ≤ K * n) : |log y| ≤ logCap K n := by
  have hl := log_le_log (inv_pos.mpr hy) hi
  rw [log_inv,log_mul hK.ne' hn.ne'] at hl
  unfold logCap
  rw [abs_le]
  constructor
  · linarith [le_abs_self (log K),le_abs_self (log (n:ℝ))]
  · linarith [log_le_sub_one_of_pos hy,abs_nonneg (log K),abs_nonneg (log (n:ℝ))]

private theorem one_side (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hK : 0 < K) (hn : 0 < (n : ℝ)) {p : ℕ → ℝ} (hp : ∀ j, p j ∈ Ioo (0 : ℝ) 1)
    (hsmall : |h| ≤ 1) (hi : Interior t r p n h)
    (hs : (∑ j ∈ Finset.range n, weight (gap t r (p j)) h) ≤ K * n)
    {j : ℕ} (hj : j ∈ Finset.range n) :
    |log (gap t r (p j))| + |log (gap t r (p j) + h)| ≤ 2 * logCap K n := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hs' := (Finset.single_le_sum (f := fun i ↦ weight (gap t r (p i)) h)
    (fun i hi' ↦ add_nonneg (inv_pos.mpr (hi i (Finset.mem_range.mp hi')).1).le
      (inv_pos.mpr (hi i (Finset.mem_range.mp hi')).2).le) hj).trans hs
  obtain ⟨hy,hx⟩ := hi j (Finset.mem_range.mp hj)
  have h1 := (gap_inside ht0 hr0 (hp j)).2
  have h2 : t/r ≤ 2 := (div_le_iff₀ hr0).mpr (by linarith [ht.2,hr.1])
  rw [two_mul]
  exact add_le_add (log_bound hK hn hy (by linarith)
    ((le_add_of_nonneg_right (inv_pos.mpr hx).le).trans hs'))
    (log_bound hK hn hx (by linarith [le_abs_self h])
    ((le_add_of_nonneg_left (inv_pos.mpr hy).le).trans hs'))

def factor (K L : ℝ) (n : ℕ) := 1 + 2 * logCap K n + 2 * logCap L n

def rate (K L t : ℝ) (n : ℕ) := factor K L n / (n:ℝ) ^ (t-1/2)

private theorem rate_zero (ht : 1 / 2 < t) (K L : ℝ) :
    Tendsto (rate K L t) atTop (𝓝 0) := by
  have h := sub_pos.mpr ht
  have h1 := ((tendsto_rpow_atTop h).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have h2 := ((isLittleO_log_rpow_atTop h).tendsto_div_nhds_zero.comp
    tendsto_natCast_atTop_atTop).abs
  have h3 := (h1.const_mul (17+2*|log K|+2*|log L|)).add (h2.const_mul 4)
  simp only [mul_zero,abs_zero,zero_add] at h3
  refine h3.congr' (Eventually.of_forall fun n ↦ ?_)
  simp only [rate,factor,logCap,Pi.inv_apply,Function.comp_apply,abs_div,
    abs_of_nonneg (rpow_nonneg (Nat.cast_nonneg n) (t-1/2))]
  ring

private theorem vec_sum (f g : ℕ → ℝ × ℝ) :
    vec (∑ j ∈ Finset.range n, f j) - vec (∑ j ∈ Finset.range n, g j) =
      ∑ j ∈ Finset.range n, (vec (f j) - vec (g j)) := by
  ext i
  fin_cases i <;> simp [vec,Prod.fst_sum,Prod.snd_sum,Finset.sum_sub_distrib]

private theorem estimate (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hK : 0 < K) (hL : 0 < L) (hC : 0 < C) (hn : 0 < (n : ℝ))
    {p : ℕ → ℝ} (hsmall : |h| ≤ 1) (hsmall' : |k| ≤ 1)
    (hi : Interior t r (fun j ↦ inside (p j)) n h)
    (hj : Interior r t (fun j ↦ 1 - inside (p j)) n k)
    (hs : (∑ j ∈ Finset.range n, weight (gap t r (inside (p j))) h) ≤ K * n)
    (hs' : (∑ j ∈ Finset.range n, weight (gap r t (1 - inside (p j))) k) ≤ L * n)
    (hh : |(n : ℝ) ^ t * h| ≤ R) (hk : |(n : ℝ) ^ r * k| ≤ R)
    {f g : ℕ → ℝ × ℝ}
    (hb : ∀ j < n, let y := gap t r (inside (p j))
                    let z := gap r t (1 - inside (p j))
                    ‖vec (f j) - vec (g j)‖ ≤ C * (|h| + |k|) *
                      (1 + |log y| + |log z| + |log (y + h)| + |log (z + k)|) *
                      (1 + y⁻¹ + z⁻¹ + (y + h)⁻¹ + (z + k)⁻¹)) :
    ‖(√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, f j) -
      (√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, g j)‖ ≤
      C * R * (1+K+L) * (rate K L t n + rate K L r n) := by
  let Y (j : ℕ) := gap t r (inside (p j))
  let Z (j : ℕ) := gap r t (1-inside (p j))
  have hu (j : ℕ) : 1-inside (p j) ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (inside_mem _).2,sub_lt_self _ (inside_mem _).1⟩
  have ha (j : ℕ) (hj' : j ∈ Finset.range n) :
      ‖vec (f j) - vec (g j)‖ ≤ C * (|h|+|k|) * factor K L n *
        (1 + weight (Y j) h + weight (Z j) k) := by
    have hj0 := Finset.mem_range.mp hj'
    have h1 : |log (Y j)| + |log (Y j+h)| ≤ 2*logCap K n :=
      one_side ht hr hK hn (fun j ↦ inside_mem (p j)) hsmall hi hs hj'
    have h2 : |log (Z j)| + |log (Z j+k)| ≤ 2*logCap L n :=
      one_side hr ht hL hn hu hsmall' hj hs' hj'
    have h3 : 0 < Y j := (hi j hj0).1
    have h4 : 0 < Y j+h := (hi j hj0).2
    have h5 : 0 < Z j := (hj j hj0).1
    have h6 : 0 < Z j+k := (hj j hj0).2
    have hb' : ‖vec (f j) - vec (g j)‖ ≤ C * (|h|+|k|) *
        (1+|log (Y j)|+|log (Z j)|+|log (Y j+h)|+|log (Z j+k)|) *
        (1+(Y j)⁻¹+(Z j)⁻¹+(Y j+h)⁻¹+(Z j+k)⁻¹) := hb j hj0
    apply hb'.trans
    rw [show 1+(Y j)⁻¹+(Z j)⁻¹+(Y j+h)⁻¹+(Z j+k)⁻¹ =
      1 + weight (Y j) h + weight (Z j) k by unfold weight; ring]
    apply mul_le_mul_of_nonneg_right _ (by unfold weight; positivity)
    exact mul_le_mul_of_nonneg_left (by unfold factor; linarith only [h1,h2]) (by positivity)
  have hsum := (norm_sum_le _ _).trans (Finset.sum_le_sum ha)
  rw [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,mul_one] at hsum
  have hfac : 0 ≤ factor K L n := by unfold factor logCap; positivity
  have hwt : (n:ℝ) + (∑ j ∈ Finset.range n, weight (Y j) h) +
      (∑ j ∈ Finset.range n, weight (Z j) k) ≤ (1+K+L)*n := by
    unfold Y Z
    linarith only [hs,hs']
  rw [abs_mul,abs_of_pos (rpow_pos_of_pos hn t),mul_comm,← le_div_iff₀ (rpow_pos_of_pos hn t)] at hh
  rw [abs_mul,abs_of_pos (rpow_pos_of_pos hn r),mul_comm,← le_div_iff₀ (rpow_pos_of_pos hn r)] at hk
  rw [← smul_sub,norm_smul,Real.norm_eq_abs,abs_of_pos (by positivity),vec_sum]
  refine (mul_le_mul_of_nonneg_left (hsum.trans
    ((mul_le_mul_of_nonneg_left hwt (by positivity)).trans (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (add_le_add hh hk) hC.le) hfac)
      (by positivity)))) (by positivity)).trans_eq ?_
  unfold rate
  rw [rpow_sub hn,rpow_sub hn,← Real.sqrt_eq_rpow]
  field_simp
  ring_nf
  rw [Real.sq_sqrt hn.le]

theorem path_dist (t r : ℝ) (q : Chart) (hx : x ∈ Icc (0 : ℝ) 1) :
    dist (shapePath t r q x) (truth t r) ≤ dist q (truth t r) := by
  simp only [dist_eq_norm,shapePath,truth,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_nonneg hx.1]
  gcongr
  exact mul_le_of_le_one_left (by positivity) hx.2

end Mixed

/-- Inputs shared by unrestricted and shape-restricted fits. -/
structure FitControl (s : IIDSample P unitLaw) (t r : ℝ) (Q : ℕ → Ω → Chart) : Prop where
  consistent : Consistent P Q (trueParam t r)
  left : LocalFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1)
  right : LocalFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)
  tight : BoundedInProbability P (report t r Q)

theorem fitControl (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    FitControl s t r Q := by
  let Z := fun n w ↦ toChart t r (Q n w)
  obtain ⟨S,hS,hmax⟩ := regular_max s ht hr h
  obtain ⟨hl,hu⟩ := mle_localFits s ht hr hS Z hmax
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  have hm' (n : ℕ) : AEMeasurable (Z n) P :=
    (measurable_toChart t r).comp_aemeasurable (hm n)
  have htight := boundedInProbability_of_limit (mle_endpoints s ht hr hS Z hm' hmax)
  exact ⟨consistent_of_maximizes ht hr _ h,hl,hu,htight⟩

theorem mixed_small_of_control (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (h : FitControl s t r Q)
    (hb : MixedBound t r) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ x ∈ Icc (0:ℝ) 1,
      let q := shapePath t r (toChart t r (Q i.1 i.2)) x
      ‖(√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r q (s.obs j i.2)) -
        (√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r ((0,0),q.2)
          (s.obs j i.2))‖ ≤ ε := by
  obtain ⟨C,hC,U,hU,hbound⟩ := hb
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp hU
  let Z := fun n w ↦ toChart t r (Q n w)
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := h.consistent
  have hlim : Tendsto (fun i ↦ Z i.1 i.2) (highProbability P) (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  obtain ⟨K,hK,hk⟩ := Mixed.sum_control ht hr (orientedLeft s) (H:=fun n w ↦ (Z n w).1.1) h.left
  obtain ⟨L,hL,hl'⟩ := Mixed.sum_control hr ht (orientedRight s) (H:=fun n w ↦ (Z n w).1.2) h.right
  apply highProbability_of_bounded h.tight
  intro R hR
  have he := ((Mixed.rate_zero ht.1 K L).add (Mixed.rate_zero hr.1 K L)).const_mul (C*R*(1+K+L))
  rw [zero_add,mul_zero] at he
  filter_upwards [hk,hl',hlim.eventually (Metric.ball_mem_nhds _ (lt_min ha zero_lt_one)),
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (he.eventually (gt_mem_nhds hε))] with i hi hj hq hn hi'
  intro hR' x hx
  let q := Z i.1 i.2
  have hq' : dist q (truth t r) < min a 1 := Metric.mem_ball.mp hq
  have hpath := hsub (Metric.mem_ball.mpr ((Mixed.path_dist t r q hx).trans_lt
    (lt_min_iff.mp hq').1))
  have hsmall := (lt_min_iff.mp hq').2.le
  rw [dist_eq_norm] at hsmall
  have h1 : |q.1.1| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  have h2 : |q.1.2| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hR'
  intro z
  refine le_trans (Mixed.estimate (p:=fun j ↦ s.obs j i.2) (f:=fun j ↦ fittedScore t r z
    (s.obs j i.2)) (g:=fun j ↦ fittedScore t r ((0,0),z.2) (s.obs j i.2))
    ht hr hK hL hC (Nat.cast_pos.mpr hn) h1 h2 hi.1 hj.1 hi.2 hj.2 hR'.1 hR'.2 ?_) hi'.le
  intro j hj'
  exact hbound _ hpath _ (hi.1 j hj').2 (hj.1 j hj').2

theorem mixed_small (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) (hb : MixedBound t r) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ x ∈ Icc (0:ℝ) 1,
      let q := shapePath t r (toChart t r (Q i.1 i.2)) x
      ‖(√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r q (s.obs j i.2)) -
        (√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r ((0,0),q.2)
          (s.obs j i.2))‖ ≤ ε :=
  mixed_small_of_control s ht hr (fitControl s ht hr hm h) hb ε hε

end Asymptotics.FKMLJoint
