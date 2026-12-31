module

public import Asymptotics.Families.FKMLJointMixedBound
public import Asymptotics.Families.FKMLJointLog
public import Asymptotics.Families.FKMLJointSensitivity
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint movement in the shape score

The log ratio of the two quantile gaps has derivative at least
1/(12 p (1-p)). Its increment cancels the fitted scale. Cauchy's mean
value theorem compares both score increments with this log ratio.

## Deviations
Both shifted gaps must be positive. The comparison imposes no
fixed lower bound on either of them.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {a b p u t r x y z L : ℝ}

private def control (a b : ℝ) :=
  ∀ p ∈ Ioo (0:ℝ) 1, DifferentiableAt ℝ (component a b) p ∧
    |deriv (component a b) p| * p * (1-p) ≤ 1000 * (1+|log p|+|log (1-p)|)

private def odds (a b p : ℝ) := log (gap a b p) - log (gap b a (1-p))

private def rate (a b p : ℝ) := jac a b p / gap a b p + jac b a (1-p) / gap b a (1-p)

private theorem odds_deriv (ha : 0 < a) (hb : 0 < b) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (odds a b) (rate a b p) p := by
  have hv : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have h1 := (gap_deriv ha hp).log (gap_inside ha hb hp).1.ne'
  have h2 := ((gap_deriv hb hv).log (gap_inside hb ha hv).1.ne').comp p
    ((hasDerivAt_id' p).const_sub 1)
  convert h1.sub h2 using 1
  · rfl
  unfold rate
  ring

private theorem jac_lower (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    1/12 ≤ jac a b p / gap a b p * p := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ht : 0 < a := by linarith [ha.1]
  have hg := gap_power_sandwich ha hb hp
  have h := hx.trans_le hg.1
  rw [div_mul_eq_mul_div, le_div_iff₀ h]
  have h1 : a * p^(a-1) ≤ jac a b p := mul_le_mul_of_nonneg_left
    (le_add_of_nonneg_right (by positivity)) ht.le
  refine le_trans ?_ (mul_le_mul_of_nonneg_right h1 hx.le)
  rw [Real.rpow_sub_one hx.ne',mul_assoc,div_mul_cancel₀ _ hx.ne']
  nlinarith [hg.2,ha.1,Real.rpow_pos_of_pos hx a]

private theorem rate_lower (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    1/12 ≤ rate a b p * p * (1-p) := by
  have hv : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  unfold rate
  linarith only [mul_le_mul_of_nonneg_right (jac_lower ha hb hp) hv.1.le,
    mul_le_mul_of_nonneg_right (jac_lower hb ha hv) hp.1.le]

private theorem comparison_algebra {R J D A B M : ℝ} (hD : 0 < D)
    (hR : 1 / 12 ≤ R * D) (hJ : |J| * D ≤ 1000 * M) (he : A * J = B * R) :
    |B| ≤ 12000*M*|A| := by
  have hr : 0 < R := pos_of_mul_pos_left (lt_of_lt_of_le (by norm_num) hR) hD.le
  have h1 := mul_le_mul_of_nonneg_left hR (abs_nonneg B)
  have h2 := mul_le_mul_of_nonneg_left hJ (abs_nonneg A)
  have h3 := congrArg (fun v : ℝ ↦ |v| * D) he
  simp only [abs_mul, abs_of_pos hr] at h3
  linarith

private def logs (p : ℝ) := |log p|+|log (1-p)|

private theorem compare_ordered (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hc : control a b) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) (h : p < u) :
    |component a b u - component a b p| ≤
      12000*(1+logs p+logs u)*|odds a b u-odds a b p| := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hs : Icc p u ⊆ Ioo (0:ℝ) 1 := Icc_subset_Ioo hp.1 hu.2
  have hd := fun x hx ↦ (hc x (hs hx)).1
  have hg := fun x hx ↦ odds_deriv ha0 hb0 (hs (show x ∈ Icc p u from hx))
  obtain ⟨v,hv,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope (component a b) (deriv (component a b))
    h (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ (hd x (Ioo_subset_Icc_self hx)).hasDerivAt) (odds a b) (rate a b)
    (fun x hx ↦ (hg x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ hg x (Ioo_subset_Icc_self hx))
  have hv' := hs (Ioo_subset_Icc_self hv)
  have h₁ := rate_lower ha hb hv'
  have h₂ := (hc v hv').2
  rw [mul_assoc] at h₁ h₂
  refine comparison_algebra (mul_pos hv'.1 (sub_pos.mpr hv'.2)) h₁ (h₂.trans ?_) he
  unfold logs
  rw [abs_of_nonpos (log_nonpos hv'.1.le hv'.2.le),
    abs_of_nonpos (log_nonpos (sub_nonneg.mpr hv'.2.le) (by linarith [hv'.1]))]
  linarith [log_le_log hp.1 hv.1.le,
    log_le_log (sub_pos.mpr hu.2) (sub_le_sub_left hv.2.le 1),
    neg_le_abs (log p), neg_le_abs (log (1-u)), abs_nonneg (log u), abs_nonneg (log (1-p))]

private theorem compare_both (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hc : control a b) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |component a b u - component a b p| ≤
      12000*(1+logs p+logs u)*|odds a b u-odds a b p| := by
  rcases lt_trichotomy p u with h|h|h
  · exact compare_ordered ha hb hc hp hu h
  · simp [h]
  rw [abs_sub_comm,abs_sub_comm (odds a b u),add_right_comm (1:ℝ)]
  exact compare_ordered ha hb hc hu hp h

private theorem vec_le {x y : ℝ × ℝ} :
    ‖vec x - vec y‖ ≤ |x.1-y.1| + |x.2-y.2| := by
  have he : ‖vec x - vec y‖^2 = |x.1-y.1|^2 + |x.2-y.2|^2 := by
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    simp [vec,Real.norm_eq_abs]
  nlinarith [mul_nonneg (abs_nonneg (x.1-y.1)) (abs_nonneg (x.2-y.2)),
    abs_nonneg (x.1-y.1),abs_nonneg (x.2-y.2)]

private theorem score_bound (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hc : control a b) (hc' : control b a)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ‖vec (score a b u) - vec (score a b p)‖ ≤
      24000*(1+logs p+logs u)*|odds a b u-odds a b p| := by
  have h := compare_both ha hb hc hp hu
  have h' := compare_both hb ha hc' (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
    (show 1-u ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)
  have rev (x : ℝ) : odds b a (1-x) = -odds a b x := by
    simp [odds,sub_sub_cancel]
  have rev' (x : ℝ) : logs (1-x) = logs x := by simp [logs,add_comm]
  rw [rev,rev,neg_sub_neg,abs_sub_comm (odds a b p),rev',rev'] at h'
  refine vec_le.trans ((add_le_add h h').trans ?_)
  exact le_of_eq (by ring)

private theorem log_change (hx : 0 < x) (hy : 0 < y) :
    |log x - log y| ≤ |x-y| * (x⁻¹ + y⁻¹) := by
  have h := log_le_sub_one_of_pos (div_pos hx hy)
  have h' := log_le_sub_one_of_pos (div_pos hy hx)
  rw [log_div hx.ne' hy.ne',show x/y-1=(x-y)*y⁻¹ by field_simp] at h
  rw [log_div hy.ne' hx.ne',show y/x-1=(y-x)*x⁻¹ by field_simp] at h'
  rw [abs_le]
  have h₁ := mul_le_mul_of_nonneg_right (le_abs_self (x-y)) (inv_pos.mpr hy).le
  have h₂ := mul_le_mul_of_nonneg_right (neg_le_abs (x-y)) (inv_pos.mpr hx).le
  constructor <;> linarith [mul_nonneg (abs_nonneg (x-y)) (inv_pos.mpr hy).le,
    mul_nonneg (abs_nonneg (x-y)) (inv_pos.mpr hx).le]

private theorem odds_eq (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hx : 0 < x) (hy : 0 < y) (hL : L = x + t / r * y) :
    odds a b (trialProb L x a b) =
      log (1+a/b) - log ((1+b/a)*(t/r)) + log x - log y := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hL0 : 0 < L := by rw [hL]; positivity
  obtain ⟨_,h₁,h₂⟩ := trial_gaps ht hr ha hb hx hy hL
  rw [odds,h₁,h₂,log_div (by positivity) hL0.ne',log_div (by positivity) hL0.ne',
    log_mul (by positivity) hx.ne',log_mul (by positivity) hy.ne']
  ring

private theorem motion {h k M : ℝ}
    (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hx : 0 < x) (hy : 0 < y) (hL : L = x + t / r * y) (hl : L ≤ 6)
    (hx' : 0 < x + h) (hy' : 0 < y + k) (hM : M = x + h + t / r * (y + k)) (hm : M ≤ 6) :
    ‖vec (score a b (trialProb M (x+h) a b)) - vec (score a b (trialProb L x a b))‖ ≤
      2904000 * (|h|+|k|) * (1+|log x|+|log y|+|log (x+h)|+|log (y+k)|) *
        (1+x⁻¹+y⁻¹+(x+h)⁻¹+(y+k)⁻¹) := by
  have hc : control a b := fun p hp ↦
    ⟨component_quantile_diff ha hb hp,component_quantile_bound ha hb hp⟩
  have hc' : control b a := fun p hp ↦
    ⟨component_quantile_diff hb ha hp,component_quantile_bound hb ha hp⟩
  let A := 1+|log x|+|log y|+|log (x+h)|+|log (y+k)|
  let B := 1+x⁻¹+y⁻¹+(x+h)⁻¹+(y+k)⁻¹
  let p := trialProb L x a b
  let u := trialProb M (x+h) a b
  have hp := (trial_gaps ht hr ha hb hx hy hL).1
  have hu := (trial_gaps ht hr ha hb hx' hy' hM).1
  have h₁ : 1+logs p+logs u ≤ 121*A := by
    unfold logs p u A
    linarith [trial_log_bound ht hr ha hb hx hy hL hl,
      trial_log_bound ht hr ha hb hx' hy' hM hm,
      neg_le_abs (log x),neg_le_abs (log y),neg_le_abs (log (x+h)),neg_le_abs (log (y+k)),
      abs_nonneg (log x),abs_nonneg (log y),abs_nonneg (log (x+h)),abs_nonneg (log (y+k))]
  have h₂ : |odds a b u - odds a b p| ≤ (|h|+|k|)*B := by
    unfold p u
    have h3 := log_change hx' hx
    have h4 := log_change hy' hy
    rw [add_sub_cancel_left] at h3 h4
    rw [odds_eq ht hr ha hb hx' hy' hM,odds_eq ht hr ha hb hx hy hL,
      show ∀ c : ℝ, c+log (x+h)-log (y+k)-(c+log x-log y) =
        log (x+h)-log x-(log (y+k)-log y) by intro;ring,add_mul]
    refine (abs_sub _ _).trans ((add_le_add h3 h4).trans ?_)
    have i1 := inv_pos.mpr hx
    have i2 := inv_pos.mpr hy
    have i3 := inv_pos.mpr hx'
    have i4 := inv_pos.mpr hy'
    unfold B
    exact add_le_add (mul_le_mul_of_nonneg_left (by linarith) (abs_nonneg _))
      (mul_le_mul_of_nonneg_left (by linarith) (abs_nonneg _))
  have ha0 : 0 < A := by unfold A; positivity
  refine (score_bound ha hb hc hc' hp hu).trans
    ((mul_le_mul (mul_le_mul_of_nonneg_left h₁ (by norm_num : (0:ℝ) ≤ 24000))
      h₂ (abs_nonneg _) (by positivity)).trans ?_)
  change 24000*(121*A)*((|h|+|k|)*B) ≤ 2904000*(|h|+|k|)*A*B
  exact le_of_eq (by ring)

theorem mixed_bound_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    MixedBound t r := by
  have hr0 : 0 < r := by linarith [hr.1]
  have hl : 1+t/r < 6 := by
    rw [add_comm,← lt_sub_iff_add_lt,div_lt_iff₀ hr0]
    linarith [ht.2,hr.1]
  let S := {q : Chart | q.2.1 ∈ ShapeRange ∧ q.2.2 ∈ ShapeRange ∧
    spanUnits t r q < 6}
  have hS : S ∈ 𝓝 (truth t r) := by
    have ha : Continuous (fun q : Chart ↦ q.2.1) := by fun_prop
    have hb : Continuous (fun q : Chart ↦ q.2.2) := by fun_prop
    have hc : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
    have h : spanUnits t r (truth t r) < 6 := by simpa [spanUnits,truth] using hl
    filter_upwards [ha.continuousAt (x := truth t r) (Ioo_mem_nhds ht.1 ht.2),
      hb.continuousAt (x := truth t r) (Ioo_mem_nhds hr.1 hr.2),
      hc.continuousAt (gt_mem_nhds h)] with q h₁ h₂ h₃ using ⟨h₁,h₂,h₃⟩
  refine ⟨2904000,by norm_num,S,hS,?_⟩
  intro q hq p y z hy' hz'
  have h := inside_mem p
  have hy : 0 < y := h.1.trans_le (gap_power_sandwich ht hr h).1
  have h' : 1-inside p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr h.2,sub_lt_self _ h.1⟩
  have hz : 0 < z := h'.1.trans_le (gap_power_sandwich hr ht h').1
  have he : 1+t/r = y+t/r*z := complementary_gap ht hr _
  have hm : spanUnits t r q = y+q.1.1+t/r*(z+q.1.2) := by
    rw [spanUnits,he]
    ring
  have he' : spanUnits t r ((0,0),q.2) = 1+t/r := by simp [spanUnits]
  unfold fittedScore
  rw [he', show distance t r p ((0,0),q.2) = y from add_zero _]
  exact motion ht hr hq.1 hq.2.1 hy hz he hl.le hy' hz' hm hq.2.2.le

theorem mixed_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    MixedBound t r := mixed_bound_wide (inShapeRange ht) (inShapeRange hr)

end Asymptotics.FKMLJoint
