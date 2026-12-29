module

public import Asymptotics.Families.FKMLContactLocOpposite
import all Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular opposite shape score after moving the contact

Issue #142. Compare the score increment with the gap increment using
the ratio of their derivatives in reflected probability coordinates.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t p u m x : ℝ}

private def coord (t x : ℝ) := 1-x + tail t x

private theorem coord_eq (t p : ℝ) : coord t (1-p) = gap 1 t p := by
  rw [coord,sub_sub_cancel,contact_gap_eq]

private theorem coord_deriv (t : ℝ) (hx : 0 < x) :
    HasDerivAt (coord t) (-(1+x^(t-1))) x := by
  unfold coord
  simpa only [Pi.add_def,neg_add] using ((hasDerivAt_id' x).const_sub 1).add (tail_deriv t hx)

theorem shifted_prob_exists (t : ℝ) (hp : p ∈ Ioo (0:ℝ) 1)
    (hm : 0 ≤ m) (hm' : m ≤ gap 1 t p) :
    ∃ u ∈ Ico (0:ℝ) 1, gap 1 t u = gap 1 t p - m ∧ u ≤ p ∧ p-u ≤ m := by
  have hx := sub_pos.mpr hp.2
  have hc : ContinuousOn (coord t) (Icc (1-p) 1) :=
    fun _ h ↦ (coord_deriv t (hx.trans_le h.1)).continuousAt.continuousWithinAt
  obtain ⟨y,hy,he⟩ := intermediate_value_Icc' (sub_le_self 1 hp.1.le) hc
    (show gap 1 t p - m ∈ Icc (coord t 1) (coord t (1-p)) by
      rw [coord_eq,show coord t 1 = 0 by simp [coord,tail]]
      exact ⟨sub_nonneg.mpr hm',sub_le_self _ hm⟩)
  refine ⟨1-y,⟨sub_nonneg.mpr hy.2,sub_lt_self _ (hx.trans_le hy.1)⟩,?_,by linarith [hy.1],?_⟩
  · rw [← coord_eq,sub_sub_cancel,he]
  rcases hy.1.eq_or_lt with h|h
  · linarith
  obtain ⟨z,hz,hd⟩ := exists_hasDerivAt_eq_slope (coord t) (fun v ↦ -(1+v^(t-1))) h
    (hc.mono (Icc_subset_Icc le_rfl hy.2)) (fun _ hv ↦ coord_deriv t (hx.trans hv.1))
  rw [he,coord_eq,eq_div_iff (sub_pos.mpr h).ne'] at hd
  linarith [mul_nonneg (rpow_nonneg (hx.trans hz.1).le (t-1)) (sub_nonneg.mpr h.le)]

private def weight (t x : ℝ) := (1+x^(1-t))⁻¹
private def motion (t x : ℝ) := velocity t x * x^(-t)

private theorem score_repr (t : ℝ) (hx : 0 < x) :
    leftScore t 1 x = -log x * weight t x - (1-t)*motion t x * weight t x ^ 2 := by
  have h₁ : x^(t-1) = (x^(1-t))⁻¹ := by rw [← rpow_neg hx.le,neg_sub]
  have h₂ : x^(t-2) = x^(-t)/(x^(1-t))^2 := by
    rw [sq,← rpow_add hx,← rpow_sub hx]
    congr 1; ring
  have hw := rpow_pos_of_pos hx (1-t)
  simp only [leftScore,displacement,locationScore,contribution,sub_self,rpow_zero,
    zero_mul,zero_div,zero_sub,h₁,h₂,weight,motion]
  field_simp
  ring

private theorem motion_deriv (t : ℝ) (hx : x ∈ Ioc (0:ℝ) 1) :
    HasDerivAt (motion t) ((log x - t*motion t x)/x) x := by
  have hp := hx.1
  convert (velocity_deriv hx t).mul ((hasDerivAt_id' x).rpow_const (p:=-t) (.inl hp.ne')) using 1
  · rfl
  unfold motion
  rw [Real.rpow_sub_one hp.ne',Real.rpow_sub_one hp.ne',rpow_neg hp.le]
  have hh := rpow_pos_of_pos hp t
  field_simp
  ring

private theorem weight_deriv (t : ℝ) (hx : 0 < x) :
    HasDerivAt (weight t) (-((1-t)*x^(1-t)*weight t x^2)/x) x := by
  convert (((hasDerivAt_id' x).rpow_const (p:=1-t) (.inl hx.ne')).const_add 1).inv
    (by dsimp; positivity) using 1
  · rfl
  rw [Real.rpow_sub_one hx.ne']
  unfold weight
  field_simp

private def factor (t x : ℝ) := (1-t)*x^(1-t)*weight t x^2

private def slope (t x : ℝ) :=
  -weight t x + log x * factor t x -
    (1-t)*((log x - t*motion t x)*weight t x^2 - motion t x*(2*weight t x*factor t x))

private theorem score_deriv (t : ℝ) (hx : x ∈ Ioc (0:ℝ) 1) :
    HasDerivAt (leftScore t 1) (slope t x / x) x := by
  have h := (weight_deriv t hx.1)
  have hd := (((hasDerivAt_log hx.1.ne').neg).mul h).sub
    (((motion_deriv t hx).const_mul (1-t)).mul (h.pow 2))
  have he : (leftScore t 1) =ᶠ[𝓝 x] (fun y ↦ -log y * weight t y -
      (1-t)*motion t y * weight t y^2) := by
    filter_upwards [lt_mem_nhds hx.1] with y hy using score_repr t hy
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert hd using 1
  simp only [factor,slope,Pi.neg_apply,Pi.pow_apply]
  ring

private theorem slope_bound (ht : t ∈ Ico (-1:ℝ) (1/2)) (hx : x ∈ Ioc (0:ℝ) 1) :
    |slope t x| ≤ 1 + 4*|log x| + 10*|motion t x| := by
  have hp := hx.1
  have ht1 : 0 < 1-t := by linarith [ht.2]
  have ht2 : 1-t ≤ 2 := by linarith [ht.1]
  have ht3 : |t| ≤ 1 := abs_le.mpr ⟨ht.1,by linarith [ht.2]⟩
  have hw : |weight t x| ≤ 1 := by
    unfold weight
    rw [abs_of_pos (by positivity)]
    exact inv_le_one_of_one_le₀ (le_add_of_nonneg_right (by positivity))
  have hf : |factor t x| ≤ 2 := by
    rw [factor,abs_mul,abs_mul,abs_of_pos ht1,abs_of_pos (rpow_pos_of_pos hp _),abs_pow]
    have hz := rpow_le_one hp.le hx.2 ht1.le
    calc
      _ ≤ 2 * (1:ℝ) * 1^2 := by gcongr
      _ = 2 := by norm_num
  unfold slope
  apply (abs_sub _ _).trans
  rw [abs_mul (1-t),abs_of_pos ht1]
  have h₁ : |-weight t x + log x * factor t x| ≤ 1 + |log x| *2 := by
    apply (abs_add_le _ _).trans
    rw [abs_neg,abs_mul]
    gcongr
  have h₂ : |log x - t*motion t x| ≤ |log x| + |motion t x| := by
    apply (abs_sub _ _).trans
    rw [abs_mul]
    exact add_le_add le_rfl (mul_le_of_le_one_left (abs_nonneg _) ht3)
  refine (add_le_add h₁ (mul_le_mul ht2 (abs_sub _ _) (abs_nonneg _) (by norm_num))).trans ?_
  rw [abs_mul,abs_pow,abs_mul,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  calc
    _ ≤ 1 + |log x| *2 + 2*((|log x|+|motion t x|)*1^2 + |motion t x| *(2*1*2)) := by gcongr
    _ = _ := by ring

private theorem slope_envelope (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ y ∈ Ioo (0:ℝ) 1, ∀ x ∈ Ioo (0:ℝ) 1, y ≤ x →
      |slope t x / x| ≤ W y * (1+x^(t-1)) := by
  obtain ⟨c,K,hc,hK,hk⟩ := weighted_bound ht.2
  let d := max c 0
  let a := max t 0
  let W := fun y : ℝ ↦ (1 + 4*|log y| + 10*K*y^(-d))*y^(-a)
  have hd : d < 1/2 := max_lt hc (by norm_num)
  have ha : a < 1/2 := max_lt ht.2 (by norm_num)
  refine ⟨W,by unfold W; fun_prop,?_,?_⟩
  · exact (((memLp_const (1:ℝ)).add (FKMLJoint.log_memLp.abs.const_mul (4:ℝ))).add
      ((power_memLp hd).const_mul (10*K))).integrable_mul (power_memLp ha)
  intro y hy x hx hyx
  have hx' := hx.1
  have hy' := hy.1
  have hp (z : ℝ) : x^(-z) ≤ y^(-(max z 0)) :=
    (rpow_le_rpow_of_exponent_ge hx' hx.2.le (neg_le_neg (le_max_left _ _))).trans
      (rpow_le_rpow_of_nonpos hy' hyx (neg_nonpos.mpr (le_max_right _ _)))
  have hl : |log x| ≤ |log y| := by
    rw [abs_of_nonpos (log_nonpos hx'.le hx.2.le),abs_of_nonpos (log_nonpos hy'.le hy.2.le)]
    exact neg_le_neg (log_le_log hy' hyx)
  have hv : |motion t x| ≤ K*y^(-d) := by
    rw [motion,abs_mul,abs_of_pos (rpow_pos_of_pos hx' _)]
    exact (hk x hx).trans (mul_le_mul_of_nonneg_left (hp c) hK.le)
  have hs : |slope t x| ≤ 1+4*|log y|+10*K*y^(-d) := by
    apply (slope_bound ht ⟨hx.1,hx.2.le⟩).trans
    rw [mul_assoc (10:ℝ)]
    gcongr
  rw [abs_div,abs_of_pos hx',div_eq_mul_inv]
  calc
    _ = |slope t x| * x^(-t) * x^(t-1) := by
      rw [mul_assoc,← rpow_add hx',show -t+(t-1) = -1 by ring,rpow_neg_one]
    _ ≤ W y * (1+x^(t-1)) := by
      have hh : x^(-t) ≤ y^(-a) := hp t
      unfold W
      exact mul_le_mul (mul_le_mul hs hh (by positivity) (by positivity))
        (le_add_of_nonneg_left zero_le_one) (by positivity) (by positivity)

theorem regular_score_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, u ≤ p →
      |rightScore 1 t u - rightScore 1 t p| ≤ (gap 1 t p - gap 1 t u)*W p := by
  obtain ⟨W,hW,hI,hb⟩ := slope_envelope ht
  refine ⟨fun p ↦ W (1-p),hW.comp (measurable_const.sub measurable_id),FKMLDouble.reflected hI,?_⟩
  intro p hp u hu hup
  rcases hup.eq_or_lt with h|h
  · simp [h]
  have hx : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have hy : 1-u ∈ Ioc (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_le_self _ hu.1⟩
  have hs : Icc (1-p) (1-u) ⊆ Ioc (0:ℝ) 1 :=
    fun _ hz ↦ ⟨hx.1.trans_le hz.1,hz.2.trans hy.2⟩
  obtain ⟨x,hx',he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (leftScore t 1) (fun z ↦ slope t z / z) (sub_lt_sub_left h 1)
    (fun _ hz ↦ (score_deriv t (hs hz)).continuousAt.continuousWithinAt)
    (fun _ hz ↦ score_deriv t (hs (Ioo_subset_Icc_self hz)))
    (coord t) (fun z ↦ -(1+z^(t-1)))
    (fun _ hz ↦ (coord_deriv t (hs hz).1).continuousAt.continuousWithinAt)
    (fun _ hz ↦ coord_deriv t (hs (Ioo_subset_Icc_self hz)).1)
  have hz : x ∈ Ioo (0:ℝ) 1 := ⟨hx.1.trans hx'.1,hx'.2.trans_le hy.2⟩
  have hpos := hz.1
  have hj : 0 < 1+x^(t-1) := by positivity
  have hg : 0 ≤ gap 1 t p - gap 1 t u := by
    obtain ⟨z,hz',he'⟩ := exists_hasDerivAt_eq_slope (coord t)
      (fun z ↦ -(1+z^(t-1))) (sub_lt_sub_left h 1)
      (fun _ hh ↦ (coord_deriv t (hs hh).1).continuousAt.continuousWithinAt)
      (fun _ hh ↦ coord_deriv t (hs (Ioo_subset_Icc_self hh)).1)
    rw [coord_eq,coord_eq,eq_div_iff (sub_pos.mpr (sub_lt_sub_left h 1)).ne'] at he'
    linarith [mul_nonneg (rpow_nonneg (hx.1.trans hz'.1).le (t-1)) (sub_nonneg.mpr h.le)]
  rw [coord_eq,coord_eq] at he
  have ha := congrArg abs he
  rw [abs_mul,abs_sub_comm (gap 1 t u),abs_of_nonneg hg,abs_mul,abs_neg,abs_of_pos hj] at ha
  apply le_of_mul_le_mul_right _ hj
  rw [mul_assoc, rightScore,rightScore,← ha]
  exact mul_le_mul_of_nonneg_left (hb _ hx _ hz hx'.1.le) hg

end Asymptotics.FKMLContact
