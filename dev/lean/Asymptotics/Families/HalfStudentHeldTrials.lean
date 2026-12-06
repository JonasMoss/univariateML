module
public import Asymptotics.Families.HalfStudentSignedEdge
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.HalfStudentHeldTrials
open HalfStudentNormalHeldGeometry
open HalfStudentNormalConfine (D)
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)

theorem L_zero : L 0= -1+2*H₀^2 := by simp [L,H₀,halfOrdExt_zero]

theorem L_derivative : HasDerivAt L (-2+3*H₀^2) 0 := by
  have h := (hasDerivAt_const (0:ℝ) (1:ℝ)).div
    ((hasDerivAt_id (0:ℝ)).const_mul 2 |>.const_sub 1) (by norm_num)
  have hh := h.neg.add ((halfOrdExt_derivative.pow 2).const_mul 2)
  convert hh using 1
  · rfl
  · simp [H₀,halfOrdExt_zero]; ring

noncomputable def disc (b a t : ℝ) :=
  L t^2*a^2+4*C t*(b^2*C 0-C t*a^2)

theorem disc_zero (b : ℝ) : disc b 0 0=4*b^2*(C 0)^2 := by unfold disc; ring

theorem disc_pos {b : ℝ} (hb : 0<b) : 0<disc b 0 0 := by
  rw [disc_zero]
  positivity [C_zero_pos]

theorem width_zero {b : ℝ} (hb : 0<b) : varianceWidth b 0 0=b := by
  have he : (L 0)^2*0^2+4*C 0*(b^2*C 0-C 0*0^2)= (2*b*C 0)^2 := by ring
  unfold varianceWidth
  rw [he,sqrt_sq (by positivity [C_zero_pos])]
  field_simp [C_zero_pos.ne']
  ring

/-- Exact root branch derivative for varying disappearing width and
inverse degrees of freedom. Both held moments can therefore be imposed
by a genuine trial on the model, instead of a tangent-only trial. -/
theorem variance_direction_derivative {b : ℝ} (hb : 0<b) (A T : ℝ) :
    HasDerivAt (fun h : ℝ ↦ varianceWidth b (A*h) (T*h))
      (-(L 0)*A/(2*C 0)-b*(2-(3/2)*H₀^2)*T/(2*C 0)) 0 := by
  have ha : HasDerivAt (fun h : ℝ ↦ A*h) A 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul A
  have ht : HasDerivAt (fun h : ℝ ↦ T*h) T 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul T
  have hc : HasDerivAt (fun h : ℝ ↦ C (T*h)) ((2-(3/2)*H₀^2)*T) 0 := by
    have hh : HasDerivAt C (2-(3/2)*H₀^2) (T*0) := by simpa using C_derivative
    convert hh.comp 0 ht using 1 <;> simp [Function.comp_def]
  have hl : HasDerivAt (fun h : ℝ ↦ L (T*h)) ((-2+3*H₀^2)*T) 0 := by
    have hh : HasDerivAt L (-2+3*H₀^2) (T*0) := by simpa using L_derivative
    convert hh.comp 0 ht using 1 <;> simp [Function.comp_def]
  have hdisc := ((hl.pow 2).mul (ha.pow 2)).add
    ((hc.const_mul 4).mul ((hc.mul (ha.pow 2)).const_sub (b^2*C 0)))
  have hz : (L (T*0))^2*(A*0)^2+4*C (T*0)*(b^2*C 0-C (T*0)*(A*0)^2)≠0 := by
    simpa [disc] using (disc_pos hb).ne'
  have hroot := hdisc.sqrt hz
  have hnum := (hl.neg.mul ha).add hroot
  have hden := hc.const_mul 2
  have h := hnum.div hden (by simp [C_zero_pos.ne'])
  convert h using 1
  · rfl
  · simp only [Pi.mul_apply,Pi.add_apply,Pi.neg_apply,Pi.pow_apply,Pi.sub_apply,mul_zero,zero_mul,zero_add,add_zero,zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,
      neg_mul,neg_zero]
    have hsq : 4*C 0*(b^2*C 0)=(2*b*C 0)^2 := by ring
    rw [hsq,sqrt_sq (by positivity [C_zero_pos])]
    field_simp [C_zero_pos.ne',hb.ne']
    ring

noncomputable def bothTrial (b A T h : ℝ) : V :=
  let a := A*h
  let t := T*h
  let r := varianceWidth b a t
  WithLp.toLp 2 ![b*H₀-halfOrdExt t*(r-a),a,r,t]

theorem bothTrial_mean (b A T h : ℝ) : mean (bothTrial b A T h)=b*H₀ := by
  unfold mean bothTrial
  simp

theorem bothTrial_join_derivative {b : ℝ} (hb : 0<b) (A T : ℝ) :
    HasDerivAt (fun h ↦ bothTrial b A T h 0)
      (H₀*A/(2*C 0)+b*H₀*T/(4*C 0)) 0 := by
  have ha : HasDerivAt (fun h : ℝ ↦ A*h) A 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul A
  have ht : HasDerivAt (fun h : ℝ ↦ T*h) T 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul T
  have hh : HasDerivAt (fun h : ℝ ↦ halfOrdExt (T*h)) (3*H₀/4*T) 0 := by
    have hh' : HasDerivAt halfOrdExt (3*H₀/4) (T*0) := by simpa [H₀] using halfOrdExt_derivative
    convert hh'.comp 0 ht using 1 <;> simp [H₀,Function.comp_def]
  have hr := variance_direction_derivative hb A T
  have hj := (hh.mul (hr.sub ha)).const_sub (b*H₀)
  convert hj using 1
  · rfl
  · simp only [Pi.sub_apply,mul_zero,sub_zero,halfOrdExt_zero,width_zero hb]
    change H₀*A/(2*C 0)+b*H₀*T/(4*C 0)=
      -(3*H₀/4*T*b+H₀*(-(L 0)*A/(2*C 0)-b*(2-(3/2)*H₀^2)*T/(2*C 0)-A))
    rw [L_zero,C_zero]
    field_simp [show 1-H₀^2≠0 from (sub_pos.mpr H₀_sq_lt).ne']
    ring

theorem bothTrial_feasible {b A T : ℝ} (hb : 0<b) (hA : 0≤A) (hT : 0≤T) :
    ∀ᶠ h : ℝ in 𝓝[>] 0, bothTrial b A T h∈D ∧
      mean (bothTrial b A T h)=b*H₀ ∧ variance (bothTrial b A T h)=b^2*C 0 := by
  have hr := (variance_direction_derivative hb A T).continuousAt
  have hr' := hr.eventually (Ioi_mem_nhds (show 0<varianceWidth b (A*0) (T*0) by simp [width_zero hb,hb]))
  have hc : ContinuousAt (fun h : ℝ ↦ C (T*h)) 0 := by
    have hh : ContinuousAt C (T*0) := by simpa using C_derivative.continuousAt
    exact hh.comp (f:=fun h : ℝ ↦ T*h) (by fun_prop)
  have hc' := hc.eventually (Ioi_mem_nhds (show 0<C (T*0) by simpa using C_zero_pos))
  have hl : ContinuousAt (fun h : ℝ ↦ L (T*h)) 0 := by
    have hh : ContinuousAt L (T*0) := by simpa using L_cont
    exact hh.comp (f:=fun h : ℝ ↦ T*h) (by fun_prop)
  have hdisc : ContinuousAt (fun h : ℝ ↦ disc b (A*h) (T*h)) 0 := by
    unfold disc
    fun_prop
  have hd' := hdisc.eventually (Ioi_mem_nhds (show 0<disc b (A*0) (T*0) by simpa using disc_pos hb))
  have ht : ContinuousAt (fun h : ℝ ↦ T*h) 0 := by fun_prop
  have ht' := ht.eventually (Iio_mem_nhds (show T*0<(1/2:ℝ) by norm_num))
  filter_upwards [self_mem_nhdsWithin,hr'.filter_mono nhdsWithin_le_nhds,
    hc'.filter_mono nhdsWithin_le_nhds,hd'.filter_mono nhdsWithin_le_nhds,ht'.filter_mono nhdsWithin_le_nhds] with h hh hR hC hD hT'
  have hh' : 0<h := hh
  have ha : 0≤A*h := mul_nonneg hA hh'.le
  have ht0 : 0≤T*h := mul_nonneg hT hh'.le
  refine ⟨⟨ha,hR.le,add_pos_of_nonneg_of_pos ha hR,ht0,hT'.le⟩,bothTrial_mean _ _ _ _,?_⟩
  exact varianceWidth_exact hC hD.le _


theorem H₀_sq_lt_two_thirds : H₀^2<2/3 := by
  unfold H₀ UnivariateML.TwoPieceNormal.halfMean
  rw [sq_sqrt (by positivity)]
  apply (div_lt_iff₀ pi_pos).mpr
  linarith [pi_gt_three]

noncomputable def cap := 2*C 0/H₀

theorem cap_gt_H : H₀<cap := by
  unfold cap
  apply (lt_div_iff₀ H₀_pos).mpr
  rw [C_zero]
  nlinarith [H₀_sq_lt_two_thirds]

theorem peak_slope_eq {b : ℝ} (hb : 0<b) :
    HalfStudentNormalComparison.peakSlope b=H₀/b := by
  unfold HalfStudentNormalComparison.peakSlope HalfNormalProfileRate.m H₀ UnivariateML.TwoPieceNormal.halfMean
  rw [sqrt_div (by norm_num : 0≤(2:ℝ))]
  field_simp [hb.ne',(sqrt_pos.mpr pi_pos).ne']

/-- The limiting cap forced by both held moments cannot bind at a
positive unconstrained edge optimum. Thus the existing Poisson profile
uniqueness theorem suffices for this held row as well. -/
theorem positive_profile_inside_cap {b D A S : ℝ} (hb : 0<b)
    (hA : 0≤A) (hS : 0≤S)
    (hp : 0<HalfStudentNormalComparison.peakSlope b*D-A/b-S/(2*A^2)) :
    0<D ∧ A<cap*D := by
  rw [peak_slope_eq hb] at hp
  have hpen : 0≤S/(2*A^2) := by positivity
  have h : A<H₀*D := by
    have hh : 0<(H₀*D-A)/b := by
      ring_nf at hp hpen ⊢
      linarith
    exact sub_pos.mp ((div_pos_iff_of_pos_right hb).mp hh)
  have hd : 0<D := pos_of_mul_pos_right (hA.trans_lt h) H₀_pos.le
  exact ⟨hd,h.trans (mul_lt_mul_of_pos_right cap_gt_H hd)⟩

/-- Given any positive-profile pair, an exact feasible two-moment ray
has the prescribed first-order join and disappearing width. -/
theorem positive_profile_trial {b D A S : ℝ} (hb : 0<b)
    (hA : 0≤A) (hS : 0≤S)
    (hp : 0<HalfStudentNormalComparison.peakSlope b*D-A/b-S/(2*A^2)) :
    ∃ T>0, (∀ᶠ h : ℝ in 𝓝[>] 0,bothTrial b A T h∈HalfStudentNormalConfine.D ∧
      mean (bothTrial b A T h)=b*H₀ ∧ variance (bothTrial b A T h)=b^2*C 0) ∧
      HasDerivAt (fun h ↦ bothTrial b A T h 0) D 0 := by
  obtain ⟨hd,hcap⟩ := positive_profile_inside_cap hb hA hS hp
  let T := 2*(cap*D-A)/b
  have hT : 0<T := by unfold T; positivity [sub_pos.mpr hcap]
  refine ⟨T,hT,bothTrial_feasible hb hA hT.le,?_⟩
  apply (bothTrial_join_derivative hb A T).congr_deriv
  unfold T cap
  field_simp [hb.ne',H₀_pos.ne',C_zero_pos.ne']
  ring

#print axioms positive_profile_trial
#print axioms positive_profile_inside_cap
#print axioms bothTrial_feasible
#print axioms bothTrial_join_derivative
#print axioms variance_direction_derivative
end Asymptotics.HalfStudentHeldTrials
end
