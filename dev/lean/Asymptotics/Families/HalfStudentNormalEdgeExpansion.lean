module
public import Asymptotics.Families.HalfStudentNormalHeldRate

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalEdgeExpansion
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate
open TwoPieceStudentRegular (V kernel)
open Twopiece2HalfJoint (studentLoss studentLoss_nonneg)

theorem loss_error {t z : ℝ} (ht : 0≤t) :
    |studentLoss t z-z^2/2|≤t*(z^2+z^4)/2 := by
  have hi := loss_difference ht (u:=z) (v:=0) (by simpa using sq_nonneg _)
  have hl := loss_difference_lower ht (u:=z) (v:=0) (by simpa using sq_nonneg _)
  rw [Twopiece2HalfJoint.studentLoss_zero,sub_zero,zero_pow (by norm_num : (2:ℕ)≠0),sub_zero] at hi hl
  have hlow : z^2/2-t*z^4/2≤z^2/(2*(1+t*z^2)) := by
    apply (le_div_iff₀ (by positivity : 0<2*(1+t*z^2))).mpr
    nlinarith [show 0≤t^2*z^6 by positivity]
  rw [abs_le]
  constructor
  · linarith [show 0≤t*z^2 by positivity]
  · linarith [show 0≤t*z^4 by positivity]

theorem normal_gain_error {t d r x : ℝ} (ht : 0≤t) (hd : 0≤d) (hr : 0<r) (hx : 0≤x) :
    |studentLoss t (x/r)-studentLoss t (max (x-d) 0/r)-d*x/r^2|≤
      d^2/(2*r^2)+t*d*(x/r^2+x^3/r^4) := by
  let u := x/r
  let z := max (x-d) 0/r
  have hz : 0≤z := div_nonneg (le_max_right _ _) hr.le
  have hzu : z≤u := div_le_div_of_nonneg_right (max_le (by linarith) hx) hr.le
  have hsq : z^2≤u^2 := pow_le_pow_left₀ hz hzu 2
  have hL := loss_difference_lower ht hsq
  have hU := loss_difference ht hsq
  have hlo : d*x/r^2-d^2/(2*r^2)≤(u^2-z^2)/2 := by
    have hh : 2*d*x-d^2≤x^2-max (x-d) 0^2 := by
      by_cases h : d≤x
      · rw [max_eq_left (sub_nonneg.mpr h)]
        ring_nf
        rfl
      · rw [max_eq_right (sub_nonpos.mpr (le_of_not_ge h))]
        nlinarith [sq_nonneg (x-d)]
    unfold u z
    rw [div_pow,div_pow,← sub_div]
    have h := div_le_div_of_nonneg_right hh (sq_nonneg r)
    ring_nf at h ⊢
    linarith
  have hhi : (u^2-z^2)/2≤d*x/r^2 := by
    have hh : x^2-max (x-d) 0^2≤2*d*x := by
      by_cases h : d≤x
      · rw [max_eq_left (sub_nonneg.mpr h)]
        nlinarith [sq_nonneg d]
      · rw [max_eq_right (sub_nonpos.mpr (le_of_not_ge h))]
        nlinarith [mul_nonneg hx (sub_nonneg.mpr (le_of_not_ge h))]
    unfold u z
    rw [div_pow,div_pow,← sub_div]
    have h := div_le_div_of_nonneg_right hh (sq_nonneg r)
    ring_nf at h ⊢
    linarith
  have hlow : (u^2-z^2)/2-t*u^2*(u^2-z^2)/2≤(u^2-z^2)/(2*(1+t*u^2)) := by
    apply (le_div_iff₀ (by positivity : 0<2*(1+t*u^2))).mpr
    nlinarith [mul_nonneg (show 0≤t^2*u^4 by positivity) (sub_nonneg.mpr hsq)]
  have hh := mul_le_mul_of_nonneg_left hhi (show 0≤t*u^2 by positivity)
  have hE : t*u^2*(u^2-z^2)/2≤t*d*x^3/r^4 := by
    unfold u at hh ⊢
    ring_nf at hh ⊢
    exact hh
  have hU' : (1+t)*(u^2-z^2)/2≤d*x/r^2+t*d*x/r^2 := by
    have h := mul_le_mul_of_nonneg_left hhi (show 0≤1+t by positivity)
    ring_nf at h ⊢
    exact h
  change |studentLoss t u-studentLoss t z-d*x/r^2|≤_
  rw [abs_le]
  constructor
  · have h := hlow.trans hL
    have hp : 0≤t*d*(x/r^2) := by positivity
    ring_nf at h hE hlo hp ⊢
    linarith
  · have h := hU.trans hU'
    have hp : 0≤t*d*(x^3/r^4) := by positivity
    have hp2 : 0≤d^2/(2*r^2) := by positivity
    ring_nf at h hp hp2 ⊢
    linarith

theorem log_width_error {a r : ℝ} (ha : 0≤a) (hr : 0<r) :
    |log (1+a/r)-a/r|≤(a/r)^2 := by
  have hx : 0≤a/r := div_nonneg ha hr.le
  have hl := log_lower hx
  have hu := log_le_sub_one_of_pos (show 0<1+a/r by positivity)
  have hh : a/r-(a/r)^2≤(a/r)/(1+a/r) := by
    apply (le_div_iff₀ (by positivity : 0<1+a/r)).mpr
    nlinarith [pow_nonneg hx 3]
  rw [abs_le]
  constructor <;> linarith

theorem loss_tail {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    log (1+z^2/2)≤studentLoss t z := by
  have h := Face.StudentT.kernel_tail_upper z ht
  have he : studentLoss t z=(1+t)*z^2*Binet.logQuot (t*z^2)/2 := by
    unfold studentLoss
    by_cases h : t=0
    · simp [h,Binet.logQuot_zero]
    · by_cases hz : z=0
      · simp [hz]
      · rw [ite_eq_right h,Binet.logQuot_formula (mul_ne_zero h (pow_ne_zero _ hz))]
        field_simp [h,hz]
  rw [he]
  linarith

/-- Maximizer of the limiting width/inverse-df quadratic on the
closed normal-side cone, and a global quantitative separation. -/
theorem cone_argmax (X Y U T : ℝ) (hT : 0≤T) :
    let T₀ := (2/3)*max 0 (Y+2*X)
    let U₀ := 2*(X+T₀)
    (U₀*X+T₀*Y-U₀^2/4+U₀*T₀-7*T₀^2/4) -
      (U*X+T*Y-U^2/4+U*T-7*T^2/4) ≥
        ((U-U₀)^2+(T-T₀)^2)/16 := by
  dsimp
  by_cases h : 0≤Y+2*X
  · rw [max_eq_right h]
    nlinarith [sq_nonneg (U-2*(X+(2/3)* (Y+2*X))-2*(T-(2/3)*(Y+2*X))),
      sq_nonneg (U-2*(X+(2/3)*(Y+2*X))-3*(T-(2/3)*(Y+2*X))),
      sq_nonneg (T-(2/3)*(Y+2*X))]
  · rw [max_eq_left (le_of_not_ge h)]
    nlinarith [mul_nonpos_of_nonneg_of_nonpos hT (le_of_not_ge h),
      sq_nonneg (U-2*X-2*T),sq_nonneg (U-2*X-3*T),sq_nonneg T]

/-- The profile width at a fixed mode really is the unique minimizer
of the limiting crossing penalty, including its zero endpoint. -/
theorem profile_width_gap {b A A₀ S : ℝ} (hb : 0<b) (hA : 0<A)
    (hA₀ : 0≤A₀) (hS : A₀^3=b*S) :
    A/b+S/(2*A^2)-3*A₀/(2*b) ≥ (A-A₀)^2/(b*A) := by
  apply (sub_nonneg.mp ?_)
  have he : A/b+S/(2*A^2)-3*A₀/(2*b)-(A-A₀)^2/(b*A)=
      A₀*(A-A₀)^2/(2*b*A^2) := by
    field_simp [hb.ne',hA.ne']
    nlinarith
  rw [he]
  positivity

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def crossSquare {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  ∑ i∈Finset.range n,(max (q 0-s.obs i ω) 0/q 1)^2

noncomputable def crossFourth {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  ∑ i∈Finset.range n,(max (q 0-s.obs i ω) 0/q 1)^4

theorem crossed_ratios_bounded {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) {q : V}
    (hq : q∈D) {C : ℝ} (hC : crossSum s n ω q≤C) :
    crossSquare s n ω q≤2*(1+2*(exp C-1))*C ∧
    crossFourth s n ω q≤2*(exp C-1)*crossSquare s n ω q := by
  have hC0 : 0≤C := (cross_nonneg s n ω hq).trans hC
  have ht : q 3∈Icc (0:ℝ) 1 := ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩
  let z (i : ℕ) := max (q 0-s.obs i ω) 0/q 1
  have hZ (i : ℕ) (hi : i∈Finset.range n) : (z i)^2≤2*(exp C-1) := by
    have hsum : studentLoss (q 3) (z i)≤crossSum s n ω q := by
      unfold crossSum
      exact Finset.single_le_sum (f:=fun j ↦ studentLoss (q 3) (z j)) (fun j _ ↦ studentLoss_nonneg ht.1 _) hi
    have h := exp_le_exp.mpr ((loss_tail ht (z i)).trans (hsum.trans hC))
    rw [exp_log (by positivity)] at h
    linarith
  have hsum (i : ℕ) (hi : i∈Finset.range n) :
      (z i)^2≤2*(1+2*(exp C-1))*studentLoss (q 3) (z i) := by
    have h := loss_difference_lower ht.1 (u:=z i) (v:=0) (by simpa using sq_nonneg _)
    simp only [zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,Twopiece2HalfJoint.studentLoss_zero] at h
    have ht0 := ht.1
    have hh := (div_le_iff₀ (by positivity : 0<2*(1+q 3*(z i)^2))).mp h
    have hbound : 2*(1+q 3*(z i)^2)≤2*(1+2*(exp C-1)) := by
      linarith [mul_le_mul ht.2 (hZ i hi) (sq_nonneg _) (by norm_num : (0:ℝ)≤1)]
    exact hh.trans (mul_le_mul_of_nonneg_left hbound (studentLoss_nonneg ht.1 _)) |>.trans_eq (mul_comm _ _)
  constructor
  · have h := Finset.sum_le_sum (s:=Finset.range n) hsum
    rw [← Finset.mul_sum] at h
    exact h.trans (mul_le_mul_of_nonneg_left hC (by linarith [exp_nonneg C,one_le_exp_iff.mpr hC0]))
  · have h := Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ by
        have hh := mul_le_mul_of_nonneg_right (hZ i hi) (sq_nonneg (z i))
        calc
          (z i)^4=(z i)^2*(z i)^2 := by ring
          _ ≤ 2*(exp C-1)*(z i)^2 := hh)
    rwa [← Finset.mul_sum] at h

/-- Deterministic finite-window edge expansion, including the crossing penalty. -/
theorem edge_error {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    {q : V} (hq : q∈D) (hd : 0≤q 0) (hr : 0<q 2)
    (hx : ∀ i,0≤s.obs i ω) :
    |edgeContrast s n ω q -
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*(∑ i∈Finset.range n,s.obs i ω)
        -crossSquare s n ω q/2)| ≤
      (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))+
      q 3*q 0*(∑ i∈Finset.range n,(s.obs i ω/(q 2)^2+(s.obs i ω)^3/(q 2)^4))+
      q 3*(crossSquare s n ω q+crossFourth s n ω q)/2 := by
  have h (i : ℕ) :
      |(-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
          studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
          studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1))-
        (-(q 1/q 2)+q 0*s.obs i ω/(q 2)^2-
          (max (q 0-s.obs i ω) 0/q 1)^2/2)| ≤
      (q 1/q 2)^2+(q 0)^2/(2*(q 2)^2)+
        q 3*q 0*(s.obs i ω/(q 2)^2+(s.obs i ω)^3/(q 2)^4)+
        q 3*((max (q 0-s.obs i ω) 0/q 1)^2+
          (max (q 0-s.obs i ω) 0/q 1)^4)/2 := by
    have h₁ := log_width_error hq.1 hr
    have h₂ := normal_gain_error hq.2.2.2.1 hd hr (hx i)
    have h₃ := loss_error (z:=max (q 0-s.obs i ω) 0/q 1) hq.2.2.2.1
    rw [abs_le] at h₁ h₂ h₃ ⊢
    constructor <;> linarith [h₁.1,h₁.2,h₂.1,h₂.2,h₃.1,h₃.2]
  have hh := (Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦
      (-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
          studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
          studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1))-
        (-(q 1/q 2)+q 0*s.obs i ω/(q 2)^2-
          (max (q 0-s.obs i ω) 0/q 1)^2/2))).trans
        (Finset.sum_le_sum fun i _ ↦ h i)
  unfold edgeContrast crossSquare crossFourth
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,smul_eq_mul,Finset.sum_neg_distrib,
    ← Finset.mul_sum,← Finset.sum_div] at hh
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.mul_sum,← Finset.sum_div]
  convert hh using 2 <;> ring

end Sample
#print axioms profile_width_gap
#print axioms cone_argmax
#print axioms edge_error
#print axioms normal_gain_error
#print axioms crossed_ratios_bounded
end Asymptotics.HalfStudentNormalEdgeExpansion
end
