module
public import Asymptotics.Families.HalfStudentNormalHeldGeometry

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfStudentSignedEdge
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalHeldRate HalfStudentNormalEdgeExpansion
open TwoPieceStudentRegular (V)
open Twopiece2HalfJoint (studentLoss)

/-- The outward join displacement needs a different survivor estimate
from the inward displacement: its standardized residuals increase,
rather than decrease. -/
theorem outward_gain_error {t d r x : ℝ} (ht : 0≤t) (hd : d≤0) (hr : 0<r) (hx : 0≤x) :
    |studentLoss t (x/r)-studentLoss t (max (x-d) 0/r)-d*x/r^2|
      ≤d^2/(2*r^2)+ t*((x-d)^2-x^2)/(2*r^2)*(1+((x-d)/r)^2) := by
  let u := (x-d)/r
  let v := x/r
  have huv : v^2≤u^2 := pow_le_pow_left₀ (div_nonneg hx hr.le)
    (div_le_div_of_nonneg_right (by linarith) hr.le) 2
  have hU := loss_difference ht huv
  have hL := loss_difference_lower ht huv
  rw [max_eq_left (by linarith : 0≤x-d)]
  have hlow : (u^2-v^2)/2-t*u^2*(u^2-v^2)/2≤(u^2-v^2)/(2*(1+t*u^2)) := by
    apply (le_div_iff₀ (by positivity : 0<2*(1+t*u^2))).mpr
    nlinarith [mul_nonneg (show 0≤t^2*u^4 by positivity) (sub_nonneg.mpr huv)]
  have hEq : (u^2-v^2)/2= -d*x/r^2+d^2/(2*r^2) := by unfold u v; ring
  have hE : t*((x-d)^2-x^2)/(2*r^2)*(1+((x-d)/r)^2)=t*(u^2-v^2)/2*(1+u^2) := by
    unfold u v; ring
  rw [hE]
  change |studentLoss t v-studentLoss t u-d*x/r^2|≤_
  rw [abs_le]
  have hnon : 0≤t*(u^2-v^2)/2 := by positivity [sub_nonneg.mpr huv]
  have hn2 : 0≤t*(u^2-v^2)/2*u^2 := by positivity
  constructor
  · ring_nf at hU hEq hn2 ⊢
    linarith only [hU,hEq,hn2]
  · have hh := hlow.trans hL
    have hp : 0≤d^2/(2*r^2) := by positivity
    ring_nf at hh hEq hnon hp ⊢
    linarith only [hh,hEq,hnon,hp]

/-- A single two-sided bound: on bounded local windows the cubic
survivor envelope is valid at either sign of the join displacement. -/
theorem signed_gain_error {t d r x : ℝ} (ht : 0≤t) (hr : 0<r) (hx : 0≤x) :
    |studentLoss t (x/r)-studentLoss t (max (x-d) 0/r)-d*x/r^2|
      ≤d^2/(2*r^2)+ t*|d| *(x+|d|)/r^2*(1+((x+|d|)/r)^2) := by
  by_cases hd : 0≤d
  · have h := normal_gain_error ht hd hr hx
    rw [abs_of_nonneg hd]
    have h1 : x/r^2+x^3/r^4≤(x+d)/r^2*(1+((x+d)/r)^2) := by
      have hh : x≤x+d := by linarith
      have h2 : x^3≤(x+d)^3 := pow_le_pow_left₀ hx hh 3
      calc
        _ ≤ (x+d)/r^2+(x+d)^3/r^4 := add_le_add
          (div_le_div_of_nonneg_right hh (sq_nonneg r))
          (div_le_div_of_nonneg_right h2 (by positivity))
        _ = _ := by ring
    exact h.trans (by
      have hn := mul_le_mul_of_nonneg_left h1 (mul_nonneg ht hd)
      ring_nf at hn ⊢
      linarith)
  · have hd' := le_of_not_ge hd
    have h := outward_gain_error ht hd' hr hx
    rw [abs_of_nonpos hd']
    have hh : ((x-d)^2-x^2)/2≤(-d)*(x+ -d) := by nlinarith
    have h1 := div_le_div_of_nonneg_right hh (sq_nonneg r)
    have h2 := mul_le_mul_of_nonneg_left h1 ht
    have h3 := mul_le_mul_of_nonneg_right h2 (show 0≤1+((x+ -d)/r)^2 by positivity)
    apply h.trans
    have hE : t*((x-d)^2-x^2)/(2*r^2)*(1+((x-d)/r)^2)=
        t*(((x-d)^2-x^2)/2/r^2)*(1+((x+ -d)/r)^2) := by ring
    rw [hE]
    convert add_le_add_left h3 (d^2/(2*r^2)) using 1 <;> ring

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem signed_edge_error {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    {q : V} (hq : q∈D) (hr : 0<q 2)
    (hx : ∀ i,0≤s.obs i ω) :
    |edgeContrast s n ω q -
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*(∑ i∈Finset.range n,s.obs i ω)
        -crossSquare s n ω q/2)| ≤
      (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))+
      q 3*|q 0| *(∑ i∈Finset.range n,(s.obs i ω+|q 0|)/(q 2)^2*
        (1+((s.obs i ω+|q 0|)/q 2)^2))+
      q 3*(crossSquare s n ω q+crossFourth s n ω q)/2 := by
  have h (i : ℕ) :
      |(-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
          studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
          studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1))-
        (-(q 1/q 2)+q 0*s.obs i ω/(q 2)^2-
          (max (q 0-s.obs i ω) 0/q 1)^2/2)| ≤
      (q 1/q 2)^2+(q 0)^2/(2*(q 2)^2)+
        q 3*|q 0| *((s.obs i ω+|q 0|)/(q 2)^2*(1+((s.obs i ω+|q 0|)/q 2)^2))+
        q 3*((max (q 0-s.obs i ω) 0/q 1)^2+
          (max (q 0-s.obs i ω) 0/q 1)^4)/2 := by
    have h₁ := log_width_error hq.1 hr
    have h₂ := signed_gain_error hq.2.2.2.1 (d:=q 0) hr (hx i)
    have h₃ := loss_error (z:=max (q 0-s.obs i ω) 0/q 1) hq.2.2.2.1
    have h₂' : |studentLoss (q 3) (s.obs i ω/q 2)-studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-q 0*s.obs i ω/(q 2)^2| ≤ (q 0)^2/(2*(q 2)^2)+q 3*|q 0| *((s.obs i ω+|q 0|)/(q 2)^2*(1+((s.obs i ω+|q 0|)/q 2)^2)) := by
      convert h₂ using 1 <;> ring
    rw [abs_le] at h₁ h₃ h₂' ⊢
    constructor <;> linarith [h₁.1,h₁.2,h₂'.1,h₂'.2,h₃.1,h₃.2]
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
#print axioms signed_gain_error
#print axioms signed_edge_error
end Asymptotics.HalfStudentSignedEdge
end
