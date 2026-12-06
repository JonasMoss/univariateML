module

public import Asymptotics.Families.NIGBoundaryNormalSeam
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology
open Asymptotics.NIGBoundaryNormalSeam
namespace Asymptotics.NIGContinuationNormalWindow

/-- The elementary denominators are uniformly separated on a window
whose maximal standardized observation times the skew coordinate is small. -/
theorem denominator_window {a b x : ℝ} (hb : 0≤b) (ha : |a*x|≤1/2) :
    1/4≤D a b x ∧ 1≤sqrt (D a b x)+1+a*x := by
  have hax := (abs_le.mp ha).1
  have h1 : 1/2≤1+a*x := by linarith
  have hD : 1/4≤D a b x := by
    unfold D
    nlinarith only [sq_nonneg (1+a*x-1/2),
      mul_nonneg hb (sq_nonneg x),mul_nonneg (show 0≤1+a*x-1/2 by linarith) (show 0≤1+a*x+1/2 by linarith)]
  have hs : 1/2≤sqrt (D a b x) := by
    apply (sq_le_sq₀ (by norm_num) (sqrt_nonneg _)).mp
    rw [sq_sqrt (by linarith)]
    linarith
  exact ⟨hD,by linarith⟩

/-- A fixed ordinary parameter neighborhood has no uniform denominator
bound over positive B, even at a fixed sufficiently large observation.
This rules out bounding the elementary seam simply by a positive
constant independent of all observations and feasible shapes. -/
theorem ordinary_ball_pole {x ε M : ℝ} (hx : x≠0)
    (hε : |x⁻¹|<ε) (hM : 0<M) :
    ∃ a b : ℝ, |a|<ε ∧ 0<b ∧ b<ε ∧
      M<(sqrt (D a b x)+1+a*x)⁻¹ := by
  let a := -x⁻¹
  have he : 1+a*x=0 := by unfold a; field_simp <;> norm_num
  have hε0 : 0<ε := (abs_nonneg _).trans_lt hε
  let b := min (ε/2) (1/(4*M^2*x^2))
  have hb : 0<b := lt_min (by positivity) (by positivity)
  have hbε : b<ε := (min_le_left _ _).trans_lt (half_lt_self hε0)
  refine ⟨a,b,by simpa [a] using hε,hb,hbε,?_⟩
  have hD : D a b x=b*x^2 := by unfold D; rw [he,zero_pow (by decide : 2≠0),zero_add]
  have hroot : sqrt (D a b x)≤1/(2*M) := by
    apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
    rw [sq_sqrt (by positivity [D_pos (a:=a) (x:=x) hb]),hD]
    have h := mul_le_mul_of_nonneg_right (min_le_right (ε/2) (1/(4*M^2*x^2))) (sq_nonneg x)
    convert h using 1
    field_simp
    ring
  have hpos := D_pos (a:=a) (x:=x) hb
  rw [show sqrt (D a b x)+1+a*x=sqrt (D a b x) by linarith]
  have hd : 0<sqrt (D a b x) := sqrt_pos.mpr hpos
  have h := inv_anti₀ hd hroot
  have h2 : (1/(2*M))⁻¹=2*M := by rw [one_div,inv_inv]
  rw [h2] at h
  linarith

/-- On the actual held-slice small-root chart the skew coordinate is
O(B). Unlike the all-free triangle, D stays separated uniformly in x. -/
theorem held_D_lower {a b x K : ℝ} (hb : 0<b) (hK : 0≤K)
    (ha : |a|≤K*b) :
    1/(1+K^2*b)≤D a b x := by
  have ht : 0<a^2+b := by positivity
  have hD : b/(a^2+b)≤D a b x := by
    apply (div_le_iff₀ ht).mpr
    unfold D
    nlinarith only [sq_nonneg ((a^2+b)*x+a)]
  have ha2 : a^2≤K^2*b^2 := by
    rw [←sq_abs a,←mul_pow]
    exact pow_le_pow_left₀ (abs_nonneg a) ha 2
  apply le_trans _ hD
  apply (div_le_div_iff₀ (by positivity) ht).mpr
  nlinarith

/-- The held-location exact relation forces A=O(B) in a small
neighborhood; this is the required bound without selecting a quadratic
root or dividing by the center displacement. -/
theorem held_A_bound {a b s D₀ K : ℝ} (hb : 0<b) (hs : 0<s)
    (hK : 0≤K) (hD : |D₀|≤K) (ha : K*|a|≤s/2)
    (he : D₀*(a^2+b)=s*a) :
    |a|≤(2*K/s)*b := by
  have H := congrArg abs he
  rw [abs_mul,abs_of_nonneg (add_nonneg (sq_nonneg a) hb.le),
    abs_mul,abs_of_pos hs] at H
  have H₁ := mul_le_mul_of_nonneg_right hD (add_nonneg (sq_nonneg a) hb.le)
  have H₂ := mul_le_mul_of_nonneg_right ha (abs_nonneg a)
  rw [←sq_abs a] at H₁ H
  rw [show 2*K/s*b=(2*K*b)/s by ring]
  apply (le_div_iff₀ hs).mpr
  nlinarith only [H,H₁,H₂]

/-- The second elementary denominator is also uniformly positive on
the small held-slice chart, because A²/B tends to zero. -/
theorem held_denominator_lower {a b x : ℝ} (hb : 0<b) (ha : a^2≤3*b) :
    1/2≤sqrt (D a b x)+1+a*x := by
  by_cases hx : 0≤ -(1/2+a*x)
  · have hD : (-(1/2+a*x))^2≤D a b x := by
      unfold D
      have h : 0≤b*x^2+a*x+3/4 := by
        by_contra! hn
        have hs := sq_nonneg (2*b*x+a)
        have hn' := mul_pos hb (neg_pos.mpr hn)
        nlinarith only [hs,ha,hn']
      nlinarith
    have H := (sq_le_sq₀ hx (sqrt_nonneg _)).mp
      (by rw [sq_sqrt (D_pos hb).le]; exact hD)
    linarith
  · linarith [sqrt_nonneg (D a b x)]

#print axioms held_denominator_lower
#print axioms held_D_lower
#print axioms held_A_bound
#print axioms denominator_window
#print axioms ordinary_ball_pole
end Asymptotics.NIGContinuationNormalWindow
end
