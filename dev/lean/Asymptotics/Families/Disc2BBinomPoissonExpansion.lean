module

public import Asymptotics.Families.BetaBinomialPoissonCone
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real MeasureTheory
namespace Asymptotics.Disc2BBinomPoissonExpansion
open BetaBinomialPoissonEffective

noncomputable def X (m d s j : ℝ) := (d+(m+1)*s)*j-s*j^2
noncomputable def Y (m d s j : ℝ) := m*(d+(m+1)*s)-m*s*(j+1)

theorem log_remainder {x : ℝ} (hx : |x|≤1/2) :
    |log (1+x)-x+x^2/2|≤2*|x|^3 := by
  have ht : |-x|<1 := by rw [abs_neg]; linarith
  have h := Real.abs_log_sub_add_sum_range_le ht 2
  norm_num [Finset.sum_range_succ] at h
  have he : -(x)+x^2/2+log (1+x)=log (1+x)-x+x^2/2 := by ring
  rw [he] at h
  apply h.trans
  apply (div_le_iff₀ (by linarith : 0<1-|x|)).mpr
  have hh := mul_le_mul_of_nonneg_left hx (show 0≤|x|^3 by positivity)
  nlinarith

/-- Normalized adjacent mass ratios have a direct second-order expansion
in the *effective* coordinates (not the two canceling reciprocal labels).
The remainder is deterministic and cubic on the displayed count collar.
The zero-cell log normalization is not included. -/
theorem ratio_log_expansion {m d s j : ℝ} (hm : 0<m)
    (hx : |X m d s j|≤1/2) (hy : |Y m d s j|≤1/2) :
    |log (chartRatio m d s j)-log m-
      (d*quadraticScoreDifference m j+s*cubicScoreDifference m j)
      +(X m d s j)^2/2-(Y m d s j)^2/2| ≤
      2*|X m d s j|^3+2*|Y m d s j|^3 := by
  let u := X m d s j
  let v := Y m d s j
  have hu : 0<1+u := by linarith [(abs_le.mp hx).1]
  have hv : 0<1+v := by linarith [(abs_le.mp hy).1]
  have he : chartRatio m d s j=m*(1+u)/(1+v) := by
    unfold chartRatio u v X Y
    congr 1 <;> ring
  have hlin : d*quadraticScoreDifference m j+s*cubicScoreDifference m j=u-v := by
    unfold quadraticScoreDifference cubicScoreDifference u v X Y
    ring
  rw [he,log_div (mul_ne_zero hm.ne' hu.ne') hv.ne',log_mul hm.ne' hu.ne',hlin]
  have he' : log m+log (1+u)-log (1+v)-log m-(u-v)+u^2/2-v^2/2 =
      (log (1+u)-u+u^2/2)-(log (1+v)-v+v^2/2) := by ring
  change |log m+log (1+u)-log (1+v)-log m-(u-v)+u^2/2-v^2/2|≤_
  rw [he']
  exact (abs_sub _ _).trans (add_le_add (log_remainder hx) (log_remainder hy))

/-- Uniform tail ratio on the whole finite support. In a sufficiently
small reciprocal-size/shape collar the beta-binomial tail is geometric
beyond a fixed cell, even along cancelling shape paths. -/
theorem tail_ratio {m u k j M : ℝ} (hm : 0<m) (hmM : m≤M)
    (hu : 0≤u) (hk : 0≤k) (hj : 0≤j) (hkj : k*j≤1)
    (hsmall : m*k*(1+u)≤1/2)
    (huM : 8*M*u≤1) (hjM : 8*M≤j+1) :
    scaledRatio m u k j/(j+1)≤1/2 := by
  have hM : 0<M := hm.trans_le hmM
  have hden : 1/2≤denominator m u k j := by
    unfold denominator
    have h := mul_le_mul_of_nonneg_left hkj (show 0≤m*u by positivity)
    nlinarith only [h,hsmall]
  have hd : 0<denominator m u k j := by linarith
  have hN : 0≤m*(1-k*j)*(1+u*j) := by
    exact mul_nonneg (mul_nonneg hm.le (sub_nonneg.mpr hkj)) (by positivity)
  have hnum : m*(1-k*j)*(1+u*j)≤m*(1+u*j) := by
    have h := mul_le_mul_of_nonneg_right (show 1-k*j≤1 by nlinarith)
      (show 0≤m*(1+u*j) by positivity)
    nlinarith only [h]
  have hratio : scaledRatio m u k j≤2*m*(1+u*j) := by
    change m*(1-k*j)*(1+u*j)/denominator m u k j≤_
    apply (div_le_iff₀ hd).mpr
    have h := mul_le_mul_of_nonneg_left hden (show 0≤2*m*(1+u*j) by positivity)
    nlinarith only [h,hnum]
  have h1 : 2*m/(j+1)≤1/4 := by
    apply (div_le_iff₀ (by positivity : 0<j+1)).mpr
    linarith
  have h2 : 2*m*u*j/(j+1)≤1/4 := by
    apply (div_le_iff₀ (by positivity : 0<j+1)).mpr
    have h : 2*m*u≤1/4 := by
      have H := mul_le_mul_of_nonneg_right hmM hu
      nlinarith
    have H := mul_le_mul_of_nonneg_right h hj
    linarith
  calc
    _ ≤ 2*m*(1+u*j)/(j+1) := div_le_div_of_nonneg_right hratio (by positivity)
    _ = 2*m/(j+1)+2*m*u*j/(j+1) := by ring
    _ ≤ _ := by linarith

/-- Actual beta-binomial integer-size ratio in the reciprocal chart. -/
theorem physical_ratio {N j : ℕ} (hj : j<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    let m := (N:ℝ)*a/(a+b)
    scaledRatio m a⁻¹ (N:ℝ)⁻¹ j =
      ((j:ℝ)+1)*(UnivariateML.Discrete4BBinom.mass N (j+1) a b/
        UnivariateML.Discrete4BBinom.mass N j a b) := by
  let m := (N:ℝ)*a/(a+b)
  have hN : 0<(N:ℝ) := by exact_mod_cast (show 0<N by omega)
  have hm : 0<m := by unfold m; positivity
  dsimp only
  rw [← ratio_eq hm (inv_pos.mpr ha) (inv_pos.mpr hN),inv_inv,inv_inv]
  have he : a*((N:ℝ)/m-1)=b := by unfold m; field_simp; ring
  rw [he,← BetaBinomialGrowingRecovery.ratio_eq_mass hj ha hb]

/-- Geometric cell envelope, in actual integer-size beta-binomial mass.
All constants are uniform in finite size. -/
theorem physical_tail {N J h : ℕ} {a b M : ℝ} (ha : 0<a) (hb : 0<b) (hN : 0<N)
    (hmM : (N:ℝ)*a/(a+b)≤M)
    (hsmall : ((N:ℝ)*a/(a+b))*(N:ℝ)⁻¹*(1+a⁻¹)≤1/2)
    (huM : 8*M*a⁻¹≤1) (hJM : 8*M≤(J:ℝ)+1) (hj : J+h≤N) :
    UnivariateML.Discrete4BBinom.mass N (J+h) a b≤(1/2:ℝ)^h := by
  let mass := fun k ↦ UnivariateML.Discrete4BBinom.mass N k a b
  let m := (N:ℝ)*a/(a+b)
  have hm : 0<m := by unfold m; positivity
  have hn : 0<(N:ℝ) := by exact_mod_cast hN
  induction h with
  | zero =>
    simp only [Nat.add_zero,pow_zero]
    rw [← BetaBinomialAtoms.law_mass N a b ha hb J]
    exact measureReal_le_one
  | succ h ih =>
    have hj' : J+h<N := by omega
    have hder := tail_ratio (m:=m) (u:=a⁻¹) (k:=(N:ℝ)⁻¹) (j:=(J+h:ℕ))
      hm hmM (by positivity) (by positivity) (by positivity)
      (by rw [inv_mul_eq_div]; exact (div_le_one hn).mpr (by exact_mod_cast hj'.le))
      hsmall huM (by push_cast; linarith [Nat.cast_nonneg (α:=ℝ) h])
    rw [physical_ratio hj' ha hb] at hder
    have he : ((J+h:ℕ):ℝ)+1≠0 := by positivity
    have hratio : mass (J+h+1)/mass (J+h)≤1/2 := by
      change (((J+h:ℕ):ℝ)+1)*(mass (J+h+1)/mass (J+h))/(((J+h:ℕ):ℝ)+1)≤1/2 at hder
      rw [mul_comm, mul_div_cancel_right₀ _ he] at hder
      exact hder
    have hp : 0<mass (J+h) := UnivariateML.Discrete4BBinom.mass_pos hj'.le ha hb
    have hstep := (div_le_iff₀ hp).mp hratio
    have hbound := mul_le_mul_of_nonneg_left (ih (by omega)) (by norm_num : 0≤(1/2:ℝ))
    rw [pow_succ]
    change mass (J+h+1)≤_
    linarith

#print axioms physical_tail
#print axioms tail_ratio
#print axioms ratio_log_expansion
end Asymptotics.Disc2BBinomPoissonExpansion
end
