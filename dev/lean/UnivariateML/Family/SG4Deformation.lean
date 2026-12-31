module

public import UnivariateML.Family.SG4TwoLevel
public import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-! # The six-observation SGED deformation

## Deviations
The starting witness, the high-shape exclusion, and the half power-mean bound are formalized. The
crossing is proved by the second clause of `AF3GEDCriterion.allFree_criterion`,
as a supremum of improving deformations at which a finite fit attains the
uniform height.
-/

@[expose] public section

open Real Set

namespace UnivariateML.SG4Deformation

open SG4Chart SG4TwoLevel
open SG4HeldSdSkew (count)

noncomputable section

def sample (a : ℝ) (i : Fin 6) : ℝ :=
  if i = 0 then 0 else if i.val ≤ 2 then (1-a)/2 else if i.val ≤ 4 then (1+a)/2 else 1

private theorem gamma_tangent {t : ℝ} (ht : 0 < t) :
    -eulerMascheroniConstant*t ≤ log (normalizer t) := by
  have hd : HasDerivAt (log ∘ Gamma) (-eulerMascheroniConstant) 1 := by
    have h := (hasDerivAt_log (x := Gamma 1) (by simp [Gamma_one])).comp 1 hasDerivAt_Gamma_one
    simpa only [Gamma_one,inv_one,one_mul] using h
  have h := convexOn_log_Gamma.le_slope_of_hasDerivAt
    (show (1 : ℝ) ∈ Ioi 0 by norm_num) (show 1+t ∈ Ioi (0 : ℝ) by simp; positivity)
    (lt_add_of_pos_right 1 ht) hd
  rw [slope_fun_def_field] at h
  simp only [Function.comp_def,Gamma_one,log_one,sub_zero,add_sub_cancel_left] at h
  exact (le_div_iff₀ ht).mp h

private theorem smaller_count {a : ℝ} (ha : a ∈ Ico (0 : ℝ) 1) :
    min (count (sample a) 0) (count (sample a) 1) = 1 := by
  classical
  have h0 : (Finset.univ.filter fun i ↦ sample a i = 0) = {(0 : Fin 6)} := by
    ext i
    fin_cases i <;> norm_num [sample] <;> linarith [ha.1,ha.2]
  have hz : count (sample a) 0 = 1 := by simp only [count,h0,Finset.card_singleton,Nat.cast_one]
  have h1 : 1 ≤ (Finset.univ.filter fun i ↦ sample a i = 1).card :=
    Finset.card_pos.mpr ⟨5,Finset.mem_filter.mpr ⟨Finset.mem_univ _,by norm_num [sample]⟩⟩
  have h' : 1 ≤ count (sample a) 1 := by
    unfold count
    exact_mod_cast h1
  rw [hz,min_eq_left h']

/-- The deformation starts above the unit uniform height, at an
interior join with unit shape and symmetric skew. -/
theorem initial_witness :
    (1/2,1/3,1,0) ∈ finite ∧ 1 < value (sample 0) (1/2,1/3,1,0) := by
  constructor
  · norm_num [finite]
  · have h : value (sample 0) (1/2,1/3,1,0) = (3:ℝ)^6 * exp (-6) := by
      norm_num [value,likelihood,normalizer,ratio,sample,Fin.sum_univ_succ]
    rw [h,show exp (-6) = exp (-1)^6 by rw [← exp_nat_mul]; norm_num,← mul_pow,
      exp_neg,← div_eq_mul_inv]
    exact one_lt_pow₀ ((one_lt_div (exp_pos _)).mpr exp_one_lt_three) (by decide)

/-- Shape at least six cannot improve on the range-uniform likelihood
anywhere on the open six-observation deformation. -/
theorem high_shape_excluded {a : ℝ} (ha : a ∈ Ico (0 : ℝ) 1) {p : Chart}
    (hp : p ∈ finite) (ht : p.2.2.1 ≤ 1/6) :
    value (sample a) p < 1 := by
  have hz : sample a 0 = 0 := by norm_num [sample]
  have ho : sample a 5 = 1 := by norm_num [sample]
  have hR : sample a 0 < sample a 5 := by rw [hz,ho]; norm_num
  have h := finite_strict_bound (sample a) hR hp
  simp only [hz,ho,sub_zero,smaller_count ha] at h
  let t := p.2.2.1
  have ht' : 0 < t := hp.2.2.1.1
  have hsign : shapeProfile (1/6) t < 0 := by
    unfold shapeProfile
    have hl := log_le_log ht' ht
    have hg := gamma_tangent ht'
    have hγ : eulerMascheroniConstant < 1 :=
      eulerMascheroniConstant_lt_two_thirds.trans (by norm_num)
    nlinarith only [mul_le_mul_of_nonneg_left hl ht'.le,hg,mul_neg_of_pos_of_neg ht'
      (sub_neg.mpr hγ)]
  refine h.trans ?_
  calc
    _ < exp 0 := by
      unfold profileHeight
      rw [log_one,sub_zero]
      exact exp_lt_exp.mpr (mul_neg_of_pos_of_neg (by norm_num) hsign)
    _ = 1 := exp_zero

/-- The six-observation deformation gives a parameter-uniform lower
bound on the power mean used by the right half profile. -/
theorem half_power_mean_lower {a p : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) (hp : 1 ≤ p) :
    (1/6 : ℝ)+(2/3)*(1/2 : ℝ)^p ≤ (∑ i, (sample a i)^p)/6 := by
  let u := (1-a)/2
  let v := (1+a)/2
  have hu : 0 ≤ u := by dsimp [u]; linarith [ha.2]
  have hv : 0 ≤ v := by dsimp [v]; linarith [ha.1]
  obtain ⟨_,hc⟩ := convexOn_rpow hp
  have hh := hc (show u ∈ Ici (0 : ℝ) from hu) (show v ∈ Ici (0 : ℝ) from hv)
    (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [smul_eq_mul,show (1/2 : ℝ)*u+(1/2)*v=1/2 by dsimp [u,v]; ring] at hh
  have hsum : ∑ i, (sample a i)^p = 1+2*u^p+2*v^p := by
    have hz : p ≠ 0 := (zero_lt_one.trans_le hp).ne'
    norm_num [Fin.sum_univ_succ,sample,u,v,zero_rpow hz]; ring
  rw [hsum]
  linarith

end
end UnivariateML.SG4Deformation
end
