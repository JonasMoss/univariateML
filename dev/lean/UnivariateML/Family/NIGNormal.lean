module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.SpecialFunctions.Trigonometric.Basic
public import Mathlib.MeasureTheory.Integral.Bochner.Basic
public import Mathlib.Analysis.SpecificLimits.Basic
public import UnivariateML.Generic.NIGBessel

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Held-location normal bound

## Deviations

The measure-level comparison uses an arbitrary probability measure with no mass
at the optimizing variance. Identifying that measure
with the NIG inverse Gaussian mixing law is separate. The explicit NIG path has a
specialization to the normalized Laplace integral for order one.
-/

@[expose] public section

namespace UnivariateML.NIGNormal

open Real Filter Set MeasureTheory Finset
open scoped Topology

noncomputable section

def kernel (d β w : ℝ) : ℝ :=
  if 0 < w then exp (-(log (2*π*w))/2 - d^2/(2*w) - β^2*w/2) else 0

theorem kernel_unique_max {d v : ℝ} (β : ℝ) (hv : 0 < v)
    (he : d^2 = v+β^2*v^2) {w : ℝ} (hw : w ≠ v) :
    kernel d β w < kernel d β v := by
  simp only [kernel, ite_eq_left hv]
  split_ifs with hp
  · apply exp_lt_exp.mpr
    have hlog := log_lt_sub_one_of_pos (div_pos hv hp)
      (fun h ↦ hw ((div_eq_iff hp.ne').mp h |>.trans (one_mul w) |>.symm))
    have hl : log (v/w) = log (2*π*v)-log (2*π*w) := by
      rw [log_div hv.ne' hp.ne', log_mul (by positivity) hv.ne',
        log_mul (by positivity) hp.ne']
      ring
    rw [hl] at hlog
    have hid : d^2/w - d^2/v + β^2*w - β^2*v =
        v/w-1 + β^2*(w-v)^2/w := by
      rw [he]
      field_simp [hv.ne', hp.ne']
      ring
    have hpos : 0 ≤ β^2*(w-v)^2/w := by positivity
    rw [show d^2/(2*v) = (d^2/v)/2 by ring, show d^2/(2*w) = (d^2/w)/2 by ring]
    linarith only [hlog, hid, hpos]
  · positivity

theorem kernel_positive_root {d : ℝ} (hd : 0 < d) (β : ℝ) :
    ∃! v : ℝ, 0 < v ∧ d^2 = v+β^2*v^2 := by
  let q := √(1+4*β^2*d^2)
  let v := 2*d^2/(1+q)
  have hq : 0 ≤ q := sqrt_nonneg _
  have hq2 : q^2 = 1+4*β^2*d^2 := sq_sqrt (by positivity)
  have hv : 0 < v := div_pos (by positivity) (by linarith)
  have he : d^2 = v+β^2*v^2 := by
    dsimp only [v]
    field_simp [show 1+q ≠ 0 by linarith]
    linear_combination hq2
  refine ⟨v, ⟨hv, he⟩, ?_⟩
  rintro w ⟨hw, hw'⟩
  have hz : (w-v)*(1+β^2*(w+v)) = 0 := by linear_combination he-hw'
  exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_right (by positivity))

theorem tilted_mixture_strict_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {d β v : ℝ} (hv : 0 < v) (he : d^2 = v+β^2*v^2)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ∀ᵐ w ∂ν, w ≠ v) (hi : Integrable (kernel d β) ν) :
    exp (β*∑ i, y i)*(∫ w, kernel d β w ∂ν)^n <
      exp (β*∑ i, y i)*(kernel d β v)^n := by
  have hp : 0 ≤ ∫ w, kernel d β w ∂ν := integral_nonneg fun w ↦ by
    unfold kernel
    split <;> positivity
  have hd : 0 < ∫ w, (kernel d β v-kernel d β w) ∂ν := by
    have ha : ∀ᵐ w ∂ν, 0 < kernel d β v-kernel d β w :=
      hν.mono fun w hw ↦ sub_pos.mpr (kernel_unique_max β hv he hw)
    apply (integral_pos_iff_support_of_nonneg_ae
      (ha.mono fun _ h ↦ h.le) ((integrable_const _).sub hi)).2
    have hm : ν (Function.support (fun w ↦ kernel d β v-kernel d β w))ᶜ = 0 :=
      ae_iff.mp (ha.mono fun _ h ↦ ne_of_gt h)
    apply pos_iff_ne_zero.mpr
    intro hzero
    have h := measure_union_null hzero hm
    rw [union_compl_self, measure_univ] at h
    exact one_ne_zero h
  rw [integral_sub (integrable_const _) hi, integral_const] at hd
  simp only [probReal_univ, one_smul] at hd
  exact mul_lt_mul_of_pos_left (pow_lt_pow_left₀ (sub_pos.mp hd) hp hn.ne') (exp_pos _)

/-- The free-tilt optimum of the normal mean log likelihood on this slice. -/
theorem free_tilt_normal_unique {d m : ℝ} (hm : m^2 < d^2) :
    let v₀ := d^2-m^2
    let β₀ := m/v₀
    ∀ v β : ℝ, 0 < v → (v,β) ≠ (v₀,β₀) →
      β*m + log (kernel d β v) < β₀*m + log (kernel d β₀ v₀) := by
  dsimp only
  let v₀ := d^2-m^2
  let β₀ := m/v₀
  have hv₀ : 0 < v₀ := sub_pos.mpr hm
  intro v β hv hne
  change β*m + log (kernel d β v) < β₀*m + log (kernel d β₀ v₀)
  have he (w b : ℝ) (hw : 0 < w) :
      b*m + log (kernel d b w) =
        -log (2*π*w)/2 - v₀/(2*w) - w*(b-m/w)^2/2 := by
    rw [kernel, ite_eq_left hw, log_exp]
    dsimp [v₀]
    field_simp [hw.ne']
    ring
  rw [he v β hv, he v₀ β₀ hv₀]
  have he₀ : β₀-m/v₀ = 0 := sub_self _
  rw [he₀, zero_pow (by decide : 2 ≠ 0), mul_zero, zero_div, sub_zero,
    show v₀/(2*v₀) = 1/2 by field_simp [hv₀.ne']]
  by_cases h : v = v₀
  · subst v
    have hb : β ≠ β₀ := fun e ↦ hne (by rw [e])
    have hp : 0 < v₀*(β-m/v₀)^2 := mul_pos hv₀
      (sq_pos_of_ne_zero (sub_ne_zero.mpr hb))
    rw [show v₀/(2*v₀) = 1/2 by field_simp [hv₀.ne']]
    linarith only [hp]
  · have hl := log_lt_sub_one_of_pos (div_pos hv₀ hv)
      (fun e ↦ h ((div_eq_iff hv.ne').mp e |>.trans (one_mul v) |>.symm))
    rw [log_div hv₀.ne' hv.ne'] at hl
    rw [log_mul (by positivity) hv.ne', log_mul (by positivity) hv₀.ne']
    rw [show v₀/(2*v) = (v₀/v)/2 by ring]
    have hp : 0 ≤ v*(β-m/v)^2 := by positivity
    linarith only [hl, hp]

def normalPathScale (j : ℕ) : ℝ := (j : ℝ)+1

def normalPathShape (v β : ℝ) (j : ℕ) : ℝ :=
  √(β^2+(normalPathScale j/v)^2)

/-- NIG density in terms of the normalized Bessel factor
`J(z) = exp z * K₁(z) * sqrt (2*z/π)`. -/
def density (J : ℝ → ℝ) (α β δ y : ℝ) : ℝ :=
  let q := √(δ^2+y^2)
  √(α*δ^2/(2*π*q^3))*exp (-(α*q-β*y-δ*√(α^2-β^2)))*J (α*q)

theorem held_location_normal_path (J : ℝ → ℝ)
    (hJ : Tendsto J atTop (𝓝 1)) {v : ℝ} (hv : 0 < v) (β y : ℝ) :
    (∀ j, 0 < normalPathScale j ∧ |β| < normalPathShape v β j) ∧
    Tendsto (fun j ↦ density J (normalPathShape v β j) β (normalPathScale j) y)
      atTop (𝓝 (exp (β*y)*kernel |y| β v)) := by
  let δ := normalPathScale
  let α := normalPathShape v β
  have hd (j : ℕ) : 0 < δ j := by dsimp [δ, normalPathScale]; positivity
  have ha2 (j : ℕ) : (α j)^2 = β^2+(δ j/v)^2 := sq_sqrt (by positivity)
  have ha (j : ℕ) : |β| < α j := by
    have hp : 0 ≤ α j := sqrt_nonneg _
    by_contra! h
    have hl := pow_le_pow_left₀ hp h 2
    nlinarith only [ha2 j, hl, sq_abs β, sq_pos_of_pos (div_pos (hd j) hv)]
  refine ⟨fun j ↦ ⟨hd j, ha j⟩, ?_⟩
  let A (r : ℝ) := √((β*r)^2+(1/v)^2)
  let Q (r : ℝ) := √(1+(y*r)^2)
  let r (j : ℕ) := (δ j)⁻¹
  have hδ : Tendsto δ atTop atTop :=
    tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop
  have hr : Tendsto r atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hδ
  have hA : A 0 = 1/v := by simp [A, sqrt_sq hv.le]
  have hQ : Q 0 = 1 := by simp [Q]
  let F (r : ℝ) := √(A r/(2*π*(Q r)^3)) *
    exp (-((β^2+y^2*(A r)^2)/(A r*Q r+1/v)-β*y))
  have hF : ContinuousAt F 0 := by
    have hcA : Continuous A := by unfold A; fun_prop
    have hcQ : Continuous Q := by unfold Q; fun_prop
    have hq0 : 2*π*(Q 0)^3 ≠ 0 := by rw [hQ]; positivity
    have ha0 : A 0*Q 0+1/v ≠ 0 := by rw [hA,hQ]; positivity
    unfold F
    apply ContinuousAt.mul
    · exact (hcA.continuousAt.div ((hcQ.pow 3).const_mul (2*π)).continuousAt hq0).sqrt
    · apply continuous_exp.continuousAt.comp
      apply ContinuousAt.neg
      exact (((hcA.pow 2).const_mul (y^2)).const_add (β^2)).continuousAt.div
        (((hcA.mul hcQ).add continuous_const).continuousAt) ha0 |>.sub continuousAt_const
  have hF0 : F 0 = exp (β*y)*kernel |y| β v := by
    unfold F
    rw [hA,hQ,kernel,ite_eq_left hv,sq_abs]
    have he : (β^2+y^2*(1/v)^2)/(1/v*1+1/v) = y^2/(2*v)+β^2*v/2 := by
      field_simp [hv.ne']
      ring
    have hs : √((1/v)/(2*π*(1:ℝ)^3)) = exp (-log (2*π*v)/2) := by
      apply (sqrt_eq_iff_mul_self_eq_of_pos (exp_pos _)).2
      rw [← exp_add, show -log (2*π*v)/2 + -log (2*π*v)/2 = -log (2*π*v) by ring,
        exp_neg, exp_log (by positivity)]
      ring
    rw [he,hs,← exp_add,← exp_add]
    congr 1
    ring
  let z (j : ℕ) := α j * √((δ j)^2+y^2)
  have hz : Tendsto z atTop atTop := by
    have hδv := hδ.atTop_div_const hv
    apply tendsto_atTop_mono _ (hδv.atTop_mul_atTop₀ hδ)
    intro j
    apply mul_le_mul _ _ (hd j).le (lt_of_le_of_lt (abs_nonneg _) (ha j)).le
    · rw [← sqrt_sq (div_pos (hd j) hv).le]
      exact sqrt_le_sqrt (by nlinarith [sq_nonneg β])
    · nth_rw 1 [← sqrt_sq (hd j).le]
      exact sqrt_le_sqrt (by nlinarith [sq_nonneg y])
  have hlim := (hF.tendsto.comp hr).mul (hJ.comp hz)
  rw [hF0, mul_one] at hlim
  apply hlim.congr
  intro j
  let q := √((δ j)^2+y^2)
  have hq : 0 < q := sqrt_pos.2 (by positivity [hd j])
  have hq2 : q^2 = (δ j)^2+y^2 := sq_sqrt (by positivity)
  have ha' : 0 < α j := (abs_nonneg _).trans_lt (ha j)
  have hAr : A (r j) = α j/δ j := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos ha' (hd j))).2
    dsimp [r]
    change (α j/δ j)*(α j/δ j) = (β*(δ j)⁻¹)^2+(1/v)^2
    field_simp [(hd j).ne', hv.ne']
    have hh := ha2 j
    field_simp [hv.ne'] at hh
    linear_combination hh
  have hQr : Q (r j) = q/δ j := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos hq (hd j))).2
    change (q/δ j)*(q/δ j) = 1+(y*(δ j)⁻¹)^2
    field_simp [(hd j).ne']
    linarith only [hq2]
  have hg : √((α j)^2-β^2) = δ j/v := by
    rw [ha2 j, add_sub_cancel_left, sqrt_sq (div_pos (hd j) hv).le]
  have hpen : (β^2+y^2*(α j/δ j)^2)/(α j/δ j*(q/δ j)+1/v) =
      α j*q-δ j*(δ j/v) := by
    have hp : 0 < α j*q*v+(δ j)^2 := by positivity
    field_simp [(hd j).ne', hv.ne', hp.ne']
    have hh := ha2 j
    field_simp [hv.ne'] at hh
    linear_combination -(v^2*(α j)^2)*hq2 - (δ j)^2*hh
  change F (r j)*J (z j) = density J (α j) β (δ j) y
  unfold F density
  change √(A (r j)/(2*π*(Q (r j))^3))*_ * J (z j) =
    √(α j*(δ j)^2/(2*π*q^3))*exp (-(α j*q-β*y-δ j*√((α j)^2-β^2)))*J (z j)
  rw [hAr,hQr,hpen,hg]
  congr 2
  · field_simp [(hd j).ne', hq.ne', pi_ne_zero]
  · ring

theorem held_location_nig_normal_path {v : ℝ} (hv : 0 < v) (β y : ℝ) :
    (∀ j, 0 < normalPathScale j ∧ |β| < normalPathShape v β j) ∧
    Tendsto (fun j ↦ density NIGBessel.normalized
      (normalPathShape v β j) β (normalPathScale j) y)
      atTop (𝓝 (exp (β*y)*kernel |y| β v)) :=
  held_location_normal_path _ NIGBessel.normalized_tendsto_one hv β y

/-- Squared mean is strictly below the common squared residual on a nonconstant slice. -/
theorem mean_sq_lt_radius_sq {n : ℕ} (y : Fin n → ℝ) {d : ℝ}
    (_hd : 0 < d) (hy : ∀ i, |y i| = d) (hne : ∃ i j, y i ≠ y j) :
    ((∑ i, y i)/n)^2 < d^2 := by
  obtain ⟨i,j,hij⟩ := hne
  have hn : 0 < (n : ℝ) := by exact_mod_cast i.isLt.pos
  have hb (k : Fin n) : -d ≤ y k ∧ y k ≤ d := abs_le.mp (hy k).le
  have hl : ∃ k, -d < y k := by
    by_contra! h
    exact hij ((le_antisymm (h i) (hb i).1).trans (le_antisymm (h j) (hb j).1).symm)
  have hu : ∃ k, y k < d := by
    by_contra! h
    exact hij ((le_antisymm (hb i).2 (h i)).trans (le_antisymm (hb j).2 (h j)).symm)
  have hls : -(n:ℝ)*d < ∑ i, y i := by
    obtain ⟨k,hk⟩ := hl
    simpa [neg_mul] using sum_lt_sum (fun k _ ↦ (hb k).1) ⟨k,mem_univ _,hk⟩
  have hus : ∑ i, y i < (n:ℝ)*d := by
    obtain ⟨k,hk⟩ := hu
    simpa using sum_lt_sum (fun k _ ↦ (hb k).2) ⟨k,mem_univ _,hk⟩
  have h₁ : -d < (∑ i, y i)/n := (lt_div_iff₀ hn).2 (by linarith only [hls])
  have h₂ : (∑ i, y i)/n < d := (div_lt_iff₀ hn).2 (by linarith only [hus])
  nlinarith only [mul_pos (sub_pos.mpr h₂) (show 0 < d+(∑ i, y i)/n by linarith)]

def gaussianMixture (ν : Measure ℝ) (β y : ℝ) : ℝ :=
  ∫ w, exp (β*y)*kernel |y| β w ∂ν

theorem equal_residual_gaussian_mixture_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {d β v : ℝ} (hy : ∀ i, |y i| = d) (hv : 0 < v) (he : d^2 = v+β^2*v^2)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ∀ᵐ w ∂ν, w ≠ v) (hi : Integrable (kernel d β) ν) :
    (∏ i, gaussianMixture ν β (y i)) <
      ∏ i, exp (β*y i)*kernel d β v := by
  simp only [gaussianMixture, hy, integral_const_mul, prod_mul_distrib, prod_const,
    card_univ, Fintype.card_fin, ← exp_sum, ← mul_sum]
  exact tilted_mixture_strict_bound hn y hv he ν hν hi

theorem held_location_nig_normal_likelihood_path {n : ℕ} (x : Fin n → ℝ)
    (μ β : ℝ) {v : ℝ} (hv : 0 < v) :
    Tendsto (fun j ↦ ∏ i, density NIGBessel.normalized
      (normalPathShape v β j) β (normalPathScale j) (x i-μ))
      atTop (𝓝 (∏ i, exp (β*(x i-μ))*kernel |x i-μ| β v)) := by
  have h (S : Finset (Fin n)) :
      Tendsto (fun j ↦ ∏ i ∈ S, density NIGBessel.normalized
        (normalPathShape v β j) β (normalPathScale j) (x i-μ))
        atTop (𝓝 (∏ i ∈ S, exp (β*(x i-μ))*kernel |x i-μ| β v)) := by
    induction S using Finset.induction_on with
    | empty => simp
    | insert i S hi ih =>
      simpa only [prod_insert hi] using (held_location_nig_normal_path hv β (x i-μ)).2.mul ih
  exact h univ

end
end UnivariateML.NIGNormal
end
