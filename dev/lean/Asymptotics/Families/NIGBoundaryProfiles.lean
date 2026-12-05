module

public import UnivariateML.Family.NIGFaces
public import Asymptotics.Families.NIGNormalChartInverse
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology
namespace Asymptotics.NIGBoundaryProfiles

open UnivariateML.NIGFaces UnivariateML.NIGCollapse UnivariateML.NIGBessel
open UnivariateML.NIGExponent

/-- A finite held tilt must be zero at the Cauchy apex. -/
theorem cauchy_held_tilt {a : ℕ → ℝ} {b : ℝ}
    (ha : Tendsto a atTop (𝓝 0)) (hc : ∀ n, |b| < a n) : b = 0 := by
  have h := le_of_tendsto_of_tendsto tendsto_const_nhds ha (Eventually.of_forall fun n => (hc n).le)
  exact abs_eq_zero.mp (le_antisymm h (abs_nonneg b))

/-- Exact log-density contrast on the oriented IG face at fixed scale and
threshold, relative to its Levy endpoint. -/
theorem levy_log_ratio {h y t : ℝ} (hh : 0 < h) (hy : 0 < y) (_ht : 0 ≤ t) :
    log (igDensity h t y) - log (igDensity h 0 y) =
      sqrt (2*h*t)-t*y := by
  unfold igDensity
  rw [ite_eq_left hy, ite_eq_left hy]
  rw [log_mul (by positivity) (exp_pos _).ne',
      log_mul (by positivity) (exp_pos _).ne', log_exp, log_exp]
  simp
  ring

/-- The positive-rate argmax of the exact Levy-face likelihood contrast.
No stochastic or NIG-global maximization hypothesis is used. -/
theorem levy_profile_unique {c S : ℝ} (hc : 0 < c) (hS : 0 < S)
    {t : ℝ} (ht : 0 ≤ t) :
    c*sqrt t-S*t ≤ c^2/(4*S) ∧
    (c*sqrt t-S*t = c^2/(4*S) ↔ t=(c/(2*S))^2) := by
  have hs := sq_sqrt ht
  have he : c^2/(4*S) - (c*sqrt t-S*t) =
      S*(sqrt t-c/(2*S))^2 := by
    field_simp
    linear_combination -16*S^2*hs
  constructor
  · linarith [mul_nonneg hS.le (sq_nonneg (sqrt t-c/(2*S)))]
  · constructor
    · intro heq
      have hz : S*(sqrt t-c/(2*S))^2=0 := by linarith
      have hz' := (mul_eq_zero.mp hz).resolve_left hS.ne'
      have h := sub_eq_zero.mp ( (pow_eq_zero_iff (by decide : 2 ≠ 0)).mp hz')
      rw [← h,hs]
    · intro heq
      rw [heq,sqrt_sq (by positivity)]
      field_simp
      norm_num

/-- Exact normalized experiment on the IG subface for rate t=k/n². -/
theorem levy_scaled_contrast {n : ℕ} (hn : 0 < n) {h k : ℝ}
    (hh : 0 < h) (hk : 0 ≤ k) (y : Fin n → ℝ) (hy : ∀ i, 0 < y i) :
    (∑ i, (log (igDensity h (k/(n:ℝ)^2) (y i)) -
      log (igDensity h 0 (y i)))) =
      sqrt (2*h*k) - k*((∑ i, y i)/(n:ℝ)^2) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  simp_rw [levy_log_ratio hh (hy _) (div_nonneg hk (sq_nonneg _))]
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_fin, nsmul_eq_mul,
    ← Finset.mul_sum]
  rw [show 2*h*(k/(n:ℝ)^2)= (2*h*k)/(n:ℝ)^2 by ring,
    sqrt_div (by positivity), sqrt_sq hn'.le]
  field_simp

/-- Exact contrast on the positive skew-Cauchy side in the free-tilt
chart. The scaled Bessel factor cancels, without any tail expansion. -/
theorem skew_log_ratio {a d t y : ℝ} (ha : 0 < a) (hd : 0 < d)
    (_ht : 0 ≤ t) (_ht' : t ≤ 2*a) :
    log (density a (a-t) d y)-log (density a a d y) =
      d*sqrt (t*(2*a-t))-t*y := by
  have hq : 0 < q d y := by unfold q; positivity
  have hp : 0 < prefactor a d (q d y) := by
    unfold prefactor
    have hs := (scaled_small_bounds (show 0 ≤ a*q d y by positivity)).1
    positivity
  unfold density
  rw [log_mul hp.ne' (exp_pos _).ne',log_mul hp.ne' (exp_pos _).ne',
    log_exp,log_exp]
  unfold exponent
  rw [sub_self,sqrt_zero,mul_zero,sub_zero,
    show a^2-(a-t)^2=t*(2*a-t) by ring]
  ring

/-- Fixed-location normal apex: every finite root-scale shape limit obeys
the linear tangent constraint, not the all-free half-plane. -/
theorem held_mu_tangent {a b c v r : ℕ → ℝ} {μ c₀ v₀ x z : ℝ}
    (hv : Tendsto v atTop (𝓝 v₀)) (hc : Tendsto c atTop (𝓝 c₀))
    (ha : Tendsto a atTop (𝓝 0))
    (hx : Tendsto (fun n ↦ r n*a n) atTop (𝓝 x))
    (hz : Tendsto (fun n ↦ r n*b n) atTop (𝓝 z))
    (he : ∀ n, (c n-μ)*((a n)^2+b n)=sqrt (v n)*a n) :
    (c₀-μ)*z=sqrt v₀*x := by
  have hl := (hc.sub_const μ).mul ((hx.mul ha).add hz)
  have hr := hv.sqrt.mul hx
  have heq : (fun n ↦ (c n-μ)*(r n*a n*a n+r n*b n)) =
      (fun n ↦ sqrt (v n)*(r n*a n)) := by
    funext n
    linear_combination r n * he n
  rw [heq] at hl
  simpa using tendsto_nhds_unique hl hr

/-- Fixed tilt restricts first-order moment-shape directions to a ray. -/
theorem held_beta_tangent {a b v r : ℕ → ℝ} {β v₀ x z : ℝ}
    (hv : Tendsto v atTop (𝓝 v₀))
    (hx : Tendsto (fun n ↦ r n*a n) atTop (𝓝 x))
    (hz : Tendsto (fun n ↦ r n*b n) atTop (𝓝 z))
    (he : ∀ n, a n=β*sqrt (v n)*b n) :
    x=β*sqrt v₀*z := by
  have hr := (hv.sqrt.const_mul β).mul hz
  apply tendsto_nhds_unique hx
  apply hr.congr
  intro n
  rw [he n]
  ring

/-- The scaled skew-side experiment at fixed alpha, delta and location has
the exact square-root normalization, with the finite-n curvature retained. -/
theorem skew_scaled_contrast {n : ℕ} (hn : 0 < n) {a d k : ℝ}
    (ha : 0 < a) (hd : 0 < d) (hk : 0 ≤ k)
    (hka : k/(n:ℝ)^2 ≤ 2*a) (y : Fin n → ℝ) :
    (∑ i, (log (density a (a-k/(n:ℝ)^2) d (y i)) -
      log (density a a d (y i)))) =
      d*sqrt (k*(2*a-k/(n:ℝ)^2)) - k*((∑ i, y i)/(n:ℝ)^2) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  simp_rw [skew_log_ratio ha hd (div_nonneg hk (sq_nonneg _)) hka]
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_fin, nsmul_eq_mul,
    ← Finset.mul_sum]
  rw [show k/(n:ℝ)^2*(2*a-k/(n:ℝ)^2) =
    (k*(2*a-k/(n:ℝ)^2))/(n:ℝ)^2 by ring,
    sqrt_div (by positivity), sqrt_sq hn'.le]
  field_simp

/-- The exact fixed-nuisance skew tilt optimizer, written in tilt rather
than tempering coordinates. -/
theorem skew_tilt_profile {a C S b : ℝ} (ha : 0<a) (hC : 0<C)
    (hb : |b| ≤ a) :
    C*sqrt (a^2-b^2)+S*b ≤ a*sqrt (C^2+S^2) := by
  have hb2 : b^2 ≤ a^2 := by
    rw [← sq_abs b]
    exact pow_le_pow_left₀ (abs_nonneg b) hb 2
  have hq := sq_sqrt (sub_nonneg.mpr hb2)
  have hr := sq_sqrt (show 0 ≤ C^2+S^2 by positivity)
  have hp : 0 ≤ a*sqrt (C^2+S^2) := by positivity
  by_contra! h
  have hs := (sq_lt_sq₀ hp (hp.trans h.le)).mpr h
  nlinarith only [hs, hq, hr, sq_nonneg (S*sqrt (a^2-b^2)-C*b),
    congrArg (fun x : ℝ ↦ x*C^2) hq, congrArg (fun x : ℝ ↦ x*S^2) hq,
    congrArg (fun x : ℝ ↦ x*a^2) hr]

/-- Attainment of the fixed-nuisance skew tilt profile in the open cone. -/
theorem skew_tilt_attains {a C S : ℝ} (ha : 0<a) (hC : 0<C) :
    let b := a*S/sqrt (C^2+S^2)
    |b| < a ∧ C*sqrt (a^2-b^2)+S*b=a*sqrt (C^2+S^2) := by
  let R := sqrt (C^2+S^2)
  have hR : 0<R := sqrt_pos.mpr (by positivity)
  have hR2 : R^2=C^2+S^2 := sq_sqrt (by positivity)
  have hSR : |S|<R := by
    apply (sq_lt_sq₀ (abs_nonneg S) hR.le).mp
    rw [sq_abs,hR2]
    linarith [sq_pos_of_pos hC]
  change |a*S/R|<a ∧ C*sqrt (a^2-(a*S/R)^2)+S*(a*S/R)=a*R
  refine ⟨?_,?_⟩
  · rw [abs_div,abs_mul,abs_of_pos ha,abs_of_pos hR]
    apply (div_lt_iff₀ hR).mpr
    exact mul_lt_mul_of_pos_left hSR ha
  · have he : a^2-(a*S/R)^2=(a*C/R)^2 := by
      field_simp
      rw [hR2]; ring
    rw [he,sqrt_sq (by positivity)]
    field_simp
    rw [hR2]

#print axioms skew_tilt_profile
#print axioms skew_tilt_attains
#print axioms held_mu_tangent
#print axioms held_beta_tangent
#print axioms skew_scaled_contrast
#print axioms cauchy_held_tilt
#print axioms levy_log_ratio
#print axioms levy_profile_unique
#print axioms levy_scaled_contrast
#print axioms skew_log_ratio
end Asymptotics.NIGBoundaryProfiles
end
