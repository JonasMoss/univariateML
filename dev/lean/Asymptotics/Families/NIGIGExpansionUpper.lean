module

public import Asymptotics.Families.NIGIGExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Upper bound for the tilted log density near the IG face

A reciprocal penalty absorbs the logarithmic singularity in Q even
when the shifted observation is negative. This allows comparison with
the Taylor polynomial when the normalized step is large.

## Deviations

The real logarithm is totalized at zero. For a translated IG trial
outside its support, the upper bound remains true even for that
totalized value.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGIGExpansion
open NIGBoundaryIGSeam
open UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel

private theorem upper_finite {H T r y : ℝ} (hH : 0 < H) (hr : 0 < r) :
    logModel H T 0 r y + T*y ≤ smoothNoise H T r y + T*y := by
  have hQ : 0 < Q H r y := by unfold Q; positivity
  have hQ2 : (Q H r y)^2 = H*r+y^2 := sq_sqrt (by positivity)
  have hp : 0 < Q H r y + y := by nlinarith [mul_pos hH hr]
  have hq : q (sqrt (H*r)) y = Q H r y := by
    unfold q Q
    rw [sq_sqrt (by positivity)]
  have hscale : (1/r)*(sqrt (H*r))^2 = H := by
    rw [sq_sqrt (by positivity)]
    field_simp
  have hnorm : sqrt (H*r)*sqrt ((1/r)^2-(1/r-T)^2) = sqrt (2*H*T-H*T^2*r) := by
    rw [← sqrt_mul (by positivity)]
    congr 1
    field_simp
    ring
  have hrat : (Q H r y-y)/r=H/(Q H r y+y) := by
    apply (div_eq_div_iff hr.ne' hp.ne').mpr
    nlinarith only [hQ2]
  have hexp : exponent (1/r) (1/r-T) (sqrt (H*r)) y =
      H/(Q H r y+y)+T*y-sqrt (2*H*T-H*T^2*r) := by
    unfold exponent
    rw [hq,hnorm,← hrat]
    ring
  have hz : 0 < (1/r)*Q H r y := by positivity
  rw [logModel,ite_eq_right hr.ne',sub_zero,
    density_eq_normalized (by positivity) (by positivity),hq,hscale,hexp,
    log_mul (by positivity) (zero_lt_one.trans_le (normalized_bounds hz).1).ne',
    log_mul (by positivity) (exp_pos _).ne',log_exp,log_sqrt (by positivity)]
  have hb := (NIGBoundaryBessel.log_normalized_first_order hz).2
  rw [show 3/(8*((1/r)*Q H r y)) = 3*r/(8*Q H r y) by field_simp] at hb
  unfold smoothNoise
  rw [div_mul_eq_div_div,log_div (by positivity) (by positivity),log_pow]
  linarith

private noncomputable def bound (h t : ℝ) :=
  |log (2*h/(2*π))/2 - 3*log (h/12)/2 + sqrt (8*h*t)| + 1

private theorem upper_smooth {h t H T r y : ℝ} (hh : 0 < h) (_ht : 0 < t)
    (hH : H ∈ Icc (h / 2) (2 * h)) (hT : T ∈ Icc 0 (2 * t)) (hr : r ∈ Icc 0 (h / 4))
    (hq : 0 < Q H r y) (hp : 0 < Q H r y + y) :
    smoothNoise H T r y + T*y ≤ bound h t := by
  have hH' := (half_pos hh).trans_le hH.1
  have hh' := hH.2
  have hr' := hr.1
  have ht' := hT.1
  have hs : sqrt (2*H*T-H*T^2*r) ≤ sqrt (8*h*t) := by
    apply sqrt_le_sqrt
    nlinarith only [mul_nonneg (mul_nonneg hH'.le (sq_nonneg T)) hr',
      mul_le_mul hh' hT.2 ht' (by positivity : 0 ≤ 2*h)]
  have hl := log_le_log (by positivity : 0 < H/(2*π))
    (div_le_div_of_nonneg_right hh' (by positivity))
  have hq' : y ≤ Q H r y := by
    have h2 : (Q H r y)^2 = H*r+y^2 := sq_sqrt (by positivity)
    nlinarith [mul_nonneg hH'.le hr']
  have hd : h/(4*Q H r y) ≤ H/(Q H r y+y) := by
    rw [div_le_div_iff₀ (by positivity) hp]
    nlinarith only [mul_le_mul_of_nonneg_right hH.1 hq.le,mul_le_mul_of_nonneg_left hq' hh.le]
  have hb : 3*r/(8*Q H r y) ≤ h/(8*Q H r y) := by
    apply div_le_div_of_nonneg_right _ (by positivity)
    linarith [hr.2]
  have hu := log_le_sub_one_of_pos (by positivity : 0 < h/12/Q H r y)
  rw [log_div (by positivity) hq.ne'] at hu
  unfold smoothNoise bound
  have he : 3/2*(h/12/Q H r y) + h/(8*Q H r y) = h/(4*Q H r y) := by field_simp; ring
  linarith only [hs,hl,hd,hb,hu,he,
    le_abs_self (log (2*h/(2*π))/2 - 3*log (h/12)/2 + sqrt (8*h*t))]

theorem tilted_bound {h t : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ∃ B > 0, ∀ H T r m x : ℝ, H ∈ Icc (h / 2) (2 * h) → T ∈ Ioc 0 (2 * t) →
      r ∈ Icc 0 (h / 4) → logModel H T m r x + T*(x-m) ≤ B := by
  have hB : 0 < bound h t := by unfold bound; positivity
  refine ⟨_,hB,?_⟩
  intro H T r m x hH hT hr
  have hH' := (half_pos hh).trans_le hH.1
  have ht' := hT.1
  have hr' := hr.1
  by_cases hy : r = 0 ∧ x-m ≤ 0
  · rw [logModel,ite_eq_left hy.1,UnivariateML.NIGFaces.igDensity,ite_eq_right hy.2.not_gt,
      log_zero,zero_add]
    exact (mul_nonpos_of_nonneg_of_nonpos ht'.le hy.2).trans hB.le
  have hp : 0 < Q H r (x-m) + (x-m) := by
    rcases hr'.eq_or_lt with h | h
    · have hx := lt_of_not_ge (fun e ↦ hy ⟨h.symm,e⟩)
      exact add_pos_of_nonneg_of_pos (sqrt_nonneg _) hx
    have hq : 0 < Q H r (x-m) := by unfold Q; positivity
    have hq' : (Q H r (x-m))^2 = H*r+(x-m)^2 := sq_sqrt (by positivity)
    nlinarith [mul_pos hH' h]
  have hq : 0 < Q H r (x-m) := by
    rcases hr'.eq_or_lt with h | h
    · have hx := lt_of_not_ge (fun e ↦ hy ⟨h.symm,e⟩)
      unfold Q
      positivity
    unfold Q
    positivity
  refine le_trans ?_ (upper_smooth hh ht hH ⟨ht'.le,hT.2⟩ hr hq hp)
  rcases hr'.eq_or_lt with h | h
  · have hx := lt_of_not_ge (fun e ↦ hy ⟨h.symm,e⟩)
    rw [←h,logModel,ite_eq_left rfl,smooth_eq hH' hx le_rfl,smooth_zero hH' ht' hx]
  · simpa only [logModel,sub_zero] using (upper_finite (y := x-m) (T := T) hH' h)

end Asymptotics.NIGIGExpansion
