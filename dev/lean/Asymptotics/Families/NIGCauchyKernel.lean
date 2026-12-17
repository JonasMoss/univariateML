module

public import UnivariateML.Generic.NIGBessel
import all UnivariateML.Generic.NIGBessel
import Mathlib.Tactic

set_option linter.style.header false

/-! # The NIG radial cost at Cauchy truth

The scaled Bessel integral and its slope move in opposite directions.
This gives strict increase of the cost derivative without differentiating
the Bessel ratio twice. The gamma integral at one half bounds that ratio
by a multiple of the square root. This suffices for summability over the
small points of the limiting process.

## Deviations

The bound uses exponent one half. The full family of exponents below
one in the written argument is unnecessary for the limiting optimizer.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGCauchy
open UnivariateML.NIGBessel

noncomputable def cost (x : ℝ) := x - log (scaled x)

noncomputable def g (x : ℝ) := 1 - UnivariateML.NIGBessel.slope x / scaled x

variable {x y : ℝ}

private theorem scale_pos (hx : 0 ≤ x) : 0 < scaled x :=
  zero_lt_one.trans_le (scaled_small_bounds hx).1

theorem cost_zero : cost 0 = 0 := by simp [cost,scaled_zero]

theorem g_zero : g 0 = 0 := by simp [g,slope_at_zero,scaled_zero]

theorem cost_eq (hx : 0 < x) : cost x = -log (x * K1 x) := by
  rw [K1,mul_div_cancel₀ _ hx.ne',log_mul (exp_pos _).ne' (scale_pos hx.le).ne',log_exp,cost]
  ring

theorem g_eq (hx : 0 < x) : g x = K0 x / K1 x := by
  rw [g,← div_self (scale_pos hx.le).ne', ← sub_div,scaled_sub_slope hx,K0,K1]
  field_simp [(scale_pos hx.le).ne']

theorem cost_deriv (hx : 0 < x) : HasDerivAt cost (g x) x :=
  (hasDerivAt_id' x).sub ((scaled_hasDerivAt hx).log (scale_pos hx.le).ne')

theorem cost_continuous : ContinuousOn cost (Ici 0) :=
  continuousOn_id.sub (scaled_continuousOn.log fun _ h ↦ (scale_pos h).ne')

theorem g_continuous : ContinuousOn g (Ici 0) :=
  continuousOn_const.sub (ContinuousOn.div (fun _ h ↦ slope_continuousWithinAt h)
    scaled_continuousOn (fun _ h ↦ (scale_pos h).ne'))

theorem g_strict : StrictMonoOn g (Ici 0) := by
  have he : StrictMonoOn scaled (Ici 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ici _) scaled_continuousOn
    rw [interior_Ici]
    intro z hz
    rw [(scaled_hasDerivAt hz).deriv]
    exact (slope_bounds hz).1
  intro a ha b hb hab
  apply sub_lt_sub_left
  have hp := (slope_bounds ((mem_Ici.mp ha).trans_lt hab)).1
  exact (div_lt_div_of_pos_left hp (scale_pos ha) (he ha hb hab)).trans_le
    (div_le_div_of_nonneg_right (slope_antitone ha hb hab.le) (scale_pos ha).le)

theorem g_pos (hx : 0 < x) : 0 < g x := g_zero ▸ g_strict le_rfl hx.le hx

theorem g_nonneg (hx : 0 ≤ x) : 0 ≤ g x := g_zero ▸ g_strict.monotoneOn le_rfl hx hx

theorem g_lt_one (hx : 0 < x) : g x < 1 :=
  sub_lt_self _ (div_pos (slope_bounds hx).1 (scale_pos hx.le))

theorem g_bound (hx : 0 ≤ x) : g x ≤ √π * √x := by
  rcases hx.eq_or_lt with h | h
  · simp [← h, g_zero]
  have hk : scaledK0 x ≤ √π / √x := by
    rw [← Gamma_one_half_eq,Gamma_eq_integral (show (0:ℝ)<1/2 by norm_num),
      div_eq_mul_inv,← integral_mul_const]
    refine setIntegral_mono_on (k0_int h)
      ((GammaIntegral_convergent (show (0:ℝ)<1/2 by norm_num)).mul_const _) measurableSet_Ioi ?_
    intro u hu
    have hu' := mem_Ioi.mp hu
    rw [show (1:ℝ)/2-1 = -(1/2) by norm_num, rpow_neg hu'.le, ← sqrt_eq_rpow,
      div_eq_mul_inv, mul_assoc, ← mul_inv, ← sqrt_mul hu'.le]
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    apply inv_anti₀ (by positivity)
    exact sqrt_le_sqrt (mul_le_mul_of_nonneg_left (by linarith) hu'.le)
  rw [g,← div_self (scale_pos hx).ne', ← sub_div,scaled_sub_slope h]
  apply (div_le_iff₀ (scale_pos hx)).mpr
  calc
    _ ≤ x * (√π / √x) := mul_le_mul_of_nonneg_left hk hx
    _ = √π * √x := by field_simp; rw [sq_sqrt hx]
    _ ≤ _ := le_mul_of_one_le_right (by positivity) (scaled_small_bounds hx).1

theorem cost_secant (hx : 0 ≤ x) (hxy : x < y) :
    g x * (y-x) < cost y - cost x ∧ cost y - cost x < g y * (y-x) := by
  obtain ⟨c,hc,he⟩ := exists_deriv_eq_slope cost hxy
    (cost_continuous.mono (fun _ h ↦ hx.trans h.1))
    (fun _ h ↦ (cost_deriv (hx.trans_lt h.1)).differentiableAt.differentiableWithinAt)
  have hp := hx.trans_lt hc.1
  rw [(cost_deriv hp).deriv] at he
  rw [← lt_div_iff₀ (sub_pos.mpr hxy),← div_lt_iff₀ (sub_pos.mpr hxy),← he]
  exact ⟨g_strict hx hp.le hc.1,g_strict hp.le (hx.trans hxy.le) hc.2⟩

theorem cost_bound (hx : 0 ≤ x) : 0 ≤ cost x ∧ cost x ≤ g x * x := by
  rcases hx.eq_or_lt with h | h
  · simp [← h,cost_zero]
  have H := cost_secant le_rfl h
  rw [cost_zero,g_zero,zero_mul,sub_zero,sub_zero] at H
  exact ⟨H.1.le,H.2.le⟩

theorem tangent (hx : 0 ≤ x) (hy : 0 ≤ y) (hne : x ≠ y) :
    cost x + g x * (y-x) < cost y := by
  rcases hne.lt_or_gt with h | h
  · linarith only [(cost_secant hx h).1]
  · linarith only [(cost_secant hy h).2]

end Asymptotics.NIGCauchy
