module

public import Asymptotics.Families.EdgeLineMomentFamilies

set_option linter.style.header false

/-! # Join determined by the two held moments

Substituting the local SD graph into the mean constraint determines
the join from the thin width and shape. Its shape derivative at zero
width has the opposite sign to the derivative of mean divided by SD.

## Deviations

These are local identities for a fixed true shape. The fitted shape
bound is imposed separately.
-/

@[expose] public section

open MeasureTheory Real Filter Topology
namespace Asymptotics.ThinEdge

noncomputable def bothJoin (μ : ℝ → Measure ℝ) (v : ℝ) (p : ℝ × ℝ) :=
  halfMean μ v - halfMean μ p.2 * (exp (sdGraph μ v ((0, p.1), p.2)) - p.1)

variable {μ : ℝ → Measure ℝ} {m v : ℝ}

theorem bothJoin_zero (hs : LineChart v (lineSD μ m v) (sdGraph μ v)) :
    bothJoin μ v (0, v) = 0 := by
  simp [bothJoin, hs.1]

theorem bothJoin_smooth (hs : LineChart v (lineSD μ m v) (sdGraph μ v))
    (hh : ContDiffAt ℝ 2 (halfMean μ) v) :
    ContDiffAt ℝ 2 (bothJoin μ v) (0, v) := by
  have ht := hs.2.1.comp (0, v) (f := fun p : ℝ × ℝ ↦ ((0, p.1), p.2)) (by fun_prop)
  have hu := hh.comp (0, v) (f := Prod.snd (α := ℝ)) (by fun_prop)
  exact contDiffAt_const.sub (hu.mul (ht.exp.sub contDiffAt_fst))

theorem power_bothJoin_smooth (hv : 0 < v) :
    ContDiffAt ℝ 2 (bothJoin powerHalf v) (0, v) :=
  bothJoin_smooth (power_sd_line_chart hv) (power_halfMean_smooth hv)

theorem bothJoin_neg (hp : 0 < halfVar μ v) (hc : ContinuousAt (halfVar μ) v)
    (hd : 0 < deriv (fun u ↦ halfMean μ u / sqrt (halfVar μ u)) v) :
    deriv (fun u ↦ bothJoin μ v (0, u)) v < 0 := by
  let R := fun u ↦ halfMean μ u / sqrt (halfVar μ u)
  have hr : DifferentiableAt ℝ R v := differentiableAt_of_deriv_ne_zero hd.ne'
  have he : (fun u ↦ bothJoin μ v (0, u)) =ᶠ[𝓝 v]
      (fun u ↦ halfMean μ v - R u * sqrt (halfVar μ v)) := by
    filter_upwards [hc.eventually (lt_mem_nhds hp)] with u hu
    have hs : 0 < sdAdjust μ v u := sqrt_pos.mpr (div_pos hp hu)
    simp only [bothJoin, sdGraph, sdWidth, zero_div, sdRoot_zero, mul_one, exp_log hs, sub_zero]
    rw [sdAdjust, sqrt_div hp.le]
    unfold R
    ring
  rw [he.deriv_eq, ((hr.hasDerivAt.mul_const _).const_sub _).deriv]
  exact neg_neg_of_pos (mul_pos hd (sqrt_pos.mpr hp))

end Asymptotics.ThinEdge
