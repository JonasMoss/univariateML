module

public import Asymptotics.Families.HuberTailBase
public import Asymptotics.Families.HuberTailRow
import all Asymptotics.Families.HuberTailWidth

set_option linter.style.header false

/-! # Normal Huber increments above a variable reference cutoff

The tail energy at cutoff d is the reciprocal of weight d. If n times
this energy is bounded by U, the compactified tail above d satisfies
the same two moment bounds as the local experiment with a constant
proportional to U.

## Deviations

The reference cutoff must exceed a fixed positive threshold. Location
and scale are fixed at standardized normal truth.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
local notation "N" => gaussianReal 0 1

theorem shell_good :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ d : ℝ in atTop, ∀ (n : ℕ) (U : ℝ), 0 < U →
      (n:ℝ) / weight d ≤ U → Good d 1 n (K*U) := by
  obtain ⟨M,hM,hm⟩ := moments
  obtain ⟨d₀,hd₀⟩ := eventually_atTop.1 hm
  refine ⟨2*sqrt (2*π)*M,by positivity,?_⟩
  filter_upwards [eventually_ge_atTop d₀,eventually_ge_atTop 1] with d hd hd' n U hU hn
  have hp := zero_lt_one.trans_le hd'
  have hw : 0 < weight d := by unfold weight; positivity
  have hcut (u : ℝ) (hu : 0 < u) (h : u ≤ 1) : d ≤ cutoff d (shift u) := by
    simpa [cutoff,shift] using cut_mono hp hu h
  have hdom (u : ℝ) (hu : 0 < u) :
      (n:ℝ) ≤ U * (2 * sqrt (2*π) * d^5 * u^3 * exp ((cutoff d (shift u))^2/2)) :=
    ((div_le_iff₀ hw).mp hn).trans (mul_le_mul_of_nonneg_left
      (domination hp hu (by linarith : weight d ≤ 2 * weight d)) hU.le)
  refine ⟨hp,fun u hu h ↦ hd'.trans (hcut u hu h),?_,?_⟩
  · intro u hu h
    let a := cutoff d (shift u)
    have ha : d ≤ a := hcut u hu h
    have hi : 0 ≤ ∫ z,bump a z ∂N := integral_nonneg fun _ ↦ by unfold bump; positivity
    have h₃ : d^5 ≤ a^3*d^2 := by
      rw [show d^5 = d^3*d^2 by ring]
      gcongr
    simp only [raw,ite_eq_left hu]
    refine (mul_le_mul_of_nonneg_right (hdom u hu) hi).trans ?_
    calc
      _ ≤ U * (2 * sqrt (2*π) * (a^3*d^2) * u^3 * exp (a^2/2)) *
          (∫ z,bump a z ∂N) := by gcongr
      _ = 2*sqrt (2*π)*(a^3*exp (a^2/2)*(∫ z,bump a z ∂N))*U*u^3*d^2 := by ring
      _ ≤ _ := by gcongr; exact (hd₀ a (hd.trans ha)).1
  intro u hu h
  let a := cutoff d (shift u)
  have ha : d ≤ a := hcut u hu h
  have hi : 0 ≤ ∫ z,bump a z ^ 2 ∂N := integral_nonneg fun _ ↦ sq_nonneg _
  simp only [raw,ite_eq_left hu]
  refine (mul_le_mul_of_nonneg_right (hdom u hu) hi).trans ?_
  calc
    _ ≤ U * (2 * sqrt (2*π) * a^5 * u^3 * exp (a^2/2)) *
        (∫ z,bump a z ^ 2 ∂N) := by gcongr
    _ = 2*sqrt (2*π)*(a^5*exp (a^2/2)*(∫ z,bump a z ^ 2 ∂N))*U*u^3 := by ring
    _ ≤ _ := by gcongr; exact (hd₀ a (hd.trans ha)).2

/-- The compactified variable uses the absolute value of a coordinate
on the unit ball so that the process is anchored at the center. -/
theorem shell_increment {d K U : ℝ} {n : ℕ} (h : Good d 1 n (K * U)) (hK : 0 < K)
    (hU : 0 < U) (s t : GB2Cubic.Window) :
    (n:ℝ) * (∫ z,(raw d |(s:ℝ)| z - raw d |(t:ℝ)| z)^2 ∂N) ≤ 72*(K*U)*dist s t^2 := by
  have hu (u : GB2Cubic.Window) : |(u:ℝ)| ≤ 1 := by
    simpa [Real.dist_eq] using (show dist (u:ℝ) 0 ≤ 1 from u.property)
  have hd : abs (|(s:ℝ)| - |(t:ℝ)|) ≤ dist s t := abs_abs_sub_abs_le_abs_sub _ _
  apply le_trans _ (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hd 2)
    (by positivity : 0 ≤ 72*(K*U)))
  rw [sq_abs]
  rcases le_total |(t:ℝ)| |(s:ℝ)| with hst|hst
  · simpa only [mul_one] using ordered_increment h (mul_pos hK hU) (abs_nonneg _) hst (hu s)
  simp_rw [sub_sq_comm (raw d |(s:ℝ)| _),sub_sq_comm |(s:ℝ)|]
  simpa only [mul_one] using ordered_increment h (mul_pos hK hU) (abs_nonneg _) hst (hu t)

end Asymptotics.HuberTail
end
