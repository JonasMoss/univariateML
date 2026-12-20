module

public import Asymptotics.Families.HuberCoreShellChart
public import Asymptotics.Families.HuberCoreRefitShift

set_option linter.style.header false

/-! # Balancing translation and scale against the cubic Huber loss

The deterministic cost of changing the bump mean is quadratic in
width times the nuisance displacement. It can be absorbed in an
arbitrarily small fraction of the joint loss in a sufficiently small
neighborhood. A translated layer bound then controls its random part.

## Deviations

These are deterministic estimates in standardized Laplace coordinates.
The stochastic inputs enter through explicit inequalities.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem small_drift :
    ∃ d > (0:ℝ), ∀ h : ℝ, 0 < h → h ≤ d →
      correction h - (∫ x, bump h x ∂law) ≤ -(1/80) * h^3 := by
  have he := drift.eventually (gt_mem_nhds (by norm_num : -(1/40:ℝ) < -(1/80)))
  obtain ⟨d,hd,he'⟩ := Metric.mem_nhdsWithin_iff.mp he
  refine ⟨d/2,half_pos hd,fun h hh hu ↦ ?_⟩
  have hi : h ∈ Metric.ball (0:ℝ) d := by
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hh]
    linarith
  exact ((div_lt_iff₀ (pow_pos hh 3)).mp (he' ⟨hi,hh⟩)).le

private theorem absorb {k h : ℝ} (hk : 0 < k) (hh : 0 ≤ h) (hu : h ≤ k ^ 2 / 8)
    (m : ℝ) : 4 * |m| * h^2 ≤ k * m^2 + k/2*h^3 := by
  apply le_of_mul_le_mul_left _ hk
  have hs := sq_nonneg (k * |m| - 2*h^2)
  rw [sub_sq,mul_pow,sq_abs] at hs
  linarith only [hs,mul_le_mul_of_nonneg_right hu (pow_nonneg hh 3)]

theorem shell_energy {b h m : ℝ} (hb : 1 / 2 ≤ b) (hb' : b ≤ 2) (hh : 0 ≤ h)
    (hh' : h ≤ 1 / 4) (hm : |m| ≤ 1 / 4) :
    m^2 + (b*h)^3 ≤ 1/2 ∧ m^2 + (b*h)^3 ≤ 8*(m^2 + h^3) := by
  have ht := mul_le_mul_of_nonneg_right hb' hh
  have ht' : 0 ≤ b*h := mul_nonneg (by linarith) hh
  have ha := pow_le_pow_left₀ (abs_nonneg m) hm 2
  rw [sq_abs] at ha
  constructor
  · linarith only [ha,pow_le_pow_left₀ ht' (show b*h ≤ 1/2 by linarith) 3]
  linarith only [pow_le_pow_left₀ ht' ht 3,sq_nonneg m]

theorem balance {k c h b m S D F M K N : ℝ} (hk : 0 < k) (hkc : 4 * k ≤ c)
    (hk' : k ≤ 1 / 320) (hh : 0 ≤ h) (hu : h ≤ k ^ 2 / 8)
    (hb : 1 / 2 ≤ b) (hb' : b ≤ 2) (hn : 0 ≤ N) (hm : 0 ≤ M)
    (hs : S ≤ K - c * (N * (m ^ 2 + (b - 1) ^ 2)))
    (hd : D ≤ -(1 / 80) * h ^ 3 + 4 * (|m| + |b - 1|) * h ^ 2)
    (hf : |F| ≤ 2 * (k / 64) * max M (N * (m ^ 2 + (b * h) ^ 3))) :
    S + N*D - F/b ≤ K + k*M - k*(N*(m^2 + (b-1)^2 + h^3)) := by
  have hb0 : 0 < b := by linarith
  have hde : D ≤ k*(m^2+(b-1)^2) - 3*k*h^3 := by
    linarith only [hd,absorb hk hh hu m,absorb hk hh hu (b-1),
      mul_le_mul_of_nonneg_right hk' (pow_nonneg hh 3)]
  have hth : (b*h)^3 ≤ 8*h^3 := by
    linarith only [pow_le_pow_left₀ (show 0 ≤ b*h by positivity)
      (mul_le_mul_of_nonneg_right hb' hh) 3]
  have he : max M (N*(m^2+(b*h)^3)) ≤ M + N*(m^2 + 8*h^3) :=
    max_le (le_add_of_nonneg_right (by positivity))
      ((mul_le_mul_of_nonneg_left (add_le_add_right hth _) hn).trans (le_add_of_nonneg_left hm))
  have hF : -F/b ≤ 2*|F| := by
    rw [div_le_iff₀ hb0]
    linarith only [neg_le_abs F,mul_le_mul_of_nonneg_left hb (abs_nonneg F)]
  rw [neg_div] at hF
  linarith only [hs,mul_le_mul_of_nonneg_left hde hn,hf,hF,
    mul_le_mul_of_nonneg_left he hk.le,
    mul_le_mul_of_nonneg_right hkc (by positivity : 0 ≤ N*(m^2+(b-1)^2)),
    show 0 ≤ k*M by positivity,show 0 ≤ k*N*m^2 by positivity,
    show 0 ≤ k*N*(b-1)^2 by positivity,show 0 ≤ k*N*h^3 by positivity]

end
end Asymptotics.HuberCore
end
