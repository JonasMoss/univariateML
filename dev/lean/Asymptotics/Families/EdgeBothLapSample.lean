module

public import Asymptotics.Families.EdgeBothFit

set_option linter.style.header false

/-! # Half-Laplace likelihood at and beyond contact

Separate the thin penalties and the clipping correction in physical
coordinates. Both vanish at the first observation when shape equals
one and the join and broad width obey the moment constraints.

## Deviations

The equalities are algebraic. At zero thin width they only represent
the statistical likelihood when the join does not exceed the minimum.
-/

@[expose] public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {n : ℕ} {x : Fin n → ℝ} {D A d a Y : ℝ} {r : JointParam}

noncomputable def lapBulk (x : Fin n → ℝ) (d a : ℝ) (z : JointParam) :=
  (∑ i, jointGain (fun u ↦ log (powerScale u)) powPhi 1 (x i) d z) -
    n * log (1 + a / exp (z 0))

theorem lap_sample_formula (hn : 0 < n) (x : Fin n → ℝ) (D A : ℝ) (r : JointParam) :
    freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 x D A r =
    lapBulk x (D / n) (A / n) (jointTrial 1 n r) -
      ∑ i, (max ((D / n - x i) / (A / n)) 0) ^ (jointTrial 1 n r 1) := by
  have he (i : Fin n) : (D / n - x i) / (A / n) = (D - n * x i) / A := by
    by_cases hA : A = 0
    · simp [hA]
    field_simp
  simp only [freeGain, sampleGain, power, lapBulk, mul_one, one_mul, div_one,
    div_div, he]

theorem lap_clipped (hn : 0 < n) (x : Fin n → ℝ) (d : ℝ) (ha : 0 ≤ a)
    (hw : 0 < lapWidth a) :
    lapBulk x d a (lapParam a) =
      n * lapGain ((∑ i, x i) / n) a - n * ((lapJoin a - d) / lapWidth a) -
      ∑ i, (max (x i - d) 0 - (x i - d)) / lapWidth a := by
  have he (i : Fin n) :
      jointGain (fun u ↦ log (powerScale u)) powPhi 1 (x i) d (lapParam a) =
      (-log (lapWidth a) + d / lapWidth a) + (1 - 1 / lapWidth a) * x i -
        (max (x i - d) 0 - (x i - d)) / lapWidth a := by
    simp only [jointGain, powPhi, lapParam, WithLp.ofLp_toLp,
      Matrix.cons_val_zero, Matrix.cons_val_one, exp_log hw, rpow_one]
    ring
  have hl : log (1 + a / lapWidth a) = log (a + lapWidth a) - log (lapWidth a) := by
    rw [← log_div (by positivity) hw.ne', add_div, div_self hw.ne', add_comm]
  unfold lapBulk lapGain
  simp_rw [he]
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, lapParam,
    WithLp.ofLp_toLp, Matrix.cons_val_zero, exp_log hw, hl]
  field_simp
  ring

theorem lap_sample_eq (hn : 0 < n) (hy : IsLeast (range x) Y)
    (ha : 0 ≤ A / n) (hw : 0 < lapWidth (A / n)) (hd : D / n = Y)
    (hj : Y = lapJoin (A / n)) (hz : jointTrial 1 n r = lapParam (A / n)) :
    freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 x D A r =
      n * lapGain ((∑ i, x i) / n) (A / n) := by
  have hlo (i : Fin n) : Y ≤ x i := hy.2 (mem_range_self i)
  have h₁ (i : Fin n) : max (x i - Y) 0 = x i - Y := max_eq_left (sub_nonneg.mpr (hlo i))
  have h₂ (i : Fin n) : max ((Y - x i) / (A / n)) 0 = 0 :=
    max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hlo i)) ha)
  rw [lap_sample_formula hn, hd, hz, lap_clipped hn x Y ha hw, ← hj]
  simp only [h₁, h₂, sub_self, zero_div, mul_zero, sub_zero, Finset.sum_const_zero,
    lapParam, WithLp.ofLp_toLp, Matrix.cons_val_one, Matrix.cons_val_zero, rpow_one]

end Asymptotics.ThinEdge
