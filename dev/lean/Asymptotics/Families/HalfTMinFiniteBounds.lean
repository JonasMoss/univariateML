module

public import Asymptotics.Families.HalfTMinFinite
public import Asymptotics.Families.HalfTMinFiniteGlobalCore
import all Asymptotics.Families.HalfTMinSelectLocal

set_option linter.style.header false

/-! # Local bounds for the two finite half-t fits

Consistency excludes the half-normal. For interior truth it also
excludes the upper bound on reciprocal degrees of freedom. At Cauchy
truth the one-sided optimality condition remains. A bound relative to
the full fitted displacement can be absorbed using only tightness of
the minimum and the projected score.

## Deviations

These deterministic bounds will be applied on high-probability events.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfTMin

local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem finiteWins.near_signs {σ ν μ : ℝ} (hν : 1 ≤ ν) :
    ∃ r > (0 : ℝ), ∀ {hold : Bool} {n : ℕ} {x : ℕ → ℝ} {p : V},
      finiteWins hold σ n x p → ‖p - finitePoint μ σ ν‖ ≤ r →
      (hold = false → gradSum n x p 1 = 0) ∧
      0 ≤ gradSum n x p 2 ∧
      (ν ≠ 1 → gradSum n x p 2 = 0) ∧
      (ν = 1 → p 2 ≤ ν⁻¹) ∧
      (p 2 < ν⁻¹ → gradSum n x p 2 = 0) := by
  have hp : 0 < ν⁻¹ := inv_pos.mpr (by linarith)
  have hu : ν⁻¹ ≤ 1 := inv_le_one_of_one_le₀ hν
  obtain ⟨r,hr,h⟩ : ∃ r > (0 : ℝ), r < ν⁻¹ ∧ (ν ≠ 1 → r < 1 - ν⁻¹) := by
    by_cases he : ν = 1
    · exact ⟨ν⁻¹ / 2, half_pos hp, half_lt_self hp, fun h ↦ (h he).elim⟩
    have hd : 0 < 1 - ν⁻¹ := sub_pos.mpr (inv_lt_one_of_one_lt₀ (lt_of_le_of_ne hν (Ne.symm he)))
    obtain ⟨r,hr,hr'⟩ := exists_between (lt_min hp hd)
    exact ⟨r,hr,(lt_min_iff.mp hr').1,fun _ ↦ (lt_min_iff.mp hr').2⟩
  refine ⟨r,hr,?_⟩
  intro hold n x p hw hpr
  have h₂ : |p 2 - ν⁻¹| ≤ r := (PiLp.norm_apply_le (p - finitePoint μ σ ν) 2).trans hpr
  have hl := abs_le.mp h₂
  obtain ⟨hg,ht,hi⟩ := hw.kkt (by linarith [h.1])
  refine ⟨hg, ht, fun hn ↦ hi (by linarith [h.2 hn]), ?_, fun hh ↦ hi (hh.trans_le hu)⟩
  intro he
  rw [he, inv_one]
  exact hw.1.1.1.2

theorem absorb_pair {ε C B : ℝ} (he : 0 < ε) (hc : 0 < C) (hb : 0 < B) :
    ∃ δ > (0 : ℝ), ∀ (n : ℕ) (p : V) (a : ℝ × ℝ), 0 < n →
      ‖((n : ℝ) * p 0, a)‖ ≤ B →
      dist (sqrt n * p 1, sqrt n * p 2) a ≤ C * (δ * (sqrt n * ‖p‖)) →
      C * (δ * (sqrt n * ‖p‖)) ≤ ε := by
  obtain ⟨δ,hd,hd'⟩ := exists_between
    (show 0 < min (1 / (4 * C)) (ε / (6 * B * C)) by positivity)
  have h1 := (lt_div_iff₀ (by positivity : 0 < 4 * C)).mp (lt_min_iff.mp hd').1
  have h2 := (lt_div_iff₀ (by positivity : 0 < 6 * B * C)).mp (lt_min_iff.mp hd').2
  refine ⟨δ, hd, ?_⟩
  intro n p a hn ha hdist
  let D := sqrt n * ‖p‖
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn
  have hs : sqrt n ≤ (n : ℝ) :=
    sqrt_le_iff.mpr ⟨by positivity, by nlinarith⟩
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, abs_mul, abs_of_nonneg (Nat.cast_nonneg n)] at ha
  have hl := (mul_le_mul_of_nonneg_right hs (abs_nonneg (p 0))).trans ha.1
  rw [dist_eq_norm] at hdist
  have hh := (sub_le_iff_le_add.mp ((norm_sub_norm_le _ a).trans hdist)).trans
    (add_le_add le_rfl ha.2)
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, norm_eq_abs, abs_mul, abs_mul,
    abs_of_nonneg (sqrt_nonneg _)] at hh
  have hd0 : 0 ≤ D := by unfold D; positivity
  have hD : D ≤ 6 * B := by
    have hu := mul_le_mul_of_nonneg_left (norm_sum p) (sqrt_nonneg (n : ℝ))
    unfold D
    linarith only [hl, hh.1, hh.2, hu, mul_le_mul_of_nonneg_right h1.le hd0]
  linarith only [h2, mul_le_mul_of_nonneg_left hD (mul_pos hc hd).le]

end Asymptotics.HalfTMin
