module

public import Asymptotics.Families.TukeyAliasExpansion
public import Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyAliasScore
import all Asymptotics.Families.TukeyAliasEnvelope
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldLocationJump
import all UnivariateML.Family.TLHeldScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey shape expansion in the original observations

## Deviations

The path fixes the true endpoints, so the trial scale is radius times shape.
The reference fit is the principal uniform representation at either alias.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {μ σ l b s x : ℝ}

/-- The trial support has center μ and radius b. -/
def fixed (μ b s : ℝ) : V := WithLp.toLp 2 ![μ, b*s, s]

theorem fixed_one : fixed μ b 1 = principal μ b := by simp [fixed, principal]

theorem fixed_log (hb : 0 < b) (hu : (1 + (x - μ) / b) / 2 ∈ Ioo (0 : ℝ) 1) (hs : s ∈ strip) :
    logE x (fixed μ b s) = ((gain ((1 + (x - μ) / b) / 2) s - log (2*b) : ℝ) : EReal) := by
  let u := (1 + (x - μ) / b) / 2
  obtain ⟨ht, _, he⟩ := rank_spec hu (strip_pos hs)
  have hx : physical (fixed μ b s) (rank u s) = x := by
    change 1 + s * UnivariateML.TLHeldScale.Q s (rank u s) = 2*u at he
    change μ + b*s * UnivariateML.TLHeldScale.Q s (rank u s) = _
    have h : μ+b*(2*u-1) = x := by unfold u; field_simp; ring
    linear_combination b * he + h
  have hp : fixed μ b s ∈ fitDomain :=
    ⟨mul_pos hb (strip_pos hs), show (-1:ℝ) ≤ s by linarith [hs.1], hs.2⟩
  have hd := density_graph_pos hp ht
  rw [hx] at hd
  have hj : density x (fixed μ b s) = density (2*u) (subuniformParam s) / b := by
    rw [← hx, ← he, density_on_graph hp ht,
      density_on_graph_wide (p := subuniformParam s) ⟨strip_pos hs, hs.2⟩ ht]
    change _ / (b*s) = _ / s / b
    rw [← div_div, div_right_comm]
    rfl
  have hpos : 0 < density (2*u) (subuniformParam s) := by
    rw [hj] at hd
    exact (div_pos_iff_of_pos_right hb).mp hd
  rw [logE, ite_eq_right hd.ne', hj, log_div hpos.ne' hb.ne', gain_eq hu hs,
    log_mul (by norm_num : (2:ℝ) ≠ 0) hb.ne']
  congr 1
  unfold u
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))

theorem fixed_total {ω : Ω} (hx : ∀ i, (unitSample hσ hl X).obs i ω ∈ Ioo (0 : ℝ) 1)
    (n : ℕ) (hs : s ∈ strip) :
    extendedTotal X logE n ω (fixed μ (σ/l) s) =
      ((total (unitSample hσ hl X) n ω s - n * log (2*(σ/l)) : ℝ) : EReal) := by
  let U := unitSample hσ hl X
  have h (i : ℕ) : logE (X.obs i ω) (fixed μ (σ/l) s) =
      ((gain (U.obs i ω) s - log (2*(σ/l)) : ℝ) : EReal) :=
    fixed_log (μ := μ) (x := X.obs i ω) (positive_radius hσ hl) (hx i) hs
  simp only [extendedTotal, h, ← Frechet.coe_sum_ereal, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  rfl

/-- The extended log likelihood has a finite reference value and a uniform
quadratic expansion at the principal representation of either uniform law. -/
theorem physical_expansion {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ s ∈ Icc (1-δ) 1,
      let v := √(n : ℝ) * (1-s)
      let z := normalizedScore (unitSample hσ hl X) score n ω
      ∃ r : ℝ, |r| ≤ ε * v^2 ∧ extendedTotal X logE n ω (fixed μ (σ/l) s) =
        extendedTotal X logE n ω (principal μ (σ/l)) + ((quadratic z v + r : ℝ) : EReal) := by
  let U := unitSample hσ hl X
  obtain ⟨δ, hd, hd', ha⟩ := expansion U he
  refine ⟨δ, hd, hd', ?_⟩
  filter_upwards [ha, unit_observations U] with ω hw hx
  filter_upwards [hw] with n hn s hs
  intro v z
  refine ⟨total U n ω s - quadratic z v, hn s hs, ?_⟩
  have hstrip : s ∈ strip := ⟨by linarith [hs.1], hs.2⟩
  have hz : total U n ω 1 = 0 := by simp [total, gain_zero]
  rw [← fixed_one, fixed_total hσ hl X hx n hstrip,
    fixed_total hσ hl X hx n (by norm_num : (1:ℝ) ∈ strip), hz, ← EReal.coe_add]
  congr 1
  unfold U
  ring

end Asymptotics.TukeyLambdaRegular.Alias
end
end
