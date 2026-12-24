module

public import Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# Uniform square-root flatness on Hellinger balls

The envelope is a majorant common to every trial in the ball. An outer
existential avoids a measurability assumption on a pointwise supremum.
The observed bound and singular-mass bound use the same radius.

## Deviations

The function v supplies pointwise representatives of tangent approximations.
The implication does not need orthogonality, finite rank or the construction
of a projection. These are separate obligations for the limit theorem.
-/

public section

open MeasureTheory

namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}
    {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}

/-- Remainder in the doubled square-root chord. -/
noncomputable def residual (p q u : X → ℝ) (x : X) : ℝ :=
  2 * (Real.sqrt (q x) - Real.sqrt (p x)) - u x

/-- Squared-envelope formulation of (U-H). The little-o budget is ε r². -/
def UniformFlat (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) μ ∧
      (∫ x, B x ^ 2 ∂μ) ≤ ε * r ^ 2 ∧
      ∀ᵐ x ∂μ, ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 → |residual p q (v q) x| ≤ B x

/-- The observed residual has a common small envelope under the truth law.
The unobserved part only requires a bound for each trial separately. -/
def ObservedFlat (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) : Prop :=
  let P := μ.withDensity (fun x ↦ ENNReal.ofReal (p x))
  ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) P ∧
      (∫ x, B x ^ 2 ∂P) ≤ ε * r ^ 2 ∧
      (∀ᵐ x ∂P, ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
        |residual p q (v q) x / Real.sqrt (p x)| ≤ B x) ∧
      ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
        4 * (∫ x in {y | p y = 0}, q x ∂μ) ≤ ε * r ^ 2

/-- Dividing by the true root simply removes the off-support part of
the squared norm, with no lower bound on the positive density. -/
theorem observed_envelope {B : X → ℝ} (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hi : Integrable (fun x ↦ B x ^ 2) μ) :
    let P := μ.withDensity (fun x ↦ ENNReal.ofReal (p x))
    Integrable (fun x ↦ (B x / Real.sqrt (p x)) ^ 2) P ∧
      (∫ x, (B x / Real.sqrt (p x)) ^ 2 ∂P) ≤ ∫ x, B x ^ 2 ∂μ := by
  let S := {x | 0 < p x}
  have hS : MeasurableSet S := measurableSet_lt measurable_const hp
  have he (x : X) : p x * (B x / Real.sqrt (p x)) ^ 2 =
      S.indicator (fun y ↦ B y ^ 2) x := by
    rw [div_pow, Real.sq_sqrt (hn x)]
    by_cases hx : 0 < p x
    · rw [Set.indicator_of_mem (show x ∈ S from hx)]
      exact mul_div_cancel₀ _ hx.ne'
    · rw [Set.indicator_of_notMem (show x ∉ S from hx),
        le_antisymm (le_of_not_gt hx) (hn x), zero_mul]
  constructor
  · rw [integrable_withDensity_iff_integrable_smul' hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (hn _), smul_eq_mul, he]
    exact hi.indicator hS
  · rw [integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (hn _), smul_eq_mul, he]
    apply integral_mono (hi.indicator hS) hi
    intro x
    by_cases hx : x ∈ S
    · exact (Set.indicator_of_mem hx _).le
    · rw [Set.indicator_of_notMem hx]
      exact sq_nonneg _

/-- (U-H) implies (U-S), with exactly the same squared-envelope budget. -/
theorem UniformFlat.observed (h : UniformFlat μ p Q v)
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ∀ x, p x = 0 → v q x = 0) :
    ObservedFlat μ p Q v := by
  intro ε hε
  obtain ⟨ρ, hρ, hb⟩ := h ε hε
  refine ⟨ρ, hρ, fun r hr hrρ ↦ ?_⟩
  obtain ⟨B, hi, hsmall, hall⟩ := hb r hr hrρ
  obtain ⟨hi', hle⟩ := observed_envelope hp hn hi
  refine ⟨fun x ↦ B x / Real.sqrt (p x), hi', hle.trans hsmall, ?_, ?_⟩
  · apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
    filter_upwards [hall] with x hx
    intro _ q hmem hd
    rw [abs_div, abs_of_nonneg (Real.sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right (hx q hmem hd) (Real.sqrt_nonneg _)
  · intro q hmem hd
    obtain ⟨hqi, hqn⟩ := hq q hmem
    have hz : MeasurableSet {y | p y = 0} := measurableSet_eq_fun hp measurable_const
    rw [← integral_indicator hz, ← integral_const_mul]
    refine le_trans (integral_mono_ae ((hqi.indicator hz).const_mul 4) hi ?_) hsmall
    filter_upwards [hall] with x hx
    change 4 * Set.indicator {y | p y = 0} q x ≤ B x ^ 2
    by_cases hzero : p x = 0
    · rw [Set.indicator_of_mem (show x ∈ {y | p y = 0} from hzero)]
      have ht := hx q hmem hd
      rw [residual, hv q hmem x hzero, hzero, Real.sqrt_zero, sub_zero, sub_zero] at ht
      have hs := pow_le_pow_left₀ (abs_nonneg _) ht 2
      rw [sq_abs, mul_pow, Real.sq_sqrt (hqn x)] at hs
      norm_num at hs
      exact hs
    · rw [Set.indicator_of_notMem (show x ∉ {y | p y = 0} from hzero), mul_zero]
      exact sq_nonneg _

end Asymptotics.Intrinsic

end
