module

public import Asymptotics.Basic.EnvelopePair
public import Asymptotics.Families.EdgeContinuous
public import Asymptotics.Families.EdgeTouch

set_option linter.style.header false

/-! # Almost sure uniqueness in a normalized half-face window

The scale slope recovers join minus width. At a positive-width winner
the first-mark slope then identifies inverse width. Other marks need
no derivative, including when the join is exactly at one of them.

## Deviations

The conclusion is at most one maximizer. The normalized inputs must
have a law dominated by a product with two atomless real factors.
-/

@[expose] public section
open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

variable {loss d : ℝ → ℝ}

theorem unique_of_slopes (h : IdentifyingLoss loss d) {C : Trial → ℝ} (hC : ∀ x, 0 ≤ C x)
    {s u : ℝ} (hs : 0 < s) (h₁ : Envelope.SameSlope (fun r ↦ value loss C r u) s)
    (h₂ : Envelope.SameSlope (value loss C s) u) :
    {i | IsMaxOn (payoff loss C s u) univ i}.Subsingleton := by
  intro i hi j hj
  have he := h₁ (scale_deriv loss C hs u i) (scale_deriv loss C hs u j)
    (value_eq h hC hi) (value_eq h hC hj)
    (Eventually.of_forall fun r ↦ payoff_le h hC r u i)
    (Eventually.of_forall fun r ↦ payoff_le h hC r u j)
  match i, j with
  | none, none => rfl
  | none, some y => exact ((surplus_gt h hC hs hj).ne he).elim
  | some x, none => exact ((surplus_gt h hC hs hi).ne he.symm).elim
  | some x, some y =>
    change surplus x = surplus y at he
    have hx := surplus_gt h hC hs hi
    have hy := surplus_gt h hC hs hj
    have hu := h₂ (mark_deriv h C s hx) (mark_deriv h C s hy)
      (value_eq h hC hi) (value_eq h hC hj)
      (Eventually.of_forall fun v ↦ payoff_le h hC s v (some x))
      (Eventually.of_forall fun v ↦ payoff_le h hC s v (some y))
    rw [← he] at hu
    have hw : x.width = y.width := inv_injective <|
      (h.slope _ (sub_pos.mpr hx)).injOn (inv_pos.mpr x.pos) (inv_pos.mpr y.pos) hu
    unfold surplus at he
    exact congrArg some (Trial.ext (by linarith) hw)

theorem ae_unique {X : Type*} [TopologicalSpace X] [MeasurableSpace X]
    [BorelSpace X] [SecondCountableTopology X] (μ : Measure X) (ν ρ : Measure ℝ)
    [SFinite μ] [SFinite ν] [SFinite ρ] [NullSingletonClass ν] [NullSingletonClass ρ]
    (h : IdentifyingLoss loss d) (C : X → Trial → ℝ) (hC : ∀ z x, 0 ≤ C z x)
    (hc : ∀ x, Continuous fun z ↦ C z x) :
    ∀ᵐ z ∂(μ.prod ν).prod ρ, 0 < z.1.2 →
      {i | IsMaxOn (payoff loss (C z.1.1) z.1.2 z.2) univ i}.Subsingleton := by
  filter_upwards [Envelope.ae_pair μ ν ρ (value_lsc h C hC hc)] with z hz hs
  exact unique_of_slopes h (hC _) hs hz.1 hz.2

theorem ae_finite {k : ℕ} (μ : Measure (Fin k → ℝ)) (ν ρ : Measure ℝ)
    [SFinite μ] [SFinite ν] [SFinite ρ] [NullSingletonClass ν] [NullSingletonClass ρ]
    (h : IdentifyingLoss loss d) {p : Measure (((Fin k → ℝ) × ℝ) × ℝ)}
    (hp : p ≪ (μ.prod ν).prod ρ) :
    ∀ᵐ z ∂p, 0 < z.1.2 →
      {i | IsMaxOn (payoff loss (costs loss z.1.1) z.1.2 z.2) univ i}.Subsingleton :=
  hp.ae_le (ae_unique μ ν ρ h (costs loss) (costs_nonneg h) (costs_continuous h))

end Asymptotics.ThinEdge
