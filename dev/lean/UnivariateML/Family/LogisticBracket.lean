module

public import UnivariateML.Family.LogisticRoot

set_option linter.style.header false

/-!
# Localization of a logistic maximum by four score signs

The location score has a unique zero for a fixed positive precision.
Along these zeros the negative precision score increases strictly.
Thus the two horizontal faces bracket the maximizing precision,
after which the two vertical faces bracket the maximizing location.

## Deviations
The signs must hold on the full faces. This lemma takes real inequalities
as inputs and makes no claim about how they are verified.
-/

@[expose] public section

open Set

namespace UnivariateML.Logistic

variable {n : ℕ} {x : Fin n → ℝ} {a b : ℝ}

/-- Weak signs on opposite rectangle faces localize both coordinates
of the global maximizer. A zero-width location interval is allowed. -/
theorem bracket {l u : ℝ} (hne : LocationScale.Nonconstant x) (hc : l ≤ u)
    (ha : 0 < a) (hk : a ≤ b)
    (hl : ∀ k ∈ Icc a b, 0 ≤ loc x l k) (hu : ∀ k ∈ Icc a b, loc x u k ≤ 0)
    (hlo : ∀ c ∈ Icc l u, spread x c a ≤ 0) (hhi : ∀ c ∈ Icc l u, 0 ≤ spread x c b)
    {p : ℝ × ℝ} (hp : p ∈ LocationScale.domain ∧
      IsMaxOn (LocationScale.logLik LocScaleInstances.logisticLoss x) LocationScale.domain p) :
    p.1 ∈ Icc l u ∧ p.2⁻¹ ∈ Icc a b :=
  LocationScale.Score.bracket LocScaleInstances.logistic_deriv psi_strict psi_continuous
    hne hc ha hk hl hu hlo hhi hp

end UnivariateML.Logistic
