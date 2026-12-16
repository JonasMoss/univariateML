module

public import Asymptotics.Local.ScoreGain
public import Asymptotics.Families.TukeyExactLimit
public import Asymptotics.Families.TukeyFittedValue

set_option linter.style.header false

/-! # Information quadratic for the maximized Tukey likelihood gain

At a binding lower shape constraint the free score need not vanish. The
halfspace is a cone, so its variational inequality still makes the score
orthogonal to the scaled estimation error. This removes the linear term
from the likelihood expansion in the same way as for an interior root.

## Deviations

The real log likelihood uses the total real logarithm on exceptional
samples. With probability tending to one all observations have positive
density both at the fit and at truth.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)

private theorem cone_orthogonal {v x g : E} (hx : 0 ≤ ⟪v, x⟫_ℝ)
    (hg : ∀ y : E, 0 ≤ ⟪v,y⟫_ℝ → ⟪g,y-x⟫_ℝ ≤ 0) : ⟪g,x⟫_ℝ = 0 := by
  have h := hg 0 (by simp)
  have h' := hg (x + x) (by rw [inner_add_right]; exact add_nonneg hx hx)
  rw [zero_sub, inner_neg_right] at h
  rw [add_sub_cancel_right] at h'
  exact le_antisymm h' (neg_nonpos.mp h)

variable (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
  (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m)

noncomputable def gainForm (x : E) : ℝ :=
  ⟪op ((information p).submatrix e e) x,x⟫_ℝ

include hp hl hm

theorem fit_orthogonal :
    BoundedInProbability P (rootNError m.estimate (Held.freeTruth e p)) ∧
    Tendsto (fun n ↦ P {ω | ⟪fittedScore e s m n ω,
      rootNError m.estimate (Held.freeTruth e p) n ω⟫_ℝ ≠ 0}) atTop (𝓝 0) := by
  by_cases h : 0 ∈ range e → 2 ∈ range e → -1 < p 2
  · have hi := (interior_exact_limit e hp hl s m hm h).2.1.2
    refine ⟨boundedInProbability_of_limit hi,?_⟩
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (fitted_interior e hp hl s m hm h) (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards with n
    exact measure_mono fun ω hne he ↦ hne (by rw [he, inner_zero_left])
  push Not at h
  obtain ⟨hmu,hshape,hlo⟩ := h
  have hfit : p ∈ fitDomain := by simpa [trialDomain,hmu,hshape] using hp
  have hb := le_antisymm hlo hfit.2.1
  obtain ⟨j,hj⟩ := hshape
  have hlim := (boundary_exact_limit e hp hl s m hm hmu hb j hj).1.2.1
  refine ⟨boundedInProbability_of_limit hlim,?_⟩
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (fitted_bound e hp hl s m hm hmu hb j hj) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards with n
  exact measure_mono fun _ hne he ↦ hne (cone_orthogonal he.1 he.2)

theorem gain_expansion :
    TendstoInMeasure P (fun n ω ↦ 2 * fittedGain e s m n ω -
      gainForm (p := p) e (rootNError m.estimate (Held.freeTruth e p) n ω))
      atTop (fun _ ↦ 0) := by
  obtain ⟨hx,hg⟩ := fit_orthogonal e hp hl s m hm
  exact score_gain (A := op ((information p).submatrix e e))
    (z := normalizedScore s (freeScore e p))
    hx hg (fitted_expansion e hp hl s m hm) (fitted_value e hp hl s m hm)

end Asymptotics.TukeyLambdaRegular.Seam
