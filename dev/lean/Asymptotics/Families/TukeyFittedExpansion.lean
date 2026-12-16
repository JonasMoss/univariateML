module

public import Asymptotics.Families.TukeyScoreExpansion
public import Asymptotics.Families.TukeySliceMaximizer
public import Asymptotics.Families.TukeySliceExpansion

set_option linter.style.header false

/-!
# Relative score expansion at fitted Tukey parameters

With probability tending to one, the fitted point lies in the smooth window
and the mean Hessian is uniformly close to minus the information there.
Projecting the score expansion to the free coordinates gives a remainder
controlled by the scaled estimation error.

## Deviations

The expansion assumes maximization with probability tending to one. It
also applies at a binding shape constraint, where the fitted score can
remain nonzero.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (n := Fin k) (𝕜 := ℝ)

/-- Any conclusion certified on the smooth window by a uniform Hessian error
bound holds at the fitted point with probability tending to one. -/
theorem fitted_window_transfer (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) (ε : ℝ) (hε : 0 < ε)
    {G : ℕ → Ω → Prop}
    (hG : ∀ {n : ℕ} {ω : Ω} {r : ℝ},
      SmoothWindow p (trialDomain e ∩ range (slice e p)) r (fun i : Fin n ↦ s.obs i ω) →
      0 < n → (∀ z : V, ‖z - p‖ ≤ r →
        ‖meanHessian s n ω z + Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)‖ ≤ ε) →
      ‖slice e p (m.estimate n ω) - p‖ ≤ r → G n ω) :
    Tendsto (fun n ↦ P {ω | ¬ G n ω}) atTop (𝓝 0) := by
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp, Held.freeTruth e p, by simp [slice, Held.chart]⟩
  obtain ⟨K, hK, hw⟩ := slice_smooth_window e hp hl s
  have hh := uniform_hessian (trialDomain_wide e hp).1 hl s K hK ε hε
  have hall := (hw.add (slice_maximizes e s m hm)).add hh
  rw [zero_add, zero_add] at hall
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply le_trans _ (add_le_add (measure_union_le _ _) le_rfl)
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hfail
  by_contra h
  obtain ⟨hgood, hbound⟩ := not_or.mp h
  obtain ⟨hw', hm'⟩ := not_or.mp hgood
  have hwin := not_not.mp hw'
  have hq := (hwin.max_inside hp' (not_not.mp hm')).le
  exact hfail (hG hwin hn (fun z hz ↦ le_of_not_ge fun he ↦ hbound ⟨z, hz, he⟩) hq)

theorem fitted_expansion (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ‖normalizedScore s (freeScore e (slice e p (m.estimate n ω))) n ω -
      (normalizedScore s (freeScore e p) n ω -
        op ((information p).submatrix e e) (rootNError m.estimate (Held.freeTruth e p) n ω))‖ ≤
      ε * ‖rootNError m.estimate (Held.freeTruth e p) n ω‖}) atTop (𝓝 0) := by
  apply fitted_window_transfer e hp hl s m hm ε hε
  intro n ω r hw hn hh hq
  exact slice_expansion e s (hw.score_expansion s hn hh hq)

end Asymptotics.TukeyLambdaRegular.Seam

end
