module

public import Asymptotics.Families.GenBetaRidgeSecond
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Asymptotic nonvanishing of a finite mixture

If the diagonal bound is negligible compared with the number of components
and the first and mixed moment bounds approach one, some component is
nonzero with probability tending to one.

## Deviations

All estimates are uniform over indices within a row. Mixed moment bounds
need only be supplied for increasing pairs of indices.
-/

public section
open MeasureTheory Filter Topology
namespace Asymptotics.GenBetaRidge

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mixture_exists {m : ℕ → ℕ} {F : (n : ℕ) → Fin (m n) → Ω → ℝ}
    {B lo hi : ℕ → ℝ} (hl : Tendsto lo atTop (𝓝 1)) (hu : Tendsto hi atTop (𝓝 1))
    (hb : Tendsto (fun n ↦ B n / (m n : ℝ)) atTop (𝓝 0))
    (h : ∀ᶠ n in atTop, 0 < m n ∧ 0 ≤ B n ∧
      (∀ i, Integrable (F n i) P) ∧
      (∀ i j, Integrable (fun w ↦ F n i w * F n j w) P) ∧
      (∀ i, lo n ≤ ∫ w, F n i w ∂P) ∧
      (∀ i, (∫ w, F n i w * F n i w ∂P) ≤ B n) ∧
      (∀ i j, i < j → (∫ w, F n i w * F n j w ∂P) ≤ hi n)) :
    ∀ᶠ i in highProbability P, ∃ j, F i.1 j i.2 ≠ 0 := by
  let δ := fun n ↦ |lo n - 1| + |hi n - 1|
  have hd : Tendsto δ atTop (𝓝 0) := by
    simpa [δ] using (hl.sub_const 1).abs.add (hu.sub_const 1).abs
  have hz : Tendsto (fun n ↦ ENNReal.ofReal (B n / (m n : ℝ) + 3 * δ n)) atTop (𝓝 0) := by
    simpa using ENNReal.tendsto_ofReal (hb.add (hd.const_mul 3))
  apply highProbability_iff.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [h] with n hn
  obtain ⟨hm, hB, hf, h2, h1, hdia, hcross⟩ := hn
  have hl' : 1 - δ n ≤ lo n := by
    unfold δ
    linarith only [neg_le_abs (lo n - 1), abs_nonneg (hi n - 1)]
  have hu' : hi n ≤ 1 + δ n := by
    unfold δ
    linarith only [le_abs_self (hi n - 1), abs_nonneg (lo n - 1)]
  refine (measure_mono ?_).trans (mixture_bound hm (F n) (show 0 ≤ δ n by unfold δ; positivity)
    hB hf h2 (fun i ↦ hl'.trans (h1 i)) hdia ?_)
  · intro w hw i
    exact not_ne_iff.mp fun hne ↦ hw ⟨i, hne⟩
  intro i j hij
  rcases lt_or_gt_of_ne hij with hlt | hgt
  · exact (hcross i j hlt).trans hu'
  simp_rw [mul_comm (F n i _) (F n j _)]
  exact (hcross j i hgt).trans hu'

end Asymptotics.GenBetaRidge
end
