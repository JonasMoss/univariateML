module

public import Asymptotics.Families.GenBetaRidgeThreshold
public import Asymptotics.Families.GenBetaRidgeGap
public import Asymptotics.Face.BoundProbability
import Asymptotics.Families.GenBetaRidgeScanMoment

set_option linter.style.header false

/-! # Negligible excursions on omitted grid points

A Gaussian tail bound at a slightly lower level controls both signs
of the sample scan. The level difference absorbs the shift in the
finite grid comparison.

## Deviations

The estimate is for deterministic finite grids inside the central
window. It does not include interpolation between grid points.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem negligible_grid (s : IIDSample P (expMeasure 1)) (x : ℝ)
    {J : ℕ → Type} [∀ n, Fintype (J n)] (t : ∀ n, J n → ℝ)
    (ht : ∀ᶠ n : ℕ in atTop, (Fintype.card (J n) : ℝ) ≤ 2 * log n * sqrt (log n) ∧
      ∀ j, t n j ∈ window n)
    {e : ℕ → ℝ} (he : Tendsto e atTop (𝓝 0))
    (hg : ∀ᶠ n in atTop, (gridGaussian (fun i : Bool × J n ↦ exp (t n i.2))).real
      {w | ∃ i, level (x - 1) n < signs i.1 * w i} ≤ e n) :
    ∀ᶠ i in highProbability P, ∀ j,
      |scan (fun k : Fin i.1 ↦ s.obs k i.2) (exp (t i.1 j))| ≤ level x i.1 := by
  obtain ⟨d, hd, hc⟩ := grid_comparison.{_, 0} s 4
  have hl : Tendsto (fun n ↦ ENNReal.ofReal (e n + d n)) atTop (𝓝 0) := by
    simpa using ENNReal.tendsto_ofReal (he.add hd)
  apply highProbability_iff.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [ht, hg, hc, level_gap (show x - 1 < x by linarith)] with n hn hgn hcn hgap
  let a (i : Bool × J n) := exp (t n i.2)
  let X (w : Ω) (i : Bool × J n) := scan (fun k : Fin n ↦ s.obs k w) (a i)
  let E := {w : Ω | ∀ i, signs i.1 * X w i ≤ level x n}
  let G := {w : Bool × J n → ℝ | ∀ i, signs i.1 * w i ≤ level x n - padding n}
  have hsize : (Fintype.card (Bool × J n) : ℝ) ≤ 4 * log n * sqrt (log n) := by
    simp only [Fintype.card_prod, Fintype.card_bool, Nat.cast_mul, Nat.cast_ofNat]
    linarith only [hn.1]
  have hp : (gridGaussian a).real G - d n ≤ P.real E := by
    have h := (hcn hsize a (fun i ↦ Or.inr ⟨_, hn.2 i.2, rfl⟩)
      (fun i ↦ signs i.1) (fun i ↦ signs_abs i.1) (fun _ ↦ level x n)).1
    simpa only [a, G, E, X, statistic, exp_ne_zero, ↓reduceIte] using h
  have hm : NullMeasurableSet E P := by
    unfold E
    rw [ofPred_forall]
    exact NullMeasurableSet.iInter fun i ↦ nullMeasurableSet_le
      ((scan_memLp_four s n (exp_pos (t n i.2))).aemeasurable.const_mul _) aemeasurable_const
  have hG : MeasurableSet G := by
    unfold G
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ measurableSet_le (by fun_prop) measurable_const
  have htail : (gridGaussian a).real Gᶜ ≤ e n := by
    refine (measureReal_mono ?_).trans hgn
    intro w hw
    change ¬ ∀ i, signs i.1 * w i ≤ level x n - padding n at hw
    push Not at hw
    obtain ⟨i, hi⟩ := hw
    exact ⟨i, by linarith only [hi, hgap, show 0 ≤ padding n by unfold padding; positivity]⟩
  have hf : P.real Eᶜ ≤ e n + d n := by
    rw [measureReal_compl₀ hm, probReal_univ]
    rw [probReal_compl_eq_one_sub hG] at htail
    linarith only [hp, htail]
  refine (measure_mono (t := Eᶜ) ?_).trans ?_
  · intro w hw hw'
    apply hw
    intro j
    apply abs_le.mpr
    constructor
    · simpa [signs, X, a, neg_le] using hw' (false, j)
    · simpa [signs, X, a] using hw' (true, j)
  rw [← ofReal_measureReal (measure_ne_top P Eᶜ)]
  exact ENNReal.ofReal_le_ofReal hf

theorem gap_sample (s : IIDSample P (expMeasure 1)) (x : ℝ)
    {J : ℕ → Type} [∀ n, Fintype (J n)] (t : ∀ n, J n → ℝ)
    (ht : ∀ᶠ n : ℕ in atTop, (Fintype.card (J n) : ℝ) ≤ 2 * log n * sqrt (log n) ∧
      ∀ j, t n j ∈ window n ∧ omitted n (t n j)) :
    ∀ᶠ i in highProbability P, ∀ j,
      |scan (fun k : Fin i.1 ↦ s.obs k i.2) (exp (t i.1 j))| ≤ level x i.1 := by
  obtain ⟨e, he, hg⟩ := gap_tail (x - 1)
  refine negligible_grid s x t (ht.mono fun _ h ↦ ⟨h.1, fun j ↦ (h.2 j).1⟩) he ?_
  filter_upwards [ht, hg] with n hn hgn
  exact hgn (t n) (fun j ↦ (hn.2 j).2)

end Asymptotics.GenBetaRidge
end
