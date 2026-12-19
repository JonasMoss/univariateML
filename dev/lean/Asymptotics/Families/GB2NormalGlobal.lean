module

public import Asymptotics.Families.GB2NormalAttainment

set_option linter.style.header false

/-! # From GB2 likelihood confinement to global fitting

The origin is feasible and has zero likelihood gain. Once every competitor
with nonnegative gain lies in a fixed chart box, a measurable maximizer in
that box also wins globally. Confinement in every neighborhood then gives
the estimator law for any measurable maximizing choice.

## Deviations

Both implications assume chart confinement at standard Gaussian truth on
the log scale. Global attainment is required only with probability tending
to one. There is no uniqueness hypothesis.
-/

@[expose] public section
open Real Filter MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

def Confined (s : IIDSample P N) : Prop :=
  ∀ ρ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ q : Chart, 0 ≤ q.2.2.2 →
    0 ≤ criterion logDensity s i.1 i.2 q → ‖q‖ ≤ ρ * √(i.1:ℝ)

def Global (s : IIDSample P N) (p : ℕ → Ω → Chart) : Prop :=
  ∀ᶠ i in highProbability P, 0 ≤ (p i.1 i.2).2.2.2 ∧
    ∀ q : Chart, 0 ≤ q.2.2.2 → criterion logDensity s i.1 i.2 q ≤
      criterion logDensity s i.1 i.2 (p i.1 i.2)

theorem criterion_zero (s : IIDSample P N) (n : ℕ) (w : Ω) :
    criterion logDensity s n w 0 = 0 := by
  simp [criterion]

variable [IsProbabilityMeasure P]

theorem global_of_confined (s : IIDSample P N) (hc : Confined s) (p : ℕ → Ω → Chart)
    (hp : ∀ n, AEMeasurable (p n) P) (hw : Global s p) : Law s p := by
  apply consistent_global_law s p hp hw
  intro ρ hρ
  filter_upwards [hc ρ hρ,hw] with i hi h
  exact hi _ h.1 ((criterion_zero s i.1 i.2).symm.le.trans (h.2 0 le_rfl))

theorem attained_of_confined (s : IIDSample P N) (hc : Confined s) :
    ∃ p : ℕ → Ω → Chart, (∀ n, AEMeasurable (p n) P) ∧ Global s p ∧ Law s p := by
  obtain ⟨p,hp,hw⟩ := local_attainment s (show (0:ℝ) ≤ 1 from zero_le_one)
  have hg : Global s p := by
    filter_upwards [hc 1 zero_lt_one] with i hi
    obtain ⟨h,_,hmax⟩ := hw i.1 i.2
    refine ⟨h,fun q hq ↦ ?_⟩
    rcases le_total 0 (criterion logDensity s i.1 i.2 q) with hq' | hq'
    · exact hmax q hq (hi q hq hq')
    · exact hq'.trans ((criterion_zero s i.1 i.2).symm.le.trans
        (hmax 0 le_rfl (by rw [norm_zero]; positivity)))
  exact ⟨p,hp,hg,global_of_confined s hc p hp hg⟩

end Asymptotics.GB2Normal
end
