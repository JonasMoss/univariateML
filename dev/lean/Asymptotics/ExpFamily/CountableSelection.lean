module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-!
# A measurable maximizing sequence for countable observations

## Deviations

The raw observations are assumed measurable. The selection has an arbitrary
fallback when the sample likelihood does not attain its maximum.
-/

public section

open MeasureTheory Set Filter

namespace Asymptotics.ExpFamily.Model

variable {X Ω : Type*} [MeasurableSpace X] [Countable X] [MeasurableSingletonClass X]
  [MeasurableSpace Ω] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem exists_countable_mle_limit (F : Model X d) {p : V} (hp : p ∈ F.domain)
    (hmin : F.MinimalAt p) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (F.law p)) (hx : ∀ i, Measurable (sample.obs i)) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability sample F.logDensity F.domain m ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (F.information p) := by
  classical
  let Fits (n : ℕ) (x : Fin n → X) (q : V) :=
    q ∈ F.domain ∧ IsMaxOn (finLogLikelihood F.logDensity x) F.domain q
  let pick (n : ℕ) (x : Fin n → X) : V :=
    if h : ∃ q, Fits n x q then h.choose else 0
  let data (n : ℕ) (ω : Ω) (i : Fin n) := sample.obs i ω
  have hdata (n : ℕ) : Measurable (data n) := Measurable.of_eval fun i ↦ hx i.val
  let m : EstimatorSequence Ω V :=
    ⟨fun n ↦ pick n ∘ data n, fun n ↦ (measurable_of_countable (f := pick n)).comp (hdata n)⟩
  let G (n : ℕ) := {ω | m.estimate n ω ∈ F.domain ∧
    IsMaxOn (sampleLogLikelihood sample F.logDensity n ω) F.domain (m.estimate n ω)}
  have he (n : ℕ) (ω : Ω) :
      sampleLogLikelihood sample F.logDensity n ω =
        finLogLikelihood F.logDensity (data n ω) :=
    funext fun q ↦ sampleLogLikelihood_eq_fin sample F.logDensity n ω q
  have hg (n : ℕ) (ω : Ω) : ω ∈ G n ↔ Fits n (data n ω) (pick n (data n ω)) := by
    simp only [G, mem_ofPred_eq, he, Fits, m, Function.comp_apply]
  have hm (n : ℕ) : MeasurableSet (G n) := by
    rw [show G n = data n ⁻¹' {x | Fits n x (pick n x)} from Set.ext (hg n)]
    exact hdata n (Set.to_countable _).measurableSet
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [F.ae_eventually_exists_mle hp hmin sample] with ω hω
    filter_upwards [hω] with n hn
    rw [he] at hn
    have h : ∃ q, Fits n (data n ω) q := hn
    rw [hg]
    simp only [pick, dite_eq_left h]
    exact h.choose_spec
  have hmax : MaximizesInProbability sample F.logDensity F.domain m :=
    tendsto_measure_compl_of_ae_eventually hm hev
  exact ⟨m, hmax, F.mle_limit hp hmin sample m hmax⟩

end Asymptotics.ExpFamily.Model
