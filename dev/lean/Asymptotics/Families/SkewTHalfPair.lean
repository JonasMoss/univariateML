module

public import Asymptotics.Families.SkewTHalfCoupling
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Joint transport of two skew-t estimators

A single conditional draw transports the pair of estimates given the
ordered observations. This preserves the dependence needed to compare
their likelihoods, even if either tie rule uses the observation order.

## Deviations

The transfer holds separately for each sample size. The statistic may
use both estimates but must be symmetric in the data argument.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfPair
open HalfStudentFiniteTruth (Q)
open TwoPieceStudentRegular (V)
open SkewTHalfRace (obs)
open SkewTHalfWin (data)
open SkewTHalfCoupling

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {b t : ℝ}

theorem pair (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m r : EstimatorSequence Ω V) :
    ∃ W U : ℕ → Z → V, Coupled s m W ∧ Coupled s r U ∧
      ∀ {n : ℕ} {f : (Fin n → ℝ) → V × V → ℝ}, Measurable (Function.uncurry f) →
        (∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) →
        R.map (fun z ↦ f (obs b t n z.1) (W n z, U n z)) =
          P.map (fun ω ↦ f (data s n ω) (m.estimate n ω, r.estimate n ω)) := by
  let p : EstimatorSequence Ω (V × V) :=
    ⟨fun n ω ↦ (m.estimate n ω, r.estimate n ω),
      fun n ↦ (m.measurable_estimate n).prodMk (r.measurable_estimate n)⟩
  obtain ⟨T, hT⟩ := couple hb ht s p
  have projection_law (n : ℕ) (proj : V × V → V) (hproj : Measurable proj) :
      R.map (fun z ↦ (sorted (obs b t n z.1), proj (T n z))) =
        P.map (fun ω ↦ (sorted (data s n ω), proj (p.estimate n ω))) :=
    hT.map_eq hb ht (f := fun y q ↦ (sorted y, proj q))
      (((sorted_measurable n).comp measurable_fst).prodMk (hproj.comp measurable_snd))
      (fun _ _ _ ↦ Prod.ext Tuple.comp_perm_comp_sort_eq_comp_sort rfl)
  refine ⟨fun n z ↦ (T n z).1, fun n z ↦ (T n z).2,
    ⟨fun n ↦ (hT.meas n).fst, fun n ↦ projection_law n _ measurable_fst⟩,
    ⟨fun n ↦ (hT.meas n).snd, fun n ↦ projection_law n _ measurable_snd⟩, ?_⟩
  intro n f hf hp
  exact hT.map_eq hb ht hf hp

end Asymptotics.SkewTHalfPair
end
