module

public import Asymptotics.Families.EdgePath
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import Mathlib.MeasureTheory.Measure.Haar.Unique

set_option linter.style.header false

/-!
# Finite prefixes of spacings and arrivals

From a finite vector of spacings, take successive partial sums and put them
in window order. Consecutive differences recover the spacings. Thus the
map is a linear isomorphism and pulls Lebesgue null sets back to null sets.

## Deviations

The result is deterministic. It transfers null sets without computing a
Jacobian or assuming any particular law of spacings.
-/

@[expose] public section

open MeasureTheory

noncomputable section

namespace Asymptotics.ThinEdge

def clock (w : ℕ → ℝ) (n : ℕ) : ℝ := ∑ i ∈ Finset.range (n + 1), w i

private def partialClock (k n : ℕ) : (Fin (k + 2) → ℝ) →ₗ[ℝ] ℝ :=
  ∑ i ∈ Finset.range (n + 1), if h : i < k + 2 then LinearMap.proj ⟨i, h⟩ else 0

private theorem partialClock_eq (k : ℕ) (w : ℕ → ℝ) {n : ℕ} (hn : n ≤ k + 1) :
    partialClock k n (fun j ↦ w j.val) = clock w n := by
  rw [partialClock, LinearMap.sum_apply, clock]
  refine Finset.sum_congr rfl fun i hi ↦ ?_
  rw [dite_eq_left ((Finset.mem_range.mp hi).trans_le (Nat.succ_le_succ hn))]
  rfl

private def prefixMap (k : ℕ) : (Fin (k + 2) → ℝ) →ₗ[ℝ] Window k :=
  ((LinearMap.pi fun i : Fin k ↦ partialClock k (i.val + 1)).prod
    (partialClock k (k + 1))).prod (partialClock k 0)

private theorem prefixMap_injective (k : ℕ) : Function.Injective (prefixMap k) := by
  intro w v he
  have hall (n : ℕ) (hn : n ≤ k + 1) : partialClock k n w = partialClock k n v := by
    rcases hn.eq_or_lt with rfl | h
    · exact congrArg (fun z ↦ z.1.2) he
    cases n with
    | zero => exact congrArg Prod.snd he
    | succ i => exact congrArg (fun z ↦ z.1.1 ⟨i, Nat.lt_of_succ_lt_succ h⟩) he
  funext i
  obtain ⟨n, hn⟩ := i
  have ha := hall n (Nat.le_of_lt_succ hn)
  cases n with
  | zero => simpa [partialClock] using ha
  | succ n =>
    have hb := hall n (by omega)
    rw [partialClock, Finset.sum_range_succ, dite_eq_left hn, LinearMap.add_apply,
      LinearMap.add_apply] at ha
    change partialClock k n w + w ⟨n + 1, hn⟩ = partialClock k n v + v ⟨n + 1, hn⟩ at ha
    exact add_left_cancel (hb ▸ ha)

theorem prefix_change (k : ℕ) :
    ∃ f : (Fin (k + 2) → ℝ) → Window k, QuasiMeasurePreserving f volume volume ∧
      ∀ w : ℕ → ℝ, f (fun j ↦ w j.val) = window (clock w) k := by
  have hdim : Module.finrank ℝ (Fin (k + 2) → ℝ) = Module.finrank ℝ (Window k) := by
    simp [Window, Module.finrank_prod]
  let e := (LinearEquiv.ofInjectiveOfFinrankEq (prefixMap k)
    (prefixMap_injective k) hdim).toContinuousLinearEquiv
  refine ⟨e, ⟨e.continuous.measurable.aemeasurable, ?_⟩, ?_⟩
  · let : (volume : Measure (Window k)).IsAddHaarMeasure :=
      Measure.prod.instIsAddHaarMeasure
        ((volume : Measure (Fin k → ℝ)).prod (volume : Measure ℝ)) (volume : Measure ℝ)
    exact Measure.absolutelyContinuous_isAddHaarMeasure (volume.map e) volume
  · intro w
    change prefixMap k (fun j ↦ w j.val) = _
    exact Prod.ext (Prod.ext (funext fun i ↦ partialClock_eq k w (by omega))
      (partialClock_eq k w le_rfl)) (partialClock_eq k w (Nat.zero_le _))

end Asymptotics.ThinEdge

end
