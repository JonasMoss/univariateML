module

public import Asymptotics.Families.GenBetaRidgeIntermediate

set_option linter.style.header false

/-! # Bounding the two outer intervals of log power

A fourth moment tail on every unit interval suffices on both outer
intervals. Their combined length is at most twenty times log log n.
The choice of the outer radius makes the union bound tend to zero.

## Deviations

The unit interval estimate is an explicit hypothesis. This argument
controls powers from two through n outside the central window.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem continuous_scan (n : ℕ) (x : Fin n → ℝ) :
    Continuous (fun t ↦ scan x (exp t)) := by
  by_cases hn : n = 0
  · simp [hn, scan, continuous_const]
  have hpos : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hi := info_pos
  have hc : Continuous (fun t ↦ center (1 / exp t)) := by
    unfold center
    refine Continuous.sub ?_ continuous_const
    apply continuous_iff_continuousAt.2
    intro t
    exact (psi_deriv_series (show 0 < 1 + 1 / exp t by positivity)).continuousAt.comp
      (f := fun u ↦ 1 + 1 / exp u) (by fun_prop (disch := positivity))
  unfold scan shapeSum
  refine Continuous.div (continuous_finsetSum _ fun j _ ↦ Continuous.add ?_ hc)
    ((continuous_const.div Real.continuous_exp (fun t ↦ (exp_pos _).ne')).sqrt)
    (fun t ↦ by positivity)
  by_cases hj : x j = 0
  · simp [hj, continuous_const]
  unfold kernel
  refine Continuous.log (by fun_prop (disch := positivity)) ?_
  intro t h
  simpa [hj] using (sub_eq_zero.mp h).symm

def StripBound (P : Measure Ω) (s : IIDSample P (expMeasure 1)) (K : ℝ) : Prop :=
  ∀ (n : ℕ) (u v R : ℝ), log 2 ≤ u → v ≤ log n → u ≤ v → v ≤ u + 1 → 0 < R →
    P {w | ∃ t ∈ Icc u v, R < |scan (fun i : Fin n ↦ s.obs i w) (exp t)|} ≤
      ENNReal.ofReal (K / R ^ 4)

theorem strip_union {s : IIDSample P (expMeasure 1)} {K u v R : ℝ} {n : ℕ}
    (hk : 0 < K) (h : StripBound P s K) (hu : log 2 ≤ u) (hv : v ≤ log n)
    (hl : v - u ≤ 10 * radius n) (hr : 1 ≤ radius n) (hR : 0 < R) :
    P {w | ∃ t ∈ Icc u v, R < |scan (fun i : Fin n ↦ s.obs i w) (exp t)|} ≤
      ENNReal.ofReal (11 * radius n * (K / R ^ 4)) := by
  by_cases huv : u ≤ v
  · let N := ⌊v - u⌋₊ + 1
    let E (i : ℕ) := {w | ∃ t ∈ Icc (u + i) (min (u + i + 1) v),
      R < |scan (fun j : Fin n ↦ s.obs j w) (exp t)|}
    have hh (i : ℕ) (hi : i ∈ Finset.range N) : P (E i) ≤ ENNReal.ofReal (K / R ^ 4) := by
      have hi' : i ≤ ⌊v - u⌋₊ := Nat.le_of_lt_succ (Finset.mem_range.mp hi)
      have hi'' : (i : ℝ) ≤ v - u :=
        (Nat.cast_le.mpr hi').trans (Nat.floor_le (sub_nonneg.mpr huv))
      exact h n _ _ R (by linarith) ((min_le_right _ _).trans hv)
        (le_min (by linarith) (by linarith)) (min_le_left _ _) hR
    refine (measure_mono (t := ⋃ i ∈ Finset.range N, E i) ?_).trans
      ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum hh).trans ?_))
    · rintro w ⟨t, ht, hw⟩
      refine mem_iUnion₂.mpr ⟨⌊t - u⌋₊, Finset.mem_range.mpr (Nat.lt_succ_of_le
        (Nat.floor_mono (sub_le_sub ht.2 (le_refl u)))), t, ⟨?_, le_min ?_ ht.2⟩, hw⟩
      · linarith [Nat.floor_le (sub_nonneg.mpr ht.1)]
      · linarith [Nat.lt_floor_add_one (t - u)]
    rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← ENNReal.ofReal_natCast,
      ← ENNReal.ofReal_mul (by positivity)]
    apply ENNReal.ofReal_le_ofReal
    refine mul_le_mul_of_nonneg_right ?_ (by positivity)
    unfold N
    rw [Nat.cast_add, Nat.cast_one]
    linarith [Nat.floor_le (sub_nonneg.mpr huv)]
  · simp [Icc_eq_empty_of_lt (lt_of_not_ge huv)]

end
end Asymptotics.GenBetaRidge
end
