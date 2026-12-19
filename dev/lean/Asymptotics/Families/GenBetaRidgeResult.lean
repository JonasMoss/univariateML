module

public import Asymptotics.Families.GenBetaRidgeReduction
public import Asymptotics.Families.GenBetaRidgeSparseLimit
public import Asymptotics.Threshold.Exponential

set_option linter.style.header false

/-! # Ordinary generalized beta maximizers under exponential sampling

The exponential mean limit controls the bulk and the sparse likelihood
bound removes the upper tail simultaneously for all rates and shapes.

## Deviations

The scan estimates and the outer likelihood estimate are
explicit premises here. GenBetaRidgeSelection discharges all three.
This result concerns positive finite parameters.
It does not compare the closure or give the law of the winning power.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem bulk_eq (s : IIDSample P (expMeasure 1)) {n : ℕ} (hn : 0 < n) (w : Ω) :
    bulk (fun j : Fin n ↦ s.obs j w) = -rootNError (empiricalMean s id) (1 : ℝ)⁻¹ n w := by
  have hn' : 0 < (n : ℝ) := by positivity
  simp only [bulk, rateSum, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, mul_one, Fin.sum_univ_eq_sum_range (fun j ↦ s.obs j w),
    rootNError, empiricalMean, smul_eq_mul, id_eq, inv_one]
  field_simp
  rw [sq_sqrt hn'.le]
  ring

theorem bulk_bound (s : IIDSample P (expMeasure 1)) {R : ℕ → ℝ}
    (hR : Tendsto R atTop atTop) :
    ∀ᶠ i in highProbability P, |bulk (fun j : Fin i.1 ↦ s.obs j i.2)| ≤ R i.1 / 2 := by
  apply highProbability_iff.mpr
  refine tendsto_order.2 ⟨fun _ hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨M, _, ht⟩ := boundedInProbability_of_limit (Threshold.exponential_mean_limit
    one_pos s) η hη
  filter_upwards [ht, hR.eventually (eventually_ge_atTop (2 * M)),
    eventually_gt_atTop (0 : ℕ)] with n hh hr hn
  refine lt_of_le_of_lt (measure_mono ?_) hh
  intro w hw
  change ¬ |bulk (fun j : Fin n ↦ s.obs j w)| ≤ R n / 2 at hw
  rw [bulk_eq s hn w, abs_neg, not_le] at hw
  change M < ‖rootNError (empiricalMean s id) (1 : ℝ)⁻¹ n w‖
  rw [Real.norm_eq_abs]
  exact lt_of_le_of_lt (by linarith) hw

theorem bulk_small (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, |bulk (fun j : Fin i.1 ↦ s.obs j i.2)| ≤ radius i.1 / 2 :=
  bulk_bound s radius_atTop

/-- Score and likelihood inputs for the intermediate reduction. -/
structure Remaining {n : ℕ} (x : Fin n → ℝ) : Prop where
  upper : ∀ a ∈ powers n, |scan x a| ≤ radius n / 2
  high : ∃ b ∈ powers n, 3 * radius n / 4 ≤ (scan x b)^2 / 2
  outer : ∀ b r s : ℝ, 0 < b → b ∉ powers n → b < sparseCutoff n → 0 < r → 0 < s →
    gain x b r s - baseline x ≤ radius n / 2

theorem reduction_iid (s : IIDSample P (expMeasure 1)) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      Tendsto (fun n ↦ shapeError n (err n)) atTop (𝓝 0) ∧
      ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
        Remaining x → (∃ a l q : ℝ, Winner x a l q) ∧
          ∀ a l q : ℝ, Winner x a l q → Matches x a l q (err i.1) := by
  obtain ⟨err, he, hq, hh⟩ := reduction
  refine ⟨err, he, hq, ?_⟩
  filter_upwards [highProbability_atTop P hh, bulk_small s, sparse_cutoff s] with i hi hz hs
  intro x hx
  apply hi x
  refine ⟨⟨hz, hx.upper⟩, hx.high, ?_⟩
  intro b r t hb ho hr ht
  rcases lt_or_ge b (sparseCutoff i.1) with hl | hl
  · exact hx.outer b r t hb ho hl hr ht
  · simpa only [one_div, inv_mul_eq_div] using hs b r t hl hr ht

end
end Asymptotics.GenBetaRidge
end
