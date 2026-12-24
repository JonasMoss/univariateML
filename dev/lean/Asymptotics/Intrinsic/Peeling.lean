module

public import Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# Localization from first-moment ball bounds

For one sample size take D to be n times squared Hellinger distance and
F to be the centered sum of doubled root increments. The trial type may
already be restricted to a fixed Hellinger neighborhood. Following the
dyadic argument in Chaining.EnergyPeeling, sum in radius rather than energy.

## Deviations

The tail bound on balls is an input. The estimate only controls fits
inside the comparison domain beating truth up to one unit of total loss.
Outer measures suffice, including for a data-dependent choice of trial.
-/

public section

open MeasureTheory Set Asymptotics.LocalRootExtended
open scoped ENNReal

namespace Asymptotics.Intrinsic

/-- Ball tails of order inverse radius suffice for a simultaneous rate.
The constant is independent of sample size and the trial type. -/
theorem radius_peeling {Ω Z : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : Z → ℝ} {F : Ω → Z → ℝ} {C M : ℝ}
    (hC : 0 ≤ C) (hM : 2 ≤ M)
    (tail : ∀ r : ℝ, 2 ≤ r →
      P {ω | ∃ z, D z ≤ 4 * r ^ 2 ∧ r ^ 2 / 2 ≤ F ω z} ≤ ENNReal.ofReal (C / r)) :
    P {ω | ∃ z, M ^ 2 ≤ D z ∧ D z ≤ F ω z + 1} ≤ ENNReal.ofReal (C / M) * 2 := by
  have hm : 0 < M := by linarith
  let r (j : ℕ) := M * 2 ^ j
  let bad (j : ℕ) := {ω | ∃ z, D z ≤ 4 * r j ^ 2 ∧ r j ^ 2 / 2 ≤ F ω z}
  have hr (j : ℕ) : 2 ≤ r j :=
    hM.trans (le_mul_of_one_le_right hm.le (one_le_pow₀ (by norm_num)))
  have hb (j : ℕ) : P (bad j) ≤ ENNReal.ofReal (C / M) * (2⁻¹ : ℝ≥0∞) ^ j := by
    refine (tail (r j) (hr j)).trans_eq ?_
    rw [show C / r j = C / M * (2⁻¹ : ℝ) ^ j by unfold r; rw [inv_pow]; field_simp,
      ENNReal.ofReal_mul (by positivity), ENNReal.ofReal_pow (by positivity),
      ENNReal.ofReal_inv_of_pos (by norm_num)]
    norm_num
  have hcover : {ω | ∃ z, M ^ 2 ≤ D z ∧ D z ≤ F ω z + 1} ⊆ ⋃ j, bad j := by
    rintro ω ⟨z, hz, hf⟩
    obtain ⟨j, hlo, hhi⟩ := exists_nat_pow_near
      ((one_le_div (sq_pos_of_pos hm)).mpr hz) (by norm_num : (1 : ℝ) < 4)
    have he : r j ^ 2 = 4 ^ j * M ^ 2 := by
      unfold r
      rw [mul_pow, ← pow_mul, mul_comm j, pow_mul]
      ring
    have hl : r j ^ 2 ≤ D z := he.le.trans ((le_div_iff₀ (sq_pos_of_pos hm)).mp hlo)
    rw [pow_succ (4 : ℝ) j] at hhi
    have hu := (div_lt_iff₀ (sq_pos_of_pos hm)).mp hhi
    refine mem_iUnion.mpr ⟨j, z, ?_, ?_⟩
    · rw [he]
      linarith only [hu]
    · nlinarith only [hl, hf, hr j, sq_nonneg (r j - 2)]
  calc
    _ ≤ P (⋃ j, bad j) := measure_mono hcover
    _ ≤ ∑' j, P (bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ENNReal.ofReal (C / M) * (2⁻¹ : ℝ≥0∞) ^ j := tsum_le_tsum hb
    _ = _ := by rw [ENNReal.tsum_mul_left, ENNReal.tsum_geometric_two]

/-- Finite-sample localization on any domain of trial densities. The bad
event includes positivity at the observed truth, so no measurability or
global positivity assumption on the observation maps is needed. -/
theorem sample_localization {Ω X ι : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {μ : Measure X} {p : X → ℝ} (Q : Set (X → ℝ))
    (s : Finset ι) (x : Ω → ι → X) {C M : ℝ}
    (hp : Measurable p) (hpn : ∀ y, 0 ≤ p y)
    (hpi : Integrable p μ) (hp1 : (∫ y, p y ∂μ) = 1)
    (hq : ∀ q ∈ Q, Measurable q ∧ (∀ y, 0 ≤ q y) ∧ Integrable q μ ∧
      (∫ y, q y ∂μ) = 1)
    (hC : 0 ≤ C) (hM : 2 ≤ M)
    (tail : ∀ r : ℝ, 2 ≤ r →
      P {ω | ∃ q : Q, s.card * hellingerSq μ p q.val ≤ 4 * r ^ 2 ∧
        r ^ 2 / 2 ≤ fluctuation s (x ω) μ p q.val} ≤ ENNReal.ofReal (C / r)) :
    P {ω | (∀ i ∈ s, 0 < p (x ω i)) ∧ ∃ q ∈ Q, M ^ 2 ≤ s.card * hellingerSq μ p q ∧
      (((∑ i ∈ s, Real.log (p (x ω i))) - 1 : ℝ) : EReal) ≤
        ∑ i ∈ s, densityLog (q (x ω i))} ≤ ENNReal.ofReal (C / M) * 2 := by
  refine le_trans (measure_mono ?_) (radius_peeling (P := P)
    (D := fun q : Q ↦ s.card * hellingerSq μ p q.val)
    (F := fun ω q ↦ fluctuation s (x ω) μ p q.val) hC hM tail)
  rintro ω ⟨hx, q, hmem, hfar, hfit⟩
  obtain ⟨hm, hn, hi, h1⟩ := hq q hmem
  have h := EReal.coe_le_coe_iff.mp (hfit.trans (sample_bound s (x ω) hp hm hpn hn
    hpi hi hp1 h1 hx))
  refine ⟨⟨q, hmem⟩, hfar, ?_⟩
  change s.card * hellingerSq μ p q ≤ fluctuation s (x ω) μ p q + 1
  linarith only [h]

end Asymptotics.Intrinsic

end
