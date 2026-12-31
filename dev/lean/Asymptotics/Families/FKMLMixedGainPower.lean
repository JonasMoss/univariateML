module

public import Asymptotics.Families.FKMLMixedGainSum
public import Asymptotics.Families.FKMLMixedPeak
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Families.FKMLShiftCompare
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The mixed FKML likelihood and its compensated log-gap process

The exact nonlinear remainder is the compensated log-gap objective
minus the linear score at truth. Tightness at the reference fit thus
suffices to control the relative error. The centered smooth score tends
to zero at the faster endpoint rate.

## Deviations
One shape strictly between one half and one, the other in [-1, 1/2).
The pathwise comparison requires the displayed bounds on the shift,
compensated objective, truth score and smooth remainder.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r R K ε δ : ℝ}

theorem fast_rates (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hR : 0 < R) (hK : 0 < K) (hε : 0 < ε) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |(n : ℝ) ^ t * b| ≤ R →
      |b| ≤ δ ∧ R / √(n : ℝ) ≤ δ ∧ K * n * b ^ 2 ≤ ε / 2 := by
  filter_upwards [rates (R := R) ht.1 hK hε hδ] with n hn b hb
  have ht₀ : 0 < t := by linarith [ht.1]
  have he : |(n : ℝ) ^ t * -(t * b)| ≤ R := by
    rw [mul_neg, abs_neg, mul_left_comm, abs_mul, abs_of_pos ht₀]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans hb
  obtain ⟨_, h₁, h₂, h₃⟩ := hn b R he (abs_of_pos hR).le
  exact ⟨h₁, (le_abs_self _).trans h₂, h₃⟩

theorem objective_eq (g : IIDSample P (gapLaw t r)) (n : ℕ) (w : Ω) (z : ℝ) :
    FKMLJoint.objective t r g n w z = z * residualAt g n w 0 +
      (1/t-1) * Edge.Gaussian.logRemainder ((n : ℝ)^t) n (fun i ↦ g.obs i w) z := by
  simp only [FKMLJoint.objective, Edge.Window.sampleLog, Edge.Window.logMark,
    Edge.Window.sampleDistance, residualAt, Edge.score, rate, Edge.Gaussian.logRemainder,
    add_zero, Finset.sum_sub_distrib]
  simp only [div_eq_mul_inv, ← Finset.mul_sum]
  ring

theorem power_expansion (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hR : 0 < R) (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ i, g.obs i w = gap t r (s.obs i w)) →
      |scaledSum s (remainder t r) t n w| ≤ ε / 4 / R →
      |residualAt g n w 0| ≤ R →
      ∀ m : ℝ, |(n : ℝ)^t * m| ≤ R →
      |FKMLJoint.objective t r g n w ((n : ℝ)^t * m)| ≤ R →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = gap t r (s.obs i w) + m) →
      |logChange t r n (fun i ↦ s.obs i w) u -
        FKMLJoint.objective t r g n w ((n : ℝ)^t * m)| ≤ ε := by
  let η := ε / 4 / (R + R * R)
  have hη : 0 < η := by unfold η; positivity
  have ht' : t ∈ Ico (1/2 : ℝ) 1 := ⟨ht.1.le, ht.2⟩
  obtain ⟨C, hC, h⟩ := sample_gap_bound ht' hr hη
  obtain ⟨K, hK, hW⟩ := weight_control_closed s hr.2 ht' hR hC
  filter_upwards [hW, sample_interior s] with w hw hp
  filter_upwards [hw, fast_rates ht hR hK hε one_pos, eventually_gt_atTop 0]
    with n hn hk hn₀ hobs hD hP m hm hobj u hu
  let p := fun i ↦ s.obs i w
  let z := (n : ℝ)^t * m
  have hN : 0 < (n : ℝ)^t := by positivity
  have hm' : z/(n : ℝ)^t = m := mul_div_cancel_left₀ _ hN.ne'
  have H := h n p u ((n : ℝ)^t) z (fun i _ ↦ hp i) (fun i hi ↦ (hu i hi).1)
    (fun i hi ↦ by rw [hm']; exact (hu i hi).2)
    (fun i hi ↦ .inr (by rw [hm']; exact hn.2 i hi m ((le_abs_self _).trans hm)))
  dsimp only at H
  rw [hm'] at H
  have he := objective_eq g n w z
  have hg : (fun i ↦ g.obs i w) = fun i ↦ gap t r (p i) := funext hobs
  rw [hg] at he
  have hv : Edge.score (gapLaw t r) (1/t) ((n : ℝ)^t) n (fun i ↦ gap t r (p i)) 0 =
      residualAt g n w 0 := by rw [residualAt, rate, hg]
  rw [hv, show (1/t-1) * Edge.Gaussian.logRemainder ((n : ℝ)^t) n
      (fun i ↦ gap t r (p i)) z = FKMLJoint.objective t r g n w z - z * residualAt g n w 0
        by linarith only [he]] at H
  have hd : |m * ∑ i ∈ Finset.range n, remainder t r (p i)| ≤ ε/4 := by
    rw [show m * (∑ i ∈ Finset.range n, remainder t r (p i)) =
        scaledSum s (remainder t r) t n w * z by unfold scaledSum p z; field_simp, abs_mul]
    exact (mul_le_mul hD hm (abs_nonneg _) (by positivity)).trans (div_mul_cancel₀ _ hR.ne').le
  have hc : (∑ i ∈ Finset.range n, (C + 300 * FKMLMixed.weight r (p i))) * m^2 / 2 ≤ ε/4 := by
    linarith only [(hk m hm).2.2, mul_le_mul_of_nonneg_right hn.1 (sq_nonneg m)]
  have hprod : |z * residualAt g n w 0| ≤ R * R := by
    rw [abs_mul]
    exact mul_le_mul hm hP (abs_nonneg _) hR.le
  have hlow : -(R + R*R) ≤ FKMLJoint.objective t r g n w z - z * residualAt g n w 0 := by
    linarith only [(abs_le.mp hobj).1, (abs_le.mp hprod).2]
  have hh := mul_le_mul_of_nonneg_left hlow hη.le
  rw [mul_neg, show η * (R+R*R) = ε/4 from div_mul_cancel₀ _ (by positivity)] at hh
  rw [abs_le] at hd H ⊢
  constructor <;> linarith only [hd, H, hc, hh, hε]

end Asymptotics.FKMLMixed
