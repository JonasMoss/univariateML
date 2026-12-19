module

public import Asymptotics.Families.GenBetaGammaEnvelope
public import Asymptotics.Families.GenBetaGammaTilt
import all Asymptotics.Families.GenBetaGammaEnvelope

set_option linter.style.header false

/-! # Uniform envelopes before centering the log change

The uncentered exponential admits a common positive minorant and an
integrable majorant that also handles the fourth power of the log
distance. Integrating the minorant bounds normalizers away from zero.

## Deviations

The bounds are local in the adjusted gamma chart.
-/

public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaGamma

open GenBetaGammaScore (V)
variable {q r : ℝ}
local notation "μ" => gammaMeasure q r

theorem raw_envelope (hq : 0 < q) (hr : 0 < r) :
    ∃ ρ ∈ Ioc (0 : ℝ) 1, ∃ d > (0 : ℝ), ∃ E : ℝ → ℝ, Integrable E μ ∧
      (∀ x, 0 ≤ E x) ∧ ∀ h : V, h ∈ space → ‖h‖ ≤ ρ →
        Integrable (fun y ↦ exp (changeRaw q y h)) μ ∧
        d ≤ (∫ y, exp (changeRaw q y h) ∂μ) ∧ ∀ y, y ^ 4 * exp (changeRaw q y h) ≤ E y := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  let A (x : ℝ) := q / 2 * |log x| + r / 2 * |x|
  let E (x : ℝ) := (1 + exp (1 + q / 2 * |log x| + r / 2 * |x|)) *
    (1 * (1 + |log x| + x ^ 2)) ^ 2
  have hi : Integrable E μ := GenBetaGammaTilt.tilted hq hr 1
  have he (x : ℝ) : exp (A x) ≤ 1 + exp (1 + q / 2 * |log x| + r / 2 * |x|) := by
    refine le_trans ?_ (le_add_of_nonneg_left zero_le_one)
    rw [exp_le_exp]
    unfold A
    linarith
  have hp (x : ℝ) : exp (A x) ≤ E x := by
    have h1 : 1 ≤ 1 * (1 + |log x| + x ^ 2) := by linarith [abs_nonneg (log x), sq_nonneg x]
    exact (he x).trans (le_mul_of_one_le_right (by positivity) (one_le_pow₀ h1))
  have hl : Integrable (fun x ↦ exp (-A x)) μ := by
    refine hi.mono' (by unfold A; fun_prop) (ae_of_all _ fun x ↦ ?_)
    rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
    exact (exp_le_exp.mpr (neg_le_self (by unfold A; positivity))).trans (hp x)
  have hd : 0 < ∫ x, exp (-A x) ∂μ := by
    apply (integral_pos_iff_support_of_nonneg (fun _ ↦ (exp_pos _).le) hl).mpr
    simp [Function.support, exp_ne_zero]
  have hk := K_pos q
  refine ⟨min 1 (min (q / 2) (min (r / 4) ((r / (2 * K q)) ^ 2))),
    ⟨by positivity, min_le_left _ _⟩, _, hd, E, hi, fun x ↦ (exp_pos _).le.trans (hp x), ?_⟩
  intro h _ hh
  simp only [le_min_iff] at hh
  have hb (x : ℝ) : -A x ≤ changeRaw q x h ∧ changeRaw q x h ≤ A x :=
    abs_le.mp (change_linear x hr hh.1 hh.2.1 hh.2.2.1 hh.2.2.2)
  have ht : Integrable (fun y ↦ exp (changeRaw q y h)) μ := by
    refine hi.mono' (((change_meas q).comp
      (measurable_id.prodMk (measurable_const (a := h)))).exp.aestronglyMeasurable)
      (ae_of_all _ fun x ↦ ?_)
    rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
    exact (exp_le_exp.mpr (hb x).2).trans (hp x)
  refine ⟨ht, integral_mono hl ht (fun x ↦ exp_le_exp.mpr (hb x).1), ?_⟩
  intro y
  have h2 : y ^ 2 ≤ 1 * (1 + |log y| + y ^ 2) := by linarith [abs_nonneg (log y)]
  rw [mul_comm, show (4 : ℕ) = 2 * 2 by decide, pow_mul]
  exact mul_le_mul ((exp_le_exp.mpr (hb y).2).trans (he y))
    (pow_le_pow_left₀ (sq_nonneg y) h2 2) (sq_nonneg _) (by positivity)

end Asymptotics.GenBetaGamma
end
