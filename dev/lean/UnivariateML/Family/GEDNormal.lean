module

public import UnivariateML.Family.Ged
public import UnivariateML.Family.ClosedForm
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The shape-two generalized error model in standard deviation coordinates

The full log likelihood, including its normalizer, agrees with the normal
model. Consequently the normal word checks apply to each hold and the joint fit.

## Deviations

The identities on parameter spaces use positive standard deviations. Conversion
from native words to exact observations remains external to this bridge.
-/

@[expose] public section

open Set Real

namespace UnivariateML.Ged

variable {n : ℕ}

private theorem factor_two : sdFactor 2 = √(1 / 2) := by
  have h := (Gamma_pos_of_pos (show (0 : ℝ) < 1 / 2 by norm_num)).ne'
  rw [sdFactor, show (3 / 2 : ℝ) = 1 / 2 + 1 by norm_num,
    Gamma_add_one (by norm_num), mul_div_cancel_right₀ _ h]

private theorem normalizer_two : logNormalizer 2 = -log (2 * π) / 2 := by
  rw [logNormalizer, factor_two, add_comm, Gamma_add_one (by norm_num), Gamma_one_half_eq,
    ← mul_assoc, show (2 : ℝ) * (1 / 2) = 1 by norm_num, one_mul,
    ← sqrt_div (by positivity), show π / (1 / 2) = 2 * π by ring,
    log_sqrt (by positivity), neg_div]

private theorem loss_two (z : ℝ) : loss 2 z = z ^ 2 / 2 := by
  rw [loss, factor_two, rpow_two, rpow_two, sq_sqrt (by norm_num), sq_abs]
  ring

theorem logLik_two (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hs : 0 < σ) :
    logLik 2 x (μ, σ) = Normal.logLik x μ σ := by
  rw [logLik, normalizer_two, Normal.logLik_formula _ _ hs]
  simp only [LocationScale.logLik, loss_two, div_pow, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    ← Finset.sum_div, Normal.residual]
  ring

theorem joint_two (x : Fin n → ℝ) (p : ℝ × ℝ) :
    p ∈ jointMaximizers 2 x ↔ p ∈ Normal.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ Normal.logLik x q.1 q.2) Normal.domain p := by
  change p ∈ Normal.domain ∧ IsMaxOn (logLik 2 x) Normal.domain p ↔ _
  apply and_congr_right
  intro hp
  rw [isMaxOn_iff, isMaxOn_iff]
  exact forall_congr' fun q ↦ forall_congr' fun hq ↦ by
    rw [← logLik_two x q.1 (show 0 < q.2 from hq.2),
      ← logLik_two x p.1 (show 0 < p.2 from hp.2)]

theorem heldScale_two (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hs : 0 < σ) :
    IsMaxOn (fun t ↦ logLik 2 x (t, σ)) univ μ ↔
      IsMaxOn (fun t ↦ Normal.logLik x t σ) univ μ := by
  simp only [logLik_two x _ hs]

theorem heldLocation_two (x : Fin n → ℝ) (μ σ : ℝ) :
    σ ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun s ↦ logLik 2 x (μ, s)) (Ioi 0) σ ↔
      σ ∈ Ioi (0 : ℝ) ∧ IsMaxOn (Normal.logLik x μ) (Ioi 0) σ := by
  apply and_congr_right
  intro hs
  rw [isMaxOn_iff, isMaxOn_iff]
  exact forall_congr' fun s ↦ forall_congr' fun h ↦ by
    rw [logLik_two x μ h, logLik_two x μ hs]

end UnivariateML.Ged
