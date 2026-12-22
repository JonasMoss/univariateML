module

public import UnivariateML.Generic.ScoreBracket
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Held-shape GB2 and Burr on the log scale

For positive excesses above a held threshold use their logarithms as x,
log scale as location and shape2 as precision. Take (A, B) = (shape1, shape3)
for GB2 and F-Pareto, (shape1, 1) for Burr XII and Pareto IV, or (1, shape1)
for inverse Burr. The normalizing constant drops out when A and B are held.

## Deviations
Results concern the transformed real objective directly. The change of
variables, face inequalities and rounding of the output are separate obligations.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic

open Set Real LocationScale LocationScale.Score

noncomputable section

variable {A B : ℝ} {n : ℕ} {x : Fin n → ℝ}

def loss (A B t : ℝ) := (A + B) * log (1 + exp t) - B * t

def psi (A B t : ℝ) := A - (A + B) / (1 + exp t)

theorem psi_eq (A B t : ℝ) : psi A B t = (A * exp t - B) / (1 + exp t) := by
  unfold psi
  field_simp
  ring

theorem loss_deriv (A B t : ℝ) : HasDerivAt (loss A B) (psi A B t) t := by
  have h := ((((hasDerivAt_exp t).const_add 1).log (by positivity)).const_mul
    (A + B)).sub ((hasDerivAt_id t).const_mul B)
  change HasDerivAt (loss A B) ((A + B) * (exp t / (1 + exp t)) - B * 1) t at h
  convert h using 1
  unfold psi
  field_simp
  ring

theorem psi_strict (hA : 0 < A) (hB : 0 < B) : StrictMono (psi A B) := by
  intro x y h
  exact sub_lt_sub_left (div_lt_div_of_pos_left (add_pos hA hB)
    (by positivity : 0 < 1 + exp x) (add_lt_add_right (exp_lt_exp.mpr h) _)) _

theorem psi_continuous (A B : ℝ) : Continuous (psi A B) := by
  unfold psi
  exact continuous_const.sub (continuous_const.div
    (continuous_const.add continuous_exp) (fun t ↦ by positivity))

private theorem tail (hA : 0 < A) (hB : 0 < B) : LinearLowerBound (loss A B) := by
  refine ⟨min A B, lt_min hA hB, 0, fun t ↦ ?_⟩
  rw [sub_zero, loss]
  rcases le_total 0 t with ht | ht
  · rw [abs_of_nonneg ht]
    have h := log_le_log (exp_pos t) (show exp t ≤ 1 + exp t by linarith)
    rw [log_exp] at h
    apply le_trans (mul_le_mul_of_nonneg_right (min_le_left A B) ht)
    linarith only [mul_le_mul_of_nonneg_left h (add_pos hA hB).le]
  · rw [abs_of_nonpos ht]
    apply le_trans (mul_le_mul_of_nonneg_right (min_le_right A B) (neg_nonneg.mpr ht))
    have h := log_nonneg (show 1 ≤ 1 + exp t by linarith only [exp_pos t])
    linarith only [mul_nonneg (add_pos hA hB).le h]

theorem existsUnique_mle (hA : 0 < A) (hB : 0 < B) (hx : Nonconstant x) :
    ∃! p, p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p := by
  apply LocationScale.existsUnique_mle _ (tail hA hB) hx
  apply StrictMono.strictConvexOn_univ_of_deriv
    (continuous_iff_continuousAt.mpr fun t ↦ (loss_deriv A B t).continuousAt)
  intro u v huv
  rw [(loss_deriv A B u).deriv, (loss_deriv A B v).deriv]
  exact psi_strict hA hB huv

theorem bracket {l u a b : ℝ} (hA : 0 < A) (hB : 0 < B) (hx : Nonconstant x)
    (hc : l ≤ u) (ha : 0 < a) (hk : a ≤ b)
    (hl : ∀ k ∈ Icc a b, 0 ≤ loc (psi A B) x l k)
    (hu : ∀ k ∈ Icc a b, loc (psi A B) x u k ≤ 0)
    (hlo : ∀ c ∈ Icc l u, spread (psi A B) x c a ≤ 0)
    (hhi : ∀ c ∈ Icc l u, 0 ≤ spread (psi A B) x c b)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p) :
    p.1 ∈ Icc l u ∧ p.2⁻¹ ∈ Icc a b :=
  Score.bracket (loss_deriv A B) (psi_strict hA hB) (psi_continuous A B)
    hx hc ha hk hl hu hlo hhi hp

end

end UnivariateML.AsymmetricLogistic
