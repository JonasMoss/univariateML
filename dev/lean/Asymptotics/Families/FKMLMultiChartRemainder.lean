module

public import Asymptotics.Families.FKMLMultiChart
public import Asymptotics.Families.FKMLMultiScore
public import Asymptotics.Families.FKMLPivotNet
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Nonlinear remainder on the mixed endpoint slice

## Deviations
Issue #114. With location fixed, the log-scale coordinate must lie in
the endpoint-preserving tangent space. With location free, the estimate
controls the interaction of log scale and shape as well as the pure
shape remainder. The normalized endpoint shift is kept exact.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {t m : ℝ} {v : V}

def multiB (k : Bool) (t : ℝ) (v : V) :=
  if k then pivotB true t (v 1)
  else pivotB false t (v 1) + ((exp (v 0) - 1) / (t + v 1) - v 0 / t)

theorem multiStep_decomp (k : Bool) (ht : 0 < t) (m : ℝ)
    (hk : k = true → t * v 0 = v 1) :
    multiStep k t m (v 0) (v 1) (v 2) =
      (pivotA k t m + multiB k t v) • pivotUnit k + multiAxis t v := by
  cases k
  · ext i
    fin_cases i <;>
      simp [multiStep, pivotA, multiB, pivotB, pivotUnit, multiAxis, locAxis]
    ring
  have he : v 0 = v 1 / t := by rw [← hk rfl, mul_div_cancel_left₀ _ ht.ne']
  have hg : (t + v 1) / t = 1 + v 1 / t := by rw [add_div, div_self ht.ne']
  ext i
  fin_cases i <;>
    simp [multiStep, pivotA, multiB, pivotB, pivotUnit, multiAxis, scaleAxisSS, he, hg] <;> ring

theorem multiB_bound_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hv : ‖v‖ ≤ 1 / 4) :
    |multiB k t v| ≤ 28 * ‖v‖ ^ 2 := by
  have hl : |v 0| ≤ ‖v‖ := PiLp.norm_apply_le v 0
  have hx : |v 1| ≤ ‖v‖ := PiLp.norm_apply_le v 1
  have hp : |pivotB k t (v 1)| ≤ 16 * ‖v‖ ^ 2 := by
    refine (pivotB_bound_closed k ht (hx.trans hv)).trans ?_
    exact mul_le_mul_of_nonneg_left (sq_le_sq.mpr (hx.trans (le_abs_self _))) (by norm_num)
  cases k
  case true =>
    simp only [multiB, ↓reduceIte]
    linarith [sq_nonneg ‖v‖]
  have ht₀ : 0 < t := by linarith [ht.1]
  have ha : 1 / 4 ≤ t + v 1 := by linarith [ht.1, (abs_le.mp hx).1]
  have ha₀ : 0 < t + v 1 := by linarith
  have hex : |(exp (v 0) - 1 - v 0) / (t + v 1)| ≤ 4 * ‖v‖ ^ 2 := by
    rw [abs_div, abs_of_pos ha₀, div_le_iff₀ ha₀]
    refine (abs_exp_sub_one_sub_id_le (hl.trans (by linarith))).trans ?_
    refine (sq_le_sq.mpr (hl.trans (le_abs_self _))).trans ?_
    linarith only [mul_le_mul_of_nonneg_right ha (sq_nonneg ‖v‖)]
  have hcross : |v 0 * v 1 / ((t + v 1) * t)| ≤ 8 * ‖v‖ ^ 2 := by
    rw [abs_div, abs_mul, abs_of_pos (mul_pos ha₀ ht₀), div_le_iff₀ (mul_pos ha₀ ht₀)]
    refine (mul_le_mul hl hx (abs_nonneg _) (norm_nonneg _)).trans ?_
    linarith only [mul_le_mul_of_nonneg_left (mul_le_mul ha ht.1 (by norm_num) ha₀.le)
      (sq_nonneg ‖v‖)]
  have he : (exp (v 0) - 1) / (t + v 1) - v 0 / t =
      (exp (v 0) - 1 - v 0) / (t + v 1) - v 0 * v 1 / ((t + v 1) * t) := by
    field_simp
    ring
  simp only [multiB, Bool.false_eq_true, ↓reduceIte, he]
  refine (abs_add_le _ _).trans ((add_le_add hp ((abs_sub _ _).trans
    (add_le_add hex hcross))).trans ?_)
  linarith

theorem multiB_bound (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hv : ‖v‖ ≤ 1 / 4) :
    |multiB k t v| ≤ 28 * ‖v‖ ^ 2 :=
  multiB_bound_closed k ⟨ht.1.le, ht.2⟩ hv

theorem multiStep_sub_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4)
    (hv : ‖v‖ ≤ 1 / 4) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2) - multiAxis t v‖ ≤ 2 * |m| + 28 * ‖v‖ ^ 2 := by
  have hu : ‖pivotUnit k‖ = 1 := by cases k <;> simp [pivotUnit, scaleAxisSS, locAxis]
  rw [multiStep_decomp k (by linarith [ht.1]) m hk, add_sub_cancel_right,
    norm_smul, hu, mul_one, norm_eq_abs]
  exact (abs_add_le _ _).trans (add_le_add (pivotA_bound_closed k ht hm) (multiB_bound_closed k ht hv))

theorem multiStep_sub (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4)
    (hv : ‖v‖ ≤ 1 / 4) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2) - multiAxis t v‖ ≤ 2 * |m| + 28 * ‖v‖ ^ 2 :=
  multiStep_sub_closed k ⟨ht.1.le, ht.2⟩ hm hv hk

theorem multiStep_norm_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1) {δ : ℝ} (hd : δ ≤ 1 / 4)
    (hm : |m| ≤ δ) (hv : ‖v‖ ≤ δ) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2)‖ ≤ 80 * δ := by
  have hh (i : Fin 3) : |v i| ≤ δ := (PiLp.norm_apply_le v i).trans hv
  have hδ := (norm_nonneg v).trans hv
  have ht₀ : 0 < t := by linarith [ht.1]
  have hl : |v 0 / t| ≤ 2 * δ := by
    rw [abs_div, abs_of_pos ht₀, div_le_iff₀ ht₀]
    linarith only [hh 0, mul_le_mul_of_nonneg_right ht.1 hδ]
  have hx : |v 1 / t ^ 2| ≤ 4 * δ := by
    rw [abs_div, abs_of_pos (by positivity : 0 < t ^ 2), div_le_iff₀ (by positivity)]
    linarith only [hh 1, mul_le_mul_of_nonneg_right
      (show 1 / 4 ≤ t ^ 2 by nlinarith [ht.1]) hδ]
  have he : ‖multiAxis t v‖ ≤ 9 * δ := by
    unfold multiAxis
    refine (norm_add_le _ _).trans ?_
    refine (add_le_add_left (norm_add_le _ _) _).trans ?_
    refine (add_le_add_left (add_le_add_left (norm_add_le _ _) _) _).trans ?_
    simp [norm_smul]
    linarith only [hh 0, hh 1, hh 2, (abs_sub _ _).trans (add_le_add hl hx)]
  refine (norm_le_norm_sub_add _ (multiAxis t v)).trans ?_
  linarith only [hδ, hm, hv, he, multiStep_sub_closed k ht (hm.trans hd) (hv.trans hd) hk,
    mul_le_mul_of_nonneg_right (hv.trans hd) (norm_nonneg v)]

theorem multiStep_norm (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {δ : ℝ} (hd : δ ≤ 1 / 4)
    (hm : |m| ≤ δ) (hv : ‖v‖ ≤ δ) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2)‖ ≤ 80 * δ :=
  multiStep_norm_closed k ⟨ht.1.le, ht.2⟩ hd hm hv hk

end Asymptotics.FKMLMixed
