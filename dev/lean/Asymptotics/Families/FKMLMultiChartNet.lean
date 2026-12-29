module

public import Asymptotics.Families.FKMLMultiChartRemainder
public import Asymptotics.Families.FKMLPivotCost
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparison to the scalar FKML reference

## Deviations
Issue #114. The nonlinear correction to the reference score is signed.
Its cancellation uses the whole sample. The pointwise bound applies
without a domain restriction beyond the local coordinate conditions.
-/

@[expose] public section
noncomputable section
open Real Set RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart}

def multiNet (k : Bool) (q : Chart) (p u m b : ℝ) (x : V) :=
  logAt q p (multiStep k q.2.1 m (x 0) (x 1) (x 2)) - logAt q p (pivotStep k q.2.1 b 0) -
    pivotFactor k q.2.1 m b * pivotRef k q.2.1 q.2.2 u - ⟪score q.2.1 q.2.2 p, x⟫

private theorem multi_net_eq (k : Bool) (ht : 0 < q.2.1)
    (p u m b : ℝ) (x : V) (hk : k = true → q.2.1 * x 0 = x 1) :
    multiNet k q p u m b x -
      FKMLRegular.residual q (multiStep k q.2.1 m (x 0) (x 1) (x 2)) p =
      pivotNet k q p u m b 0 - FKMLRegular.residual q (pivotStep k q.2.1 m 0) p +
      multiB k q.2.1 x * pivotRef k q.2.1 q.2.2 p := by
  have he : ⟪scoreVector q.2.1 q.2.2 p, pivotUnit k⟫ = pivotRef k q.2.1 q.2.2 p := by
    cases k <;> simp [pivotUnit, pivotRef, scaleAxisSS, locAxis, scoreVector,
      EuclideanSpace.inner_single_right]
  have hb : pivotB k q.2.1 0 = 0 := by simp [pivotB]
  simp only [multiNet, pivotNet, FKMLRegular.residual, multiStep_decomp k ht m hk,
    pivotStep_decomp, inner_add_right, real_inner_smul_right, he, multi_inner, hb]
  ring

theorem multi_net_bound_closed (k : Bool) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (p u m b : ℝ) (x y : V) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2)
    (hkx : k = true → q.2.1 * x 0 = x 1) (hky : k = true → q.2.1 * y 0 = y 1) :
    multiNet k q p u m b x - multiNet k q p u b b y -
      8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
      (multiB k q.2.1 x - multiB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p ≤
      FKMLRegular.residual q (multiStep k q.2.1 m (x 0) (x 1) (x 2)) p -
      FKMLRegular.residual q (multiStep k q.2.1 b (y 0) (y 1) (y 2)) p +
      |m - b| * (2 * |pivotRef k q.2.1 q.2.2 u - pivotRef k q.2.1 q.2.2 p|) := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  linarith only [pivot_net_bound_closed k ht p u m b 0 0 hm hb,
    multi_net_eq k ht₀ p u m b x hkx, multi_net_eq k ht₀ p u b b y hky]

theorem multi_net_bound (k : Bool) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (p u m b : ℝ) (x y : V) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2)
    (hkx : k = true → q.2.1 * x 0 = x 1) (hky : k = true → q.2.1 * y 0 = y 1) :
    multiNet k q p u m b x - multiNet k q p u b b y -
      8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
      (multiB k q.2.1 x - multiB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p ≤
      FKMLRegular.residual q (multiStep k q.2.1 m (x 0) (x 1) (x 2)) p -
      FKMLRegular.residual q (multiStep k q.2.1 b (y 0) (y 1) (y 2)) p +
      |m - b| * (2 * |pivotRef k q.2.1 q.2.2 u - pivotRef k q.2.1 q.2.2 p|) :=
  multi_net_bound_closed k ⟨ht.1.le, ht.2⟩ p u m b x y hm hb hkx hky

theorem multiStep_sq_closed (k : Bool) {t m : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hm : |m| ≤ 1 / 4) {v : V} (hv : ‖v‖ ≤ 1 / 4) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2)‖ ^ 2 ≤ 6400 * (m ^ 2 + ‖v‖ ^ 2) := by
  have h := multiStep_norm_closed k ht (max_le hm hv) (le_max_left _ _) (le_max_right _ _) hk
  have h' := pow_le_pow_left₀ (norm_nonneg _) h 2
  rcases max_choice |m| ‖v‖ with he|he <;> rw [he] at h' <;>
    linarith only [h', sq_abs m, sq_nonneg m, sq_nonneg ‖v‖]

theorem multiStep_sq (k : Bool) {t m : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : |m| ≤ 1 / 4) {v : V} (hv : ‖v‖ ≤ 1 / 4) (hk : k = true → t * v 0 = v 1) :
    ‖multiStep k t m (v 0) (v 1) (v 2)‖ ^ 2 ≤ 6400 * (m ^ 2 + ‖v‖ ^ 2) :=
  multiStep_sq_closed k ⟨ht.1.le, ht.2⟩ hm hv hk

end Asymptotics.FKMLMixed
