module

public import Asymptotics.Families.EdgeBothFit
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Thin width at half-Laplace contact

The shape-one profile has widths on the unit circle and join one
plus their difference. Solving for thin width at join y selects the
root passing through zero.

## Deviations

The root formula inverts the join only locally at the true endpoint.
-/

@[expose] public section

open Real Filter Topology Set
namespace Asymptotics.ThinEdge

noncomputable def lapRoot (y : ℝ) := (y - 1 + sqrt (2 - (1 - y) ^ 2)) / 2

@[simp] theorem lapRoot_zero : lapRoot 0 = 0 := by norm_num [lapRoot]

theorem lapRoot_deriv : HasDerivAt lapRoot 1 0 := by
  have h := hasDerivAt_id' (0 : ℝ)
  have hd := (((h.const_sub 1).pow 2).const_sub 2).sqrt (by norm_num)
  apply (((h.sub_const 1).add hd).div_const 2).congr_deriv
  norm_num

theorem lapRoot_tendsto : Tendsto lapRoot (𝓝 0) (𝓝 0) := by
  simpa using lapRoot_deriv.continuousAt.tendsto

theorem lapRoot_local :
    ∀ᶠ y in 𝓝 0, lapJoin (lapRoot y) = y ∧ (0 < y → 0 < lapRoot y) := by
  filter_upwards [Ioo_mem_nhds (by norm_num : (-1 / 4 : ℝ) < 0)
    (by norm_num : (0 : ℝ) < 1 / 4)] with y hy
  have hp : 0 < 2 - (1 - y) ^ 2 := by
    nlinarith only [hy.1, hy.2, mul_pos (sub_pos.mpr hy.1) (sub_pos.mpr hy.2)]
  have hs := sq_sqrt hp.le
  have hn := sqrt_pos.mpr hp
  constructor
  · have he : 1 - lapRoot y ^ 2 = (1 + lapRoot y - y) ^ 2 := by
      unfold lapRoot
      linarith only [hs]
    have hv : 0 ≤ 1 + lapRoot y - y := by unfold lapRoot; linarith [hy.2]
    rw [lapJoin, lapWidth, he, sqrt_sq hv]
    ring
  intro hy'
  have hg : 1 < sqrt (2 - (1 - y) ^ 2) := by
    nlinarith only [hs, hn, mul_pos hy' (sub_pos.mpr hy.2), hy']
  unfold lapRoot
  linarith

end Asymptotics.ThinEdge
