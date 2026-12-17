module

public import Asymptotics.Families.NIGIGCompetitor
public import Asymptotics.Families.NIGLevyFit

set_option linter.style.header false

/-! # Comparison against held-location inverse Gaussian trials

A common finite path with location exactly zero approximates every
inverse Gaussian trial on a positive sample. Thus every upper bound
for held-location finite likelihoods also applies to these trials.

## Deviations

The observations are oriented distances from the fixed threshold.
The rate is strictly positive.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGHeld
open NIGDistinctEscape NIGContinuationIGLaw NIGSecondIGTrace NIGIGExpansion

theorem likelihood_le {H T r B : ℝ} {n : ℕ}
    (hH : 0 < H) (hT : 0 < T) (hr : 0 ≤ r) (hrt : r * T < 1)
    (y : ℕ → ℝ) (hy : ∀ i < n, 0 < y i)
    (hb : ∀ p ∈ NIGLevyFit.trials true 0, ∑ i ∈ Finset.range n, nigLog (y i) p ≤ B) :
    ∑ i ∈ Finset.range n, logModel H T 0 r (y i) ≤ B := by
  rcases hr.eq_or_lt with h | h
  · subst r
    let q (a : ℝ) : Param := (a, a - T, sqrt (H / a), 0)
    have hlim : Tendsto (fun a : ℝ ↦ ∑ i ∈ Finset.range n, nigLog (y i) (q a)) atTop
        (𝓝 (∑ i ∈ Finset.range n, logModel H T 0 0 (y i))) := by
      apply tendsto_finsetSum
      intro i hi
      have hx := (NIGContinuationIGIdentify.side_pos_iff (t := T) hH).mpr
        (sub_pos.mpr (hy i (Finset.mem_range.mp hi)))
      rw [logModel,ite_eq_left rfl]
      exact (Real.continuousAt_log hx.ne').tendsto.comp (ig_face_path hH hT (y i - 0)).2
    apply le_of_tendsto hlim
    filter_upwards [(ig_face_path hH hT 0).1] with a ha
    exact hb (q a) ⟨ha, fun _ ↦ rfl⟩
  · have hβ : 0 < 1 / r - T := sub_pos.mpr ((lt_div_iff₀ h).mpr (by rwa [mul_comm]))
    have hp : (1 / r, 1 / r - T, sqrt (H * r), 0) ∈ feasible := by
      refine ⟨sqrt_pos.mpr (mul_pos hH h),?_⟩
      change |1 / r - T| < 1 / r
      rw [abs_of_pos hβ]
      exact sub_lt_self _ hT
    simp only [logModel,ite_eq_right h.ne']
    exact hb _ ⟨hp, fun _ ↦ rfl⟩

end Asymptotics.NIGIGHeld
