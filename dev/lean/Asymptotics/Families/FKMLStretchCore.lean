module

public import Asymptotics.Families.FKMLStretchLog
public import Asymptotics.Families.FKMLShiftCore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Central Taylor bound for a scale change and a slow FKML shape

## Deviations
Issue #114. The scale coordinate in the criterion is logarithmic. The
bound uses a relative increment to match the moving endpoint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def stretchCut (q : Chart) (d m x p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (stepSS m x)) p

theorem stretch_core (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), r ≤ 1 / 2 ∧ ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m x : ℝ, |m| ≤ r → |x| ≤ r →
        |(∑ i ∈ Finset.range n, stretchCut q t m x (s.obs i w)) +
          n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2| ≤ n * (K * m ^ 2 + ε * x ^ 2) := by
  obtain ⟨t, hp, htd, r, hr', K, hK, H⟩ :=
    central_axis scaleAxisSS (by simp [scaleAxisSS]) s hq ht hr hd he
  refine ⟨t, hp, htd, min (r / 2) (1 / 2), by positivity, min_le_right _ _,
    4 * K, by positivity, ?_⟩
  filter_upwards [H] with w hw
  filter_upwards [hw] with n hn m x hm hx
  obtain ⟨hm₁, hm₂⟩ := le_min_iff.mp hm
  have hl := stretch_log_bound hm₂
  have hs := pow_le_pow_left₀ (abs_nonneg _) hl 2
  rw [sq_abs, mul_pow, sq_abs] at hs
  refine (hn (log (1 + m)) x (by linarith) (by linarith [(le_min_iff.mp hx).1])).trans ?_
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
  linarith only [mul_le_mul_of_nonneg_left hs hK.le]

end Asymptotics.FKMLMixed
