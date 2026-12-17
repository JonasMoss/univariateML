module

public import Asymptotics.Families.NIGNormalOneChord
public import Asymptotics.Families.NIGNormalLLN
import Mathlib.Tactic

set_option linter.style.header false

/-! # Chord control for the NIG sample likelihood at Gaussian truth

The shrinking denominator window holds for every observation eventually.
The sample average of the integrable weight absorbs the summed quadratic
chord error because the local displacement scale is the inverse square root
of the sample size.

## Deviations

The base vector lies on the zero fourth-coordinate hyperplane in a fixed
bounded window. Both positive offsets are at most one.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem chord (m : Mask) (s : IIDSample P (gaussianReal 0 1)) {R : ℝ} (hR : 0 < R) :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ (v : V) (a d : ℝ),
      ‖v‖ ≤ R → v 3 = 0 → 0 < a → a ≤ d → d ≤ 1 →
      let L := fun t : ℝ ↦ value m s n ω (v + t • direction m)
      d * (L a - L 0) ≤ a * (L d - L 0 + C * d^2) := by
  obtain ⟨δ,hδ,C,hC,hc⟩ := one_chord m hR
  obtain ⟨M,hM,hm⟩ := weight_lln s
  refine ⟨C*M,by positivity,?_⟩
  filter_upwards [sample_window s one_pos hδ,hm] with ω hw hω
  filter_upwards [hw,hω,eventually_gt_atTop 0] with n hn hnM hn0 v a d hv hv3 ha had hd
  let w := (√(n : ℝ))⁻¹
  have hw0 : 0 < w := by unfold w; positivity
  let L := fun t : ℝ ↦ fun i ↦
    closedLog (chart m (w • (v + t • direction m))) (s.obs i ω) - truth (s.obs i ω)
  have h (i : ℕ) (hi : i ∈ Finset.range n) :
      d * (L a i - L 0 i) ≤ a * (L d i - L 0 i + C * weight (s.obs i ω) * w^2 * d^2) :=
    hc v _ w a d hv hv3 hw0 (by simpa only [one_mul] using (hn i (Finset.mem_range.mp hi)).le)
      ha had hd
  have H := Finset.sum_le_sum h
  rw [← Finset.mul_sum,← Finset.mul_sum,Finset.sum_add_distrib,
    Finset.sum_sub_distrib (f := L a) (g := L 0),
    Finset.sum_sub_distrib (f := L d) (g := L 0),
    ← Finset.sum_mul,← Finset.sum_mul,← Finset.mul_sum] at H
  refine H.trans (mul_le_mul_of_nonneg_left (add_le_add le_rfl ?_) ha.le)
  have hw2 : w^2 = (n : ℝ)⁻¹ := by unfold w; rw [inv_pow,sq_sqrt (by positivity)]
  rw [hw2]
  calc
    _ ≤ C * (M * n) * (n : ℝ)⁻¹ * d^2 := by gcongr
    _ = C * M * d^2 := by field_simp

end Asymptotics.NIGNormalFit
