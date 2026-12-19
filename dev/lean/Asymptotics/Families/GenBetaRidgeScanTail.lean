module

public import Asymptotics.Families.GenBetaRidgeResult
public import Asymptotics.Families.GenBetaRidgeMarkov

set_option linter.style.header false

/-! # A pointwise scan tail by exponential tilting

Two trials in the scaled shape direction detect both signs. A score
of size one third of the log log radius would make one of those trials
beat the truth by at least three times the radius.

## Deviations

This estimate is for the central window and all sufficiently large
sample sizes. The threshold is chosen for an upper envelope and does
not give the sharp extreme-value constants.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem detection {n : ℕ} {a ε : ℝ} (hn : Ready n ε)
    (he : ε ≤ 1) (hr : 73 ≤ radius n) (ha : a ∈ powers n)
    (x : Fin n → ℝ) (h : radius n / 3 < |scan x a|) :
    3 * radius n ≤ localGain x a 0 12 ∨ 3 * radius n ≤ localGain x a 0 (-12) := by
  have hd (w : ℝ) (hw : |w| ≤ 12) := (abs_le.mp (hn.error x a ha (0, w)
    (show (0, w) ∈ box (radius n) from
      ⟨⟨by dsimp; linarith, by dsimp; linarith⟩, abs_le.mp (hw.trans (by linarith))⟩))).1
  rcases lt_abs.mp h with hl | hl
  · left
    have hh := hd 12 (by norm_num)
    simp only [quad, zero_mul] at hh
    linarith
  · right
    have hh := hd (-12) (by norm_num)
    simp only [quad, zero_mul] at hh
    linarith

theorem scan_tail (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ n : ℕ in atTop, ∀ t ∈ window n,
      P {w | radius n / 3 < |scan (fun i : Fin n ↦ s.obs i w) (exp t)|} ≤
        ENNReal.ofReal (2 * exp (-(3 * radius n))) := by
  obtain ⟨C, hC, hB⟩ := partition_bound
  filter_upwards [ready hC hB, radius_atTop.eventually (eventually_ge_atTop 73),
    (tolerance_zero C).eventually (ge_mem_nhds one_pos)] with n hn hr he t h
  have ha : exp t ∈ powers n := mem_image_of_mem exp h
  let E (v : ℝ) := {w | 3 * radius n ≤ localGain (fun i : Fin n ↦ s.obs i w) (exp t) 0 v}
  have hb (v : ℝ) (hv : |v| ≤ 12) :
      P (E v) ≤ ENNReal.ofReal (exp (-(3 * radius n))) := by
    have hd := hn.inside _ ha (show ((0 : ℝ), v) ∈ box (radius n) from
      ⟨⟨by dsimp; linarith, by dsimp; linarith⟩, abs_le.mp (hv.trans (by linarith))⟩)
    exact gain_tail (n := n) s (exp_pos t) hd.1 hd.2 _
  refine (measure_mono (t := E 12 ∪ E (-12)) (fun _ hw ↦ detection hn he hr ha _ hw)).trans ?_
  rw [two_mul, ENNReal.ofReal_add (by positivity) (by positivity)]
  exact (measure_union_le _ _).trans (add_le_add (hb 12 (by norm_num)) (hb (-12) (by norm_num)))

end
end Asymptotics.GenBetaRidge
end
