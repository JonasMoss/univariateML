module

public import Asymptotics.Families.BroadShift
public import Asymptotics.Families.BroadScaleTaylor

set_option linter.style.header false

/-! # Joint displacement and scale expansion on the broad side

At held shape the normalizing constant cancels. The clipped log
likelihood below is the broad part alone, before charging the crossing
cost and the width penalty. Its uniform remainder can be absorbed into
a linear displacement allowance and a fraction of scale information.

## Deviations

The result is local to the true join and log scale. It does not assert
that an unrestricted maximizer belongs to this neighborhood.
-/

@[expose] public section

open MeasureTheory Filter Set Real Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {φ : ℝ → ℝ → ℝ} {S J : ℝ → ℝ → ℝ} {v c I : ℝ} {L : ℝ → ℝ}

noncomputable def broadGain (φ : ℝ → ℝ) (x d r : ℝ) :=
  -r - φ (max (x - d) 0 / exp r) + φ x

def BroadExpansion (s : IIDSample P ν) (φ : ℝ → ℝ) (f : ℝ → ℝ) (c I : ℝ) : Prop :=
  ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ d r : ℝ,
    |d| < δ → |r| < δ →
    |(∑ i : Fin n, broadGain φ (s.obs i ω) d r) - n * d * c -
      r * (∑ i : Fin n, f (s.obs i ω)) + n * I * r ^ 2 / 2| ≤ ε * n * (|d| + r ^ 2)

theorem broad_expansion (s : IIDSample P (halfLaw L c)) (hs : ShiftExpansion s φ v c)
    (h : ScaleLoss (halfLaw L c) (φ v) S J I) :
    BroadExpansion s (φ v) (fun x ↦ S x 0) c I := by
  obtain ⟨H, hi, hb⟩ := h.bound
  have hu := s.local_sum (K := Icc (-1 : ℝ) 1) (t₀ := 0) isCompact_Icc
    (Icc_mem_nhds (by norm_num) zero_lt_one) (f := J)
    (fun x ↦ (h.cont x).continuousOn) (fun r _ ↦ h.meas r) hi
    (fun x r hr ↦ hb x r (abs_le.mpr hr)) h.info
  filter_upwards [hu, hs, sample_pos s] with ω hw hshift hx
  intro ε hε
  obtain ⟨a, ha, hsa⟩ := hw ε hε
  obtain ⟨b, hb', hsb⟩ := hshift ε hε
  obtain ⟨e, he, hse⟩ := Metric.continuousAt_iff.mp (continuous_exp.continuousAt
    (x := 0)) b hb'
  refine ⟨min a (min b e), lt_min ha (lt_min hb' he), ?_⟩
  filter_upwards [hsa, hsb] with n hn hn' d r hd hr
  have ht := h.taylor (fun i : Fin n ↦ s.obs i ω) (fun i ↦ hx i) hε
    (δ := a) (fun t ht ↦ hn t (by simpa [Real.dist_eq] using ht)) (lt_min_iff.mp hr).1
  have hex : |exp r - 1| < b := by
    simpa [Real.dist_eq] using hse (x := r) (by
      simpa [Real.dist_eq] using (lt_min_iff.mp (lt_min_iff.mp hr).2).2)
  have hd' := hn' d (exp r) v (lt_min_iff.mp (lt_min_iff.mp hd).2).1 hex
    (by simpa using hb')
  have heq (x : ℝ) : broadGain (φ v) x d r =
      shiftGain (φ v) x d (exp r) + (scaleLog (φ v) x r - scaleLog (φ v) x 0) := by
    simp only [broadGain, shiftGain, scaleLog, exp_zero, div_one]
    ring
  simp_rw [heq]
  rw [Finset.sum_add_distrib, mul_add]
  refine le_trans (le_of_eq ?_) ((abs_add_le _ _).trans (add_le_add hd' ht))
  congr 1
  ring

end Asymptotics.ThinEdge
