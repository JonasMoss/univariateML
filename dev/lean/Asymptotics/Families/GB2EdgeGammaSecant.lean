module

public import Asymptotics.Families.GB2EdgeGammaSum
public import Asymptotics.Families.GB2EdgeGammaNorm
public import Asymptotics.Families.GB2EdgeGammaCorrection

set_option linter.style.header false

/-! # Inward score comparison at the GB2 exponential penalty axis

The normalizer contributes minus three halves. The remaining term is
a series over the centered marks, independent of the first arrival.
These secants compare moving interior fits directly with their projections
at the same contact, first width and bulk rate.

## Deviations

The first width has a strictly positive finite limit. Strict negativity
at an axis winner requires separate control of the limiting experiment.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def inward (E : ℕ → ℝ) (U D : ℝ) :=
  -(3:ℝ)/2 + ∑' i, (gammaV E U D i + (gammaV E U D i)^2/2)/U

private theorem split_secant (y : ℕ → ℝ) (m : ℕ) (r d u : ℝ) {k : ℝ} (hk : 0 < k) :
    (axisScore y m r d u k - axisScore y m r d u 0) / k =
      (correction r u k - correction r u 0) / (r*k) +
      (∑ i ∈ Finset.range m, (penalty u 0 (y i - d) - penalty u k (y i - d)) / k) -
      r * ∑ i ∈ Finset.range m, penalty u k (y i - d) := by
  rw [axisScore, axisScore, ← Finset.sum_div, Finset.sum_sub_distrib, ← div_div]
  field_simp
  ring

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ u k d : ℕ → ℝ} {U D : ℝ}

theorem gamma_secant (h : Arrival E) (hN : Tendsto N atTop atTop) (hn : ∀ i, 0 < N i)
    (hu : ∀ n, 0 < u n) (hk : ∀ n, 0 < k n) (hU : 0 < U)
    (tρ : Tendsto ρ atTop (𝓝 1)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 0)) (td : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun n ↦
      (axisScore (scaledDepth E (N n) (ρ n)) (N n) (1/N n) (d n) (u n) (k n) -
       axisScore (scaledDepth E (N n) (ρ n)) (N n) (1/N n) (d n) (u n) 0) / k n)
      atTop (𝓝 (inward E U D)) := by
  have tr : Tendsto (fun n ↦ 1 / (N n:ℝ)) atTop (𝓝 0) := by
    simpa only [one_div, Function.comp_def] using
      (tendsto_inv_atTop_zero (𝕜 := ℝ)).comp (tendsto_natCast_atTop_atTop.comp hN)
  have hr (i : ℕ) : 0 < 1 / (N i:ℝ) := one_div_pos.mpr (Nat.cast_pos.mpr (hn i))
  have tc := gamma_correction hr hu hk hU tr tu tk
  have ts := gamma_sum_limit h hN hu hk hU tρ tu tk td
  have tp := gamma_penalty_limit h hN hu hk hU tρ tu tk td
  have ht := (tc.add ts).sub (tr.mul tp)
  rw [zero_mul, sub_zero] at ht
  exact ht.congr fun n ↦ (split_secant _ _ _ _ _ (hk n)).symm

end
end Asymptotics.GB2Edge
end
