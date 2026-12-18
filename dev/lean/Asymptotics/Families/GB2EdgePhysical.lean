module

public import Asymptotics.Families.GB2EdgeArea
public import Asymptotics.Families.GB2EdgeRanks

set_option linter.style.header false

/-! # Exact GB2 likelihood gain in unit width directions

The standardized observations are measured relative to the sample
minimum. At fixed bulk rate ρ the best hard fit places the lower
endpoint at this minimum. The total width w on the rank scale is
split into the fractions u and k, and b is the contact in units of w.

## Deviations

The identity is algebraic and requires positive total width. The
interpretation as a hard-fit comparison requires the observed depths
to be nonnegative, as they are on positive increasing arrival paths.
-/

@[expose] public section
open Real MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

def gain (E : ℕ → ℝ) (N : ℕ) (ρ w u k b : ℝ) :=
  w * (b + drift (w / (N:ℝ)) u k) -
    (1 + w / (N:ℝ) * k) * ∑ i ∈ Finset.range N, penalty u k (ρ * depth E N i / w - b)

variable {N : ℕ} {ρ w u k b : ℝ}

/-- The log density as a function of distance from the adjusted contact. -/
def trialLog (ρ U K z : ℝ) :=
  log ρ + correction ρ U K - ρ*z - (1+ρ*K)*penalty U K z

theorem trialLog_mass {U K : ℝ} (hr : 0 < ρ) (hU : 0 ≤ U) (hK : 0 ≤ K) (h : 0 < U + K) :
    (∫ z, exp (trialLog ρ U K z)) = 1 := by
  have he (z : ℝ) : exp (trialLog ρ U K z) = exp (log ρ + correction ρ U K) * kernel ρ U K z := by
    unfold trialLog kernel
    rw [← exp_add]
    ring_nf
  simp_rw [he, integral_const_mul, kernel_mass hr hU hK h, ← exp_add, add_neg_cancel, exp_zero]

private theorem log_difference (hn : 0 < N) (hr : 0 < ρ) (hw : 0 < w) (x : ℝ) :
    trialLog ρ (w*u/(N*ρ)) (w*k/(N*ρ)) (x/N - w*b/(N*ρ)) - (log ρ - ρ*(x/N)) =
      (w/N) * (b + drift (w/N) u k) - (1+w/N*k) * penalty u k (ρ*x/w-b) := by
  let s := w / (N*ρ)
  have hs : 0 < s := by unfold s; positivity
  have he (a : ℝ) : w*a/(N*ρ) = s*a := by unfold s; ring
  have hr' : ρ*s = w/N := by unfold s; field_simp
  have hz : x/N - w*b/(N*ρ) = s*(ρ*x/w-b) := by unfold s; field_simp
  rw [trialLog,hz,he u,he k,correction_scale _ _ _ hs,penalty_scale _ _ _ hs,
    ← mul_assoc ρ s,hr',drift,ite_eq_left (by positivity)]
  unfold s
  field_simp
  ring

/-- Exact gain over the hard contact at the same bulk rate. This identity
holds on both open axes and throughout the finite GB2 interior. -/
theorem gain_eq (E : ℕ → ℝ) (hn : 0 < N) (hr : 0 < ρ) (hw : 0 < w)
    (_hu : 0 ≤ u) (_hk : 0 ≤ k) (_hwid : u + k = 1) :
    let c := w*b/(N*ρ)
    let U := w*u/(N*ρ)
    let K := w*k/(N*ρ)
    let y := fun i ↦ depth E N i / N
    gain E N ρ w u k b = ∑ i ∈ Finset.range N,
      (trialLog ρ U K (y i-c) - (log ρ - ρ*y i)) := by
  dsimp only
  simp_rw [log_difference hn hr hw]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    ← Finset.mul_sum, ← mul_assoc, mul_div_cancel₀ _ (by positivity : (N:ℝ) ≠ 0)]
  rfl

end
end Asymptotics.GB2Edge
end
