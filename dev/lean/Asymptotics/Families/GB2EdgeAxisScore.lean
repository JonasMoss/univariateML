module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # Comparing GB2 trials with either width held fixed

The contact and the two widths are measured in units of sample size
times fitted rate. In these units the penalty has no further rescaling,
and either width can be set to zero while retaining the other.

## Deviations

The gain identity requires positive sample size. It concerns nonhard
trials, including both open axes, at a common bulk rate.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def axisScore (y : ℕ → ℝ) (n : ℕ) (r d u k : ℝ) :=
  d + correction r u k / r -
    (1+r*k) * ∑ i ∈ Finset.range n, penalty u k (y i - d)

def scaledDepth (E : ℕ → ℝ) (n : ℕ) (ρ : ℝ) (i : ℕ) := ρ * depth E n i

theorem scaledDepth_mono {E : ℕ → ℝ} (h : Arrival E) (n : ℕ) {ρ : ℝ} (hr : 0 < ρ) :
    MonotoneOn (scaledDepth E n ρ) (Iio n) :=
  fun _ hi _ hj hij ↦ mul_le_mul_of_nonneg_left (depth_mono h.strict h.start n hi hj hij) hr.le

theorem sample_axis (E : ℕ → ℝ) {n : ℕ} (hn : 0 < n) (ρ : ℝ) (p : Trial) :
    sample E n ρ (some p) =
      axisScore (scaledDepth E n ρ) n (1/n) (p.w*p.b) (p.w*p.u) (p.w*p.k) := by
  have hw := p.pos
  have he (i : ℕ) : penalty (p.w*p.u) (p.w*p.k) (scaledDepth E n ρ i - p.w*p.b) =
      penalty p.u p.k (ρ * depth E n i / p.w - p.b) := by
    rw [← penalty_scale p.u p.k _ hw, mul_sub, mul_div_cancel₀ _ hw.ne']
    rfl
  rw [sample,gain,axisScore,correction_scale _ _ _ hw,drift,ite_eq_left (by positivity),
    show 1 / (n:ℝ) * p.w = p.w / n by ring]
  simp_rw [he]
  have hn' : 0 < (n:ℝ) := by positivity
  field_simp

def joinTrial (d : ℝ) {k : ℝ} (hk : 0 < k) : Trial :=
  ⟨k,0,1,d/k,hk,le_rfl,zero_le_one,zero_add _⟩

theorem sample_join (E : ℕ → ℝ) {n : ℕ} (hn : 0 < n) (ρ d : ℝ) {k : ℝ} (hk : 0 < k) :
    sample E n ρ (some (joinTrial d hk)) =
      axisScore (scaledDepth E n ρ) n (1/n) d 0 k := by
  rw [sample_axis E hn]
  simp [joinTrial,mul_div_cancel₀ _ hk.ne']

end
end Asymptotics.GB2Edge
end
