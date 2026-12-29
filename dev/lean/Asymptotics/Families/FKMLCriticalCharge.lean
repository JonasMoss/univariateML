module

public import Asymptotics.Families.FKMLCriticalLocation
public import Asymptotics.Families.FKMLShiftCharge
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint curvature at the critical rate

## Deviations
Issue #142. These are properties of the true gaps. The reference
displacement is bounded in critical units. The competitor is unrestricted.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {r : ℝ}

/-- Absorb any fixed quadratic cost in a sufficiently small neighborhood. -/
theorem charge_dominates (s : IIDSample P unitLaw) (hr : r ∈ Icc (-1 : ℝ) 1)
    {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m b : ℝ, |m| ≤ δ → |b| ≤ δ →
      M * n * (m - b) ^ 2 ≤ ∑ i ∈ Finset.range n, charge (1/2) r (s.obs i w) m b := by
  obtain ⟨a, ha, H⟩ := inverse_band s (show 0 < 25 * M by positivity)
  refine ⟨√a, sqrt_pos.mpr ha, ?_⟩
  filter_upwards [H] with w hw
  filter_upwards [hw] with n hn m b hm hb
  apply le_of_mul_le_mul_left _ (by norm_num : (0:ℝ) < 25)
  rw [show 25 * (M * n * (m-b)^2) = (m-b)^2 * (25 * M * n) by ring]
  refine (mul_le_mul_of_nonneg_left hn (sq_nonneg _)).trans ?_
  rw [Finset.mul_sum, Finset.mul_sum]
  refine Finset.sum_le_sum fun i _ ↦ ?_
  rw [Set.indicator, charge]
  split
  · rename_i hp
    have hx := ha.trans hp.1
    have hg := critical_gap_upper hr ⟨hx,hp.2⟩
    have hu := sqrt_le_sqrt hp.1.le
    have h0 := (rpow_pos_of_pos hx _).trans_le
      (power_le_gap half_mem.1 hr ⟨hx.le, by linarith [hp.2]⟩)
    have hd : gap (1/2) r (s.obs i w) + |m| + |b| ≤ 5 * √(s.obs i w) := by linarith
    have hsq := pow_le_pow_left₀ (by positivity) hd 2
    rw [mul_pow, sq_sqrt hx.le] at hsq
    rw [div_pow, ← div_eq_mul_inv, ← mul_div_assoc, div_le_div_iff₀ hx (by positivity)]
    linarith only [mul_le_mul_of_nonneg_left hsq (sq_nonneg (m-b))]
  · rw [mul_zero]; positivity

private theorem single {g m b R δ A : ℝ} (hA : 0 < A) (hδ : 0 < δ)
    (hg : 2 * R + δ < A * g) (hb : |A * b| ≤ R) (hd : δ ≤ |A * (m-b)|) :
    (δ / (2*A))^2 * (g⁻¹)^2 ≤ ((m-b) / (g + |m| + |b|))^2 := by
  rw [abs_mul, abs_of_pos hA] at hb hd
  have hg0 : 0 < g := pos_of_mul_pos_right (by nlinarith [abs_nonneg b] : 0 < A*g) hA.le
  have h1 : δ * (g + |m| + |b|) ≤ |m-b| * (2*A*g) := by
    have hx : |m| ≤ |m-b| + |b| := by simpa using abs_add_le (m-b) b
    linarith only [mul_le_mul_of_nonneg_left hx hδ.le,
      mul_le_mul_of_nonneg_left hd hg0.le, mul_le_mul_of_nonneg_left hd (abs_nonneg b),
      mul_le_mul_of_nonneg_left (show 2 * (A * |b|) + δ ≤ A * g by linarith)
        (abs_nonneg (m-b))]
  rw [← mul_pow, ← div_eq_mul_inv, div_div, sq_le_sq,
    abs_of_pos (by positivity), abs_div, abs_of_pos (by positivity : 0 < g + |m| + |b|)]
  exact (div_le_div_iff₀ (by positivity) (by positivity)).mpr (by linarith)

variable [IsProbabilityMeasure P]

/-- If the two shifts differ by δ in critical units their total loss
is bounded below, even for competitors outside every bounded window. -/
theorem separation (s : IIDSample P unitLaw) (hr : r ∈ Icc (-1 : ℝ) 1)
    {R δ : ℝ} (hR : 0 < R) (hδ : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ b : ℝ, |criticalRate i.1 * b| ≤ R →
      (∀ j < i.1, (1 + (R+1))⁻¹ * gap (1/2) r (s.obs j i.2) ≤ gap (1/2) r (s.obs j i.2) + b) ∧
      ∀ m : ℝ, δ ≤ |criticalRate i.1 * (m-b)| →
        δ ^ 2 / 8 ≤ ∑ j ∈ Finset.range i.1, charge (1/2) r (s.obs j i.2) m b := by
  let g := leftGaps s (1/2) r
  have he := gap_edge half_mem hr
  have hd := gap_density half_mem hr
  norm_num at he hd
  have h := highProbability_tendsto (Edge.Gaussian.critical_square_lln he hd g)
  have hi := s.highProbability_obs (p := fun p ↦ p ∈ Ioo (0:ℝ) 1)
    measurableSet_Ioo (ae_restrict_mem measurableSet_Ioo)
  filter_upwards [hi, window g hr (show 0 < 2*R+δ by positivity) one_pos,
    h.eventually (lt_mem_nhds (show (1:ℝ)/2 < 1 by norm_num)),
    highProbability_atTop P (criticalRate_atTop.eventually (eventually_gt_atTop 0))]
    with i hp hw hsum hA b hb
  have hgap (j : ℕ) : g.obs j i.2 = gap (1/2) r (s.obs j i.2) := by
    simp [g, leftGaps, inside, (hp j).1, (hp j).2]
  have hg (j : ℕ) (hj : j < i.1) : 2 * R + δ < criticalRate i.1 * gap (1/2) r (s.obs j i.2) := by
    have hu := (hw (-(2*R+δ)) (by rw [abs_neg,abs_of_pos (by positivity)])).1 j hj
    simp only [hgap] at hu
    linarith
  constructor
  · intro j hj
    have hx := hg j hj
    have hy := pos_of_mul_pos_right (lt_trans (by positivity) hx) hA.le
    have hk : (1+(R+1))⁻¹ ≤ 1/2 := by rw [inv_le_comm₀ (by positivity) (by positivity)]; norm_num; linarith
    apply le_trans (mul_le_mul_of_nonneg_right hk hy.le)
    apply le_of_mul_le_mul_left _ hA
    linarith [(abs_le.mp hb).1]
  intro m hm
  refine le_trans ?_ (Finset.sum_le_sum (s := Finset.range i.1) (fun j hj ↦
    single hA hδ (hg j (Finset.mem_range.mp hj)) hb hm))
  change (1:ℝ)/2 < (∑ j ∈ Finset.range i.1, (g.obs j i.2)⁻¹^2)/(criticalRate i.1)^2 at hsum
  simp_rw [hgap] at hsum
  rw [← Finset.mul_sum, div_pow, mul_pow, div_mul_eq_mul_div, le_div_iff₀ (by positivity)]
  have hx := (lt_div_iff₀ (by positivity)).mp hsum
  nlinarith only [mul_le_mul_of_nonneg_left hx.le (sq_nonneg δ)]

end Asymptotics.FKMLCritical
