module

public import UnivariateML.Family.NIG3Criterion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-third contacts at a held NIG location

Holding the location at the extreme observation forces every scaled offset
to be zero. The finite chart then determines the contact factor, and the
large chart would require a strictly positive offset.

## Deviations

The critical values are indexed by all positive shape-scale products.
The upper bound supplies an actual product for each competitive trace
without requiring a maximizer of the one-variable contact factor.
-/

@[expose] public section

namespace UnivariateML.NIGHeldThird

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIGBessel
open UnivariateML.NIG3Criterion

noncomputable section

/-- Held-location contact value for limiting shape-scale product `a`. -/
def value {n : ℕ} (x : Fin n → ℝ) (z a : ℝ) : ℝ :=
  (a ^ 2 * K1 a / π) ^ (multiplicity x z) *
    ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote 0 |x i - z|

/-- Every competitive one-third trace with location held at its atom is
bounded by a contact value in the finite chart with tilt gap zero. -/
theorem upper {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param} {z s T L : ℝ}
    (hi : ∃ i, x i ≠ z) (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hfix : ∀ᶠ k in atTop, (u k).2.2.2 = z)
    (hpos : 0 < L) (hlim : Tendsto (joint x ∘ u) atTop (𝓝 L))
    (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s * (x i - z))
    (hm : n = 3 * multiplicity x z)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ (u k).1 * (u k).2.2.1 ^ 2) atTop (𝓝 0))
    (hT : 0 ≤ T)
    (ht : Tendsto (fun k ↦ (u k).1 - |(u k).2.1|) atTop (𝓝 T))
    (hr : thirdRegime z s u) : ∃ a > 0, L ≤ value x z a := by
  have hoff (d : ℕ → ℝ) :
      Tendsto (fun k ↦ s * (z - (u k).2.2.2) / d k) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [hfix] with k hk
    simp [hk]
  rcases hr with ⟨a, ha, _, hA, _⟩ | ⟨_, w, hw, hW⟩
  · have hsg := third_contact_tilt_sign x hs hside hi hm (half_pos hpos) hp
      ((hlim.eventually (lt_mem_nhds (half_lt_self hpos))).mono fun _ hk ↦ hk.le) hα hδ hμ
    have hprod := (third_contact_exact_product x hs hside hm hp hsg hα hδ hμ hh ht).1
      a ha 0 hA (hoff _)
    have hpeak : NIGContactPeak.finitePeak a 0 = a ^ 2 * K1 a / π := by
      simp [NIGContactPeak.finitePeak]
      ring
    refine ⟨a, ha, ?_⟩
    rw [tendsto_nhds_unique hlim hprod, hpeak]
    unfold value
    have hscaled : 0 < scaled a := zero_lt_one.trans_le (scaled_small_bounds ha.le).1
    have hk : 0 < K1 a := by unfold K1; positivity
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply Finset.prod_le_prod₀ (fun _ _ ↦ by unfold thirdRemote; positivity)
    intro i _
    have hd : |x i - z| = s * (x i - z) := by
      rw [← abs_of_nonneg (hside i), abs_mul]
      rcases hs with rfl | rfl <;> simp
    rw [hd]
    unfold thirdRemote
    apply mul_le_mul_of_nonneg_left _ (sqrt_nonneg _)
    rw [zero_mul, neg_zero, exp_zero]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg hT (hside i)))
  · exact (hw.ne' (tendsto_nhds_unique hW (hoff _))).elim

/-- Both orientations of the contact are reachable by a feasible path
that fixes the location exactly. -/
theorem reachable {n : ℕ} (x : Fin n → ℝ) {z a : ℝ}
    (he : extreme x z) (hm : n = 3 * multiplicity x z) (ha : 0 < a) :
    ∃ p : ℝ → Param, (∀ᶠ r in atTop, p r ∈ feasible ∧ (p r).2.2.2 = z) ∧
      Tendsto (joint x ∘ p) atTop (𝓝 (value x z a)) := by
  rcases he with he | he
  · obtain ⟨hp, ht⟩ := held_third_contact_path x he hm ha
    refine ⟨fun r ↦ (a ^ 2 * r, a ^ 2 * r - r⁻¹, (a * r)⁻¹, z),
      hp.mono fun _ hr ↦ ⟨hr, rfl⟩, ?_⟩
    have hd (i : Fin n) : |x i - z| = x i - z := abs_of_nonneg (sub_nonneg.mpr (he i))
    unfold value
    simp_rw [hd]
    exact ht
  · have hm' : n = 3 * multiplicity (fun i ↦ -x i) (-z) := by
      simpa [NIGCollapse.multiplicity] using hm
    obtain ⟨hp, ht⟩ := held_third_contact_path (fun i ↦ -x i)
      (fun i ↦ neg_le_neg (he i)) hm' ha
    refine ⟨fun r ↦ (a ^ 2 * r, -(a ^ 2 * r - r⁻¹), (a * r)⁻¹, z), ?_, ?_⟩
    · filter_upwards [hp] with r hr
      exact ⟨⟨hr.1, by simpa only [abs_neg] using hr.2⟩, rfl⟩
    have hd (i : Fin n) : -x i - -z = |x i - z| := by
      rw [abs_of_nonpos (sub_nonpos.mpr (he i))]
      ring
    simp only [NIGCollapse.multiplicity, neg_inj, ne_eq, hd] at ht
    apply ht.congr'
    filter_upwards with r
    simpa only [neg_neg, Function.comp_apply, joint] using
      likelihood_reflect x (a ^ 2 * r) (-(a ^ 2 * r - r⁻¹))
        ((a * r)⁻¹) z

/-- Strict one-third excess makes the held-location likelihood unbounded. -/
theorem unbounded {n : ℕ} (x : Fin n → ℝ) {z : ℝ} (he : extreme x z)
    (hm : n < 3 * multiplicity x z) (B : ℝ) :
    ∃ p ∈ feasible, p.2.2.2 = z ∧ B < joint x p := by
  obtain ⟨s, hs, hside⟩ : ∃ s : ℝ, (s = 1 ∨ s = -1) ∧ ∀ i, 0 ≤ s * (x i - z) := by
    rcases he with he | he
    · exact ⟨1, Or.inl rfl, fun i ↦ by simpa only [one_mul, sub_nonneg] using he i⟩
    · exact ⟨-1, Or.inr rfl, fun i ↦ by simpa only [neg_one_mul, neg_nonneg, sub_nonpos] using he i⟩
  obtain ⟨r, hr, hf, hB⟩ := extreme_mass_collapse x z s hs hside hm B
  exact ⟨((r ^ 2)⁻¹, s * ((r ^ 2)⁻¹ - r ^ 2), r ^ 2, z), ⟨pow_pos hr.1 _, hf⟩, rfl, hB⟩

end
end UnivariateML.NIGHeldThird
end
