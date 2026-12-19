module

public import Asymptotics.Families.GenBetaRidgeContest
public import Asymptotics.Families.GenBetaRidgeGainLimit
import all Asymptotics.Families.GenBetaRidgeHeight

set_option linter.style.header false

/-! # Transferring the scan height and bulk score to a fitted winner

The retained grid controls the central peak up to any fixed tolerance
on the centered likelihood scale. The winner comparison bounds both
its gain error relative to this peak and its rate error relative to
the bulk score.

## Deviations

The choice need only maximize with high probability. The event
inclusions use strictly separated thresholds in both coordinates.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def fitted (s : IIDSample P (expMeasure 1)) (a l q : ℕ → Ω → ℝ) (x z : ℝ) (n : ℕ) :=
  {w | let data := fun j : Fin n ↦ s.obs j w
       gain data (a n w) (l n w) (q n w) - baseline data - centering n ≤ x ∧
         sqrt n * (l n w - 1) ≤ z}

private theorem total_iff_grid (s : IIDSample P (expMeasure 1)) (x z : ℝ) (n : ℕ) (w : Ω) :
    w ∈ total s x z n ↔ retained (fun j : Fin n ↦ s.obs j w) (level x n) ∧
      bulk (fun j : Fin n ↦ s.obs j w) ≤ z := by
  simp only [total, signedPoint, retained, mem_ofPred_eq, Prod.forall, Bool.forall_bool, signs,
    abs_le, Bool.false_eq_true, ↓reduceIte, one_mul, neg_mul, neg_le]
  grind

variable [IsProbabilityMeasure P]

theorem fitted_bounds (s : IIDSample P (expMeasure 1)) {a l q : ℕ → Ω → ℝ}
    (hw : ∀ᶠ i in highProbability P, Winner (fun j : Fin i.1 ↦ s.obs j i.2)
      (a i.1 i.2) (l i.1 i.2) (q i.1 i.2))
    {x y z w : ℝ} (hxy : x < y) (hzw : z < w) :
    ∀ᶠ i in highProbability P,
      (i.2 ∈ total s x z i.1 → i.2 ∈ fitted s a l q y w i.1) ∧
      (i.2 ∈ fitted s a l q x z i.1 → i.2 ∈ total s y w i.1) := by
  obtain ⟨v, hxv, hvy⟩ := exists_between hxy
  obtain ⟨err, he, -, hs⟩ := selection s
  have ht := he.const_mul 4
  rw [mul_zero] at ht
  have hd := sub_pos.mpr hzw
  filter_upwards [hw, hs 1 one_pos, all_points s hxv,
    highProbability_atTop P (ht.eventually (gt_mem_nhds (sub_pos.mpr hvy))),
    highProbability_atTop P (ht.eventually (gt_mem_nhds (pow_pos hd 2))),
    highProbability_atTop P window_cover, highProbability_atTop P lattice_spec,
    highProbability_atTop P (level_sq v), highProbability_atTop P (level_sq y)]
    with i hwin hsel hgrid hgain hrate hc hl hv hy
  let data := fun j : Fin i.1 ↦ s.obs j i.2
  have h := hsel.2 _ _ _ hwin
  obtain ⟨hlo, hhi⟩ := abs_le.mp h.height_error
  have hcoord : |sqrt i.1 * (l i.1 i.2 - 1) - bulk data| ≤ w - z := by
    rw [← sq_le_sq₀ (abs_nonneg _) hd.le, sq_abs]
    exact (le_add_of_nonneg_right (sq_nonneg _)).trans (h.comparison.coordinates.trans hrate.le)
  have hp := peak_attained data ⟨_, h.comparison.central⟩
  rw [total_iff_grid, total_iff_grid]
  constructor
  · rintro ⟨hr, hb⟩
    refine ⟨?_, by linarith only [hb, (abs_le.mp hcoord).2]⟩
    obtain ⟨_, ⟨t, ht, rfl⟩, ha⟩ := hp.1
    have hu := pow_le_pow_left₀ (abs_nonneg _) (hgrid hr t ht) 2
    rw [sq_abs, hv] at hu
    change gain data _ _ _ - baseline data - centering i.1 ≤ y
    unfold centering
    linarith only [hu, ha, hgain, hhi]
  · rintro ⟨hg, hb⟩
    refine ⟨?_, by linarith only [hb, (abs_le.mp hcoord).1]⟩
    intro b j
    have ht : lattice i.1 j + origin i.1 b ∈ window i.1 := hc.1 b
      ⟨by linarith [(hl.1 j).1], by linarith [(hl.1 j).2]⟩
    have hu := hp.2 _ (mem_image_of_mem exp ht)
    change |scan data (exp (lattice i.1 j + origin i.1 b))| ≤ level y i.1
    have hy' : 0 ≤ level y i.1 := sqrt_nonneg _
    rw [← sq_le_sq₀ (abs_nonneg _) hy', sq_abs, hy]
    unfold centering at hg
    linarith only [hu, hlo, hg, hgain, hxv]

#print axioms fitted_bounds

end
end Asymptotics.GenBetaRidge
end
