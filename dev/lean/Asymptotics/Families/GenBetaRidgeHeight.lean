module

public import Asymptotics.Families.GenBetaRidgeRetained
public import Asymptotics.Families.GenBetaRidgeSelection
public import Asymptotics.Families.GenBetaRidgeGapMesh
public import Asymptotics.Families.GenBetaRidgeGapSample
public import Asymptotics.Families.GenBetaRidgeInterpolation
public import Asymptotics.Families.GenBetaRidgeSandwich

set_option linter.style.header false

/-! # The empirical scan height over the full central window

The regular window mesh approximates the continuous scan. Each mesh
point lies either in a retained block or in an omitted interval. On the
former use the block lattice and on the latter use the gap estimate.

## Deviations

The centering and limit refer to the half square. This is a CDF limit
and does not require selecting a maximizer.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def centering (n : ℕ) := log (log n * frequency / π)

private theorem all_points (s : IIDSample P (expMeasure 1)) {y x : ℝ} (hy : y < x) :
    ∀ᶠ i in highProbability P, let z := fun j : Fin i.1 ↦ s.obs j i.2
      retained z (level y i.1) → ∀ t ∈ window i.1, |scan z (exp t)| ≤ level x i.1 := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [scan_mesh_window s, retained_interpolation s, gap_sample s y gapPoint gap_spec,
    highProbability_atTop P window_cover, highProbability_atTop P (large_level_gap hy),
    highProbability_atTop P (central_window info_pos),
    highProbability_atTop P (hlog.eventually (eventually_gt_atTop 0))]
    with i hm hi hg hc hgap hn hl
  intro z hz t ht
  change 0 < log i.1 at hl
  let k := meshIndex (10 * radius i.1) (meshWidth i.1) t
  have hu : 10 * radius i.1 ≤ log i.1 - 10 * radius i.1 := nonempty_Icc.mp hn.1
  have hh : 0 < meshWidth i.1 := by unfold meshWidth; positivity
  have hk : k < windowCount i.1 := (meshIndex_spec hh
    (show t ∈ Icc (10 * radius i.1) (log i.1 - 10 * radius i.1) from ht)).1
  let v := windowPoint i.1 k
  have hv : v ∈ window i.1 := meshPoint_mem hu hh hk
  have hmid : |scan z (exp v)| ≤ level y i.1 + 1 / radius i.1 := by
    rcases hc.2 v hv with ⟨b, hb⟩ | ho
    · obtain ⟨j, hj⟩ := hi b v hb
      have ha : |scan z (exp v)| - |scan z (retainedPower i.1 b j)| ≤ 1 / radius i.1 :=
        (abs_sub_abs_le_abs_sub _ _).trans hj
      linarith [hz b j]
    · have hw : |scan z (exp v)| ≤ level y i.1 := hg ⟨⟨k, hk⟩, ho⟩
      exact hw.trans (le_add_of_nonneg_right (by have := hn.2.1; positivity))
  have ha : |scan z (exp t)| - |scan z (exp v)| ≤ 1 / radius i.1 :=
    (abs_sub_abs_le_abs_sub _ _).trans (hm t ht)
  rw [show 2 / radius i.1 = 1 / radius i.1 + 1 / radius i.1 by ring] at hgap
  linarith only [ha, hmid, hgap]

theorem peak_gumbel (s : IIDSample P (expMeasure 1)) (x : ℝ) :
    Tendsto (fun n ↦ P.real {w | peak (fun j : Fin n ↦ s.obs j w) - centering n ≤ x})
      atTop (𝓝 (exp (-exp (-x)))) := by
  refine hp_sandwich (A := fun y n ↦ {w | retained (fun j : Fin n ↦ s.obs j w) (level y n)})
    (x := x) (F := fun y ↦ exp (-exp (-y))) (by fun_prop) (retained_limit s) ?_ ?_
  · intro y hy
    filter_upwards [highProbability_atTop P window_cover,
      highProbability_atTop P (central_window info_pos), highProbability_atTop P lattice_spec,
      highProbability_atTop P (level_sq y),
      highProbability_atTop P ((level_top y).eventually (eventually_gt_atTop 0))]
      with i hc hn hl he hu
    let z := fun j : Fin i.1 ↦ s.obs j i.2
    intro h b j
    change peak z - centering i.1 ≤ x at h
    have ht : lattice i.1 j + origin i.1 b ∈ window i.1 := hc.1 b
      ⟨by linarith [(hl.1 j).1], by linarith [(hl.1 j).2]⟩
    have hp := (peak_attained z hn.1).2 _ (mem_image_of_mem exp ht)
    change |scan z (exp (lattice i.1 j + origin i.1 b))| ≤ level y i.1
    rw [← sq_le_sq₀ (abs_nonneg _) hu.le, sq_abs, he]
    unfold centering at h
    linarith
  · intro y hy
    filter_upwards [all_points s hy, highProbability_atTop P (central_window info_pos),
      highProbability_atTop P (level_sq x)] with i hi hn he
    let z := fun j : Fin i.1 ↦ s.obs j i.2
    intro h
    obtain ⟨a, ⟨t, ht, rfl⟩, ha⟩ := (peak_attained z hn.1).1
    have hu := pow_le_pow_left₀ (abs_nonneg _) (hi h t ht) 2
    rw [sq_abs, he] at hu
    change peak z - centering i.1 ≤ x
    unfold centering
    linarith

end
end Asymptotics.GenBetaRidge
end
