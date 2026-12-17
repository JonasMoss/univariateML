module

public import Asymptotics.Families.EdgeBothLapGain
public import Asymptotics.Families.EdgeFitCompare

set_option linter.style.header false

/-! # The minimum and first moment under half-Laplace sampling

The existing unconstrained width law already includes the first depth.
Projecting to that coordinate gives the first arrival law.

## Deviations

All statements use the oriented half law with unit broad scale.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem lapMean_limit (s : IIDSample P (powerHalf 1)) :
    TendstoInMeasure P (fun n ω ↦ lapMean (fun i : Fin n ↦ s.obs i ω)) atTop (fun _ ↦ 1) := by
  have hi : Integrable (fun x ↦ x) (powerHalf 1) := by
    simpa [powerHalf] using power_moment_integrable one_pos (show (-1 : ℝ) < 1 by norm_num)
  have h := s.empiricalMean_tendsto_ae measurable_id hi
  have he : (∫ x, x ∂powerHalf 1) = 1 := by
    rw [powerHalf, power_mean one_pos]
    norm_num [powerScale]
  change ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean s id n ω) atTop (𝓝 (∫ x, x ∂powerHalf 1)) at h
  rw [he] at h
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    unfold lapMean
    exact ((Finset.aemeasurable_fun_sum _ fun i : Fin n ↦ fun _ ↦
      (s.law i).aemeasurable).div aemeasurable_const).aestronglyMeasurable
  filter_upwards [h] with ω hω
  apply hω.congr'
  filter_upwards with n
  rw [empiricalMean, smul_eq_mul, ← div_eq_inv_mul, lapMean,
    ← Fin.sum_univ_eq_sum_range (fun i ↦ id (s.obs i ω))]
  rfl

omit [IsProbabilityMeasure P] in
private theorem depth_min (s : IIDSample P (powerHalf 1)) (n : ℕ) (ω : Ω) :
    (⨅ i, depths s (powerScale 1) n ω i) = (n : ℝ) * ⨅ i : Fin n, s.obs i ω := by
  by_cases hn : 0 < n
  · obtain ⟨Y, hY⟩ := (finite_range (fun i : Fin n ↦ s.obs i ω)).isCompact.exists_isLeast
      (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn⟩⟩)
    have hy : IsLeast (range (depths s (powerScale 1) n ω)) (n * Y) := by
      have h1 : powerScale 1 = 1 := by norm_num [powerScale]
      unfold depths
      simp only [h1, one_mul]
      refine ⟨?_, ?_⟩
      · obtain ⟨i, rfl⟩ := hY.1
        exact ⟨i, rfl⟩
      · rintro _ ⟨i, rfl⟩
        exact mul_le_mul_of_nonneg_left (hY.2 (mem_range_self i)) (Nat.cast_nonneg _)
    exact hy.csInf_eq.trans (congrArg (fun x : ℝ ↦ n * x) hY.csInf_eq.symm)
  · obtain rfl : n = 0 := Nat.eq_zero_of_not_pos hn
    simp [iInf, Real.sInf_empty]

theorem lap_depth_limit (s : IIDSample P (powerHalf 1)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * ⨅ i : Fin n, s.obs i ω)
      atTop (fun w ↦ clock w 0) (fun _ ↦ P) spacingLaw := by
  have hf := power_fit_limit one_pos s
  obtain ⟨D, A, r, hfit⟩ := hf.2.1
  obtain ⟨a, _, hw, _⟩ := hf.2.2
  have ht := (hf.edge_of_choice hw D A r hfit).1.continuous_comp continuous_snd.snd.snd
  simp only [Function.comp_def, edgeData, edgeOnly] at ht
  simp_rw [← depth_min]
  exact ht

end Asymptotics.ThinEdge
