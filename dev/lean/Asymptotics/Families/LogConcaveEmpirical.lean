module

public import Asymptotics.Families.SupportEmpiricalIntervals

set_option linter.style.header false

/-! # Empirical comparison of clipped log-concave fits

Finite mass bounds the length of every superlevel interval. This lets us
apply the empirical interval inequality after clipping the log density
from below, including when its support varies between trials.

## Deviations

The reference distribution is atomless. The competing measure may have atoms.
-/

@[expose] public section
open Filter Topology Real Set MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.LogConcaveFit

theorem small_tail {ν : Measure ℝ} [IsProbabilityMeasure ν] {f : ℝ → ℝ}
    (hfm : Measurable f) (hfi : Integrable f ν)
    {η : ℝ} (hη : 0 < η) :
    ∃ M : ℝ, 0 ≤ M ∧ ∃ W : ℝ → ℝ, Integrable W ν ∧ (∫ x, W x ∂ν) < η ∧
      ∀ x, 0 ≤ W x ∧ 2 - M - f x ≤ W x := by
  let W (n : ℕ) (x : ℝ) := max 0 (2 - n - f x)
  have hm (n : ℕ) : AEStronglyMeasurable (W n) ν :=
    (measurable_const.max (measurable_const.sub hfm)).aestronglyMeasurable
  have hb (n : ℕ) : ∀ᵐ x ∂ν, ‖W n x‖ ≤ 2 + |f x| := by
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ W n x from le_max_left _ _)]
    exact max_le (by positivity) (by linarith [neg_abs_le (f x), Nat.cast_nonneg (α:=ℝ) n])
  have hi : Integrable (fun x ↦ 2 + |f x|) ν := (integrable_const _).add hfi.abs
  have ht : Tendsto (fun n ↦ ∫ x, W n x ∂ν) atTop (𝓝 (∫ _ : ℝ, (0 : ℝ) ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence _ hm hi hb
    refine ae_of_all _ fun x ↦ tendsto_const_nhds.congr' ?_
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2 - f x))]
      with n hn
    exact (max_eq_left (show 2 - n - f x ≤ 0 by linarith)).symm
  rw [integral_zero] at ht
  obtain ⟨n, hn⟩ := (ht.eventually (Iio_mem_nhds hη)).exists
  exact ⟨n, by positivity, W n, hi.mono' (hm n) (hb n), hn,
    fun x ↦ ⟨le_max_left _ _, le_max_right _ _⟩⟩

private theorem bounded_levels {D : Set ℝ} {g : ℝ → ℝ} (hc : ConcaveOn ℝ D g)
    (hi : IntegrableOn (fun z ↦ exp (g z)) D volume) (r : ℝ) :
    BddBelow {x ∈ D | r < g x} ∧ BddAbove {x ∈ D | r < g x} := by
  let A := {x ∈ D | r < g x}
  by_cases h : A.Nonempty
  · obtain ⟨x,hx⟩ := h
    let L := (∫ z in D, exp (g z)) / exp r
    have hdist (y : ℝ) (hy : y ∈ A) : |y-x| ≤ L := by
      let I := Icc (min x y) (max x y)
      have hI : I ⊆ A := (hc.convex_gt r).ordConnected.uIcc_subset hx hy
      have hD : I ⊆ D := fun _ hz ↦ (hI hz).1
      have hm := setIntegral_mono_on (μ := volume)
        (integrableOn_const (by simp [I] : volume I ≠ ⊤) (C := exp r))
        (hi.mono_set hD) (measurableSet_Icc (a := min x y) (b := max x y))
        (fun _ hz ↦ exp_le_exp.mpr (hI hz).2.le)
      have hle := hm.trans (setIntegral_mono_set hi (ae_of_all _ fun _ ↦ (exp_pos _).le)
        (Filter.Eventually.of_forall hD))
      rw [setIntegral_const,measureReal_def,volume_Icc,
        ENNReal.toReal_ofReal (sub_nonneg.mpr (le_trans (min_le_left _ _) (le_max_left _ _))),
        max_sub_min_eq_abs,smul_eq_mul] at hle
      exact (le_div_iff₀ (exp_pos _)).mpr hle
    exact ⟨⟨x-L,fun y hy ↦ by linarith [(abs_le.mp (hdist y hy)).1]⟩,
      ⟨x+L,fun y hy ↦ by linarith [(abs_le.mp (hdist y hy)).2]⟩⟩
  change BddBelow A ∧ BddAbove A
  simp [not_nonempty_iff_eq_empty.mp h]

private theorem clipped_bound {D : Set ℝ} {g : ℝ → ℝ} {B K : ℝ} (hB : 0 < B) (hK : 0 < K)
    (hp : ∀ z ∈ D, exp (g z) ≤ B) (z : ℝ) :
    D.indicator (fun x ↦ max (g x + K) 0) z ≤ B + K := by
  by_cases hz : z ∈ D
  · rw [indicator_of_mem hz]
    exact max_le (add_le_add_left (by linarith [add_one_le_exp (g z),hp z hz]) K)
      (add_pos hB hK).le
  rw [indicator_of_notMem hz]
  exact (add_pos hB hK).le

theorem clipped_integrable (ν : Measure ℝ) [IsProbabilityMeasure ν] {D : Set ℝ} {g : ℝ → ℝ}
    (hD : MeasurableSet D) (hg : Measurable g) {B K : ℝ} (hB : 0 < B) (hK : 0 < K)
    (hp : ∀ z ∈ D, exp (g z) ≤ B) :
    Integrable (D.indicator (fun x ↦ max (g x + K) 0)) ν := by
  apply (integrable_const (B+K)).mono'
    (((hg.add_const K).max measurable_const).indicator hD).aestronglyMeasurable
  apply ae_of_all
  intro z
  rw [Real.norm_eq_abs,abs_of_nonneg (indicator_nonneg (fun _ _ ↦ le_max_right _ _) z)]
  exact clipped_bound hB hK hp z

theorem clipped_upper (μ ν : Measure ℝ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    [NullSingletonClass ν] {D : Set ℝ} {g : ℝ → ℝ} (hD : MeasurableSet D) (hg : Measurable g)
    (hc : ConcaveOn ℝ D g) (hi : IntegrableOn (fun z ↦ exp (g z)) D volume)
    {B K : ℝ} (hB : 0 < B) (hK : 0 < K) (hp : ∀ z ∈ D, exp (g z) ≤ B) :
    (∫ z, D.indicator (fun x ↦ max (g x + K) 0) z ∂μ) ≤
      (∫ z, D.indicator (fun x ↦ max (g x + K) 0) z ∂ν) +
        (B + K) * (2 * kolmogorovSmirnovDist μ ν) := by
  apply SupportIntervalUniform.bounded_upper μ ν
    (((hg.add_const K).max measurable_const).indicator hD) (add_pos hB hK)
    (indicator_nonneg (fun _ _ ↦ le_max_right _ _)) (clipped_bound hB hK hp)
  intro t ht
  have he : {z | t < D.indicator (fun x ↦ max (g x + K) 0) z} = {z ∈ D | t-K < g z} := by
    ext z
    by_cases hz : z ∈ D
    · simp [hz,lt_max_iff,not_lt.mpr ht.le,sub_lt_iff_lt_add]
    simp [hz,not_lt.mpr ht.le]
  rw [he]
  exact ⟨hc.convex_gt _,bounded_levels hc hi _⟩

end Asymptotics.LogConcaveFit
end
