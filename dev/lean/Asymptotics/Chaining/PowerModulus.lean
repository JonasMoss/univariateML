module

public import Asymptotics.Chaining.Equicontinuity

set_option linter.style.header false

/-! # Local oscillation for continuous processes with power increments

The moment order and distance exponent may differ. In particular,
half-Hölder increments in dimension four can use the tenth moment.

## Deviations

The paths themselves are assumed continuous. The probability bound
holds for the given paths, with no change of version.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Chaining
noncomputable section

open ProbabilityTheory Metric
open scoped NNReal ENNReal
variable {Ω T : Type*} [MeasurableSpace Ω] [MetricSpace T] {P : Measure Ω}

theorem holder_of_power [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d p q : ℝ} (hp : 0 < p) {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hdq : d < q) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P p q M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) :
    ∃ H : Ω → ℝ≥0∞, AEMeasurable H P ∧
      (∫⁻ w, H w ∂P) ≤ M * constL c d p q β ∧
      ∀ w, H w ≠ ∞ → ∀ s t : T,
        edist (G s w) (G t w) ^ p ≤ H w * edist s t ^ ((β : ℝ) * p) := by
  obtain ⟨D, hD, hdense⟩ := TopologicalSpace.exists_countable_dense T
  let : Countable D := hD
  let H (w : Ω) := ⨆ (s : D) (t : D),
    edist (G s w) (G t w) ^ p / edist s t ^ ((β : ℝ) * p)
  have hH : AEMeasurable H P := by
    apply AEMeasurable.iSup
    intro s
    apply AEMeasurable.iSup
    intro t
    exact (hG.aemeasurable_edist.pow_const _).div_const _
  have hb := countable_kolmogorov_chentsov hcov hG hd hdq hβ D (Set.subset_univ _)
  have hβp : 0 < (β : ℝ) * p := by positivity
  have hpair (w : Ω) (hfin : H w ≠ ∞) (s t : T) :
      edist (G s w) (G t w) ^ p ≤ H w * edist s t ^ ((β : ℝ) * p) := by
    let B : Set (T × T) := {z | edist (G z.1 w) (G z.2 w) ^ p ≤
      H w * edist z.1 z.2 ^ ((β : ℝ) * p)}
    have hclosed : IsClosed B := isClosed_le
      (ENNReal.continuous_rpow_const.comp
        (continuous_edist.comp (((hcont w).comp continuous_fst).prodMk
          ((hcont w).comp continuous_snd))))
      ((ENNReal.continuous_const_mul hfin).comp
        (ENNReal.continuous_rpow_const.comp continuous_edist))
    have hsub : D ×ˢ D ⊆ B := by
      intro z hz
      obtain ⟨hz₁, hz₂⟩ := hz
      let s' : D := ⟨z.1, hz₁⟩
      let t' : D := ⟨z.2, hz₂⟩
      by_cases he : z.1 = z.2
      · simp [B, he, ENNReal.zero_rpow_of_pos hp]
      have hn : edist z.1 z.2 ^ ((β : ℝ) * p) ≠ 0 := by
        simp [ENNReal.rpow_eq_zero_iff, he, hβp]
      have ht : edist z.1 z.2 ^ ((β : ℝ) * p) ≠ ∞ := by finiteness
      exact (ENNReal.div_le_iff hn ht).mp
        (le_iSup_of_le s' (le_iSup_of_le t' le_rfl))
    have hcl := hclosed.closure_subset_iff.mpr hsub
    rw [(hdense.prod hdense).closure_eq] at hcl
    exact hcl (Set.mem_univ (s,t))
  exact ⟨H, hH, hb, hpair⟩

theorem local_oscillation [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d p q : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hc : c ≠ ∞) (hd : 0 < d) (hp : 0 < p) (hq : d < q)
    (hβ : 0 < β) (hb' : (β : ℝ) < (q - d) / p)
    {G : ℕ → T → Ω → ℝ} (hG : ∀ n, IsAEKolmogorovProcess (G n) P p q M)
    (hcont : ∀ n w, Continuous (fun t ↦ G n t w)) (t₀ : T)
    (ε : ℝ) (hε : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ n,
      P {w | ¬ ∀ t, dist t t₀ < δ → |G n t w - G n t₀ w| < ε} < η := by
  let C : ℝ≥0∞ := M * constL c d p q β
  have hC : C ≠ ∞ := (ENNReal.mul_lt_top (by finiteness)
    (constL_lt_top hc hd hp hq hb')).ne
  let τ : ℝ≥0∞ := ENNReal.ofReal ε ^ p
  have hτ : τ ≠ 0 := by simp [τ, ENNReal.rpow_eq_zero_iff, not_le_of_gt hε, hp]
  have hτ' : τ ≠ ∞ := by dsimp [τ]; finiteness
  have hβp : 0 < (β : ℝ) * p := by positivity
  let F (r : ℝ) := (ENNReal.ofReal r) ^ ((β : ℝ) * p) * C / τ
  have hFc : Continuous F :=
    (ENNReal.continuous_div_const _ hτ).comp
      ((ENNReal.continuous_mul_const hC).comp
        (ENNReal.continuous_rpow_const.comp ENNReal.continuous_ofReal))
  have hF0 : F 0 = 0 := by simp [F, ENNReal.zero_rpow_of_pos hβp]
  obtain ⟨r, hr, hmem⟩ := Metric.mem_nhds_iff.mp
    (hFc.continuousAt (x := 0) (show Set.Iio η ∈ 𝓝 (F 0) by rw [hF0]; exact Iio_mem_nhds hη))
  let δ := r/2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hsmall : F δ < η := hmem (by simp [Metric.mem_ball, δ, abs_of_pos hr]; linarith)
  refine ⟨δ, hδ, fun n ↦ ?_⟩
  obtain ⟨H, hH, hb, ht⟩ := holder_of_power hp hcov hd hq hβ (hG n) (hcont n)
  let B (w : Ω) := (ENNReal.ofReal δ)^((β : ℝ) * p) * H w
  have hB : AEMeasurable B P := aemeasurable_const.mul hH
  have hsub : {w | ¬ ∀ t : T, dist t t₀ < δ → |G n t w - G n t₀ w| < ε} ⊆ {w | τ ≤ B w} := by
    intro w hw
    push Not at hw
    obtain ⟨t, hdist', he⟩ := hw
    have hdist : edist t t₀ ≤ ENNReal.ofReal δ := by
      rw [edist_dist]
      exact ENNReal.ofReal_le_ofReal hdist'.le
    have hεle : τ ≤ edist (G n t w) (G n t₀ w) ^ p := by
      rw [edist_dist, Real.dist_eq]
      exact ENNReal.rpow_le_rpow (ENNReal.ofReal_le_ofReal he) hp.le
    by_cases hfin : H w = ∞
    · change τ ≤ (ENNReal.ofReal δ)^((β : ℝ) * p) * H w
      rw [hfin, ENNReal.mul_top (by simp [ENNReal.rpow_eq_zero_iff, not_le_of_gt hδ, hβp])]
      exact le_top
    · exact hεle.trans ((ht w hfin t t₀).trans (by
        change _ ≤ (ENNReal.ofReal δ)^((β : ℝ) * p) * H w
        rw [mul_comm]; exact mul_le_mul' (ENNReal.rpow_le_rpow hdist hβp.le) le_rfl))
  calc
    _ ≤ P {w | τ ≤ B w} := measure_mono hsub
    _ ≤ (∫⁻ w, B w ∂P) / τ := meas_ge_le_lintegral_div hB hτ hτ'
    _ ≤ F δ := by
      rw [show (∫⁻ w, B w ∂P) = (ENNReal.ofReal δ)^((β : ℝ) * p) * ∫⁻ w, H w ∂P from
        lintegral_const_mul'' _ hH]
      exact ENNReal.div_le_div (mul_le_mul' le_rfl hb) le_rfl
    _ < η := hsmall

end
end Asymptotics.Chaining
end
