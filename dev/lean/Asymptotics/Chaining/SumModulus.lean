module

public import Asymptotics.Chaining.Equicontinuity
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false

/-! # Modulus bounds for localized empirical sums

In a shrinking layer the fourth moment of one increment may be much
larger than its variance squared. Keep the two contributions separate
in the iid fourth moment identity before applying chaining.

## Deviations

The sums are centered and unnormalized. The probability bound uses
outer measure, so it controls simultaneous comparisons even when the
choice of a pair of indices has no measurability assumption.
-/

@[expose] public section
open Set Metric MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
noncomputable section

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

def localEmpiricalSum (sample : IIDSample P ν) (f : T → X → ℝ) (n : ℕ) (t : T) (w : Ω) :=
  ∑ i ∈ Finset.range n, (f t (sample.obs i w) - ∫ y, f t y ∂ν)

omit [IsProbabilityMeasure ν] in
private theorem fourth (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h4 : MemLp f 4 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, f (sample.obs i w)) ^ 4 ∂P) =
      n * (∫ x, f x ^ 4 ∂ν) + 3 * n * (n - 1 : ℝ) * (∫ x, f x ^ 2 ∂ν) ^ 2 := by
  let Y (i : ℕ) := f ∘ sample.obs i
  have hid (i : ℕ) : IdentDistrib (sample.obs i) id P ν := by
    refine ⟨(sample.law i).aemeasurable, aemeasurable_id, ?_⟩
    rw [(sample.law i).map_eq, Measure.map_id]
  have hy (i : ℕ) : IdentDistrib (Y i) f P ν := by simpa [Y] using (hid i).comp hf
  have hY : iIndepFun Y P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he (i k : ℕ) : ∫ w, Y i w ^ k ∂P = ∫ x, f x ^ k ∂ν :=
    ((hy i).comp (measurable_id.pow_const k)).integral_eq
  exact fourthMoment_sum hY (fun i ↦ (hy i).memLp_iff.mpr h4)
    (fun i ↦ (hy i).integral_eq.trans hm) (fun i ↦ he i 2) (fun i ↦ he i 4) n

theorem sum_kolmogorov (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    {V W : ℝ} (hW : 0 ≤ W)
    (hvar : ∀ s t, (∫ x, (f s x - f t x) ^ 2 ∂ν) ≤ V * dist s t ^ 2)
    (hw : ∀ s t, (∫ x, (f s x - f t x) ^ 4 ∂ν) ≤ W * dist s t ^ 4)
    (n : ℕ) : IsAEKolmogorovProcess (localEmpiricalSum sample f n) P 4 4
      (16 * n * W + 3 * (n : ℝ)^2 * V^2).toNNReal := by
  refine sum_process_kolmogorov (by decide : Even 4) (by decide) sample f hf h4 1 n
    (fun t w ↦ (one_mul _).symm) (by norm_num) fun s t u v hu' hv' hvm hu hv hzero ↦ ?_
  have hv2 : (∫ x, v x ^ 2 ∂ν) ≤ V * dist s t ^ 2 := by
    subst hu' hv'
    exact (variance_eq_integral hu.aemeasurable).symm.trans_le
      ((variance_le_expectation_sq hu.aestronglyMeasurable).trans (hvar s t))
  have hv4 : (∫ x, v x ^ 4 ∂ν) ≤ 16 * (W * dist s t ^ 4) := by
    subst hu' hv'
    have hc := centered_moment_le (p := 4) (f := fun x ↦ f s x - f t x) (by decide)
      (by simpa using hu)
    norm_num [centerMomentConst] at hc
    exact hc.trans (mul_le_mul_of_nonneg_left (hw s t) (by norm_num))
  have h2 := pow_le_pow_left₀ (integral_nonneg fun _ ↦ sq_nonneg _) hv2 2
  have h3 := mul_le_mul_of_nonneg_right (show 3 * n * (n - 1 : ℝ) ≤ 3 * (n : ℝ)^2 by
    nlinarith [Nat.cast_nonneg (α := ℝ) n]) (sq_nonneg (∫ x, v x ^ 2 ∂ν))
  rw [Real.coe_toNNReal _ (by positivity), Real.rpow_ofNat]
  simp only [one_mul]
  rw [fourth sample hvm hv hzero]
  exact (add_le_add (mul_le_mul_of_nonneg_left hv4 (Nat.cast_nonneg n))
    (h3.trans (mul_le_mul_of_nonneg_left h2 (by positivity)))).trans_eq (by ring)

omit [IsProbabilityMeasure P] in
/-- A uniform constant for all continuous processes on a fixed compact
planar domain. Taking the Hölder exponent 1/4 gives a linear modulus
in the tail bound. -/
theorem planar_modulus {K : Set (EuclideanSpace ℝ (Fin 2))} (hK : IsCompact K)
    (P : Measure Ω) :
    ∃ C : ℝ≥0∞, C ≠ ∞ ∧ ∀ (G : K → Ω → ℝ) (M : ℝ≥0),
      IsAEKolmogorovProcess G P 4 4 M → (∀ w, Continuous (fun t ↦ G t w)) →
      ∀ δ : ℝ, 0 ≤ δ → ∀ a : ℝ, 0 < a →
      P {w | ∃ s t : K, dist s t ≤ δ ∧ a ≤ |G s w - G t w|} ≤
        ENNReal.ofReal δ * (M * C) / ENNReal.ofReal (a ^ 4) := by
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  obtain ⟨c, hc, hcov⟩ := compact_subtype_coveringExponent (by decide) hK
  let β : ℝ≥0 := 1/4
  have hd : (0 : ℝ) < (2 : ℕ) := by norm_num
  have hd4 : ((2 : ℕ) : ℝ) < 4 := by norm_num
  have hb : (β : ℝ) < (4 - (2 : ℕ)) / 4 := by norm_num [β]
  refine ⟨constL c 2 4 4 β, (constL_lt_top hc.ne hd (by norm_num) hd4 hb).ne, ?_⟩
  intro G M hG hcont δ hδ a ha
  let d : ℝ≥0 := ⟨δ, hδ⟩
  let H (w : Ω) := ⨆ (s : K) (t : {t : K // edist s t ≤ d}),
    edist (G s w) (G t w) ^ (4 : ℝ)
  have hm : AEMeasurable H P := continuous_process_modulus_aemeasurable hG hcont d 4
  have ht : (∫⁻ w, H w ∂P) ≤ ENNReal.ofReal δ * (M * constL c 2 4 4 β) := by
    have hh := continuous_process_modulus_bound hcov hd hd4
      (show 0 < β by norm_num [β]) hG hcont d
    rw [show (β : ℝ) * 4 = 1 by norm_num [β], ENNReal.rpow_one] at hh
    rw [ENNReal.ofReal_eq_coe_nnreal hδ]
    simp only [Nat.cast_ofNat] at hh
    exact hh
  refine le_trans (b := P {w | ENNReal.ofReal (a ^ 4) ≤ H w}) (measure_mono ?_)
    ((meas_ge_le_lintegral_div hm (by positivity) (by finiteness)).trans
      (ENNReal.div_le_div ht le_rfl))
  rintro w ⟨s, t, hst, h⟩
  have he : edist s t ≤ d := by
    rw [edist_dist, ← ENNReal.ofReal_coe_nnreal]
    exact ENNReal.ofReal_le_ofReal hst
  simp only [mem_ofPred_eq, H]
  apply le_iSup_of_le s
  apply le_iSup_of_le (⟨t, he⟩ : {t : K // edist s t ≤ d})
  rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg, Real.dist_eq]
  exact ENNReal.ofReal_le_ofReal (pow_le_pow_left₀ ha.le h 4)

end
end Asymptotics.Chaining
end
