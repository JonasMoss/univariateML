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
  let G := localEmpiricalSum sample f n
  have hm (t : T) : AEMeasurable (G t) P := by
    have h : Measurable (fun x ↦ f t x - ∫ y, f t y ∂ν) := (hf t).sub_const _
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦ h.comp_aemeasurable
      (sample.law i).aemeasurable
  let Y (t : T) := (hm t).mk (G t)
  have hY (t : T) : G t =ᵐ[P] Y t := (hm t).ae_eq_mk
  refine ⟨Y, IsKolmogorovProcess.mk_of_secondCountableTopology
    (fun t ↦ (hm t).measurable_mk) ?_ (by norm_num) (by norm_num), hY⟩
  intro s t
  let u (x : X) := f s x - f t x
  let v (x : X) := u x - ∫ y, u y ∂ν
  have hu : MemLp u 4 ν := (h4 s).sub (h4 t)
  have hv : MemLp v 4 ν := hu.sub (memLp_const _)
  have hvm : Measurable v := ((hf s).sub (hf t)).sub_const _
  have hzero : ∫ x, v x ∂ν = 0 := by
    rw [show v = (fun x ↦ u x - ∫ y, u y ∂ν) from rfl,
      integral_sub (hu.integrable (by norm_num)) (integrable_const _), integral_const]
    simp
  have heq (w : Ω) : G s w - G t w = ∑ i ∈ Finset.range n, v (sample.obs i w) := by
    have hi := integral_sub ((h4 s).integrable (by norm_num)) ((h4 t).integrable (by norm_num))
    simp only [G, localEmpiricalSum, ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [v, u]
    rw [hi]
    ring
  have hnorm : MemLp (fun w ↦ ∑ i ∈ Finset.range n, v (sample.obs i w)) 4 P := by
    exact memLp_finsetSum (Finset.range n) (fun i _ ↦
      (show MemLp v 4 (P.map (sample.obs i)) by rw [(sample.law i).map_eq]; exact hv).comp_of_map
      (sample.law i).aemeasurable)
  have hi := integrable_pow_of_memLp hnorm 4 (by norm_num)
  have hlin : (∫⁻ w, edist (G s w) (G t w) ^ (4 : ℝ) ∂P) =
      ENNReal.ofReal (∫ w, (∑ i ∈ Finset.range n, v (sample.obs i w))^4 ∂P) := by
    rw [ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun w ↦ by positivity)]
    apply lintegral_congr
    intro w
    rw [edist_dist, dist_eq_norm, heq, ENNReal.rpow_ofNat,
      ← ENNReal.ofReal_pow (norm_nonneg _), Real.norm_eq_abs, ← abs_pow]
    norm_num [abs_of_nonneg (show 0 ≤ (∑ i ∈ Finset.range n, v (sample.obs i w)) ^ 4 by positivity)]
  calc
    _ = ∫⁻ w, edist (G s w) (G t w) ^ (4 : ℝ) ∂P := by
      apply lintegral_congr_ae
      filter_upwards [hY s, hY t] with w hs ht
      rw [hs, ht]
    _ = _ := hlin
    _ ≤ ENNReal.ofReal ((16 * n * W + 3 * (n : ℝ)^2 * V^2) * dist s t ^ 4) := by
      apply ENNReal.ofReal_le_ofReal
      rw [fourth sample hvm hv hzero]
      have hv2 : (∫ x, v x ^ 2 ∂ν) ≤ V * dist s t ^ 2 := by
        rw [show (∫ x, v x ^ 2 ∂ν) = Var[u; ν] from
          (variance_eq_integral hu.aemeasurable).symm]
        exact (variance_le_expectation_sq hu.aestronglyMeasurable).trans (hvar s t)
      have hv4 : (∫ x, v x ^ 4 ∂ν) ≤ 16 * (W * dist s t ^ 4) :=
        by
          have hc := centered_moment_le (p := 4) (by decide) (by simpa using hu : MemLp u ↑(4 : ℕ) ν)
          norm_num [centerMomentConst] at hc
          exact hc.trans (mul_le_mul_of_nonneg_left (hw s t) (by norm_num))
      have h2 := pow_le_pow_left₀ (integral_nonneg fun _ ↦ sq_nonneg _) hv2 2
      have h3 := mul_le_mul_of_nonneg_right (show 3 * n * (n - 1 : ℝ) ≤ 3 * (n : ℝ)^2 by
        nlinarith [Nat.cast_nonneg (α := ℝ) n]) (sq_nonneg (∫ x, v x ^ 2 ∂ν))
      exact (add_le_add (mul_le_mul_of_nonneg_left hv4 (Nat.cast_nonneg n))
        (h3.trans (mul_le_mul_of_nonneg_left h2 (by positivity)))).trans_eq (by ring)
    _ = _ := by
      rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg,
        ENNReal.ofReal_mul (by positivity)]
      rfl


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
