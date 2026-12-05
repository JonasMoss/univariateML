module

public import PaperLib.Probability.Cdf.QuantileConvergence
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution

import PaperLib.Probability.Independence.KolmogorovMaximal.Basic
import PaperLib.Probability.Independence.KolmogorovMaximal.OneSeries
import PaperLib.Probability.Independence.KolmogorovMaximal.ThreeSeries
import Mathlib.Probability.CentralLimitTheorem
import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Cdf

/-!
# Uniform CDF Convergence, Scale-Ratio Slutsky Perturbations, and Anscombe's Theorem

This module develops three pillars for weak convergence on `ℝ` and asymptotic transfer of central
limit theorems across varying probability spaces and random stopping horizons:

1. **Gaussian CDF Lipschitz regularity, Pólya uniform CDF convergence, and anti-concentration**:
   global `(√(2 * π * v))⁻¹`-Lipschitz continuity of `ProbabilityTheory.cdf (gaussianReal m v)` for
   `v ≠ 0`, equivalence of weak and distributional convergence to an atomless real law with uniform
   `sSup` / `ProbabilityTheory.kolmogorovCdfDist` convergence, and closed-interval
   anti-concentration.
2. **Varying-space metric Slutsky perturbation and Studentized scale-ratio convergence**:
   metric perturbation stability of `MeasureTheory.TendstoInDistribution` across `(Ω i, P i)`,
   continuous joint Slutsky transfer, clamped-inverse rescaling `(s i ω)⁻¹ • X i ω → c⁻¹ • Z ω'` for
   `c ≠ 0`, scalar ratios, and Studentized `gaussianReal 0 1` convergence with an active witness.
3. **Anscombe's random-index convergence and stopped i.i.d. central limit theorem**:
   `AEMeasurable` closure of `ω ↦ Y (σ ω) ω`, metric Anscombe transfer in probability and in
   distribution, and Anscombe's stopped i.i.d. central limit theorem under both `(√(θ * a n))⁻¹` and
   `(√(τ n ω : ℝ))⁻¹` without assuming positive variance or independence between `τ` and `X`.

## Main declarations

* `ProbabilityTheory.lipschitzWith_cdf_gaussianReal`,
  `ProbabilityTheory.abs_cdf_gaussianReal_sub_le`: global `(√(2 * π * v))⁻¹`-Lipschitz Gaussian CDF.
* `MeasureTheory.ProbabilityMeasure.tendsto_iff_tendsto_kolmogorovCdfDist`,
  `MeasureTheory.ProbabilityMeasure.tendsto_iff_tendsto_sSup_abs_cdf_sub`,
  `MeasureTheory.tendstoInDistribution_iff_tendsto_sSup_abs_cdf_sub`,
  `MeasureTheory.tendstoInDistribution_iff_tendsto_sSup_abs_measureReal_le_sub`: Pólya uniform CDF
  characterizations of weak convergence and convergence in distribution.
* `MeasureTheory.ProbabilityMeasure.eventually_sSup_measureReal_Icc_lt_of_tendsto`,
  `MeasureTheory.ProbabilityMeasure.eventually_forall_measureReal_Icc_lt_of_tendsto`: uniform
  interval anti-concentration along weakly convergent families with atomless limits.
* `MeasureTheory.tendstoInDistribution_of_tendsto_measure_dist_ge`,
  `MeasureTheory.TendstoInDistribution.prodMk_of_tendsto_measure_dist_ge`,
  `MeasureTheory.TendstoInDistribution.continuous_comp_prodMk_of_tendsto_measure_dist_ge`: metric
  perturbation and continuous joint Slutsky transfer across varying probability spaces.
* `MeasureTheory.TendstoInDistribution.inv_smul_of_tendsto_measure_abs_sub_ge`,
  `MeasureTheory.TendstoInDistribution.div_of_tendsto_measure_abs_sub_ge`,
  `ProbabilityTheory.tendstoInDistribution_div_gaussianReal_std`,
  `ProbabilityTheory.exists_tendstoInDistribution_div_gaussianReal_std_witness`: inverse-scale and
  Studentized Gaussian ratio convergence with active non-vacuity witness on `ℝ`.
* `MeasureTheory.aemeasurable_eval_randomIndex`,
  `MeasureTheory.tendstoInMeasure_dist_comp_randomIndex`,
  `MeasureTheory.tendstoInDistribution_comp_randomIndex`,
  `ProbabilityTheory.tendstoInDistribution_inv_sqrt_mul_stopped_sum_sub`,
  `ProbabilityTheory.tendstoInDistribution_inv_sqrt_randomIndex_mul_stopped_sum_sub`: Anscombe
  random-index transfer and stopped i.i.d. central limit theorems.
-/

public section

open Filter MeasureTheory ProbabilityTheory Real Set
open scoped ENNReal NNReal Topology

/-! ### Gaussian CDF Lipschitz Regularity, Pólya Uniform Convergence, and Anti-Concentration -/

namespace ProbabilityTheory

private lemma gaussianPDFReal_le_inv_sqrt (m : ℝ) (v : ℝ≥0) (x : ℝ) :
    gaussianPDFReal m v x ≤ (√(2 * π * (v : ℝ)))⁻¹ := by
  rw [gaussianPDFReal_def]
  exact mul_le_of_le_one_right (inv_nonneg.mpr (Real.sqrt_nonneg _)) <| Real.exp_le_one_iff.mpr <|
    div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg (x - m))) (by positivity)

/-- For any mean `m : ℝ` and nonzero variance `v : ℝ≥0` (`v ≠ 0`), the Gaussian cumulative
distribution function `cdf (gaussianReal m v)` is globally `(√(2 * π * v))⁻¹`-Lipschitz on `ℝ`. -/
theorem lipschitzWith_cdf_gaussianReal (m : ℝ) {v : ℝ≥0} (hv : v ≠ 0) :
    LipschitzWith (NNReal.mk (√(2 * π * (v : ℝ)))⁻¹ (inv_nonneg.mpr (Real.sqrt_nonneg _)))
      (cdf (gaussianReal m v)) := by
  refine lipschitzWith_of_nnNorm_deriv_le
    (fun x ↦ (TauCeti.Probability.hasDerivAt_cdf_gaussianReal m hv x).differentiableAt) fun x ↦ ?_
  rw [← NNReal.coe_le_coe, coe_nnNorm, NNReal.coe_mk,
    (TauCeti.Probability.hasDerivAt_cdf_gaussianReal m hv x).deriv,
    Real.norm_of_nonneg (gaussianPDFReal_nonneg m v x)]
  exact gaussianPDFReal_le_inv_sqrt m v x

/-- For any mean `m : ℝ`, nonzero variance `v : ℝ≥0` (`v ≠ 0`), and `x, y : ℝ`,
`|cdf (gaussianReal m v) x - cdf (gaussianReal m v) y| ≤ (√(2 * π * v))⁻¹ * |x - y|`. -/
theorem abs_cdf_gaussianReal_sub_le (m : ℝ) {v : ℝ≥0} (hv : v ≠ 0) (x y : ℝ) :
    |cdf (gaussianReal m v) x - cdf (gaussianReal m v) y| ≤
      (√(2 * π * (v : ℝ)))⁻¹ * |x - y| := by
  simpa only [Real.dist_eq, NNReal.coe_mk] using
    (lipschitzWith_cdf_gaussianReal m hv).dist_le_mul x y

/-- For any two Borel measures `μ` and `ν` on `ℝ`, the range of `x ↦ |cdf μ x - cdf ν x|` is
bounded above. -/
theorem bddAbove_range_abs_cdf_sub (μ ν : Measure ℝ) :
    BddAbove (Set.range fun x : ℝ ↦ |cdf μ x - cdf ν x|) :=
  bddAbove_range_abs_sub_of_Icc (isCdf_cdf μ).mem_Icc (isCdf_cdf ν).mem_Icc

end ProbabilityTheory

namespace MeasureTheory

/-- For finite measures `P` and `P'` and functions `X : Ω → ℝ` and `Z : Ω' → ℝ`, the range of
`x ↦ |P.real {ω | X ω ≤ x} - P'.real {ω' | Z ω' ≤ x}|` is bounded above. -/
theorem bddAbove_range_abs_measureReal_le_sub {Ω Ω' : Type*} [MeasurableSpace Ω]
    [MeasurableSpace Ω'] (P : Measure Ω) [IsFiniteMeasure P] (P' : Measure Ω')
    [IsFiniteMeasure P'] (X : Ω → ℝ) (Z : Ω' → ℝ) :
    BddAbove (Set.range fun x : ℝ ↦ |P.real {ω | X ω ≤ x} - P'.real {ω' | Z ω' ≤ x}|) :=
  ⟨P.real Set.univ + P'.real Set.univ, by
    rintro _ ⟨x, rfl⟩
    exact (abs_sub _ _).trans <| add_le_add
      ((abs_of_nonneg measureReal_nonneg).trans_le (measureReal_mono (Set.subset_univ _)))
      ((abs_of_nonneg measureReal_nonneg).trans_le (measureReal_mono (Set.subset_univ _)))⟩

/-- For any finite Borel measure `ν` on `ℝ` and half-width `η : ℝ`, the range of interval masses
`c ↦ ν.real (Set.Icc (c - η) (c + η))` is bounded above. -/
theorem bddAbove_range_measureReal_Icc (ν : Measure ℝ) [IsFiniteMeasure ν] (η : ℝ) :
    BddAbove (Set.range fun c : ℝ ↦ ν.real (Set.Icc (c - η) (c + η))) :=
  ⟨ν.real Set.univ, by rintro _ ⟨c, rfl⟩; exact measureReal_mono (Set.subset_univ _)⟩

namespace ProbabilityMeasure

section PolyaUniformCdf

variable {ι : Type*} {l : Filter ι} {μs : ι → ProbabilityMeasure ℝ} {μ : ProbabilityMeasure ℝ}

/-- **Pólya's uniform convergence theorem** for probability measures on `ℝ`: if `μ` is atomless and
`μs` converges weakly to `μ` along `l`, then `kolmogorovCdfDist (cdf (μs i)) (cdf μ) → 0` along
`l`. -/
theorem tendsto_kolmogorovCdfDist_of_tendsto [NullSingletonClass (μ : Measure ℝ)]
    (h : Tendsto μs l (𝓝 μ)) :
    Tendsto (fun i ↦ kolmogorovCdfDist (cdf (μs i : Measure ℝ)) (cdf (μ : Measure ℝ)))
      l (𝓝 0) :=
  tendsto_kolmogorovCdfDist_of_pointwise
    (Eventually.of_forall fun i ↦ monotone_cdf (μs i : Measure ℝ))
    (Eventually.of_forall fun i x ↦ (isCdf_cdf (μs i : Measure ℝ)).mem_Icc x)
    (monotone_cdf (μ : Measure ℝ)) (Measure.continuous_cdf_of_noAtoms (μ : Measure ℝ))
    (tendsto_cdf_atBot (μ : Measure ℝ)) (tendsto_cdf_atTop (μ : Measure ℝ)) fun x ↦
      tendsto_cdf_of_tendsto_of_continuousAt h
        ((Measure.continuous_cdf_of_noAtoms (μ : Measure ℝ)).continuousAt (x := x))

/-- Along a countably generated filter `l`, weak convergence of probability measures `μs → μ` on `ℝ`
to an atomless limit `μ` is equivalent to `kolmogorovCdfDist (cdf (μs i)) (cdf μ) → 0`. -/
theorem tendsto_iff_tendsto_kolmogorovCdfDist [l.IsCountablyGenerated]
    [NullSingletonClass (μ : Measure ℝ)] :
    Tendsto μs l (𝓝 μ) ↔
      Tendsto (fun i ↦ kolmogorovCdfDist (cdf (μs i : Measure ℝ)) (cdf (μ : Measure ℝ)))
        l (𝓝 0) where
  mp := tendsto_kolmogorovCdfDist_of_tendsto
  mpr h := tendsto_iff_tendsto_cdf.mpr fun x ↦ tendsto_iff_norm_sub_tendsto_zero.mpr <|
    squeeze_zero (fun _ ↦ norm_nonneg _) (fun i ↦ (Real.norm_eq_abs _).trans_le <|
      abs_sub_le_kolmogorovCdfDist
        (bddAbove_range_abs_cdf_sub (μs i : Measure ℝ) (μ : Measure ℝ)) x) h

/-- Along a countably generated filter `l`, weak convergence of probability measures `μs → μ` on `ℝ`
to an atomless limit `μ` is equivalent to
`sSup (Set.range fun x ↦ |cdf (μs i) x - cdf μ x|) → 0`. -/
theorem tendsto_iff_tendsto_sSup_abs_cdf_sub [l.IsCountablyGenerated]
    [NullSingletonClass (μ : Measure ℝ)] :
    Tendsto μs l (𝓝 μ) ↔
      Tendsto
        (fun i ↦ sSup (Set.range fun x : ℝ ↦ |cdf (μs i : Measure ℝ) x - cdf (μ : Measure ℝ) x|))
        l (𝓝 0) := by
  simp_rw [← kolmogorovCdfDist_def]; exact tendsto_iff_tendsto_kolmogorovCdfDist

/-- **Uniform interval anti-concentration** (`sSup` form): if `μs` converges weakly to an atomless
probability measure `μ` on `ℝ` along `l`, then for every `ε > 0` there exists `η > 0` such that
eventually `sSup (Set.range fun c ↦ (μs i).real [c - η, c + η]) < ε`. -/
theorem eventually_sSup_measureReal_Icc_lt_of_tendsto [NullSingletonClass (μ : Measure ℝ)]
    (h : Tendsto μs l (𝓝 μ)) {ε : ℝ} (hε : 0 < ε) :
    ∃ η > 0, ∀ᶠ i in l,
      sSup (Set.range fun c : ℝ ↦ (μs i : Measure ℝ).real (Set.Icc (c - η) (c + η))) < ε := by
  let G : ℝ → ℝ := cdf (μ : Measure ℝ)
  have hG_cont : Continuous G := Measure.continuous_cdf_of_noAtoms (μ : Measure ℝ)
  have hG_mono : Monotone G := monotone_cdf (μ : Measure ℝ)
  have hε4 : 0 < ε / 4 := by positivity
  obtain ⟨u, hu⟩ := ((tendsto_cdf_atBot (μ : Measure ℝ)).eventually (gt_mem_nhds hε4)).exists
  obtain ⟨v₀, hv₀⟩ := eventually_atTop.mp <|
    (tendsto_cdf_atTop (μ : Measure ℝ)).eventually (lt_mem_nhds (by linarith : 1 - ε / 4 < 1))
  let v : ℝ := max (u + 1) v₀
  have hv : 1 - ε / 4 < G v := hv₀ v (le_max_right _ _)
  obtain ⟨r, hr_pos, hr⟩ := Metric.uniformContinuousOn_iff.mp
    (isCompact_Icc.uniformContinuousOn_of_continuous (s := Set.Icc (u - 3) (v + 3))
      hG_cont.continuousOn) (ε / 4) hε4
  let η : ℝ := min 1 (r / 4)
  have hη_pos : 0 < η := lt_min zero_lt_one (by positivity)
  have hη_le : η ≤ 1 := min_le_left 1 (r / 4)
  have h3η_lt : 3 * η < r := by linarith [min_le_right (1 : ℝ) (r / 4)]
  have hG_osc (c : ℝ) : G (c + η) - G (c - 2 * η) < ε / 4 := by
    by_cases hcu : c + η ≤ u
    · linarith [show G u < ε / 4 from hu, hG_mono hcu, cdf_nonneg (μ : Measure ℝ) (c - 2 * η)]
    · by_cases hvc : v ≤ c - 2 * η
      · linarith [cdf_le_one (μ : Measure ℝ) (c + η), hG_mono hvc]
      · push Not at hcu hvc
        have hdist : dist (c + η) (c - 2 * η) < r := by
          rwa [Real.dist_eq, show (c + η) - (c - 2 * η) = 3 * η by ring, abs_of_pos (by positivity)]
        exact (le_abs_self _).trans_lt (Real.dist_eq (G (c + η)) (G (c - 2 * η)) ▸
          hr (c + η) ⟨by linarith, by linarith⟩ (c - 2 * η) ⟨by linarith, by linarith⟩ hdist)
  refine ⟨η, hη_pos, ?_⟩
  filter_upwards [(tendsto_kolmogorovCdfDist_of_tendsto h).eventually
    (gt_mem_nhds (by positivity : 0 < ε / 8))] with i hi
  have h_pt (c : ℝ) : (μs i : Measure ℝ).real (Set.Icc (c - η) (c + η)) ≤ ε / 2 := by
    have hsub : Set.Icc (c - η) (c + η) ⊆ Set.Ioc (c - 2 * η) (c + η) :=
      fun x hx ↦ ⟨by linarith [hx.1], hx.2⟩
    have hmass : (μs i : Measure ℝ).real (Set.Icc (c - η) (c + η)) ≤
        cdf (μs i : Measure ℝ) (c + η) - cdf (μs i : Measure ℝ) (c - 2 * η) :=
      (measureReal_mono hsub).trans_eq
        ((μs i : Measure ℝ).measureReal_Ioc_eq_cdf_sub (by linarith))
    have hbdd := bddAbove_range_abs_cdf_sub (μs i : Measure ℝ) (μ : Measure ℝ)
    have h_hi : cdf (μs i : Measure ℝ) (c + η) - G (c + η) < ε / 8 :=
      (le_abs_self _).trans_lt ((abs_sub_le_kolmogorovCdfDist hbdd (c + η)).trans_lt hi)
    have h_lo : G (c - 2 * η) - cdf (μs i : Measure ℝ) (c - 2 * η) < ε / 8 :=
      neg_sub (cdf (μs i : Measure ℝ) (c - 2 * η)) (G (c - 2 * η)) ▸ (neg_le_abs _).trans_lt
        ((abs_sub_le_kolmogorovCdfDist hbdd (c - 2 * η)).trans_lt hi)
    linarith [hG_osc c]
  exact (csSup_le (Set.range_nonempty _) (by rintro _ ⟨c, rfl⟩; exact h_pt c)).trans_lt
    (half_lt_self hε)

/-- **Uniform interval anti-concentration** (pointwise uniform form): if `μs` converges weakly to an
atomless probability measure `μ` on `ℝ` along `l`, then for every `ε > 0` there exists `η > 0` such
that eventually `(μs i).real [c - η, c + η] < ε` for all `c : ℝ`. -/
theorem eventually_forall_measureReal_Icc_lt_of_tendsto [NullSingletonClass (μ : Measure ℝ)]
    (h : Tendsto μs l (𝓝 μ)) {ε : ℝ} (hε : 0 < ε) :
    ∃ η > 0, ∀ᶠ i in l, ∀ c : ℝ, (μs i : Measure ℝ).real (Set.Icc (c - η) (c + η)) < ε := by
  obtain ⟨η, hη_pos, hev⟩ := eventually_sSup_measureReal_Icc_lt_of_tendsto h hε
  exact ⟨η, hη_pos, hev.mono fun i hi c ↦
    (le_csSup (bddAbove_range_measureReal_Icc (μs i : Measure ℝ) η) ⟨c, rfl⟩).trans_lt hi⟩

end PolyaUniformCdf

end ProbabilityMeasure

section PolyaRandomVariable

variable {ι Ω' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  {X : (i : ι) → Ω i → ℝ} {Z : Ω' → ℝ} {l : Filter ι}

/-- Along a countably generated filter `l`, convergence in distribution `X i → Z` to a random
variable whose law `P'.map Z` is atomless is equivalent to
`kolmogorovCdfDist (cdf ((P i).map (X i))) (cdf (P'.map Z)) → 0`. -/
theorem tendstoInDistribution_iff_tendsto_kolmogorovCdfDist [l.IsCountablyGenerated]
    [NullSingletonClass (P'.map Z)] (hX : ∀ i, AEMeasurable (X i) (P i))
    (hZ : AEMeasurable Z P') :
    TendstoInDistribution X l Z P P' ↔
      Tendsto (fun i ↦ kolmogorovCdfDist (cdf ((P i).map (X i))) (cdf (P'.map Z))) l (𝓝 0) := by
  rw [tendstoInDistribution_iff_tendsto_cdf hX hZ]
  refine ⟨tendsto_kolmogorovCdfDist_of_pointwise
      (Eventually.of_forall fun i ↦ monotone_cdf ((P i).map (X i)))
      (Eventually.of_forall fun i x ↦ (isCdf_cdf ((P i).map (X i))).mem_Icc x)
      (monotone_cdf (P'.map Z)) (Measure.continuous_cdf_of_noAtoms (P'.map Z))
      (tendsto_cdf_atBot (P'.map Z)) (tendsto_cdf_atTop (P'.map Z)),
    fun h x ↦ tendsto_iff_norm_sub_tendsto_zero.mpr <| squeeze_zero (fun _ ↦ norm_nonneg _)
      (fun i ↦ (Real.norm_eq_abs _).trans_le <|
        abs_sub_le_kolmogorovCdfDist (bddAbove_range_abs_cdf_sub ((P i).map (X i)) (P'.map Z)) x) h⟩

/-- Along a countably generated filter `l`, convergence in distribution `X i → Z` to a random
variable whose law `P'.map Z` is atomless is equivalent to uniform cumulative-distribution
convergence `sSup (Set.range fun x ↦ |cdf ((P i).map (X i)) x - cdf (P'.map Z) x|) → 0`. -/
theorem tendstoInDistribution_iff_tendsto_sSup_abs_cdf_sub [l.IsCountablyGenerated]
    [NullSingletonClass (P'.map Z)] (hX : ∀ i, AEMeasurable (X i) (P i))
    (hZ : AEMeasurable Z P') :
    TendstoInDistribution X l Z P P' ↔
      Tendsto (fun i ↦ sSup (Set.range fun x : ℝ ↦
        |cdf ((P i).map (X i)) x - cdf (P'.map Z) x|)) l (𝓝 0) := by
  simp_rw [← kolmogorovCdfDist_def]; exact tendstoInDistribution_iff_tendsto_kolmogorovCdfDist hX hZ

/-- Along a countably generated filter `l`, convergence in distribution `X i → Z` to a random
variable whose law `P'.map Z` is atomless is equivalent to uniform sublevel-probability convergence
`sSup (Set.range fun x ↦ |(P i).real {ω | X i ω ≤ x} - P'.real {ω' | Z ω' ≤ x}|) → 0`. -/
theorem tendstoInDistribution_iff_tendsto_sSup_abs_measureReal_le_sub [l.IsCountablyGenerated]
    [NullSingletonClass (P'.map Z)] (hX : ∀ i, AEMeasurable (X i) (P i))
    (hZ : AEMeasurable Z P') :
    TendstoInDistribution X l Z P P' ↔
      Tendsto (fun i ↦ sSup (Set.range fun x : ℝ ↦
        |(P i).real {ω | X i ω ≤ x} - P'.real {ω' | Z ω' ≤ x}|)) l (𝓝 0) := by
  rw [tendstoInDistribution_iff_tendsto_sSup_abs_cdf_sub hX hZ]
  simp_rw [fun i x ↦ Measure.cdf_map (P i) (X i) (hX i) x, Measure.cdf_map P' Z hZ]; exact Iff.rfl

end PolyaRandomVariable

end MeasureTheory

namespace ProbabilityTheory

/-- Gaussian specialization of Pólya's uniform convergence theorem: for `v ≠ 0` and
`HasLaw Z (gaussianReal m v) P'`, convergence in distribution `X i → Z` along a countably generated
filter `l` is equivalent to
`sSup (Set.range fun x ↦ |(P i).real {ω | X i ω ≤ x} - cdf (gaussianReal m v) x|) → 0`. -/
theorem tendstoInDistribution_iff_tendsto_sSup_abs_cdf_gaussianReal_sub
    {ι Ω' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
    {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : (i : ι) → Ω i → ℝ} {Z : Ω' → ℝ} {l : Filter ι} [l.IsCountablyGenerated]
    {m : ℝ} {v : ℝ≥0} (hv : v ≠ 0) (hX : ∀ i, AEMeasurable (X i) (P i))
    (hZ : HasLaw Z (gaussianReal m v) P') :
    TendstoInDistribution X l Z P P' ↔
      Tendsto (fun i ↦ sSup (Set.range fun x : ℝ ↦
        |(P i).real {ω | X i ω ≤ x} - cdf (gaussianReal m v) x|)) l (𝓝 0) := by
  have : NullSingletonClass (P'.map Z) := hZ.map_eq.symm ▸ nullSingletonClass_gaussianReal hv
  rw [tendstoInDistribution_iff_tendsto_sSup_abs_cdf_sub hX hZ.aemeasurable]
  simp_rw [fun i x ↦ Measure.cdf_map (P i) (X i) (hX i) x, hZ.map_eq]; exact Iff.rfl

end ProbabilityTheory

/-! ### Varying-Space Metric Slutsky Perturbation and Studentized Scale-Ratio Convergence -/

namespace MeasureTheory

private lemma tendsto_measureReal_dist_ge_of_eventually_lt {ι E : Type*} {Ω : ι → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : ι) → Measure (Ω i)} [PseudoMetricSpace E]
    {f g : (i : ι) → Ω i → E} {l : Filter ι} {ε : ℝ}
    (h : ∀ᶠ i in l, ∀ ω, dist (f i ω) (g i ω) < ε) :
    Tendsto (fun i ↦ (P i).real {ω | ε ≤ dist (f i ω) (g i ω)}) l (𝓝 0) :=
  tendsto_const_nhds.congr' <| h.mono fun i hi ↦ by
    dsimp only; rw [Set.eq_empty_of_forall_notMem (s := {ω | ε ≤ dist (f i ω) (g i ω)})
      fun ω hge ↦ not_lt_of_ge hge (hi ω), measureReal_empty]

section VaryingSpaceSlutsky

variable {ι E Ω' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  {X Y : (i : ι) → Ω i → E} {Z : Ω' → E} {l : Filter ι}

/-- **Metric Slutsky perturbation across varying probability spaces (`Measure.real` form)**:
on a second-countable pseudometric space `E` with measurable open sets, if `X i → Z` in
distribution along a countably generated filter `l`, each `Y i` is `(P i)`-almost everywhere
measurable, and `(P i).real {ω | ε ≤ dist (Y i ω) (X i ω)} → 0` along `l` for every `ε > 0`, then
`Y i → Z` in distribution along `l`. -/
theorem tendstoInDistribution_of_tendsto_measure_dist_ge
    [PseudoMetricSpace E] [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [l.IsCountablyGenerated] (hXZ : TendstoInDistribution X l Z P P')
    (hY : ∀ i, AEMeasurable (Y i) (P i))
    (hdist : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun i ↦ (P i).real {ω | ε ≤ dist (Y i ω) (X i ω)}) l (𝓝 0)) :
    TendstoInDistribution Y l Z P P' := by
  by_cases hE : IsEmpty E
  · exact absurd (by rw [← measure_univ (μ := P'),
      Set.eq_empty_of_forall_notMem (s := (Set.univ : Set Ω')) fun ω' _ ↦ hE.false (Z ω'),
      measure_empty] : (1 : ℝ≥0∞) = 0) one_ne_zero
  · have : Nonempty E := not_isEmpty_iff.mp hE
    obtain ⟨x₀⟩ := this
    have hX : ∀ i, AEMeasurable (X i) (P i) := hXZ.forall_aemeasurable
    refine ⟨hY, hXZ.aemeasurable_limit, tendsto_iff_forall_lipschitz_integral_tendsto.mpr ?_⟩
    rintro F ⟨M, hF_bdd⟩ ⟨L, hF_lip⟩
    have hF_cont : Continuous F := hF_lip.continuous
    rcases eq_zero_or_pos L with rfl | hL
    · obtain ⟨c, hc⟩ : ∃ c : ℝ, ∀ x, F x = c :=
        ⟨F x₀, fun x ↦ dist_le_zero.mp (by simpa using hF_lip.dist_le_mul x x₀)⟩
      simp_rw [ProbabilityMeasure.coe_mk, funext hc, integral_const, probReal_univ, one_smul]
      exact tendsto_const_nhds
    · have hL_pos : 0 < (L : ℝ) := NNReal.coe_pos.mpr hL
      have hXZ_int : Tendsto (fun i ↦ ∫ x, F x ∂((P i).map (X i))) l
          (𝓝 (∫ x, F x ∂(P'.map Z))) := by
        simpa only [ProbabilityMeasure.coe_mk] using
          (tendsto_iff_forall_lipschitz_integral_tendsto.mp hXZ.tendsto) F ⟨M, hF_bdd⟩ ⟨L, hF_lip⟩
      rw [Metric.tendsto_nhds]; intro ε hε
      let δ : ℝ := ε / (2 * (L : ℝ))
      have hδ_pos : 0 < δ := by positivity
      have h_le (i : ι) :
          |∫ x, F x ∂((P i).map (Y i)) - ∫ x, F x ∂(P'.map Z)| ≤
            ε / 2 + M * (P i).real {ω | δ ≤ dist (Y i ω) (X i ω)} +
              |∫ x, F x ∂((P i).map (X i)) - ∫ x, F x ∂(P'.map Z)| := by
        refine (abs_sub_le (∫ x, F x ∂((P i).map (Y i))) (∫ x, F x ∂((P i).map (X i)))
          (∫ x, F x ∂(P'.map Z))).trans (add_le_add ?_ le_rfl)
        have h_int {W : Ω i → E} (hW : AEMeasurable W (P i)) :
            Integrable (fun ω ↦ F (W ω)) (P i) :=
          Integrable.of_bound (hF_cont.measurable.comp_aemeasurable hW).aestronglyMeasurable
            (‖F x₀‖ + M) (ae_of_all _ fun ω ↦ by
              simp only [Real.norm_eq_abs]
              linarith [Real.dist_eq (F (W ω)) (F x₀) ▸ hF_bdd (W ω) x₀,
                abs_sub_abs_le_abs_sub (F (W ω)) (F x₀)])
        have h_int_diff : Integrable (fun ω ↦ |F (Y i ω) - F (X i ω)|) (P i) :=
          ((h_int (hY i)).sub (h_int (hX i))).norm
        have hS_meas : NullMeasurableSet {ω | dist (Y i ω) (X i ω) < δ} (P i) :=
          nullMeasurableSet_lt
            (continuous_dist.measurable.comp_aemeasurable ((hY i).prodMk (hX i)))
            aemeasurable_const
        rw [integral_map (hY i) hF_cont.aestronglyMeasurable,
          integral_map (hX i) hF_cont.aestronglyMeasurable,
          ← integral_sub (h_int (hY i)) (h_int (hX i)), ← Real.norm_eq_abs]
        calc
          ‖∫ ω, F (Y i ω) - F (X i ω) ∂(P i)‖
              ≤ ∫ ω, |F (Y i ω) - F (X i ω)| ∂(P i) := by
            simpa only [Real.norm_eq_abs] using
              norm_integral_le_integral_norm (fun ω ↦ F (Y i ω) - F (X i ω))
          _ = (∫ ω in {ω | dist (Y i ω) (X i ω) < δ}, |F (Y i ω) - F (X i ω)| ∂(P i)) +
                ∫ ω in {ω | δ ≤ dist (Y i ω) (X i ω)}, |F (Y i ω) - F (X i ω)| ∂(P i) := by
            rw [show {ω | δ ≤ dist (Y i ω) (X i ω)} = {ω | dist (Y i ω) (X i ω) < δ}ᶜ by
              ext ω; simp [not_lt]]
            exact (integral_add_compl₀ hS_meas h_int_diff).symm
          _ ≤ (∫ _ in {ω | dist (Y i ω) (X i ω) < δ}, (ε / 2) ∂(P i)) +
                ∫ _ in {ω | δ ≤ dist (Y i ω) (X i ω)}, M ∂(P i) :=
            add_le_add
              (setIntegral_mono_on₀ h_int_diff.integrableOn integrableOn_const hS_meas fun ω hω ↦
                (Real.dist_eq (F (Y i ω)) (F (X i ω)) ▸ hF_lip.dist_le_mul (Y i ω) (X i ω)).trans
                  ((mul_le_mul_of_nonneg_left (le_of_lt hω) hL_pos.le).trans_eq
                    (by dsimp [δ]; field_simp [hL_pos.ne'])))
              (setIntegral_mono h_int_diff.integrableOn integrableOn_const fun ω ↦ by
                simpa only [Real.dist_eq] using hF_bdd (Y i ω) (X i ω))
          _ = (ε / 2) * (P i).real {ω | dist (Y i ω) (X i ω) < δ} +
                M * (P i).real {ω | δ ≤ dist (Y i ω) (X i ω)} := by
            simp only [integral_const, MeasurableSet.univ, measureReal_restrict_apply,
              Set.univ_inter, smul_eq_mul]; ring
          _ ≤ ε / 2 + M * (P i).real {ω | δ ≤ dist (Y i ω) (X i ω)} := by
            nlinarith [measureReal_le_one (μ := P i) (s := {ω | dist (Y i ω) (X i ω) < δ})]
      have h_rem : Tendsto (fun i ↦ M * (P i).real {ω | δ ≤ dist (Y i ω) (X i ω)} +
          |∫ x, F x ∂((P i).map (X i)) - ∫ x, F x ∂(P'.map Z)|) l (𝓝 0) := by
        simpa using ((hdist δ hδ_pos).const_mul M).add
          (tendsto_iff_norm_sub_tendsto_zero.mp hXZ_int)
      filter_upwards [h_rem.eventually (gt_mem_nhds (half_pos hε))] with i hi
      simp only [ProbabilityMeasure.coe_mk, Real.dist_eq]; linarith [h_le i]

/-- **Metric Slutsky perturbation across varying probability spaces (`ℝ≥0∞` measure form)**:
counterpart of `MeasureTheory.tendstoInDistribution_of_tendsto_measure_dist_ge` phrased with
`ℝ≥0∞`-valued tail measures `(P i) {ω | ε ≤ dist (Y i ω) (X i ω)} → 0`. -/
theorem tendstoInDistribution_of_tendsto_measure_dist_ge'
    [PseudoMetricSpace E] [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [l.IsCountablyGenerated] (hXZ : TendstoInDistribution X l Z P P')
    (hY : ∀ i, AEMeasurable (Y i) (P i))
    (hdist : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun i ↦ (P i) {ω | ε ≤ dist (Y i ω) (X i ω)}) l (𝓝 0)) :
    TendstoInDistribution Y l Z P P' :=
  tendstoInDistribution_of_tendsto_measure_dist_ge hXZ hY fun ε hε ↦ by
    simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (hdist ε hε)

/-- **Joint pair Slutsky theorem across varying probability spaces**: if `X i → Z` in distribution
along `l` and `(P i).real {ω | ε ≤ dist (W i ω) c} → 0` for a constant `c : E'` and every `ε > 0`,
then `(X i, W i) → (Z, c)` in distribution along `l`. -/
theorem TendstoInDistribution.prodMk_of_tendsto_measure_dist_ge
    {E' : Type*} [PseudoMetricSpace E] [SecondCountableTopology E] [MeasurableSpace E]
    [BorelSpace E] [PseudoMetricSpace E'] [SecondCountableTopology E'] [MeasurableSpace E']
    [BorelSpace E'] [l.IsCountablyGenerated] {W : (i : ι) → Ω i → E'} {c : E'}
    (hXZ : TendstoInDistribution X l Z P P') (hW : ∀ i, AEMeasurable (W i) (P i))
    (hWc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ dist (W i ω) c}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ (X i ω, W i ω)) l (fun ω' ↦ (Z ω', c)) P P' := by
  refine tendstoInDistribution_of_tendsto_measure_dist_ge (X := fun i ω ↦ (X i ω, c))
    (hXZ.continuous_comp (g := fun x : E ↦ (x, c)) (by fun_prop))
    (fun i ↦ (hXZ.forall_aemeasurable i).prodMk (hW i)) fun ε hε ↦ (hWc ε hε).congr fun i ↦ ?_
  congr 1; ext ω; simp only [Set.mem_ofPred_eq]
  rw [Prod.dist_eq, dist_self, max_eq_right dist_nonneg]

/-- **Continuous joint Slutsky theorem across varying probability spaces**: if `X i → Z` in
distribution along `l`, `(P i).real {ω | ε ≤ dist (W i ω) c} → 0` for every `ε > 0`, and
`g : E × E' → F` is continuous, then `g (X i ω, W i ω) → g (Z ω', c)` in distribution along `l`. -/
theorem TendstoInDistribution.continuous_comp_prodMk_of_tendsto_measure_dist_ge
    {E' F : Type*} [PseudoMetricSpace E] [SecondCountableTopology E] [MeasurableSpace E]
    [BorelSpace E] [PseudoMetricSpace E'] [SecondCountableTopology E'] [MeasurableSpace E']
    [BorelSpace E'] [TopologicalSpace F] [MeasurableSpace F] [BorelSpace F]
    [l.IsCountablyGenerated] {W : (i : ι) → Ω i → E'} {c : E'} {g : E × E' → F}
    (hXZ : TendstoInDistribution X l Z P P') (hg : Continuous g)
    (hW : ∀ i, AEMeasurable (W i) (P i))
    (hWc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ dist (W i ω) c}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ g (X i ω, W i ω)) l (fun ω' ↦ g (Z ω', c)) P P' :=
  (hXZ.prodMk_of_tendsto_measure_dist_ge hW hWc).continuous_comp hg

/-- **Inverse-scale Slutsky theorem across varying probability spaces**: on a second-countable real
normed Borel space `E`, if `X i → Z` in distribution along `l`, each `s i : Ω i → ℝ` is `(P i)`-a.e.
measurable, and `(P i).real {ω | ε ≤ |s i ω - c|} → 0` for `c ≠ 0` and every `ε > 0`, then
`(s i ω)⁻¹ • X i ω → c⁻¹ • Z ω'` in distribution along `l`. -/
theorem TendstoInDistribution.inv_smul_of_tendsto_measure_abs_sub_ge
    [NormedAddCommGroup E] [NormedSpace ℝ E] [SecondCountableTopology E] [MeasurableSpace E]
    [BorelSpace E] [l.IsCountablyGenerated] {s : (i : ι) → Ω i → ℝ} {c : ℝ} (hc : c ≠ 0)
    (hXZ : TendstoInDistribution X l Z P P') (hs : ∀ i, AEMeasurable (s i) (P i))
    (hsc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ |s i ω - c|}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ (s i ω)⁻¹ • X i ω) l (fun ω' ↦ c⁻¹ • Z ω') P P' := by
  let ψ (y : ℝ) : ℝ := if 0 < c then (max (c / 2) y)⁻¹ else (min (c / 2) y)⁻¹
  have hψ_cont : Continuous ψ := by
    by_cases hc_pos : 0 < c
    · simp_rw [ψ, ite_eq_left hc_pos]
      exact (continuous_const.max continuous_id).inv₀ fun _ ↦
        (lt_of_lt_of_le (half_pos hc_pos) (le_max_left _ _)).ne'
    · simp_rw [ψ, ite_eq_right hc_pos]
      exact (continuous_const.min continuous_id).inv₀ fun _ ↦
        (lt_of_le_of_lt (min_le_left _ _)
          (div_neg_of_neg_of_pos (lt_of_le_of_ne (not_lt.mp hc_pos) hc) zero_lt_two)).ne
  have hψ_c : ψ c = c⁻¹ := by
    dsimp only [ψ]; split_ifs with hc_pos
    · rw [max_eq_right (by linarith)]
    · rw [min_eq_right (by linarith [lt_of_le_of_ne (not_lt.mp hc_pos) hc])]
  have hψ_eq {y : ℝ} (hy : |y - c| < |c| / 2) : ψ y = y⁻¹ := by
    dsimp only [ψ]; split_ifs with hc_pos
    · rw [abs_of_pos hc_pos] at hy; rw [max_eq_right (by linarith [(abs_lt.mp hy).1])]
    · rw [abs_of_neg (lt_of_le_of_ne (not_lt.mp hc_pos) hc)] at hy
      rw [min_eq_right (by linarith [(abs_lt.mp hy).2])]
  have h_clamped : TendstoInDistribution (fun i ω ↦ ψ (s i ω) • X i ω) l
      (fun ω' ↦ c⁻¹ • Z ω') P P' := by
    simpa only [hψ_c] using hXZ.continuous_comp_prodMk_of_tendsto_measure_dist_ge (c := c)
      (g := fun p : E × ℝ ↦ ψ p.2 • p.1) ((hψ_cont.comp continuous_snd).smul continuous_fst) hs
      fun ε hε ↦ by simpa only [Real.dist_eq] using hsc ε hε
  refine tendstoInDistribution_of_tendsto_measure_dist_ge h_clamped
    (fun i ↦ (hs i).inv.smul (hXZ.forall_aemeasurable i)) fun ε hε ↦
      squeeze_zero (fun _ ↦ measureReal_nonneg) (fun i ↦ measureReal_mono fun ω hω ↦ ?_)
        (hsc (|c| / 2) (half_pos (abs_pos.mpr hc)))
  simp only [Set.mem_ofPred_eq] at hω ⊢; by_contra! hlt
  rw [hψ_eq hlt, dist_self] at hω; exact not_le_of_gt hε hω

/-- **Scalar ratio Slutsky theorem across varying probability spaces**: if real random variables
`X i → Z` in distribution along `l` and `(P i).real {ω | ε ≤ |s i ω - c|} → 0` for `c ≠ 0` and every
`ε > 0`, then `X i ω / s i ω → Z ω' / c` in distribution along `l`. -/
theorem TendstoInDistribution.div_of_tendsto_measure_abs_sub_ge
    {X s : (i : ι) → Ω i → ℝ} {Z : Ω' → ℝ} {c : ℝ} [l.IsCountablyGenerated] (hc : c ≠ 0)
    (hXZ : TendstoInDistribution X l Z P P') (hs : ∀ i, AEMeasurable (s i) (P i))
    (hsc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ |s i ω - c|}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ X i ω / s i ω) l (fun ω' ↦ Z ω' / c) P P' := by
  simpa only [smul_eq_mul, inv_mul_eq_div] using
    hXZ.inv_smul_of_tendsto_measure_abs_sub_ge hc hs hsc

end VaryingSpaceSlutsky

end MeasureTheory

namespace ProbabilityTheory

/-- **Studentized Gaussian scale-ratio convergence**: if `X i → Z` in distribution along a countably
generated filter `l` where `Z` has centered Gaussian law `gaussianReal 0 ⟨c ^ 2, sq_nonneg c⟩` with
`c > 0`, `(P i).real {ω | ε ≤ |s i ω - c|} → 0` for every `ε > 0`, and `W` has standard normal law
`gaussianReal 0 1`, then `X i ω / s i ω → W` in distribution along `l`. -/
theorem tendstoInDistribution_div_gaussianReal_std
    {ι Ω' Ω'' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
    {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    [MeasurableSpace Ω''] {P'' : Measure Ω''} [IsProbabilityMeasure P'']
    {X s : (i : ι) → Ω i → ℝ} {Z : Ω' → ℝ} {W : Ω'' → ℝ} {l : Filter ι} [l.IsCountablyGenerated]
    {c : ℝ} (hc : 0 < c) (hXZ : TendstoInDistribution X l Z P P')
    (hZ : HasLaw Z (gaussianReal 0 ⟨c ^ 2, sq_nonneg c⟩) P')
    (hW : HasLaw W (gaussianReal 0 1) P'') (hs : ∀ i, AEMeasurable (s i) (P i))
    (hsc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ |s i ω - c|}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ X i ω / s i ω) l W P P'' := by
  have hdiv := hXZ.div_of_tendsto_measure_abs_sub_ge hc.ne' hs hsc
  have hZc_law : HasLaw (fun ω' ↦ Z ω' / c) (gaussianReal 0 1) P' := by
    have hv0 : (⟨c ^ 2, sq_nonneg c⟩ : ℝ≥0) = NNReal.mk (c ^ 2) (sq_nonneg c) := by ext; rfl
    have hv1 : NNReal.mk (c ^ 2) (sq_nonneg c) ≠ 0 := NNReal.coe_ne_zero.mp (sq_pos_of_pos hc).ne'
    exact congrArg₂ gaussianReal (zero_div c) (div_self hv1) ▸ gaussianReal_div_const (hv0 ▸ hZ) c
  refine ⟨hdiv.forall_aemeasurable, hW.aemeasurable, ?_⟩
  have hlim_eq : (⟨P'.map (fun ω' ↦ Z ω' / c), inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨P''.map W, inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective (hZc_law.map_eq.trans hW.map_eq.symm)
  exact hlim_eq ▸ hdiv.tendsto

/-- Active non-vacuity witness on `ℝ` equipped with `gaussianReal 0 1`: there exist sequences
`X s : ℕ → ℝ → ℝ`, a limit variable `Z : ℝ → ℝ`, and `c > 0` satisfying every hypothesis of
`ProbabilityTheory.tendstoInDistribution_div_gaussianReal_std` with genuinely varying scales
`s n ω ≠ c`, such that `X n ω / s n ω` converges in distribution to `gaussianReal 0 1`. -/
theorem exists_tendstoInDistribution_div_gaussianReal_std_witness :
    Nontrivial ℝ ∧
      ∃ (X s : ℕ → ℝ → ℝ) (Z : ℝ → ℝ) (c : ℝ),
        0 < c ∧ (∀ n ω, s n ω ≠ c) ∧
        TendstoInDistribution X atTop Z (fun _ ↦ gaussianReal 0 1) (gaussianReal 0 1) ∧
        HasLaw Z (gaussianReal 0 ⟨c ^ 2, sq_nonneg c⟩) (gaussianReal 0 1) ∧
        (∀ n, AEMeasurable (s n) (gaussianReal 0 1)) ∧
        (∀ ε > 0, Tendsto (fun n ↦ (gaussianReal 0 1).real {ω | ε ≤ |s n ω - c|}) atTop (𝓝 0)) ∧
        TendstoInDistribution (fun n ω ↦ X n ω / s n ω) atTop (id : ℝ → ℝ)
          (fun _ ↦ gaussianReal 0 1) (gaussianReal 0 1) := by
  let Z : ℝ → ℝ := fun ω ↦ 2 * ω
  let X : ℕ → ℝ → ℝ := fun _ ↦ Z
  let s : ℕ → ℝ → ℝ := fun n _ ↦ 2 + 1 / ((n : ℝ) + 1)
  have hZ_law : HasLaw Z (gaussianReal 0 ⟨(2 : ℝ) ^ 2, sq_nonneg 2⟩) (gaussianReal 0 1) := by
    have h := gaussianReal_const_mul (HasLaw.id (μ := gaussianReal 0 1)) 2
    have hv : NNReal.mk ((2 : ℝ) ^ 2) (sq_nonneg 2) * 1 = ⟨(2 : ℝ) ^ 2, sq_nonneg 2⟩ := by
      ext; simp; rfl
    rwa [mul_zero, hv] at h
  have hXZ : TendstoInDistribution X atTop Z (fun _ ↦ gaussianReal 0 1) (gaussianReal 0 1) :=
    ⟨fun _ ↦ hZ_law.aemeasurable, hZ_law.aemeasurable, tendsto_const_nhds⟩
  have hs_aem : ∀ n, AEMeasurable (s n) (gaussianReal 0 1) := fun _ ↦ aemeasurable_const
  have hs_lim : Tendsto (fun n : ℕ ↦ (2 : ℝ) + 1 / ((n : ℝ) + 1)) atTop (𝓝 2) := by
    simpa only [add_zero] using
      (tendsto_const_nhds (x := (2 : ℝ))).add tendsto_one_div_add_atTop_nhds_zero_nat
  have hsc (ε : ℝ) (hε : 0 < ε) :
      Tendsto (fun n ↦ (gaussianReal 0 1).real {ω : ℝ | ε ≤ |s n ω - 2|}) atTop (𝓝 0) := by
    simp_rw [← Real.dist_eq]
    exact tendsto_measureReal_dist_ge_of_eventually_lt <|
      (hs_lim.eventually (Metric.ball_mem_nhds 2 hε)).mono fun _ hn _ ↦ hn
  have hs_ne (n : ℕ) (ω : ℝ) : s n ω ≠ 2 := by
    dsimp [s]; linarith [one_div_pos.mpr (by positivity : (0 : ℝ) < (n : ℝ) + 1)]
  exact ⟨inferInstance, X, s, Z, 2, zero_lt_two, hs_ne, hXZ, hZ_law, hs_aem, hsc,
    tendstoInDistribution_div_gaussianReal_std zero_lt_two hXZ hZ_law HasLaw.id hs_aem hsc⟩

end ProbabilityTheory

/-! ### Anscombe's Random-Index Convergence and Stopped i.i.d. Central Limit Theorem -/

namespace MeasureTheory

/-- If each `Y j : Ω → E` (`j : ℕ`) and the random index `σ : Ω → ℕ` are `P`-almost everywhere
measurable, then the stopped observable `ω ↦ Y (σ ω) ω` is `P`-almost everywhere measurable. -/
theorem aemeasurable_eval_randomIndex {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [MeasurableSpace E] {Y : ℕ → Ω → E} {σ : Ω → ℕ}
    (hY : ∀ j, AEMeasurable (Y j) P) (hσ : AEMeasurable σ P) :
    AEMeasurable (fun ω ↦ Y (σ ω) ω) P := by
  let Y' : ℕ → Ω → E := fun j ↦ (hY j).mk (Y j)
  let σ' : Ω → ℕ := hσ.mk σ
  refine ⟨fun ω ↦ Y' (σ' ω) ω, fun U hU ↦ ?_, ?_⟩
  · rw [show (fun ω ↦ Y' (σ' ω) ω) ⁻¹' U = ⋃ m : ℕ, σ' ⁻¹' {m} ∩ Y' m ⁻¹' U by
      ext ω; simp only [mem_preimage, mem_iUnion, mem_inter_iff, mem_singleton_iff]
      exact ⟨fun h ↦ ⟨σ' ω, rfl, h⟩, fun ⟨m, hm, hY'⟩ ↦ hm.symm ▸ hY'⟩]
    exact MeasurableSet.iUnion fun m ↦
      (hσ.measurable_mk (measurableSet_singleton m)).inter ((hY m).measurable_mk hU)
  · filter_upwards [ae_all_iff.mpr fun j ↦ (hY j).ae_eq_mk, hσ.ae_eq_mk] with ω hY_eq hσ_eq
    rw [hσ_eq, hY_eq (σ' ω)]

/-- **Anscombe's metric perturbation in probability**: if for every `ε > 0` and `η > 0` there exist
`δ > 0` and `N : ℕ` such that for all `n ≥ N`, both `P.real {|τ n - k n| > δ * k n} ≤ η` and
`P.real {∃ j, |j - k n| ≤ δ * k n ∧ ε ≤ dist (Y j ω) (Y (k n) ω)} ≤ η`, then
`dist (Y (τ n ω) ω) (Y (k n) ω) → 0` in `P`-measure as `n → ∞`. -/
theorem tendstoInMeasure_dist_comp_randomIndex {Ω E : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] [PseudoMetricSpace E]
    {Y : ℕ → Ω → E} {k : ℕ → ℕ} {τ : ℕ → Ω → ℕ}
    (hanscombe : ∀ ε > 0, ∀ η > 0, ∃ δ > (0 : ℝ), ∃ N : ℕ, ∀ n ≥ N,
      P.real {ω | δ * (k n : ℝ) < |(τ n ω : ℝ) - (k n : ℝ)|} ≤ η ∧
        P.real {ω | ∃ j : ℕ, |(j : ℝ) - (k n : ℝ)| ≤ δ * (k n : ℝ) ∧
          ε ≤ dist (Y j ω) (Y (k n) ω)} ≤ η) :
    TendstoInMeasure P (fun n ω ↦ dist (Y (τ n ω) ω) (Y (k n) ω)) atTop 0 := by
  rw [tendstoInMeasure_iff_dist]; intro ε hε
  have hreal : Tendsto (fun n ↦ P.real {ω | ε ≤ dist (Y (τ n ω) ω) (Y (k n) ω)}) atTop (𝓝 0) := by
    rw [Metric.tendsto_nhds]; intro η hη
    obtain ⟨δ, _, N, hN⟩ := hanscombe ε hε (η / 3) (by positivity)
    filter_upwards [eventually_ge_atTop N] with n hn
    obtain ⟨h1, h2⟩ := hN n hn
    have hsub : {ω | ε ≤ dist (Y (τ n ω) ω) (Y (k n) ω)} ⊆
        {ω | δ * (k n : ℝ) < |(τ n ω : ℝ) - (k n : ℝ)|} ∪
          {ω | ∃ j : ℕ, |(j : ℝ) - (k n : ℝ)| ≤ δ * (k n : ℝ) ∧
            ε ≤ dist (Y j ω) (Y (k n) ω)} := fun ω hω ↦
      (lt_or_ge (δ * (k n : ℝ)) |(τ n ω : ℝ) - (k n : ℝ)|).imp id fun hle ↦ ⟨τ n ω, hle, hω⟩
    have hle : P.real {ω | ε ≤ dist (Y (τ n ω) ω) (Y (k n) ω)} ≤ 2 * (η / 3) :=
      (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans (by linarith))
    rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]; linarith
  refine (by simpa only [ENNReal.ofReal_zero] using ENNReal.tendsto_ofReal hreal :
      Tendsto (fun n ↦ ENNReal.ofReal (P.real {ω | ε ≤ dist (Y (τ n ω) ω) (Y (k n) ω)}))
        atTop (𝓝 0)).congr fun n ↦ ?_
  rw [MeasureTheory.ofReal_measureReal]; congr 1; ext ω; simp [abs_of_nonneg dist_nonneg]

/-- **Anscombe's random-index convergence theorem**: on a second-countable pseudometric space `E`
with measurable open sets, if `Y (k n) → Z` in distribution as `n → ∞`, each `Y j` and `τ n` is
`P`-a.e. measurable, and the Anscombe index-tightness and local-oscillation conditions hold, then
`ω ↦ Y (τ n ω) ω` converges in distribution to `Z` as `n → ∞`. -/
theorem tendstoInDistribution_comp_randomIndex {Ω Ω' E : Type*} [MeasurableSpace Ω]
    [MeasurableSpace Ω'] {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] [PseudoMetricSpace E] [SecondCountableTopology E]
    [MeasurableSpace E] [OpensMeasurableSpace E] {Y : ℕ → Ω → E} {Z : Ω' → E}
    {k : ℕ → ℕ} {τ : ℕ → Ω → ℕ}
    (hYZ : TendstoInDistribution (fun n ω ↦ Y (k n) ω) atTop Z (fun _ ↦ P) P')
    (hY : ∀ j, AEMeasurable (Y j) P) (hτ : ∀ n, AEMeasurable (τ n) P)
    (hanscombe : ∀ ε > 0, ∀ η > 0, ∃ δ > (0 : ℝ), ∃ N : ℕ, ∀ n ≥ N,
      P.real {ω | δ * (k n : ℝ) < |(τ n ω : ℝ) - (k n : ℝ)|} ≤ η ∧
        P.real {ω | ∃ j : ℕ, |(j : ℝ) - (k n : ℝ)| ≤ δ * (k n : ℝ) ∧
          ε ≤ dist (Y j ω) (Y (k n) ω)} ≤ η) :
    TendstoInDistribution (fun n ω ↦ Y (τ n ω) ω) atTop Z (fun _ ↦ P) P' :=
  tendstoInDistribution_of_tendsto_measure_dist_ge' hYZ
    (fun n ↦ aemeasurable_eval_randomIndex hY (hτ n)) fun ε hε ↦
      ((tendstoInMeasure_iff_dist.mp (tendstoInMeasure_dist_comp_randomIndex hanscombe)) ε hε).congr
        fun _ ↦ by congr 1; ext ω; simp [abs_of_nonneg dist_nonneg]

end MeasureTheory

namespace ProbabilityTheory

private lemma measureReal_exists_le_abs_sum_range_le {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ξ : ℕ → Ω → ℝ} (hind : iIndepFun ξ P)
    (hLp : ∀ k, MemLp (ξ k) 2 P) (hmean : ∀ k, ∫ ω, ξ k ω ∂P = 0) (N : ℕ) {ε : ℝ} (hε : 0 < ε) :
    P.real {ω : Ω | ∃ k ≤ N, ε ≤ |∑ i ∈ Finset.range k, ξ i ω|} ≤
      ε⁻¹ ^ 2 * ∑ k ∈ Finset.range N, ∫ ω, (ξ k ω) ^ 2 ∂P := by
  let v₀ : EuclideanSpace ℝ (Fin 1) := WithLp.toLp 2 (fun _ : Fin 1 ↦ (1 : ℝ))
  have hv₀ : ‖v₀‖ = 1 := by rw [EuclideanSpace.norm_eq]; simp [v₀]
  let e : ℝ →L[ℝ] EuclideanSpace ℝ (Fin 1) := (ContinuousLinearMap.id ℝ ℝ).smulRight v₀
  have he_norm (x : ℝ) : ‖e x‖ = |x| := by simp [e, norm_smul, hv₀, Real.norm_eq_abs]
  have hmean_e (k : ℕ) : ∫ ω, e (ξ k ω) ∂P = 0 := by
    rw [e.integral_comp_comm ((hLp k).integrable one_le_two), hmean k, map_zero]
  have hkol := measureReal_exists_le_norm_sum_range_le
    (hind.comp (fun _ ↦ e) (fun _ ↦ e.measurable)) (fun k ↦ e.comp_memLp' (hLp k)) hmean_e N hε
  have hset : {ω : Ω | ∃ k ≤ N, ε ≤ |∑ i ∈ Finset.range k, ξ i ω|} =
      {ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, e (ξ i ω)‖} := by
    ext ω; simp only [Set.mem_ofPred_eq, ← map_sum e, he_norm]
  have hsum : (∑ k ∈ Finset.range N, ∫ ω, ‖e (ξ k ω)‖ ^ 2 ∂P) =
      ∑ k ∈ Finset.range N, ∫ ω, (ξ k ω) ^ 2 ∂P :=
    Finset.sum_congr rfl fun k _ ↦ integral_congr_ae (Eventually.of_forall fun ω ↦ by
      dsimp only; rw [he_norm, sq_abs])
  rwa [hset, ← hsum]

private lemma tendsto_natFloor_div_self {b : ℕ → ℝ} (hb : Tendsto b atTop atTop) :
    Tendsto (fun n ↦ (⌊b n⌋₊ : ℝ) / b n) atTop (𝓝 1) := by
  rw [Metric.tendsto_nhds]; intro ε hε
  obtain ⟨M, hM⟩ := exists_nat_gt (max 1 (1 / ε))
  have hM1 : (1 : ℝ) < M := (le_max_left 1 (1 / ε)).trans_lt hM
  have hMε : 1 / ε < M := (le_max_right 1 (1 / ε)).trans_lt hM
  filter_upwards [hb.eventually (eventually_ge_atTop (M : ℝ))] with n hn
  have hb_pos : 0 < b n := lt_of_lt_of_le (by positivity) hn
  have h1 : (⌊b n⌋₊ : ℝ) / b n ≤ 1 := (div_le_one hb_pos).mpr (Nat.floor_le hb_pos.le)
  have h2 : 1 - 1 / b n < (⌊b n⌋₊ : ℝ) / b n := by
    rw [sub_div' hb_pos.ne', one_mul]
    exact div_lt_div_of_pos_right (by linarith [Nat.lt_floor_add_one (b n)]) hb_pos
  have hinv : 1 / b n < ε :=
    (div_lt_iff₀ hb_pos).mpr (by linarith [(div_lt_iff₀ hε).mp (hMε.trans_le hn)])
  rw [Real.dist_eq, abs_sub_lt_iff]; exact ⟨by linarith, by linarith⟩

private lemma tendsto_measureReal_stopped_sum_natFloor_diff
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ξ : ℕ → Ω → ℝ} {a : ℕ → ℝ} {τ : ℕ → Ω → ℕ} {θ v : ℝ}
    (hind_ξ : iIndepFun ξ P) (hLp_ξ : ∀ j, MemLp (ξ j) 2 P)
    (hmean_ξ : ∀ j, ∫ ω, ξ j ω ∂P = 0) (hsq_ξ : ∀ j, ∫ ω, (ξ j ω) ^ 2 ∂P = v)
    (hv_nn : 0 ≤ v) (ha : Tendsto a atTop atTop) (hθ : 0 < θ)
    (hτa : TendstoInMeasure P (fun n ω ↦ (τ n ω : ℝ) / a n) atTop (fun _ ↦ θ))
    {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P.real {ω | ε ≤ dist
      ((√(⌊θ * a n⌋₊ : ℝ))⁻¹ * ∑ j ∈ Finset.range (τ n ω), ξ j ω)
      ((√(⌊θ * a n⌋₊ : ℝ))⁻¹ * ∑ j ∈ Finset.range ⌊θ * a n⌋₊, ξ j ω)}) atTop (𝓝 0) := by
  let S : ℕ → Ω → ℝ := fun m ω ↦ ∑ j ∈ Finset.range m, ξ j ω
  let b : ℕ → ℝ := fun n ↦ θ * a n
  have hb : Tendsto b atTop atTop := Tendsto.const_mul_atTop hθ ha
  let k : ℕ → ℕ := fun n ↦ ⌊b n⌋₊
  rw [Metric.tendsto_nhds]; intro η hη
  let δ : ℝ := min (1 / 4) (η * ε ^ 2 / (24 * (v + 1)))
  have hδ_pos : 0 < δ := lt_min (by norm_num) (by positivity)
  have hδ_le_q : δ ≤ 1 / 4 := min_le_left _ _
  have hδv_le : 8 * δ * v / ε ^ 2 ≤ η / 3 := by
    have h2 : 8 * δ * v ≤ 8 * (η * ε ^ 2 / (24 * (v + 1))) * (v + 1) := by
      nlinarith [min_le_right (1 / 4 : ℝ) (η * ε ^ 2 / (24 * (v + 1)))]
    have h3 : 8 * (η * ε ^ 2 / (24 * (v + 1))) * (v + 1) = η * ε ^ 2 / 3 := by
      field_simp [show v + 1 ≠ 0 by linarith]; ring
    rw [div_le_iff₀ (sq_pos_of_pos hε)]; linarith
  have hτ_prob : Tendsto (fun n ↦ P.real {ω | δ * θ / 4 ≤ |(τ n ω : ℝ) / a n - θ|})
      atTop (𝓝 0) := by
    simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero, Real.dist_eq] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp
        ((tendstoInMeasure_iff_dist.mp hτa) (δ * θ / 4) (by positivity))
  obtain ⟨M₀, hM₀⟩ := exists_nat_gt (max 2 (2 / δ))
  filter_upwards [hb.eventually (eventually_ge_atTop ((M₀ : ℝ) + 1)),
    hτ_prob.eventually (gt_mem_nhds (by positivity : 0 < η / 3))] with n hbn hτ_small
  have hkn_ge_M₀ : M₀ ≤ k n := Nat.le_floor (by linarith : (M₀ : ℝ) ≤ b n)
  have hM₀_ge2 : (2 : ℝ) ≤ M₀ := (le_max_left 2 (2 / δ)).trans hM₀.le
  have hknR_ge : (M₀ : ℝ) ≤ (k n : ℝ) := by exact_mod_cast hkn_ge_M₀
  have hkn_pos : 0 < (k n : ℝ) := by linarith
  have hsqrt_pos : 0 < √(k n : ℝ) := Real.sqrt_pos.mpr hkn_pos
  have hkn_gt_δ : 2 / δ < (k n : ℝ) := ((le_max_right 2 (2 / δ)).trans_lt hM₀).trans_le hknR_ge
  have han_pos : 0 < a n := (mul_pos_iff_of_pos_left hθ).mp (by linarith : 0 < b n)
  let r : ℕ := ⌊δ * (k n : ℝ)⌋₊
  have hr_le_kn : r ≤ k n :=
    Nat.cast_le (α := ℝ).mp ((Nat.floor_le (by positivity)).trans (by nlinarith))
  let m₀ : ℕ := k n - r
  have h_event_sub :
      {ω | ε ≤ dist ((√(k n : ℝ))⁻¹ * S (τ n ω) ω) ((√(k n : ℝ))⁻¹ * S (k n) ω)} ⊆
        {ω | δ * θ / 4 ≤ |(τ n ω : ℝ) / a n - θ|} ∪
          {ω | ∃ u ≤ 2 * r, (ε / 2) * √(k n : ℝ) ≤ |∑ i ∈ Finset.range u, ξ (m₀ + i) ω|} := by
    intro ω hω
    simp only [Set.mem_ofPred_eq, Set.mem_union, Real.dist_eq, ← mul_sub, abs_mul,
      abs_inv, abs_of_pos hsqrt_pos] at hω ⊢
    have hS_ge : ε * √(k n : ℝ) ≤ |S (τ n ω) ω - S (k n) ω| :=
      by linarith [(le_inv_mul_iff₀ hsqrt_pos).mp hω]
    rcases lt_or_ge (δ * (k n : ℝ)) |(τ n ω : ℝ) - (k n : ℝ)| with h_idx_far | h_idx_near
    · refine Or.inl (by_contra fun h_close ↦ ?_)
      have h_close' : |(τ n ω : ℝ) / a n - θ| < δ * θ / 4 := lt_of_not_ge h_close
      have hdiff_id : (τ n ω : ℝ) - (k n : ℝ) =
          a n * ((τ n ω : ℝ) / a n - θ) + (b n - (k n : ℝ)) := by
        dsimp [b]; field_simp [han_pos.ne']; ring
      have hfl_diff : |b n - (k n : ℝ)| ≤ 1 := by
        rw [abs_of_nonneg (sub_nonneg.mpr (Nat.floor_le (by positivity)))]
        linarith [Nat.lt_floor_add_one (b n)]
      have han_le : a n ≤ (2 / θ) * (k n : ℝ) := by
        rw [div_mul_eq_mul_div, le_div_iff₀ hθ]
        linarith [Nat.lt_floor_add_one (b n), show a n * θ = b n by dsimp [b]; ring]
      have h1_lt : 1 < (δ / 2) * (k n : ℝ) := by linarith [(div_lt_iff₀ hδ_pos).mp hkn_gt_δ]
      have htri : |(τ n ω : ℝ) - (k n : ℝ)| ≤
          a n * |(τ n ω : ℝ) / a n - θ| + |b n - (k n : ℝ)| :=
        hdiff_id ▸ (abs_add_le _ _).trans (by rw [abs_mul, abs_of_pos han_pos])
      have hmul1 : a n * |(τ n ω : ℝ) / a n - θ| ≤ ((2 / θ) * (k n : ℝ)) * (δ * θ / 4) :=
        mul_le_mul han_le h_close'.le (abs_nonneg _) (by positivity)
      linarith [show ((2 / θ) * (k n : ℝ)) * (δ * θ / 4) = (δ / 2) * (k n : ℝ) by
        field_simp [hθ.ne']; ring]
    · refine Or.inr ?_
      let j : ℕ := τ n ω
      have hj_bounds : m₀ ≤ j ∧ j ≤ m₀ + 2 * r := by
        rcases lt_or_ge j (k n) with hlt | hge
        · have hsub_le : k n - j ≤ r := Nat.le_floor <| (Nat.cast_sub hlt.le).trans_le <|
            (le_abs_self _).trans (abs_sub_comm (j : ℝ) (k n : ℝ) ▸ h_idx_near)
          exact ⟨by omega, by omega⟩
        · have hsub_le : j - k n ≤ r := Nat.le_floor <|
            (Nat.cast_sub hge).trans_le ((le_abs_self _).trans h_idx_near)
          exact ⟨by omega, by omega⟩
      have hSj : S j ω - S m₀ ω = ∑ i ∈ Finset.range (j - m₀), ξ (m₀ + i) ω := by
        have hadd := Finset.sum_range_add (fun i ↦ ξ i ω) m₀ (j - m₀)
        rw [Nat.add_sub_of_le hj_bounds.1] at hadd; dsimp [S]; linarith
      have hSk : S (k n) ω - S m₀ ω = ∑ i ∈ Finset.range r, ξ (m₀ + i) ω := by
        have hadd := Finset.sum_range_add (fun i ↦ ξ i ω) m₀ r
        rw [show m₀ + r = k n by omega] at hadd; dsimp [S]; linarith
      have htri : |S j ω - S (k n) ω| ≤
          |∑ i ∈ Finset.range (j - m₀), ξ (m₀ + i) ω| + |∑ i ∈ Finset.range r, ξ (m₀ + i) ω| := by
        rw [← hSj, ← hSk, show S j ω - S (k n) ω = (S j ω - S m₀ ω) - (S (k n) ω - S m₀ ω) by ring]
        exact abs_sub _ _
      by_contra! hall; linarith [hall (j - m₀) (by omega), hall r (by omega)]
  have hkol_bound : P.real
      {ω | ∃ u ≤ 2 * r, (ε / 2) * √(k n : ℝ) ≤ |∑ i ∈ Finset.range u, ξ (m₀ + i) ω|} ≤ η / 3 := by
    refine (measureReal_exists_le_abs_sum_range_le (ξ := fun i ↦ ξ (m₀ + i))
      (hind_ξ.precomp (add_right_injective m₀)) (fun i ↦ hLp_ξ (m₀ + i))
      (fun i ↦ hmean_ξ (m₀ + i)) (2 * r) (ε := (ε / 2) * √(k n : ℝ)) (by positivity)).trans ?_
    simp_rw [hsq_ξ, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    have hr_le : (r : ℝ) ≤ δ * (k n : ℝ) := Nat.floor_le (by positivity)
    rw [inv_pow, mul_pow, Real.sq_sqrt hkn_pos.le, Nat.cast_mul, Nat.cast_ofNat]
    refine ((mul_le_mul_of_nonneg_left
      (show 2 * (r : ℝ) * v ≤ 2 * (δ * (k n : ℝ)) * v by nlinarith)
      (by positivity)).trans_eq ?_).trans hδv_le
    field_simp [hε.ne', hkn_pos.ne']; ring
  have htot : P.real
      {ω | ε ≤ dist ((√(k n : ℝ))⁻¹ * S (τ n ω) ω) ((√(k n : ℝ))⁻¹ * S (k n) ω)} ≤
        η / 3 + η / 3 :=
    (measureReal_mono h_event_sub).trans
      ((measureReal_union_le _ _).trans (add_le_add (le_of_lt hτ_small) hkol_bound))
  rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]; exact htot.trans_lt (by linarith)

/-- **Anscombe's stopped i.i.d. central limit theorem (deterministic scale)**: for mutually
independent, identically distributed `L²(P)` real random variables `X : ℕ → Ω → ℝ`, deterministic
scales `a n → +∞`, `θ > 0`, and `P`-a.e. measurable random indices `τ n : Ω → ℕ` satisfying
`τ n / a n → θ` in `P`-measure (with no assumption `Var[X 0; P] > 0` and no independence between
`τ` and `X`), `(√(θ * a n))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0])` converges in
distribution to any `Z` with law `gaussianReal 0 Var[X 0; P].toNNReal`. -/
theorem tendstoInDistribution_inv_sqrt_mul_stopped_sum_sub
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → ℝ} {Z : Ω' → ℝ} {a : ℕ → ℝ} {τ : ℕ → Ω → ℕ} {θ : ℝ}
    (hZ : HasLaw Z (gaussianReal 0 Var[X 0; P].toNNReal) P')
    (hX : MemLp (X 0) 2 P) (hindep : iIndepFun X P)
    (hident : ∀ j, IdentDistrib (X j) (X 0) P P) (ha : Tendsto a atTop atTop) (hθ : 0 < θ)
    (hτ : ∀ n, AEMeasurable (τ n) P)
    (hτa : TendstoInMeasure P (fun n ω ↦ (τ n ω : ℝ) / a n) atTop (fun _ ↦ θ)) :
    TendstoInDistribution
      (fun n ω ↦ (√(θ * a n))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0]))
      atTop Z (fun _ ↦ P) P' := by
  let μ : ℝ := P[X 0]
  let v : ℝ := Var[X 0; P]
  let ξ : ℕ → Ω → ℝ := fun j ω ↦ X j ω - μ
  have hind_ξ : iIndepFun ξ P := hindep.comp (fun _ x ↦ x - μ) (fun _ ↦ measurable_sub_const μ)
  have hident_ξ (j : ℕ) : IdentDistrib (ξ j) (ξ 0) P P :=
    (hident j).comp (measurable_sub_const μ)
  have hLp_ξ (j : ℕ) : MemLp (ξ j) 2 P := (hident_ξ j).memLp_iff.mpr (hX.sub (memLp_const μ))
  have hmean_ξ (j : ℕ) : ∫ ω, ξ j ω ∂P = 0 := by
    rw [(hident_ξ j).integral_eq]; dsimp [ξ, μ]
    rw [integral_sub (hX.integrable one_le_two) (integrable_const _), integral_const, probReal_univ,
      one_smul, sub_self]
  have hsq_ξ (j : ℕ) : ∫ ω, (ξ j ω) ^ 2 ∂P = v := by
    have hid : ∫ ω, (ξ j ω) ^ 2 ∂P = ∫ ω, (ξ 0 ω) ^ 2 ∂P := by
      simpa only [Function.comp_apply] using
        ((hident_ξ j).comp (u := fun x : ℝ ↦ x ^ 2) (by fun_prop)).integral_eq
    exact hid.trans (variance_eq_integral hX.aemeasurable).symm
  let S : ℕ → Ω → ℝ := fun m ω ↦ ∑ j ∈ Finset.range m, ξ j ω
  have hS_stop_aem (n : ℕ) : AEMeasurable (fun ω ↦ S (τ n ω) ω) P :=
    aemeasurable_eval_randomIndex
      (fun _ ↦ Finset.aemeasurable_fun_sum _ fun j _ ↦ (hLp_ξ j).aemeasurable) (hτ n)
  let b : ℕ → ℝ := fun n ↦ θ * a n
  have hb : Tendsto b atTop atTop := Tendsto.const_mul_atTop hθ ha
  let k : ℕ → ℕ := fun n ↦ ⌊b n⌋₊
  have hclt : TendstoInDistribution (fun (m : ℕ) ω ↦ (√(m : ℝ))⁻¹ * S m ω) atTop Z
      (fun _ ↦ P) P' := by
    have heq (m : ℕ) (ω : Ω) :
        (√(m : ℝ))⁻¹ * S m ω = (√(m : ℝ))⁻¹ * (∑ j ∈ Finset.range m, X j ω - m * P[X 0]) := by
      dsimp [S, ξ, μ]
      rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    simpa only [heq] using tendstoInDistribution_inv_sqrt_mul_sum_sub hZ hX hindep hident
  have hclt_k : TendstoInDistribution (fun n ω ↦ (√(k n : ℝ))⁻¹ * S (k n) ω) atTop Z
      (fun _ ↦ P) P' :=
    ⟨fun n ↦ hclt.forall_aemeasurable (k n), hclt.aemeasurable_limit,
      hclt.tendsto.comp (tendsto_nat_floor_atTop.comp hb)⟩
  have hstopped_k : TendstoInDistribution (fun n ω ↦ (√(k n : ℝ))⁻¹ * S (τ n ω) ω) atTop Z
      (fun _ ↦ P) P' :=
    tendstoInDistribution_of_tendsto_measure_dist_ge hclt_k
      (fun n ↦ (hS_stop_aem n).const_mul _) fun _ hε ↦
        tendsto_measureReal_stopped_sum_natFloor_diff hind_ξ hLp_ξ hmean_ξ hsq_ξ
          (variance_nonneg (X 0) P) ha hθ hτa hε
  let w : ℕ → ℝ := fun n ↦ √((k n : ℝ) / b n)
  have hw_lim : Tendsto w atTop (𝓝 1) := by
    simpa only [Function.comp_def, Real.sqrt_one] using
      (Real.continuous_sqrt.tendsto 1).comp (tendsto_natFloor_div_self hb)
  have hscaled : TendstoInDistribution
      (fun n ω ↦ w n * ((√(k n : ℝ))⁻¹ * S (τ n ω) ω)) atTop Z (fun _ ↦ P) P' := by
    simpa only [one_mul] using hstopped_k.continuous_comp_prodMk_of_tendsto_measure_dist_ge
      (W := fun n (_ : Ω) ↦ w n) (c := (1 : ℝ)) (g := fun p : ℝ × ℝ ↦ p.2 * p.1)
      (continuous_snd.mul continuous_fst) (fun _ ↦ aemeasurable_const) fun ε hε ↦
        tendsto_measureReal_dist_ge_of_eventually_lt <|
          (hw_lim.eventually (Metric.ball_mem_nhds 1 hε)).mono fun _ hn _ ↦ hn
  refine tendstoInDistribution_of_tendsto_measure_dist_ge hscaled
    (fun n ↦ (hS_stop_aem n).const_mul _) fun ε hε ↦
      tendsto_measureReal_dist_ge_of_eventually_lt ?_
  filter_upwards [hb.eventually (eventually_ge_atTop 1)] with n hbn ω
  have : 1 ≤ k n := Nat.le_floor (by exact_mod_cast hbn : ((1 : ℕ) : ℝ) ≤ b n)
  have hkn_pos : 0 < (k n : ℝ) := by exact_mod_cast Nat.pos_of_ne_zero (by omega)
  have hsqrt_k_ne : √(k n : ℝ) ≠ 0 := (Real.sqrt_pos.mpr hkn_pos).ne'
  have hpt : (√(b n))⁻¹ * S (τ n ω) ω = w n * ((√(k n : ℝ))⁻¹ * S (τ n ω) ω) := by
    dsimp [w]
    rw [Real.sqrt_div hkn_pos.le, div_mul_eq_mul_div, mul_inv_cancel_left₀ hsqrt_k_ne,
      div_eq_inv_mul]
  rwa [hpt, dist_self]

/-- **Anscombe's stopped i.i.d. central limit theorem (random scale)**: under the hypotheses of
`ProbabilityTheory.tendstoInDistribution_inv_sqrt_mul_stopped_sum_sub`, the randomly normalized
stopped partial sum `(√(τ n ω : ℝ))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0])` converges in
distribution to `Z` as `n → ∞`. -/
theorem tendstoInDistribution_inv_sqrt_randomIndex_mul_stopped_sum_sub
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → ℝ} {Z : Ω' → ℝ} {a : ℕ → ℝ} {τ : ℕ → Ω → ℕ} {θ : ℝ}
    (hZ : HasLaw Z (gaussianReal 0 Var[X 0; P].toNNReal) P')
    (hX : MemLp (X 0) 2 P) (hindep : iIndepFun X P)
    (hident : ∀ j, IdentDistrib (X j) (X 0) P P) (ha : Tendsto a atTop atTop) (hθ : 0 < θ)
    (hτ : ∀ n, AEMeasurable (τ n) P)
    (hτa : TendstoInMeasure P (fun n ω ↦ (τ n ω : ℝ) / a n) atTop (fun _ ↦ θ)) :
    TendstoInDistribution
      (fun n ω ↦ (√(τ n ω : ℝ))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0]))
      atTop Z (fun _ ↦ P) P' := by
  have hdet := tendstoInDistribution_inv_sqrt_mul_stopped_sum_sub hZ hX hindep hident ha hθ hτ hτa
  let s : ℕ → Ω → ℝ := fun n ω ↦ √((τ n ω : ℝ) / (θ * a n))
  have hcast_meas : Measurable (Nat.cast : ℕ → ℝ) := measurable_from_top
  have hs_aem (n : ℕ) : AEMeasurable (s n) P :=
    Real.continuous_sqrt.measurable.comp_aemeasurable
      ((hcast_meas.comp_aemeasurable (hτ n)).div_const (θ * a n))
  have hs_lim (ε : ℝ) (hε : 0 < ε) :
      Tendsto (fun n ↦ P.real {ω | ε ≤ |s n ω - 1|}) atTop (𝓝 0) := by
    obtain ⟨δ, hδ_pos, hδ⟩ :=
      Metric.continuousAt_iff.mp (Real.continuous_sqrt.continuousAt (x := 1)) ε hε
    have hreal : Tendsto (fun n ↦ P.real {ω | δ * θ / 2 ≤ |(τ n ω : ℝ) / a n - θ|})
        atTop (𝓝 0) := by
      simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero, Real.dist_eq] using
        (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp
          ((tendstoInMeasure_iff_dist.mp hτa) (δ * θ / 2) (by positivity))
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ measureReal_mono fun ω hω ↦ ?_) hreal
    simp only [Set.mem_ofPred_eq] at hω ⊢
    by_contra! hlt
    have hdiv : |(τ n ω : ℝ) / (θ * a n) - 1| < δ := by
      have h_id : (τ n ω : ℝ) / (θ * a n) - 1 = θ⁻¹ * ((τ n ω : ℝ) / a n - θ) := by
        rw [div_mul_eq_div_div_swap]; field_simp [hθ.ne']
      rw [h_id, abs_mul, abs_of_pos (inv_pos.mpr hθ)]
      linarith [mul_lt_mul_of_pos_left hlt (inv_pos.mpr hθ),
        show θ⁻¹ * (δ * θ / 2) = δ / 2 by field_simp [hθ.ne']]
    have hsqrt_lt := hδ hdiv; rw [Real.dist_eq, Real.sqrt_one] at hsqrt_lt
    exact not_lt_of_ge hω hsqrt_lt
  have hdiv : TendstoInDistribution
      (fun n ω ↦ ((√(θ * a n))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0])) / s n ω)
      atTop Z (fun _ ↦ P) P' := by
    simpa only [div_one] using hdet.div_of_tendsto_measure_abs_sub_ge one_ne_zero hs_aem hs_lim
  have hS_aem (n : ℕ) :
      AEMeasurable (fun ω ↦ (√(τ n ω : ℝ))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0])) P :=
    ((Real.continuous_sqrt.measurable.comp_aemeasurable
      (hcast_meas.comp_aemeasurable (hτ n))).inv).mul <|
      aemeasurable_eval_randomIndex
        (fun _ ↦ Finset.aemeasurable_fun_sum _ fun j _ ↦ (hident j).aemeasurable_fst.sub_const _)
        (hτ n)
  refine tendstoInDistribution_of_tendsto_measure_dist_ge hdiv hS_aem fun ε hε ↦
    tendsto_measureReal_dist_ge_of_eventually_lt ?_
  filter_upwards [ha.eventually (eventually_gt_atTop 0)] with n han ω
  have hsqrt_θa_ne : √(θ * a n) ≠ 0 := (Real.sqrt_pos.mpr (mul_pos hθ han)).ne'
  have hpt : (√(τ n ω : ℝ))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0]) =
      ((√(θ * a n))⁻¹ * ∑ j ∈ Finset.range (τ n ω), (X j ω - P[X 0])) / s n ω := by
    rcases eq_or_ne (τ n ω) 0 with h0 | hne
    · simp [h0]
    · dsimp [s]; rw [Real.sqrt_div (Nat.cast_nonneg _)]; field_simp [hsqrt_θa_ne]
  rwa [hpt, dist_self]

end ProbabilityTheory

end
