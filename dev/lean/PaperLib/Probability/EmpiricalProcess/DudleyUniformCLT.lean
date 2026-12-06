module

public import PaperLib.Probability.EmpiricalProcess.EmpProcessDonsker
public import PaperLib.Probability.EmpiricalProcess.PolyLinfEntropy

import PaperLib.Probability.CentralLimitTheorem.MultivariateDelta
import PaperLib.Probability.EmpiricalProcess.Chaining
import PaperLib.Probability.EmpiricalProcess.DudleyContinuity
import PaperLib.Probability.StochasticProcess.ProjectiveLimit.Gaussian
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.MeasureTheory.Constructions.Pi
import TauCeti.MeasureTheory.Function.TendstoInDistribution
import TauCeti.MeasureTheory.Measure.Tight.ContinuousMap

/-!
# Dudley-to-Donsker Uniform Empirical Central Limit Theorem

This module proves the uniform Dudley-to-Donsker central limit theorem for measurable bounded
function classes `ℱ : Set (α →ᵇ ℝ)` satisfying polynomial uniform $L^\infty$ metric entropy
`ProbabilityTheory.HasPolyUniformLinfEntropy ℱ M C c` with exponent `0 ≤ c < 2`:

1. **Second-Moment and Tightness Control**:
   - Variance bound `∫ ω, empProcFun n P X ω g ^ 2 ∂μ ≤ ‖g‖ ^ 2` for i.i.d. observations.
   - Prokhorov tightness of the sample-path laws `μ.map (empProcContinuous n P X ℱ)` on
     `C(EmpQuot ℱ, ℝ)` via finite empirical Rademacher chaining over difference classes and the
     dominated convergence decay of the truncated polynomial entropy integral.
2. **Dudley-to-Donsker Uniform CLT**:
   - Finite-dimensional multivariate Lindeberg–Feller convergence on `EuclideanSpace ℝ J` combined
     with sample-path tightness via Prokhorov–Billingsley path convergence
     (`ProbabilityTheory.isPDonsker_of_hasPolyUniformLinfEntropy`).

## Main declarations

- `ProbabilityTheory.isPDonsker_of_hasPolyUniformLinfEntropy`: any measurable class `ℱ` satisfying
  `HasPolyUniformLinfEntropy ℱ M C c` with `0 ≤ c < 2` is $P$-Donsker along every i.i.d. sequence
  `X` with marginal law `P`.
-/

@[expose] public section

noncomputable section

open BoundedContinuousFunction Filter MeasureTheory Metric Set TopologicalSpace
open scoped BigOperators ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

section DudleyCLT

variable {α : Type*} [MeasurableSpace α] [TopologicalSpace α]

private lemma integral_sq_empProcFun_le {P : Measure α} [IsProbabilityMeasure P]
    {Ω : Type*} [MeasurableSpace Ω] {X : ℕ → Ω → α} {μ : Measure Ω} [IsProbabilityMeasure μ]
    (hX_meas : ∀ i, Measurable (X i)) (hX_ind : iIndepFun X μ) (hX_map : ∀ i, μ.map (X i) = P)
    {g : α →ᵇ ℝ} (hg : Measurable (g : α → ℝ)) (n : ℕ) :
    ∫ ω, empProcFun n P X ω g ^ 2 ∂μ ≤ ‖g‖ ^ 2 := by
  rcases Nat.eq_zero_or_pos n with rfl | hn
  · simp
  · have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    let Y : ℕ → Ω → ℝ := fun i ω ↦ g (X i ω) - ∫ x, g x ∂P
    have hY_meas (i : ℕ) : Measurable (Y i) := (hg.comp (hX_meas i)).sub measurable_const
    have hY_memLp (i : ℕ) : MemLp (Y i) 2 μ :=
      MemLp.of_bound (hY_meas i).aestronglyMeasurable (2 * ‖g‖) (ae_of_all μ fun ω ↦ by
        rw [Real.norm_eq_abs]
        have h1 : |g (X i ω)| ≤ ‖g‖ := g.norm_coe_le_norm (X i ω)
        have h2 : |∫ x, g x ∂P| ≤ ‖g‖ := by
          calc |∫ x, g x ∂P|
            _ = ‖∫ x, g x ∂P‖ := (Real.norm_eq_abs _).symm
            _ ≤ ∫ x, ‖g x‖ ∂P := norm_integral_le_integral_norm _
            _ ≤ ∫ _x : α, ‖g‖ ∂P :=
                integral_mono (integrable_coe_bounded P hg).norm (integrable_const _)
                  g.norm_coe_le_norm
            _ = ‖g‖ := by simp
        exact (abs_sub _ _).trans (by linarith))
    have hY_mean (i : ℕ) : ∫ ω, Y i ω ∂μ = 0 := by
      have hint : Integrable (fun ω ↦ g (X i ω)) μ := by
        have h1 : Integrable (g : α → ℝ) (μ.map (X i)) := hX_map i ▸ integrable_coe_bounded P hg
        exact (integrable_map_measure hg.aestronglyMeasurable (hX_meas i).aemeasurable).mp h1
      rw [integral_sub hint (integrable_const _), integral_const, probReal_univ, one_smul,
        ← integral_map (hX_meas i).aemeasurable hg.aestronglyMeasurable (f := (g : α → ℝ)),
        hX_map i, sub_self]
    have hY_ind : iIndepFun Y μ :=
      hX_ind.comp (fun _ a ↦ g a - ∫ x, g x ∂P) (fun _ ↦ hg.sub measurable_const)
    have hsum_mean : ∫ ω, (∑ i ∈ Finset.range n, Y i) ω ∂μ = 0 := by
      simp_rw [Finset.sum_apply]
      rw [integral_finsetSum _ fun i _ ↦ (hY_memLp i).integrable one_le_two]
      simp [hY_mean]
    have hvar_sum :
        ∫ ω, (∑ i ∈ Finset.range n, Y i ω) ^ 2 ∂μ = ∑ i ∈ Finset.range n, Var[Y i; μ] := by
      have hsub_zero : ∫ ω, (∑ i ∈ Finset.range n, Y i) ω ^ 2 ∂μ =
          ∫ ω, ((∑ i ∈ Finset.range n, Y i) ω -
            ∫ ω', (∑ i ∈ Finset.range n, Y i) ω' ∂μ) ^ 2 ∂μ := by
        simp only [hsum_mean, sub_zero]
      have hsum_eq : (∑ i ∈ Finset.range n, Y i) = fun ω ↦ ∑ i ∈ Finset.range n, Y i ω := by
        ext ω
        simp only [Finset.sum_apply]
      have hsum_fn : (fun ω ↦ (∑ i ∈ Finset.range n, Y i ω) ^ 2) =
          fun ω ↦ (∑ i ∈ Finset.range n, Y i) ω ^ 2 := by
        ext ω
        simp only [Finset.sum_apply]
      have hsum_aemeas : AEMeasurable (∑ i ∈ Finset.range n, Y i) μ := by
        rw [hsum_eq]
        exact Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ (hY_meas i).aemeasurable
      rw [hsum_fn, hsub_zero, ← variance_eq_integral hsum_aemeas,
        IndepFun.variance_sum (fun i _ ↦ hY_memLp i) (fun i _ j _ hij ↦ hY_ind.indepFun hij)]
    have hvar_i (i : ℕ) : Var[Y i; μ] ≤ ‖g‖ ^ 2 := by
      have hsub_id : Y i = ((g : α → ℝ) - fun _ ↦ ∫ y, g y ∂P) ∘ X i := rfl
      rw [hsub_id, ← variance_map (hg.sub measurable_const).aemeasurable (hX_meas i).aemeasurable,
        hX_map i]
      calc Var[(g : α → ℝ) - fun _ ↦ ∫ y, g y ∂P; P]
        _ ≤ ∫ x, (g x - ∫ y, g y ∂P) ^ 2 ∂P :=
            variance_le_expectation_sq (hg.sub measurable_const).aestronglyMeasurable
        _ = Var[(g : α → ℝ); P] :=
            (variance_eq_integral hg.aemeasurable).symm
        _ ≤ ∫ x, (g x) ^ 2 ∂P :=
            variance_le_expectation_sq hg.aestronglyMeasurable
        _ ≤ ∫ _x : α, ‖g‖ ^ 2 ∂P :=
            integral_mono
              ((MemLp.of_bound hg.aestronglyMeasurable ‖g‖
                (ae_of_all P g.norm_coe_le_norm)).integrable_sq)
              (integrable_const _)
              (fun x ↦ sq_le_sq' (by linarith [abs_le.mp (g.norm_coe_le_norm x)])
                (by linarith [abs_le.mp (g.norm_coe_le_norm x)]))
        _ = ‖g‖ ^ 2 := by simp
    have hsq_eq : (fun ω ↦ empProcFun n P X ω g ^ 2) =
        fun ω ↦ (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, Y i ω) ^ 2 := by
      ext ω
      rw [empProcFun_def, mul_pow, Real.sq_sqrt (Nat.cast_nonneg n)]
      have havg : (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (X i ω) - ∫ x, g x ∂P =
          (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, Y i ω := by
        simp only [Y, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
        field_simp [hn_pos.ne']
      rw [havg]
      calc (n : ℝ) * ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, Y i ω) ^ 2
        _ = ((n : ℝ) * (n : ℝ)⁻¹) * ((n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, Y i ω) ^ 2) := by ring
        _ = (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, Y i ω) ^ 2 := by
            rw [mul_inv_cancel₀ hn_pos.ne', one_mul]
    rw [hsq_eq, integral_const_mul, hvar_sum]
    calc (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, Var[Y i; μ]
      _ ≤ (n : ℝ)⁻¹ * ∑ _i ∈ Finset.range n, ‖g‖ ^ 2 :=
          mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hvar_i i)
            (inv_nonneg.mpr hn_pos.le)
      _ = ‖g‖ ^ 2 := by
          simp [hn_pos.ne']

private lemma isTightMeasureSet_empProcContinuous
    {P : Measure α} [IsProbabilityMeasure P] {Ω : Type*} [MeasurableSpace Ω]
    {X : ℕ → Ω → α} {μ : Measure Ω} [IsProbabilityMeasure μ]
    (hX_meas : ∀ i, Measurable (X i)) (hX_ind : iIndepFun X μ) (hX_map : ∀ i, μ.map (X i) = P)
    {ℱ : Set (α →ᵇ ℝ)} (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    {M C c : ℝ} (hℱ_ent : HasPolyUniformLinfEntropy ℱ M C c) (hc2 : c < 2) :
    let _ := compactSpace_empQuot hℱ_ent.totallyBounded
    IsTightMeasureSet (Set.range fun n : ℕ ↦ μ.map (empProcContinuous n P X ℱ)) := by
  let _ := compactSpace_empQuot hℱ_ent.totallyBounded
  rcases ℱ.eq_empty_or_nonempty with rfl | ⟨g₀, hg₀⟩
  · have hemp : IsEmpty (EmpQuot (∅ : Set (α →ᵇ ℝ))) := by
      refine ⟨fun q ↦ ?_⟩
      obtain ⟨⟨g, hg⟩, _⟩ := SeparationQuotient.surjective_mk (X := closure ∅) q
      rw [closure_empty] at hg
      exact hg
    have hsub : Subsingleton C(EmpQuot (∅ : Set (α →ᵇ ℝ)), ℝ) := DFunLike.coe_injective.subsingleton
    have : CompactSpace C(EmpQuot (∅ : Set (α →ᵇ ℝ)), ℝ) := Subsingleton.compactSpace
    rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
    intro ε _
    exact ⟨Set.univ, isCompact_univ, fun ν _ ↦ by simp⟩
  · refine TauCeti.isTightMeasureSet_of_map_eval_of_continuity_modulus (dense_range_toEmpQuot ℱ)
      (fun q hq ↦ ?_) (fun η hη ε hε ↦ ?_)
    · obtain ⟨⟨g, hg⟩, rfl⟩ := hq
      rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
      intro ε hε
      let ε_real : ℝ := (min 1 ε).toReal
      have hε_real : 0 < ε_real := ENNReal.toReal_pos (lt_min one_pos hε).ne'
        ((min_le_left 1 ε).trans_lt ENNReal.one_lt_top).ne
      let R : ℝ := max 1 (‖g‖ / √ε_real + 1)
      have hR_pos : 0 < R := by positivity
      refine ⟨Metric.closedBall (0 : ℝ) R, isCompact_closedBall 0 R, ?_⟩
      rintro _ ⟨_, ⟨n, rfl⟩, rfl⟩
      dsimp only
      have hmeas_n :=
        measurable_empProcContinuous (P := P) hX_meas hℱ_meas hℱ_ent.totallyBounded n
      have hev_meas : Measurable (fun γ : C(EmpQuot ℱ, ℝ) ↦
          γ (toEmpQuot ℱ (subset_closure hg))) :=
        ((continuous_apply (toEmpQuot ℱ (subset_closure hg))).comp continuous_coeFun).measurable
      rw [Measure.map_map hev_meas hmeas_n,
        Measure.map_apply (hev_meas.comp hmeas_n)
          (isCompact_closedBall 0 R).isClosed.measurableSet.compl]
      have hsub_ev : ((fun γ : C(EmpQuot ℱ, ℝ) ↦ γ (toEmpQuot ℱ (subset_closure hg))) ∘
            empProcContinuous n P X ℱ) ⁻¹' (Metric.closedBall (0 : ℝ) R)ᶜ ⊆
          {ω : Ω | R ^ 2 ≤ empProcFun n P X ω g ^ 2} := by
        intro ω hω
        simp only [Set.mem_preimage, Set.mem_compl_iff, Metric.mem_closedBall, dist_zero_right,
          Real.norm_eq_abs, Function.comp_apply, not_le, empProcContinuous_apply hℱ_meas n ω
            (subset_closure hg)] at hω
        rw [Set.mem_ofPred_eq, ← sq_abs (empProcFun n P X ω g)]
        exact pow_le_pow_left₀ hR_pos.le hω.le 2
      have hsq_meas : Measurable (fun ω ↦ empProcFun n P X ω g ^ 2) := by
        simp_rw [empProcFun_def]
        exact (measurable_const.mul ((measurable_const.mul
          (Finset.measurable_sum _ fun i _ ↦ (hℱ_meas g hg).comp (hX_meas i))).sub
          measurable_const)).pow_const 2
      have hsq_int : Integrable (fun ω ↦ empProcFun n P X ω g ^ 2) μ := by
        refine Integrable.of_bound hsq_meas.aestronglyMeasurable
          ((2 * √(n : ℝ) * ‖g‖) ^ 2) (ae_of_all μ fun ω ↦ ?_)
        rw [Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _)]
        have hm0 : Measurable ((0 : α →ᵇ ℝ) : α → ℝ) := measurable_zero
        have hsub0 := abs_empProcFun_sub_le P X n ω (hℱ_meas g hg) hm0
        rw [empProcFun_zero_right, sub_zero, dist_zero_right] at hsub0
        rw [← sq_abs]
        exact sq_le_sq' (by linarith [abs_nonneg (empProcFun n P X ω g)]) hsub0
      have hmk := mul_meas_ge_le_integral_of_nonneg (ae_of_all μ fun ω ↦ sq_nonneg _) hsq_int
        (R ^ 2)
      have hR2_pos : 0 < R ^ 2 := sq_pos_of_pos hR_pos
      have hreal_le : μ.real {ω | R ^ 2 ≤ empProcFun n P X ω g ^ 2} ≤ ε_real := by
        rw [← mul_le_mul_iff_right₀ hR2_pos]
        calc R ^ 2 * μ.real {ω | R ^ 2 ≤ empProcFun n P X ω g ^ 2}
          _ ≤ ∫ ω, empProcFun n P X ω g ^ 2 ∂μ := hmk
          _ ≤ ‖g‖ ^ 2 := integral_sq_empProcFun_le hX_meas hX_ind hX_map (hℱ_meas g hg) n
          _ ≤ R ^ 2 * ε_real := by
              have hlt : ‖g‖ / √ε_real < R := (lt_add_one _).trans_le (le_max_right 1 _)
              have hle : ‖g‖ ≤ R * √ε_real := ((div_lt_iff₀ (Real.sqrt_pos.mpr hε_real)).mp hlt).le
              calc ‖g‖ ^ 2
                _ ≤ (R * √ε_real) ^ 2 := sq_le_sq' (by linarith [norm_nonneg g]) hle
                _ = R ^ 2 * ε_real := by rw [mul_pow, Real.sq_sqrt hε_real.le]
      calc μ (((fun γ : C(EmpQuot ℱ, ℝ) ↦ γ (toEmpQuot ℱ (subset_closure hg))) ∘
              empProcContinuous n P X ℱ) ⁻¹' (Metric.closedBall (0 : ℝ) R)ᶜ)
        _ ≤ μ {ω | R ^ 2 ≤ empProcFun n P X ω g ^ 2} := measure_mono hsub_ev
        _ = ENNReal.ofReal (μ.real {ω | R ^ 2 ≤ empProcFun n P X ω g ^ 2}) := by
            rw [Measure.real_def, ENNReal.ofReal_toReal (measure_ne_top μ _)]
        _ ≤ ENNReal.ofReal ε_real := ENNReal.ofReal_le_ofReal hreal_le
        _ = min 1 ε := ENNReal.ofReal_toReal ((min_le_left 1 ε).trans_lt ENNReal.one_lt_top).ne
        _ ≤ ε := min_le_right 1 ε
    · have hC : 0 ≤ C := hℱ_ent.nonneg_C
      let ψ : ℝ → ℝ :=
        fun r ↦ √(Real.log 4) + √(2 * C) * (4 : ℝ) ^ (c / 2) * max r 0 ^ (-c / 2)
      have hψ_nn (r : ℝ) : 0 ≤ ψ r := by positivity
      have hψ_eq_of_pos {r : ℝ} (hr : 0 < r) :
          ψ r = √(Real.log 4) + √(2 * C) * (4 : ℝ) ^ (c / 2) * r ^ (-c / 2) := by
        simp [ψ, hr.le]
      have hψ_int : IntegrableOn ψ (Set.Ioc 0 1) volume := by
        have hi : IntervalIntegrable (fun r : ℝ ↦ r ^ (-c / 2)) volume 0 1 :=
          intervalIntegral.intervalIntegrable_rpow' (by linarith : (-1 : ℝ) < -c / 2)
        have hi_on : IntegrableOn (fun r : ℝ ↦ r ^ (-c / 2)) (Set.Ioc 0 1) volume :=
          (intervalIntegrable_iff_integrableOn_Ioc_of_le zero_le_one).mp hi
        have hsum_on : IntegrableOn
            (fun r : ℝ ↦ √(Real.log 4) + √(2 * C) * (4 : ℝ) ^ (c / 2) * r ^ (-c / 2))
            (Set.Ioc 0 1) volume :=
          ((integrableOn_const_iff).mpr (Or.inr (by simp))).add
            (hi_on.const_mul (√(2 * C) * (4 : ℝ) ^ (c / 2)))
        exact hsum_on.congr_fun (fun r hr ↦ (hψ_eq_of_pos hr.1).symm) measurableSet_Ioc
      have htend_int :
          Tendsto (fun k : ℕ ↦ ∫ r in Set.Ioc (0 : ℝ) (1 / ((k : ℝ) + 1)), ψ r) atTop (𝓝 0) := by
        let F : ℕ → ℝ → ℝ := fun k r ↦ (Set.Ioc (0 : ℝ) (1 / ((k : ℝ) + 1))).indicator ψ r
        let Gdom : ℝ → ℝ := (Set.Ioc (0 : ℝ) 1).indicator ψ
        have hGdom_int : Integrable Gdom volume :=
          hψ_int.integrable_indicator measurableSet_Ioc
        have hF_meas (k : ℕ) : AEStronglyMeasurable (F k) volume :=
          ((hψ_int.mono_set (Set.Ioc_subset_Ioc_right (div_le_self zero_le_one
            (by linarith : (1 : ℝ) ≤ (k : ℝ) + 1)))).integrable_indicator
              measurableSet_Ioc).aestronglyMeasurable
        have hF_bound (k : ℕ) : ∀ᵐ r ∂volume, ‖F k r‖ ≤ Gdom r := by
          refine ae_of_all volume fun r ↦ ?_
          rw [Real.norm_eq_abs]
          by_cases hr : r ∈ Set.Ioc (0 : ℝ) (1 / ((k : ℝ) + 1))
          · have hr1 : r ∈ Set.Ioc (0 : ℝ) 1 :=
              ⟨hr.1, hr.2.trans (div_le_self zero_le_one (by linarith))⟩
            dsimp [F, Gdom]
            rw [Set.indicator_of_mem hr, Set.indicator_of_mem hr1, abs_of_nonneg (hψ_nn r)]
          · dsimp [F, Gdom]
            rw [Set.indicator_of_notMem hr, abs_zero]
            exact Set.indicator_nonneg (fun x _ ↦ hψ_nn x) r
        have hF_lim : ∀ᵐ r ∂volume, Tendsto (fun k ↦ F k r) atTop (𝓝 0) := by
          refine ae_of_all volume fun r ↦ ?_
          rcases le_or_gt r 0 with hr0 | hr0
          · exact tendsto_const_nhds.congr fun k ↦ by
              have hnot : r ∉ Set.Ioc (0 : ℝ) (1 / ((k : ℝ) + 1)) := fun h ↦ hr0.not_gt h.1
              dsimp [F]
              rw [Set.indicator_of_notMem hnot]
          · obtain ⟨K, hK⟩ := exists_nat_one_div_lt hr0
            refine tendsto_const_nhds.congr' ((eventually_ge_atTop K).mono fun k hk ↦ ?_)
            have hlt : 1 / ((k : ℝ) + 1) < r :=
              (one_div_le_one_div_of_le (by positivity)
                (by exact_mod_cast Nat.add_le_add_right hk 1)).trans_lt hK
            have hnot : r ∉ Set.Ioc (0 : ℝ) (1 / ((k : ℝ) + 1)) := fun h ↦ hlt.not_ge h.2
            dsimp [F]
            rw [Set.indicator_of_notMem hnot]
        simpa [F, integral_indicator measurableSet_Ioc] using
          tendsto_integral_of_dominated_convergence Gdom hF_meas hGdom_int hF_bound hF_lim
      have hε_real : 0 < (min 1 ε).toReal := ENNReal.toReal_pos (lt_min one_pos hε).ne'
        ((min_le_left 1 ε).trans_lt ENNReal.one_lt_top).ne
      have hzero_lt : (24 : ℝ) * 0 < (η / 3) * (min 1 ε).toReal := by
        rw [mul_zero]
        positivity
      obtain ⟨k₀, hk₀⟩ :=
        ((htend_int.const_mul 24).eventually (gt_mem_nhds hzero_lt) |>.and
          (eventually_ge_atTop 1)).exists
      let δ : ℝ := 1 / (2 * ((k₀ : ℝ) + 1))
      have hδ_pos : 0 < δ := by positivity
      have h2δ_eq : 2 * δ = 1 / ((k₀ : ℝ) + 1) := by
        dsimp [δ]
        field_simp
      have h2δ_le_half : 2 * δ ≤ 1 / 2 := by
        rw [h2δ_eq]
        have hk1 : (2 : ℝ) ≤ (k₀ : ℝ) + 1 := by exact_mod_cast Nat.add_le_add_right hk₀.2 1
        exact one_div_le_one_div_of_le zero_lt_two hk1
      refine ⟨δ, hδ_pos, ?_⟩
      rintro _ ⟨n, rfl⟩
      rcases Nat.eq_zero_or_pos n with rfl | hn_pos
      · have hsub0 :
            {γ : C(EmpQuot ℱ, ℝ) | ∃ s t, dist s t < δ ∧ η ≤ dist (γ s) (γ t)} ⊆
              ({0} : Set C(EmpQuot ℱ, ℝ))ᶜ := by
          intro γ ⟨s, t, _, hle⟩ h0
          subst h0
          simp only [ContinuousMap.zero_apply, dist_self] at hle
          exact hη.not_ge hle
        have hmap0 : μ.map (empProcContinuous 0 P X ℱ) = Measure.dirac 0 := by
          rw [show empProcContinuous 0 P X ℱ = fun _ ↦ 0 from
              funext (empProcContinuous_zero_left P X ℱ),
            Measure.map_const, measure_univ, one_smul]
        calc (μ.map (empProcContinuous 0 P X ℱ))
              {γ : C(EmpQuot ℱ, ℝ) | ∃ s t, dist s t < δ ∧ η ≤ dist (γ s) (γ t)}
          _ ≤ (Measure.dirac (0 : C(EmpQuot ℱ, ℝ))) ({0} : Set C(EmpQuot ℱ, ℝ))ᶜ :=
              hmap0 ▸ measure_mono hsub0
          _ = 0 := by simp
          _ ≤ ε := bot_le
      · obtain ⟨m, rfl⟩ := Nat.exists_eq_succ_of_ne_zero hn_pos.ne'
        obtain ⟨ℱ₀, hℱ₀_sub, hℱ₀_count, hℱ₀_dense⟩ :=
          hℱ_ent.totallyBounded.isSeparable.exists_countable_dense_subset
        have hℱ₀_ne : ℱ₀.Nonempty := by
          obtain ⟨f, hf, _⟩ := Metric.mem_closure_iff.mp (hℱ₀_dense hg₀) 1 zero_lt_one
          exact ⟨f, hf⟩
        obtain ⟨u, hu_range⟩ := hℱ₀_count.exists_eq_range hℱ₀_ne
        let q_of : ℕ → EmpQuot ℱ := fun k ↦
          toEmpQuot ℱ (subset_closure (hℱ₀_sub (hu_range ▸ Set.mem_range_self k)))
        let E_open : Set C(EmpQuot ℱ, ℝ) :=
          ⋃ (k₁ : ℕ) (k₂ : ℕ) (_ : dist (u k₁) (u k₂) < δ),
            {γ : C(EmpQuot ℱ, ℝ) | η / 3 < |γ (q_of k₁) - γ (q_of k₂)|}
        have hE_open : IsOpen E_open := by
          refine isOpen_iUnion fun k₁ ↦ isOpen_iUnion fun k₂ ↦ isOpen_iUnion fun _ ↦ ?_
          have hev (q : EmpQuot ℱ) : Continuous fun γ : C(EmpQuot ℱ, ℝ) ↦ γ q :=
            (continuous_apply q).comp continuous_coeFun
          exact isOpen_lt continuous_const ((hev _).sub (hev _)).abs
        have hbad_sub :
            {γ : C(EmpQuot ℱ, ℝ) | ∃ s t, dist s t < δ ∧ η ≤ dist (γ s) (γ t)} ⊆ E_open := by
          rintro γ ⟨s, t, hst, hle⟩
          let ε₁ : ℝ := (δ - dist s t) / 2
          have hε₁ : 0 < ε₁ := half_pos (sub_pos.mpr hst)
          have hγ_s : ContinuousAt (γ : EmpQuot ℱ → ℝ) s := γ.continuous.continuousAt
          have hγ_t : ContinuousAt (γ : EmpQuot ℱ → ℝ) t := γ.continuous.continuousAt
          obtain ⟨δ_s, hδ_s, hcont_s⟩ := Metric.continuousAt_iff.mp hγ_s (η / 3) (by positivity)
          obtain ⟨δ_t, hδ_t, hcont_t⟩ := Metric.continuousAt_iff.mp hγ_t (η / 3) (by positivity)
          have hD₀_dense : Dense (Set.range q_of) := by
            rw [Metric.dense_iff]
            intro q r hr
            obtain ⟨⟨h, hh⟩, hq⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q
            subst hq
            have hh' : h ∈ closure ℱ₀ := closure_minimal hℱ₀_dense isClosed_closure hh
            obtain ⟨f, hf, hfh⟩ := Metric.mem_closure_iff.mp hh' r hr
            rw [hu_range] at hf
            obtain ⟨k, rfl⟩ := hf
            let q_k : EmpQuot ℱ := q_of k
            let q_h : EmpQuot ℱ := SeparationQuotient.mk (X := closure ℱ) ⟨h, hh⟩
            have hd_k : dist q_k q_h < r := by
              change dist (SeparationQuotient.mk (X := closure ℱ) ⟨u k, _⟩)
                (SeparationQuotient.mk (X := closure ℱ) ⟨h, hh⟩) < r
              rw [SeparationQuotient.dist_mk, Subtype.dist_eq, dist_comm]
              exact hfh
            exact ⟨q_k, hd_k, ⟨k, rfl⟩⟩
          obtain ⟨q₁, hk₁, hq₁_mem⟩ :=
            Metric.dense_iff.mp hD₀_dense s (min ε₁ δ_s) (lt_min hε₁ hδ_s)
          obtain ⟨k₁, rfl⟩ := hq₁_mem
          obtain ⟨q₂, hk₂, hq₂_mem⟩ :=
            Metric.dense_iff.mp hD₀_dense t (min ε₁ δ_t) (lt_min hε₁ hδ_t)
          obtain ⟨k₂, rfl⟩ := hq₂_mem
          refine Set.mem_iUnion.mpr ⟨k₁, Set.mem_iUnion.mpr ⟨k₂, Set.mem_iUnion.mpr ⟨?_, ?_⟩⟩⟩
          · rw [← dist_toEmpQuot ℱ (subset_closure (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁)))
              (subset_closure (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂)))]
            calc dist (q_of k₁) (q_of k₂)
              _ ≤ dist (q_of k₁) s + dist s t + dist t (q_of k₂) := dist_triangle4 _ _ _ _
              _ < ε₁ + dist s t + ε₁ := by
                  gcongr
                  · exact hk₁.trans_le (min_le_left _ _)
                  · rw [dist_comm]
                    exact hk₂.trans_le (min_le_left _ _)
              _ = δ := by dsimp [ε₁]; ring
          · have hs_diff := hcont_s (hk₁.trans_le (min_le_right _ _))
            have ht_diff := hcont_t (hk₂.trans_le (min_le_right _ _))
            rw [Real.dist_eq] at hs_diff ht_diff hle
            have htri : |γ s - γ t| ≤
                |γ s - γ (q_of k₁)| + |γ (q_of k₁) - γ (q_of k₂)| + |γ (q_of k₂) - γ t| := by
              calc |γ s - γ t|
                _ = |(γ s - γ (q_of k₁)) + (γ (q_of k₁) - γ (q_of k₂)) +
                      (γ (q_of k₂) - γ t)| := by ring_nf
                _ ≤ |(γ s - γ (q_of k₁)) + (γ (q_of k₁) - γ (q_of k₂))| +
                      |γ (q_of k₂) - γ t| := abs_add_le _ _
                _ ≤ |γ s - γ (q_of k₁)| + |γ (q_of k₁) - γ (q_of k₂)| +
                      |γ (q_of k₂) - γ t| := add_le_add (abs_add_le _ _) le_rfl
            rw [abs_sub_comm (γ s) (γ (q_of k₁))] at htri
            change η / 3 < |γ (q_of k₁) - γ (q_of k₂)|
            linarith
        have hmeas_m :=
          measurable_empProcContinuous (P := P) hX_meas hℱ_meas hℱ_ent.totallyBounded (m + 1)
        let A : ℕ → Set Ω := fun N_sub ↦
          ⋃ k₁ ∈ Finset.range (N_sub + 1), ⋃ k₂ ∈ Finset.range (N_sub + 1),
            ⋃ (_ : dist (u k₁) (u k₂) < δ),
              {ω : Ω | η / 3 < |empProcFun (m + 1) P X ω (u k₁ - u k₂)|}
        have hA_meas (N_sub : ℕ) : MeasurableSet (A N_sub) := by
          refine Finset.measurableSet_biUnion _ fun k₁ _ ↦
            Finset.measurableSet_biUnion _ fun k₂ _ ↦ MeasurableSet.iUnion fun _ ↦ ?_
          have hm1 : Measurable (u k₁ : α → ℝ) :=
            hℱ_meas (u k₁) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁))
          have hm2 : Measurable (u k₂ : α → ℝ) :=
            hℱ_meas (u k₂) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂))
          have hfun_meas : Measurable (fun ω ↦ |empProcFun (m + 1) P X ω (u k₁ - u k₂)|) := by
            simp_rw [empProcFun_def]
            exact continuous_abs.measurable.comp (measurable_const.mul ((measurable_const.mul
              (Finset.measurable_sum _ fun i _ ↦ (hm1.sub hm2).comp (hX_meas i))).sub
              measurable_const))
          exact measurableSet_lt measurable_const hfun_meas
        have hA_mono : Monotone A := by
          intro a b hab ω hω
          simp only [A, Set.mem_iUnion, Finset.mem_range, exists_prop] at hω ⊢
          rcases hω with ⟨k₁, hk₁, k₂, hk₂, hdist, hgt⟩
          exact ⟨k₁, hk₁.trans_le (Nat.add_le_add_right hab 1), k₂,
            hk₂.trans_le (Nat.add_le_add_right hab 1), hdist, hgt⟩
        have hpre_eq : empProcContinuous (m + 1) P X ℱ ⁻¹' E_open = ⋃ N_sub : ℕ, A N_sub := by
          ext ω
          simp only [Set.mem_preimage, E_open, A, Set.mem_iUnion, Finset.mem_range, exists_prop,
            Set.mem_ofPred_eq, q_of]
          constructor
          · rintro ⟨k₁, k₂, hdist, hgt⟩
            rw [empProcContinuous_apply hℱ_meas (m + 1) ω _,
              empProcContinuous_apply hℱ_meas (m + 1) ω _,
              ← empProcFun_sub (m + 1) P X ω
                (hℱ_meas (u k₁) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁)))
                (hℱ_meas (u k₂) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂)))] at hgt
            exact ⟨max k₁ k₂, k₁, Nat.lt_succ_of_le (le_max_left _ _),
              k₂, Nat.lt_succ_of_le (le_max_right _ _), hdist, hgt⟩
          · rintro ⟨_, k₁, _, k₂, _, hdist, hgt⟩
            refine ⟨k₁, k₂, hdist, ?_⟩
            rw [empProcContinuous_apply hℱ_meas (m + 1) ω _,
              empProcContinuous_apply hℱ_meas (m + 1) ω _,
              ← empProcFun_sub (m + 1) P X ω
                (hℱ_meas (u k₁) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁)))
                (hℱ_meas (u k₂) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂)))]
            exact hgt
        have hA_bound (N_sub : ℕ) : μ (A N_sub) ≤ ε := by
          classical
          let S_sub : Finset (α →ᵇ ℝ) := (Finset.range (N_sub + 1)).image u
          let 𝒟 : Finset (α →ᵇ ℝ) := insert 0
            ((S_sub ×ˢ S_sub).filter (fun p ↦ dist p.1 p.2 < δ) |>.image fun p ↦ p.1 - p.2)
          let 𝒟_fn : Finset (α → ℝ) := 𝒟.image fun h : α →ᵇ ℝ ↦ (h : α → ℝ)
          have h0_mem : (0 : α → ℝ) ∈ 𝒟_fn :=
            Finset.mem_image.mpr ⟨0, Finset.mem_insert_self _ _, rfl⟩
          have h𝒟_mem : ∀ h ∈ 𝒟, Measurable (h : α → ℝ) ∧ ‖h‖ ≤ δ := by
            intro h hh
            rcases Finset.mem_insert.mp hh with rfl | hh'
            · exact ⟨measurable_zero, by simp [hδ_pos.le]⟩
            · obtain ⟨⟨f, g⟩, hfg, rfl⟩ := Finset.mem_image.mp hh'
              obtain ⟨hfg_mem, hfg_dist⟩ := Finset.mem_filter.mp hfg
              obtain ⟨hf_mem, hg_mem⟩ := Finset.mem_product.mp hfg_mem
              obtain ⟨k₁, _, rfl⟩ := Finset.mem_image.mp hf_mem
              obtain ⟨k₂, _, rfl⟩ := Finset.mem_image.mp hg_mem
              have hm1 := hℱ_meas (u k₁) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁))
              have hm2 := hℱ_meas (u k₂) (hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂))
              exact ⟨hm1.sub hm2, (dist_eq_norm (u k₁) (u k₂)).symm ▸ hfg_dist.le⟩
          have h𝒟_fn_meas : ∀ φ ∈ 𝒟_fn, Measurable φ := by
            intro φ hφ
            obtain ⟨h, hh, rfl⟩ := Finset.mem_image.mp hφ
            exact (h𝒟_mem h hh).1
          have h𝒟_fn_int : ∀ φ ∈ 𝒟_fn, Integrable φ P := fun φ hφ ↦ by
            obtain ⟨h, hh, rfl⟩ := Finset.mem_image.mp hφ
            exact integrable_coe_bounded P (h𝒟_mem h hh).1
          let samp : Ω → Fin (m + 1) → α := fun ω i ↦ X i.1 ω
          have hsamp_meas : Measurable samp := measurable_pi_iff.mpr fun i ↦ hX_meas i.1
          have hsamp_map : μ.map samp = Measure.pi (fun _ : Fin (m + 1) ↦ P) := by
            refine (Measure.pi_eq fun s hs ↦ ?_).symm
            rw [Measure.map_apply hsamp_meas (.univ_pi hs)]
            have hinter : samp ⁻¹' (Set.univ.pi s) =
                ⋂ i ∈ (Finset.univ : Finset (Fin (m + 1))), X i.1 ⁻¹' s i := by
              ext ω; simp [samp]
            rw [hinter]
            have hind_fin : iIndepFun (fun i : Fin (m + 1) ↦ X i.1) μ :=
              hX_ind.precomp Fin.val_injective
            rw [hind_fin.meas_biInter fun i _ ↦ ⟨s i, hs i, rfl⟩]
            refine Finset.prod_congr rfl fun i _ ↦ ?_
            rw [← Measure.map_apply (hX_meas i.1) (hs i), hX_map i.1]
          have hsub_disc : A N_sub ⊆
              {ω : Ω | (η / 3) ≤ √((m + 1 : ℕ) : ℝ) *
                empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω)} := by
            intro ω hω
            simp only [A, Set.mem_iUnion, Finset.mem_range, exists_prop] at hω
            rcases hω with ⟨k₁, hk₁, k₂, hk₂, hdist, hgt⟩
            have hmemD : u k₁ - u k₂ ∈ 𝒟 :=
              Finset.mem_insert_of_mem (Finset.mem_image.mpr ⟨(u k₁, u k₂),
                Finset.mem_filter.mpr ⟨Finset.mem_product.mpr
                  ⟨Finset.mem_image_of_mem u (Finset.mem_range.mpr hk₁),
                    Finset.mem_image_of_mem u (Finset.mem_range.mpr hk₂)⟩, hdist⟩, rfl⟩)
            have hmemD_fn : ((u k₁ - u k₂ : α →ᵇ ℝ) : α → ℝ) ∈ (𝒟_fn : Set (α → ℝ)) :=
              Finset.mem_coe.mpr (Finset.mem_image_of_mem _ hmemD)
            have hbdd_disc : BddAbove ((fun φ : α → ℝ ↦
                |empiricalExpectation (samp ω) φ - ∫ a, φ a ∂P|) '' (𝒟_fn : Set (α → ℝ))) :=
              (𝒟_fn.finite_toSet.image _).bddAbove
            have hle_disc : |empiricalExpectation (samp ω) ((u k₁ - u k₂ : α →ᵇ ℝ) : α → ℝ) -
                ∫ a, (u k₁ - u k₂) a ∂P| ≤
                empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω) := by
              rw [empiricalSupDiscrepancy_def]
              exact le_csSup hbdd_disc ⟨_, hmemD_fn, rfl⟩
            have hemp_eq : empProcFun (m + 1) P X ω (u k₁ - u k₂) =
                √((m + 1 : ℕ) : ℝ) *
                  (empiricalExpectation (samp ω) ((u k₁ - u k₂ : α →ᵇ ℝ) : α → ℝ) -
                    ∫ a, (u k₁ - u k₂) a ∂P) := by
              rw [empProcFun_def, empiricalExpectation_def, Fintype.card_fin]
              congr 3
              exact (Fin.sum_univ_eq_sum_range (fun i ↦ (u k₁ - u k₂) (X i ω)) (m + 1)).symm
            rw [Set.mem_ofPred_eq, hemp_eq, abs_mul,
              abs_of_nonneg (Real.sqrt_nonneg _)] at hgt
            exact hgt.le.trans (mul_le_mul_of_nonneg_left hle_disc (Real.sqrt_nonneg _))
          have hdisc_pi_int : Integrable
              (empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)))
              (Measure.pi fun _ : Fin (m + 1) ↦ P) :=
            integrable_empiricalSupDiscrepancy_finset P h𝒟_fn_meas h𝒟_fn_int
          have hdisc_map :
              Integrable (empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ))) (μ.map samp) := by
            rw [hsamp_map]
            exact hdisc_pi_int
          have hdisc_samp : Integrable
              (fun ω ↦ empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω)) μ :=
            (integrable_map_measure hdisc_map.aestronglyMeasurable
              hsamp_meas.aemeasurable).mp hdisc_map
          have hdisc_int : Integrable (fun ω ↦
              √((m + 1 : ℕ) : ℝ) * empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω)) μ :=
            hdisc_samp.const_mul _
          have hmk := mul_meas_ge_le_integral_of_nonneg
            (ae_of_all μ fun ω ↦ mul_nonneg (Real.sqrt_nonneg _)
              (empiricalSupDiscrepancy_nonneg _ _ (samp ω)))
            hdisc_int (η / 3)
          have hrad_pi_int : Integrable
              (absEmpiricalRademacherComplexity (𝒟_fn : Set (α → ℝ)))
              (Measure.pi fun _ : Fin (m + 1) ↦ P) :=
            integrable_absEmpiricalRademacherComplexity_finset P h𝒟_fn_meas h𝒟_fn_int
          have hrad_le (x : Fin (m + 1) → α) :
              absEmpiricalRademacherComplexity (𝒟_fn : Set (α → ℝ)) x ≤
                12 / √((m + 1 : ℕ) : ℝ) * ∫ r in Set.Ioc (0 : ℝ) (2 * δ), ψ r := by
            have hdiam : ∀ φ₁ ∈ 𝒟_fn, ∀ φ₂ ∈ 𝒟_fn, empiricalL2Dist x φ₁ φ₂ ≤ 2 * δ := by
              intro φ₁ hφ₁ φ₂ hφ₂
              obtain ⟨h₁, hh₁, rfl⟩ := Finset.mem_image.mp hφ₁
              obtain ⟨h₂, hh₂, rfl⟩ := Finset.mem_image.mp hφ₂
              calc empiricalL2Dist x (h₁ : α → ℝ) (h₂ : α → ℝ)
                _ ≤ dist h₁ h₂ := empiricalL2Dist_le_dist x h₁ h₂
                _ ≤ ‖h₁‖ + ‖h₂‖ := dist_le_norm_add_norm h₁ h₂
                _ ≤ δ + δ := add_le_add (h𝒟_mem h₁ hh₁).2 (h𝒟_mem h₂ hh₂).2
                _ = 2 * δ := (two_mul δ).symm
            have hchain := absEmpiricalRademacherComplexity_finset_le_absDudleyEntropyIntegral
              x h0_mem (by positivity : 0 ≤ 2 * δ) hdiam
            rw [Fintype.card_fin] at hchain
            refine hchain.trans (mul_le_mul_of_nonneg_left ?_ (by positivity))
            have hpt_x : ∀ r ∈ Set.Ioc (0 : ℝ) (2 * δ),
                √(Real.log (2 * ((Metric.coveringNumber (Real.toNNReal r)
                  (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ)))).toNat : ℝ))) ≤ ψ r := by
              intro r hr
              have hr4 : 0 < r / 4 := by linarith [hr.1]
              have hneF := hℱ_ent.coveringNumber_ne_top hr4
              obtain ⟨T, hT_ne, hT_sub, hT_card, hT_cov⟩ :=
                exists_finset_isCover_of_coveringNumber_lt_top ⟨g₀, hg₀⟩
                  (lt_top_iff_ne_top.mpr hneF)
              let U_x : Finset (EmpiricalL2 x) :=
                insert (toEmpiricalL2 x (0 : α → ℝ))
                  ((T ×ˢ T).image fun p ↦ toEmpiricalL2 x ((p.1 - p.2 : α →ᵇ ℝ) : α → ℝ))
              have hU_cov : Metric.IsCover (Real.toNNReal (r / 2))
                  (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ))) (U_x : Set (EmpiricalL2 x)) := by
                rintro _ ⟨φ, hφ, rfl⟩
                obtain ⟨h, hh, rfl⟩ := Finset.mem_image.mp hφ
                rcases Finset.mem_insert.mp hh with rfl | hh'
                · refine ⟨toEmpiricalL2 x (0 : α → ℝ),
                    Finset.mem_coe.mpr (Finset.mem_insert_self _ _), by simp⟩
                · obtain ⟨⟨f, g⟩, hfg, rfl⟩ := Finset.mem_image.mp hh'
                  obtain ⟨hfg_mem, _⟩ := Finset.mem_filter.mp hfg
                  obtain ⟨hf_mem, hg_mem⟩ := Finset.mem_product.mp hfg_mem
                  obtain ⟨k₁, _, rfl⟩ := Finset.mem_image.mp hf_mem
                  obtain ⟨k₂, _, rfl⟩ := Finset.mem_image.mp hg_mem
                  have hk₁_F : u k₁ ∈ ℱ := hℱ₀_sub (hu_range ▸ Set.mem_range_self k₁)
                  have hk₂_F : u k₂ ∈ ℱ := hℱ₀_sub (hu_range ▸ Set.mem_range_self k₂)
                  obtain ⟨v₁, hv₁, hfv₁⟩ := Set.mem_iUnion₂.mp (hT_cov hk₁_F)
                  obtain ⟨v₂, hv₂, hgv₂⟩ := Set.mem_iUnion₂.mp (hT_cov hk₂_F)
                  refine ⟨toEmpiricalL2 x ((v₁ - v₂ : α →ᵇ ℝ) : α → ℝ),
                    Finset.mem_coe.mpr (Finset.mem_insert_of_mem (Finset.mem_image.mpr
                      ⟨(v₁, v₂), Finset.mem_product.mpr ⟨hv₁, hv₂⟩, rfl⟩)), ?_⟩
                  change edist (toEmpiricalL2 x ((u k₁ - u k₂ : α →ᵇ ℝ) : α → ℝ))
                    (toEmpiricalL2 x ((v₁ - v₂ : α →ᵇ ℝ) : α → ℝ)) ≤ Real.toNNReal (r / 2)
                  have hcoe : ((Real.toNNReal (r / 2) : ℝ≥0) : ℝ≥0∞) = ENNReal.ofReal (r / 2) := by
                    rw [← ENNReal.ofReal_coe_nnreal,
                      Real.coe_toNNReal _ (by linarith [hr.1] : 0 ≤ r / 2)]
                  rw [edist_dist, dist_toEmpiricalL2, hcoe]
                  refine ENNReal.ofReal_le_ofReal ?_
                  rw [Real.coe_toNNReal _ hr4.le] at hfv₁ hgv₂
                  have hd1 : dist (u k₁) v₁ ≤ r / 4 := Metric.mem_closedBall.mp hfv₁
                  have hd2 : dist (u k₂) v₂ ≤ r / 4 := Metric.mem_closedBall.mp hgv₂
                  calc empiricalL2Dist x ((u k₁ - u k₂ : α →ᵇ ℝ) : α → ℝ)
                        ((v₁ - v₂ : α →ᵇ ℝ) : α → ℝ)
                    _ ≤ dist (u k₁ - u k₂) (v₁ - v₂) := empiricalL2Dist_le_dist x _ _
                    _ = ‖(u k₁ - v₁) - (u k₂ - v₂)‖ := by
                        rw [dist_eq_norm]
                        congr 1
                        abel
                    _ ≤ ‖u k₁ - v₁‖ + ‖u k₂ - v₂‖ := norm_sub_le _ _
                    _ = dist (u k₁) v₁ + dist (u k₂) v₂ := by rw [dist_eq_norm, dist_eq_norm]
                    _ ≤ r / 4 + r / 4 := add_le_add hd1 hd2
                    _ = r / 2 := by ring
              have hcov_r : Metric.coveringNumber (Real.toNNReal r)
                  (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ))) ≤
                  (1 + T.card ^ 2 : ℕ) := by
                have h2mul : Real.toNNReal r = 2 * Real.toNNReal (r / 2) := by
                  ext
                  simp [Real.coe_toNNReal _ hr.1.le,
                    Real.coe_toNNReal _ (by linarith [hr.1] : 0 ≤ r / 2)]
                  ring
                rw [h2mul]
                calc Metric.coveringNumber (2 * Real.toNNReal (r / 2))
                      (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ)))
                  _ ≤ Metric.externalCoveringNumber (Real.toNNReal (r / 2))
                        (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ))) :=
                      Metric.coveringNumber_two_mul_le_externalCoveringNumber _ _
                  _ ≤ (U_x : Set (EmpiricalL2 x)).encard := hU_cov.externalCoveringNumber_le_encard
                  _ = U_x.card := Set.encard_coe_eq_coe_finsetCard U_x
                  _ ≤ (1 + ((T ×ˢ T).image
                        (fun p ↦ toEmpiricalL2 x ((p.1 - p.2 : α →ᵇ ℝ) : α → ℝ))).card : ℕ) := by
                      exact_mod_cast (Finset.card_insert_le _ _).trans (by omega)
                  _ ≤ (1 + T.card ^ 2 : ℕ) := by
                      exact_mod_cast Nat.add_le_add_left
                        (Finset.card_image_le.trans_eq (by rw [Finset.card_product, sq])) 1
              have hne_L2 : Metric.coveringNumber (Real.toNNReal r)
                  (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ))) ≠ ⊤ :=
                ne_top_of_le_ne_top (ENat.natCast_ne_top _) hcov_r
              refine Real.sqrt_le_iff.mpr ⟨hψ_nn r, ?_⟩
              set NL2 := (Metric.coveringNumber (Real.toNNReal r)
                (toEmpiricalL2 x '' (𝒟_fn : Set (α → ℝ)))).toNat
              have hNL2_le : NL2 ≤ 1 + T.card ^ 2 :=
                ENat.toNat_le_of_le_natCast (by simpa [NL2, ENat.natCast_toNat hne_L2] using hcov_r)
              have h1T_le : 1 + T.card ^ 2 ≤ 2 * T.card ^ 2 := by
                have hT_pos : 1 ≤ T.card := hT_ne.card_pos
                nlinarith
              have hlog_NL2 : Real.log (2 * (NL2 : ℝ)) ≤
                  Real.log 4 + 2 * Real.log (T.card : ℝ) := by
                have hT_pos' : (0 : ℝ) < T.card := Nat.cast_pos.mpr hT_ne.card_pos
                rcases Nat.eq_zero_or_pos NL2 with hNL2_0 | hNL2_pos
                · rw [hNL2_0, Nat.cast_zero, mul_zero, Real.log_zero]
                  exact add_nonneg (Real.log_nonneg (by norm_num))
                    (mul_nonneg zero_le_two (Real.log_natCast_nonneg _))
                · calc Real.log (2 * (NL2 : ℝ))
                    _ = Real.log 2 + Real.log (NL2 : ℝ) :=
                        Real.log_mul (by norm_num) (by positivity)
                    _ ≤ Real.log 2 + Real.log ((2 * T.card ^ 2 : ℕ) : ℝ) := by
                        gcongr
                        exact_mod_cast (hNL2_le.trans h1T_le)
                    _ = Real.log 4 + 2 * Real.log (T.card : ℝ) := by
                        push_cast
                        rw [Real.log_mul (by norm_num) (by positivity), Real.log_pow,
                          Nat.cast_ofNat]
                        have h4 : Real.log 4 = Real.log 2 + Real.log 2 := by
                          rw [show (4 : ℝ) = 2 * 2 by norm_num,
                            Real.log_mul (by norm_num) (by norm_num)]
                        linarith
              have hF_bound : Real.log (T.card : ℝ) ≤ C * (r / 4) ^ (-c) := by
                rw [hT_card]
                exact hℱ_ent.log_coveringNumber_le hr4
              have hr4_eq : (r / 4) ^ (-c) = (4 : ℝ) ^ c * r ^ (-c) := by
                rw [Real.div_rpow hr.1.le (by norm_num : (0 : ℝ) ≤ 4),
                  Real.rpow_neg (by norm_num : (0 : ℝ) ≤ 4), div_inv_eq_mul, mul_comm]
              have hquad : Real.log 4 + 2 * Real.log (T.card : ℝ) ≤ ψ r ^ 2 := by
                calc Real.log 4 + 2 * Real.log (T.card : ℝ)
                  _ ≤ Real.log 4 + 2 * (C * ((4 : ℝ) ^ c * r ^ (-c))) := by
                      gcongr
                      rwa [← hr4_eq]
                  _ = (√(Real.log 4)) ^ 2 + (√(2 * C) * (4 : ℝ) ^ (c / 2) * r ^ (-c / 2)) ^ 2 := by
                      rw [Real.sq_sqrt (Real.log_nonneg (by norm_num : (1 : ℝ) ≤ 4)),
                        mul_pow, mul_pow, Real.sq_sqrt (by positivity),
                        ← Real.rpow_natCast ((4 : ℝ) ^ (c / 2)) 2,
                        ← Real.rpow_mul (by norm_num : (0 : ℝ) ≤ 4),
                        ← Real.rpow_natCast (r ^ (-c / 2)) 2,
                        ← Real.rpow_mul hr.1.le]
                      ring_nf
                  _ ≤ ψ r ^ 2 := by
                      rw [hψ_eq_of_pos hr.1]
                      have hr0 : 0 ≤ r := hr.1.le
                      have h1 : 0 ≤ √(Real.log 4) := Real.sqrt_nonneg _
                      have h2 : 0 ≤ √(2 * C) * (4 : ℝ) ^ (c / 2) * r ^ (-c / 2) := by positivity
                      nlinarith
              exact hlog_NL2.trans hquad
            have hψ_int_2δ : IntegrableOn ψ (Set.Ioc 0 (2 * δ)) volume :=
              hψ_int.mono_set (Set.Ioc_subset_Ioc_right (by linarith [h2δ_le_half]))
            rw [absDudleyEntropyIntegral_def]
            exact setIntegral_mono_on
              (integrableOn_absDudleyEntropyIntegrand_of_finite
                ((𝒟_fn.finite_toSet).image _) (2 * δ))
              hψ_int_2δ measurableSet_Ioc hpt_x
          have hreal_le : μ.real (A N_sub) ≤ (min 1 ε).toReal := by
            refine le_of_mul_le_mul_left ?_ (by positivity : (0 : ℝ) < η / 3)
            calc (η / 3) * μ.real (A N_sub)
              _ ≤ (η / 3) * μ.real {ω : Ω | (η / 3) ≤ √((m + 1 : ℕ) : ℝ) *
                    empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω)} :=
                  mul_le_mul_of_nonneg_left (measureReal_mono hsub_disc) (by positivity)
              _ ≤ ∫ ω, √((m + 1 : ℕ) : ℝ) *
                    empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) (samp ω) ∂μ := hmk
              _ = √((m + 1 : ℕ) : ℝ) *
                    ∫ x : Fin (m + 1) → α, empiricalSupDiscrepancy P (𝒟_fn : Set (α → ℝ)) x
                      ∂Measure.pi (fun _ ↦ P) := by
                  rw [integral_const_mul, ← hsamp_map,
                    integral_map hsamp_meas.aemeasurable hdisc_map.aestronglyMeasurable]
              _ ≤ √((m + 1 : ℕ) : ℝ) *
                    (2 * absPopulationRademacherComplexity (Fin (m + 1)) P (𝒟_fn : Set (α → ℝ))) :=
                  mul_le_mul_of_nonneg_left
                    (integral_empiricalSupDiscrepancy_finset_le P ⟨_, h0_mem⟩ h𝒟_fn_meas h𝒟_fn_int)
                    (Real.sqrt_nonneg _)
              _ = √((m + 1 : ℕ) : ℝ) *
                    (2 * ∫ x : Fin (m + 1) → α,
                      absEmpiricalRademacherComplexity (𝒟_fn : Set (α → ℝ)) x
                        ∂Measure.pi (fun _ ↦ P)) := by
                  rw [absPopulationRademacherComplexity_def]
              _ ≤ √((m + 1 : ℕ) : ℝ) *
                    (2 * ∫ _x : Fin (m + 1) → α,
                      (12 / √((m + 1 : ℕ) : ℝ) * ∫ r in Set.Ioc (0 : ℝ) (2 * δ), ψ r)
                        ∂Measure.pi (fun _ ↦ P)) := by
                  refine mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left
                    (integral_mono hrad_pi_int (integrable_const _) hrad_le) zero_le_two)
                    (Real.sqrt_nonneg _)
              _ = 24 * ∫ r in Set.Ioc (0 : ℝ) (1 / ((k₀ : ℝ) + 1)), ψ r := by
                  rw [integral_const, probReal_univ, one_smul, h2δ_eq]
                  have hsqrt_ne : √((m + 1 : ℕ) : ℝ) ≠ 0 := by positivity
                  field_simp [hsqrt_ne]
                  ring
              _ ≤ (η / 3) * (min 1 ε).toReal := hk₀.1.le
          calc μ (A N_sub)
            _ = ENNReal.ofReal (μ.real (A N_sub)) := by
                rw [Measure.real_def, ENNReal.ofReal_toReal (measure_ne_top μ _)]
            _ ≤ ENNReal.ofReal (min 1 ε).toReal := ENNReal.ofReal_le_ofReal hreal_le
            _ = min 1 ε := ENNReal.ofReal_toReal
                ((min_le_left 1 ε).trans_lt ENNReal.one_lt_top).ne
            _ ≤ ε := min_le_right 1 ε
        have htend_A : Tendsto (fun N_sub : ℕ ↦ μ (A N_sub)) atTop (𝓝 (μ (⋃ N_sub : ℕ, A N_sub))) :=
          tendsto_measure_iUnion_atTop hA_mono
        calc (μ.map (empProcContinuous (m + 1) P X ℱ))
              {γ : C(EmpQuot ℱ, ℝ) | ∃ s t, dist s t < δ ∧ η ≤ dist (γ s) (γ t)}
          _ ≤ (μ.map (empProcContinuous (m + 1) P X ℱ)) E_open := measure_mono hbad_sub
          _ = μ (empProcContinuous (m + 1) P X ℱ ⁻¹' E_open) :=
              Measure.map_apply hmeas_m hE_open.measurableSet
          _ = μ (⋃ N_sub : ℕ, A N_sub) := by rw [hpre_eq]
          _ ≤ ε := le_of_tendsto htend_A (Eventually.of_forall hA_bound)

/-- **Dudley-to-Donsker Central Limit Theorem**: any measurable class `ℱ : Set (α →ᵇ ℝ)`
satisfying `HasPolyUniformLinfEntropy ℱ M C c` with `0 ≤ c < 2` is $P$-Donsker along any i.i.d.
sequence `X` with marginal law `P`. -/
theorem isPDonsker_of_hasPolyUniformLinfEntropy
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure α} [IsProbabilityMeasure P]
    {X : ℕ → Ω → α} {μ : Measure Ω} [IsProbabilityMeasure μ]
    (hX_meas : ∀ i, Measurable (X i)) (hX_ind : iIndepFun X μ) (hX_map : ∀ i, μ.map (X i) = P)
    {ℱ : Set (α →ᵇ ℝ)} (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    {M C c : ℝ} (hℱ_ent : HasPolyUniformLinfEntropy ℱ M C c) (hc0 : 0 ≤ c) (hc2 : c < 2) :
    IsPDonsker P X μ ℱ := by
  let _ := compactSpace_empQuot hℱ_ent.totallyBounded
  obtain ⟨G, hG_fdd, _⟩ :=
    existsUnique_empBridgeLaw_of_hasPolyUniformLinfEntropy (P := P) hℱ_meas hℱ_ent hc0 hc2
  refine ⟨hℱ_meas, hℱ_ent.totallyBounded, inferInstance, G, ?_, hG_fdd⟩
  rw [tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_fdd (dense_range_toEmpQuot ℱ)]
  refine ⟨isTightMeasureSet_empProcContinuous hX_meas hX_ind hX_map hℱ_meas hℱ_ent hc2,
    fun K_fin hK_sub ↦ ?_⟩
  classical
  let _ := Classical.decEq ℱ
  have hmem : ∀ q : K_fin, ∃ g : ℱ, toEmpQuot ℱ (subset_closure g.2) = q.1 := by
    intro q
    obtain ⟨g, hg⟩ := hK_sub q.2
    exact ⟨g, hg⟩
  choose g_of hg_of using hmem
  let J : Finset ℱ := Finset.univ.image g_of
  let L : EuclideanSpace ℝ J → (K_fin → ℝ) :=
    fun v q ↦ v ⟨g_of q, Finset.mem_image_of_mem g_of (Finset.mem_univ q)⟩
  have hL_cont : Continuous L :=
    continuous_pi fun q ↦ PiLp.continuous_apply 2 (fun _ : J ↦ ℝ)
      ⟨g_of q, Finset.mem_image_of_mem g_of (Finset.mem_univ q)⟩
  let S : Matrix J J ℝ := Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]
  have hS_psd : S.PosSemidef :=
    isCovarianceKernel_covariance P (fun j : ℱ ↦
      MemLp.of_bound (hℱ_meas j.1 j.2).aestronglyMeasurable ‖j.1‖
        (ae_of_all P j.1.norm_coe_le_norm)) J
  let ξ : ℕ → ℕ → Ω → EuclideanSpace ℝ J := fun n k ω ↦
    if k < n then
      WithLp.toLp 2 fun j : J ↦ (√(n : ℝ))⁻¹ * (j.1.1 (X k ω) - ∫ x, j.1.1 x ∂P)
    else 0
  have hξ_meas (n k : ℕ) : Measurable (ξ n k) := by
    by_cases hk : k < n
    · simp only [ξ, ite_eq_left_iff.mpr fun h ↦ absurd hk h]
      exact (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp (measurable_pi_iff.mpr fun j ↦
        measurable_const.mul (((hℱ_meas j.1.1 j.1.2).comp (hX_meas k)).sub measurable_const))
    · simp only [ξ, ite_eq_right_iff.mpr fun h ↦ absurd h hk]
      exact measurable_const
  let B_J : ℝ := ∑ j : J, (2 * ‖j.1.1‖) ^ 2
  have hB_J_nn : 0 ≤ B_J := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hξ_norm_sq (n k : ℕ) (ω : Ω) : ‖ξ n k ω‖ ^ 2 ≤ B_J * (n : ℝ)⁻¹ := by
    by_cases hk : k < n
    · simp only [ξ, ite_eq_left_iff.mpr fun h ↦ absurd hk h, EuclideanSpace.norm_sq_eq,
        Real.norm_eq_abs, sq_abs]
      calc ∑ j : J, ((√(n : ℝ))⁻¹ * (j.1.1 (X k ω) - ∫ x, j.1.1 x ∂P)) ^ 2
        _ = (n : ℝ)⁻¹ * ∑ j : J, (j.1.1 (X k ω) - ∫ x, j.1.1 x ∂P) ^ 2 := by
            simp_rw [mul_pow, inv_pow, Real.sq_sqrt (Nat.cast_nonneg n), ← Finset.mul_sum]
        _ ≤ (n : ℝ)⁻¹ * ∑ j : J, (2 * ‖j.1.1‖) ^ 2 := by
            refine mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun j _ ↦ ?_) (by positivity)
            have h1 : |j.1.1 (X k ω)| ≤ ‖j.1.1‖ := j.1.1.norm_coe_le_norm (X k ω)
            have h2 : |∫ x, j.1.1 x ∂P| ≤ ‖j.1.1‖ := by
              calc |∫ x, j.1.1 x ∂P|
                _ = ‖∫ x, j.1.1 x ∂P‖ := (Real.norm_eq_abs _).symm
                _ ≤ ∫ x, ‖j.1.1 x‖ ∂P := norm_integral_le_integral_norm _
                _ ≤ ∫ _x : α, ‖j.1.1‖ ∂P :=
                    integral_mono (integrable_coe_bounded P (hℱ_meas j.1.1 j.1.2)).norm
                      (integrable_const _) j.1.1.norm_coe_le_norm
                _ = ‖j.1.1‖ := by simp
            have habs : |j.1.1 (X k ω) - ∫ x, j.1.1 x ∂P| ≤ 2 * ‖j.1.1‖ :=
              (abs_sub _ _).trans (by linarith)
            exact sq_le_sq' (by linarith [abs_le.mp habs]) (by linarith [abs_le.mp habs])
        _ = B_J * (n : ℝ)⁻¹ := mul_comm _ _
    · dsimp only [ξ]
      rw [ite_eq_right_iff.mpr fun h ↦ absurd h hk, norm_zero, zero_pow (by norm_num)]
      positivity
  have hξ_Lp (n k : ℕ) (_ : k < n) : MemLp (ξ n k) 2 μ :=
    MemLp.of_bound (hξ_meas n k).aestronglyMeasurable (√(B_J * (n : ℝ)⁻¹))
      (ae_of_all μ fun ω ↦ Real.le_sqrt_of_sq_le (hξ_norm_sq n k ω))
  have hξ_ind (n : ℕ) : iIndepFun ((Finset.range n).restrict (ξ n)) μ := by
    have hind_range : iIndepFun ((Finset.range n).restrict X) μ :=
      iIndepFun.precomp (g := (Subtype.val : Finset.range n → ℕ)) Subtype.val_injective hX_ind
    refine hind_range.comp (fun (k : Finset.range n) (x : α) ↦
      if hkn : k.1 < n then WithLp.toLp 2 fun j : J ↦ (√(n : ℝ))⁻¹ * (j.1.1 x - ∫ y, j.1.1 y ∂P)
      else 0) (fun k ↦ ?_)
    by_cases hkn : k.1 < n
    · simp only [dite_eq_left hkn]
      exact (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp (measurable_pi_iff.mpr fun j ↦
        measurable_const.mul ((hℱ_meas j.1.1 j.1.2).sub measurable_const))
    · simp only [dite_eq_right hkn]
      exact measurable_const
  have hξ_mean (n k : ℕ) (hk : k < n) : ∫ ω, ξ n k ω ∂μ = 0 := by
    have hint : Integrable (ξ n k) μ := (hξ_Lp n k hk).integrable one_le_two
    ext j
    have hint_comp := (ContinuousLinearMap.proj (R := ℝ) j |>.comp
      (PiLp.continuousLinearEquiv 2 ℝ (fun _ : J ↦ ℝ)).toContinuousLinearMap).integral_comp_comm
      hint
    change (ContinuousLinearMap.proj (R := ℝ) j ∘SL
      (PiLp.continuousLinearEquiv 2 ℝ (fun _ : J ↦ ℝ)).toContinuousLinearMap)
      (∫ ω, ξ n k ω ∂μ) = 0
    rw [← hint_comp]
    have hξ_eq : (fun ω ↦ (ContinuousLinearMap.proj (R := ℝ) j ∘SL
        (PiLp.continuousLinearEquiv 2 ℝ (fun _ : J ↦ ℝ)).toContinuousLinearMap) (ξ n k ω)) =
        fun ω ↦ (√(n : ℝ))⁻¹ * (j.1.1 (X k ω) - ∫ x, j.1.1 x ∂P) := by
      ext ω
      simp only [ContinuousLinearMap.comp_apply, ContinuousLinearMap.proj_apply, ξ,
        ite_eq_left_iff.mpr fun h ↦ absurd hk h]
      rfl
    rw [hξ_eq]
    have hint_map : Integrable (j.1.1 : α → ℝ) (μ.map (X k)) := by
      rw [hX_map k]
      exact integrable_coe_bounded P (hℱ_meas j.1.1 j.1.2)
    have hint_g : Integrable (fun ω ↦ j.1.1 (X k ω)) μ :=
      (integrable_map_measure hint_map.aestronglyMeasurable (hX_meas k).aemeasurable).mp hint_map
    rw [integral_const_mul, integral_sub hint_g (integrable_const _), integral_const, probReal_univ,
      one_smul, ← integral_map (hX_meas k).aemeasurable
        (hℱ_meas j.1.1 j.1.2).aestronglyMeasurable (f := (j.1.1 : α → ℝ)),
      hX_map k, sub_self, mul_zero]
  have hξ_lind (ε : ℝ) (hε : 0 < ε) :
      Tendsto (fun n ↦ ∑ k ∈ Finset.range n, ∫ ω in {ω | ε < ‖ξ n k ω‖}, ‖ξ n k ω‖ ^ 2 ∂μ)
        atTop (𝓝 0) := by
    obtain ⟨N, hN⟩ := exists_nat_gt (B_J / ε ^ 2)
    refine tendsto_const_nhds.congr' ((eventually_ge_atTop (max N 1)).mono fun n hn ↦ ?_)
    have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr (lt_of_lt_of_le zero_lt_one (le_trans
      (le_max_right N 1) hn))
    have hBN : B_J / (n : ℝ) < ε ^ 2 := by
      have hnN : (N : ℝ) ≤ n := Nat.cast_le.mpr ((le_max_left N 1).trans hn)
      have h1 : B_J / ε ^ 2 < n := hN.trans_le hnN
      exact (div_lt_iff₀ hn_pos).mpr ((div_lt_iff₀ (sq_pos_of_pos hε)).mp h1 |>.trans_eq
        (mul_comm _ _))
    have hemp (k : ℕ) : {ω | ε < ‖ξ n k ω‖} = ∅ := by
      refine Set.eq_empty_of_forall_notMem fun ω hω ↦ ?_
      have hsq1 : ε ^ 2 < ‖ξ n k ω‖ ^ 2 :=
        sq_lt_sq' (by linarith [norm_nonneg (ξ n k ω)]) hω
      have hsq2 : ‖ξ n k ω‖ ^ 2 ≤ B_J / (n : ℝ) :=
        (hξ_norm_sq n k ω).trans_eq (div_eq_mul_inv _ _).symm
      linarith
    simp [hemp]
  have hξ_cov (a b : J) :
      Tendsto (fun n ↦ ∑ k ∈ Finset.range n, ∫ ω, ξ n k ω a * ξ n k ω b ∂μ) atTop (𝓝 (S a b)) := by
    refine tendsto_const_nhds.congr' ((eventually_ge_atTop 1).mono fun n hn ↦ ?_)
    have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    have hterm (k : ℕ) (hk : k ∈ Finset.range n) :
        ∫ ω, ξ n k ω a * ξ n k ω b ∂μ = (n : ℝ)⁻¹ * S a b := by
      have hk' : k < n := Finset.mem_range.mp hk
      simp only [ξ, ite_eq_left_iff.mpr fun h ↦ absurd hk' h, PiLp.toLp_apply]
      have hmul_eq : (fun ω ↦ ((√(n : ℝ))⁻¹ * (a.1.1 (X k ω) - ∫ x, a.1.1 x ∂P)) *
            ((√(n : ℝ))⁻¹ * (b.1.1 (X k ω) - ∫ x, b.1.1 x ∂P))) =
          fun ω ↦ (n : ℝ)⁻¹ * ((a.1.1 (X k ω) - ∫ x, a.1.1 x ∂P) *
            (b.1.1 (X k ω) - ∫ x, b.1.1 x ∂P)) := by
        ext ω
        rw [show (√(n : ℝ))⁻¹ * (a.1.1 (X k ω) - ∫ x, a.1.1 x ∂P) *
            ((√(n : ℝ))⁻¹ * (b.1.1 (X k ω) - ∫ x, b.1.1 x ∂P)) =
            ((√(n : ℝ))⁻¹ * (√(n : ℝ))⁻¹) * ((a.1.1 (X k ω) - ∫ x, a.1.1 x ∂P) *
              (b.1.1 (X k ω) - ∫ x, b.1.1 x ∂P)) by ring,
          ← mul_inv, Real.mul_self_sqrt (Nat.cast_nonneg n)]
      rw [hmul_eq, integral_const_mul]
      congr 1
      have hmap_ab :
          ∫ ω, (a.1.1 (X k ω) - ∫ x, a.1.1 x ∂P) * (b.1.1 (X k ω) - ∫ x, b.1.1 x ∂P) ∂μ =
            ∫ x, (a.1.1 x - ∫ y, a.1.1 y ∂P) * (b.1.1 x - ∫ y, b.1.1 y ∂P) ∂P := by
        have hm_ab : Measurable (fun x : α ↦ (a.1.1 x - ∫ y, a.1.1 y ∂P) *
            (b.1.1 x - ∫ y, b.1.1 y ∂P)) :=
          ((hℱ_meas a.1.1 a.1.2).sub measurable_const).mul
            ((hℱ_meas b.1.1 b.1.2).sub measurable_const)
        rw [← integral_map (hX_meas k).aemeasurable hm_ab.aestronglyMeasurable
          (f := fun x : α ↦ (a.1.1 x - ∫ y, a.1.1 y ∂P) * (b.1.1 x - ∫ y, b.1.1 y ∂P)),
          hX_map k]
      rw [hmap_ab]
      rfl
    dsimp only
    rw [Finset.sum_congr rfl hterm, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
      ← mul_assoc, mul_inv_cancel₀ hn_pos.ne', one_mul]
  have hclt_lp := tendstoInDistribution_sum_multivariateGaussian_of_lindeberg
    hS_psd hξ_Lp hξ_ind hξ_mean hξ_lind hξ_cov (hG_fdd J)
  have hcomp_emp (n : ℕ) :
      ContinuousMap.evalFinset K_fin ∘ empProcContinuous n P X ℱ =
        L ∘ (fun ω ↦ ∑ k ∈ Finset.range n, ξ n k ω) := by
    ext ω q
    simp only [Function.comp_apply, ContinuousMap.evalFinset_apply, L]
    rw [← hg_of q, empProcContinuous_apply hℱ_meas n ω (subset_closure (g_of q).2), empProcFun_def]
    let jq : J := ⟨g_of q, Finset.mem_image_of_mem g_of (Finset.mem_univ q)⟩
    have hsum_k : (∑ k ∈ Finset.range n, ξ n k ω) jq =
        ∑ k ∈ Finset.range n,
          (√(n : ℝ))⁻¹ * ((g_of q).1 (X k ω) - ∫ x, (g_of q).1 x ∂P) := by
      rw [WithLp.ofLp_sum, Finset.sum_apply]
      refine Finset.sum_congr rfl fun k hk ↦ ?_
      have hk' : k < n := Finset.mem_range.mp hk
      change (ξ n k ω) jq = _
      dsimp only [ξ]
      rw [ite_eq_left_iff.mpr fun h ↦ absurd hk' h, PiLp.toLp_apply]
    rw [hsum_k]
    rcases Nat.eq_zero_or_pos n with rfl | hn_pos
    · simp
    · have hn_pos' : (0 : ℝ) < n := Nat.cast_pos.mpr hn_pos
      simp_rw [← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range,
        nsmul_eq_mul]
      have hsqrt_ne : √(n : ℝ) ≠ 0 := by positivity
      calc √(n : ℝ) * ((n : ℝ)⁻¹ * ∑ x ∈ Finset.range n, (g_of q).1 (X x ω) - ∫ x, (g_of q).1 x ∂P)
        _ = (√(n : ℝ))⁻¹ * (∑ x ∈ Finset.range n, (g_of q).1 (X x ω) -
              (n : ℝ) * ∫ x, (g_of q).1 x ∂P) := by
            have hinv : (n : ℝ)⁻¹ = (√(n : ℝ))⁻¹ * (√(n : ℝ))⁻¹ := by
              rw [← mul_inv, Real.mul_self_sqrt hn_pos'.le]
            rw [hinv]
            field_simp [hsqrt_ne]
            rw [Real.sq_sqrt hn_pos'.le]
            ring
  have hcomp_lim : ContinuousMap.evalFinset K_fin ∘ (id : C(EmpQuot ℱ, ℝ) → C(EmpQuot ℱ, ℝ)) =
      L ∘ (fun γ : C(EmpQuot ℱ, ℝ) ↦
        WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2))) := by
    ext γ q
    simp [L, hg_of q]
  rw [show (fun n ↦ ContinuousMap.evalFinset K_fin ∘ empProcContinuous n P X ℱ) =
      fun n ↦ L ∘ (fun ω ↦ ∑ k ∈ Finset.range n, ξ n k ω) from funext hcomp_emp,
    hcomp_lim]
  exact hclt_lp.continuous_comp hL_cont

end DudleyCLT

end ProbabilityTheory
