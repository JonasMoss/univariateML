module

public import PaperLib.Probability.Independence.KolmogorovMaximal.Basic
public import Mathlib.MeasureTheory.Integral.Bochner.Basic

import Mathlib.Probability.Independence.Integration
import TauCeti.MeasureTheory.Function.L2Space

/-!
# Kolmogorov's $L^2$ Maximal Inequality and the Khinchin–Kolmogorov One-Series Theorem

Stopped-prefix $L^2$ orthogonality in $\mathbb{R}^d$ yields Kolmogorov's maximal inequality in
product and ratio forms on both prefixes `[0, N)` and intervals `[n, n + M]`, the
Khinchin–Kolmogorov one-series almost-sure convergence theorem under summable second moments, the
stopped-variance upper bound for uniformly bounded centered increments, and the resulting
necessary-and-sufficient variance summability characterization.

## Main declarations

* `ProbabilityTheory.mul_measureReal_exists_le_norm_sum_range_le`,
  `ProbabilityTheory.measureReal_exists_le_norm_sum_range_le`,
  `ProbabilityTheory.mul_measureReal_exists_le_norm_sum_Icc_le`,
  `ProbabilityTheory.measureReal_exists_le_norm_sum_Icc_le`: Kolmogorov's maximal inequality in
  product and ratio forms on `[0, N)` and `[n, n + M]`.
* `ProbabilityTheory.ae_exists_tendsto_sum_range_of_summable_norm_sq`,
  `ProbabilityTheory.measureReal_preExitLe_mul_sum_integral_norm_sq_le`,
  `ProbabilityTheory.summable_integral_norm_sq_of_ae_exists_tendsto_sum_range`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_iff_summable_norm_sq_of_ae_le`:
  Khinchin–Kolmogorov one-series theorem, stopped-variance bound, and bounded $L^2$ equivalence.
-/

public section

section KolmogorovMaximalAndOneSeries
open MeasureTheory Filter Set
open scoped Topology NNReal ENNReal RealInnerProductSpace
namespace ProbabilityTheory

private lemma sum_range_prefix_ite {α : Type*} [AddCommMonoid α] (f : ℕ → α) {k j : ℕ}
    (hj : j ≤ k) :
    (∑ i : Finset.range k, if (i : ℕ) < j then f i else 0) = ∑ i ∈ Finset.range j, f i := by
  rw [Finset.sum_coe_sort (Finset.range k) (fun i ↦ if i < j then f i else 0), ← Finset.sum_filter]
  congr 1; ext i; simp only [Finset.mem_filter, Finset.mem_range]; omega

private lemma sum_range_succ_add_eq_sum_Icc {α : Type*} [AddCommMonoid α] (f : ℕ → α) (n j : ℕ) :
    ∑ i ∈ Finset.range (j + 1), f (n + i) = ∑ i ∈ Finset.Icc n (n + j), f i := by
  refine Finset.sum_bij (fun i _ ↦ n + i)
    (fun i hi ↦ by simp only [Finset.mem_range, Finset.mem_Icc] at hi ⊢; omega)
    (fun _ _ _ _ h ↦ by omega)
    (fun m hm ↦ ⟨m - n, by simp only [Finset.mem_Icc, Finset.mem_range] at hm ⊢; omega,
      by simp only [Finset.mem_Icc] at hm; omega⟩) (fun _ _ ↦ rfl)

private lemma sum_range_stopped_eq {Ω α : Type*} [AddCommMonoid α] {A : ℕ → Set Ω}
    {Y : ℕ → Ω → α} {N τ : ℕ} {ω : Ω} (hτ_le : τ ≤ N) (h_in : ∀ k < τ, ω ∈ A k)
    (h_out : ∀ k, τ ≤ k → k < N → ω ∉ A k) :
    ∑ k ∈ Finset.range N, (A k).indicator (Y k) ω = ∑ i ∈ Finset.range τ, Y i ω := by
  rw [← Finset.sum_range_add_sum_Ico _ hτ_le,
    Finset.sum_congr rfl (fun k hk ↦ Set.indicator_of_mem (h_in k (Finset.mem_range.mp hk)) (Y k)),
    Finset.sum_eq_zero (fun k hk ↦
      Set.indicator_of_notMem (h_out k (Finset.mem_Ico.mp hk).1 (Finset.mem_Ico.mp hk).2) (Y k)),
    add_zero]

private lemma continuous_prefixSum_ite {E : Type*} [SeminormedAddCommGroup E] (k j : ℕ) :
    Continuous (fun x : Finset.range k → E ↦
      ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖) := by
  refine continuous_norm.comp (continuous_finsetSum Finset.univ fun i _ ↦ ?_)
  by_cases hij : (i : ℕ) < j
  · simpa only [hij, ↓reduceIte] using continuous_apply i
  · simpa only [hij, ↓reduceIte] using continuous_const

private lemma preExit_eq_preimage {Ω E : Type*} [SeminormedAddCommGroup E] (p : ℝ → Prop)
    (X : ℕ → Ω → E) (k : ℕ) :
    {ω : Ω | ∀ j ≤ k, p ‖∑ i ∈ Finset.range j, X i ω‖} = (fun ω (i : Finset.range k) ↦ X i ω) ⁻¹'
      (⋂ j ∈ Finset.range (k + 1),
        {x : Finset.range k → E | p ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖}) := by
  ext ω; simp only [mem_preimage, mem_iInter, Finset.mem_range, Nat.lt_succ_iff, Set.mem_ofPred_eq]
  exact ⟨fun h j hj ↦ (sum_range_prefix_ite (fun i ↦ X i ω) hj).symm ▸ h j hj,
    fun h j hj ↦ sum_range_prefix_ite (fun i ↦ X i ω) hj ▸ h j hj⟩

private lemma measurableSet_preExitLt_prefix {E : Type*} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E] (ε : ℝ) (k : ℕ) :
    MeasurableSet (⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → E | ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ < ε}) :=
  Finset.measurableSet_biInter _ fun j _ ↦
    (isOpen_lt (continuous_prefixSum_ite k j) continuous_const).measurableSet

private lemma measurableSet_preExitLe_prefix {E : Type*} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E] (M : ℝ) (k : ℕ) :
    MeasurableSet (⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → E | ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ ≤ M}) :=
  Finset.measurableSet_biInter _ fun j _ ↦
    (isClosed_le (continuous_prefixSum_ite k j) continuous_const).measurableSet

variable {Ω : Type*} [MeasurableSpace Ω] {d : ℕ}

private lemma exists_measurable_ae_eq_indepFun {E : Type*} [MeasurableSpace E] {μ : Measure Ω}
    {X : ℕ → Ω → E} (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) :
    ∃ X' : ℕ → Ω → E, (∀ k, Measurable (X' k)) ∧ (∀ k, X' k =ᵐ[μ] X k) ∧ iIndepFun X' μ :=
  ⟨fun k ↦ (hX k).mk (X k), fun k ↦ (hX k).measurable_mk,
    fun k ↦ (hX k).ae_eq_mk.symm, hind.congr fun k ↦ (hX k).ae_eq_mk⟩

private lemma tendsto_measureReal_iUnion_of_monotone {μ : Measure Ω} [IsFiniteMeasure μ]
    {A : ℕ → Set Ω} (hmono : Monotone A) :
    Tendsto (fun n ↦ μ.real (A n)) atTop (𝓝 (μ.real (⋃ n, A n))) :=
  (ENNReal.tendsto_toReal (measure_ne_top μ (⋃ n, A n))).comp (tendsto_measure_iUnion_atTop hmono)

private lemma ae_exists_tendsto_of_tail_null {μ : Measure Ω}
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (htail : ∀ m : ℕ, μ (⋂ n : ℕ,
      {ω : Ω | ∃ j : ℕ, ((m : ℝ) + 1)⁻¹ ≤ ‖∑ i ∈ Finset.Icc n (n + j), X i ω‖}) = 0) :
    ∀ᵐ ω ∂μ, ∃ s : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 s) := by
  have h_all : ∀ᵐ ω ∂μ, ∀ m : ℕ, ∃ n : ℕ, ∀ j : ℕ,
      ‖∑ i ∈ Finset.Icc n (n + j), X i ω‖ < ((m : ℝ) + 1)⁻¹ := by
    rw [ae_all_iff]; intro m
    filter_upwards [compl_mem_ae_iff.mpr (by simpa only [compl_compl] using htail m)] with ω hω
    rw [mem_compl_iff, mem_iInter, not_forall] at hω; obtain ⟨n, hn⟩ := hω
    simp only [Set.mem_ofPred_eq, not_exists, not_le] at hn; exact ⟨n, hn⟩
  filter_upwards [h_all] with ω hω
  refine cauchySeq_tendsto_of_complete (Metric.cauchySeq_iff'.mpr fun ε hε ↦ ?_)
  obtain ⟨m, hm⟩ := exists_nat_gt (2 / ε)
  have hm_pos : (0 : ℝ) < (m : ℝ) + 1 := by positivity
  have h_inv_lt : 2 * ((m : ℝ) + 1)⁻¹ < ε := by
    rw [← div_eq_mul_inv, div_lt_iff₀ hm_pos]; linarith [(div_lt_iff₀ hε).mp hm]
  obtain ⟨n, hn⟩ := hω m; refine ⟨n, fun k hk ↦ ?_⟩; rw [dist_eq_norm]
  by_cases hkn : k = n
  · subst hkn; simp [hε]
  · have h_eq : Finset.Ico n k = Finset.Icc n (n + (k - 1 - n)) := by
      ext i; simp only [Finset.mem_Ico, Finset.mem_Icc]; omega
    rw [show (∑ i ∈ Finset.range k, X i ω) - (∑ i ∈ Finset.range n, X i ω) =
        ∑ i ∈ Finset.Icc n (n + (k - 1 - n)), X i ω by
      rw [← h_eq, ← Finset.sum_range_add_sum_Ico _ hk, add_sub_cancel_left]]
    exact (hn (k - 1 - n)).trans (by linarith [inv_pos.mpr hm_pos])

private lemma indepFun_prefix_tuple {μ : Measure Ω} {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX_meas : ∀ i, Measurable (X i)) (hind : iIndepFun X μ) (k : ℕ) :
    IndepFun (fun ω' (i : Finset.range k) ↦ X i ω') (X k) μ := by
  simpa only [Function.comp_def, id_eq] using
    (hind.indepFun_finset (Finset.range k) {k}
      (Finset.disjoint_singleton_right.mpr (by simp)) hX_meas).comp
      measurable_id (measurable_pi_apply ⟨k, Finset.mem_singleton_self k⟩)

private lemma integral_norm_sq_indicator_prefix {μ : Measure Ω}
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hX_meas : ∀ i, Measurable (X i))
    (hind : iIndepFun X μ) (hLp : ∀ i, MemLp (X i) 2 μ) (k : ℕ)
    {B : Set (Finset.range k → EuclideanSpace ℝ (Fin d))} (hB : MeasurableSet B) :
    ∫ ω, ‖((fun ω' (i : Finset.range k) ↦ X i ω') ⁻¹' B).indicator (X k) ω‖ ^ 2 ∂μ =
      μ.real ((fun ω' (i : Finset.range k) ↦ X i ω') ⁻¹' B) * ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  set A : Set Ω := (fun ω' (i : Finset.range k) ↦ X i ω') ⁻¹' B
  have hA_meas : MeasurableSet A := hB.preimage (Measurable.of_eval fun i ↦ hX_meas i)
  have h_ind_real : IndepFun (A.indicator (fun _ : Ω ↦ (1 : ℝ))) (fun ω ↦ ‖X k ω‖ ^ 2) μ := by
    have h_eq : A.indicator (fun _ : Ω ↦ (1 : ℝ)) =
        (B.indicator fun _ ↦ (1 : ℝ)) ∘ (fun ω' (i : Finset.range k) ↦ X i ω') := by
      ext ω; by_cases hx : (fun i : Finset.range k ↦ X i ω) ∈ B <;> simp [A, hx]
    exact h_eq ▸ (indepFun_prefix_tuple hX_meas hind k).comp (measurable_const.indicator hB)
      ((continuous_pow 2).measurable.comp continuous_norm.measurable)
  rw [show (fun ω ↦ ‖A.indicator (X k) ω‖ ^ 2) =
      fun ω ↦ A.indicator (fun _ : Ω ↦ (1 : ℝ)) ω * ‖X k ω‖ ^ 2 by
      ext ω; by_cases hω : ω ∈ A <;> simp [hω],
    h_ind_real.integral_fun_mul_eq_mul_integral
      (measurable_const.indicator hA_meas).aestronglyMeasurable
      ((hLp k).integrable_norm_pow (by norm_num)).aestronglyMeasurable,
    integral_indicator_const _ hA_meas, smul_eq_mul, mul_one]

private lemma integral_inner_indicator_prefix_eq_zero {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hX_meas : ∀ j, Measurable (X j))
    (hind : iIndepFun X μ) (hLp : ∀ j, MemLp (X j) 2 μ) (hmean : ∀ j, ∫ ω, X j ω ∂μ = 0)
    {i k : ℕ} (hik : i < k)
    {Bi : Set (Finset.range i → EuclideanSpace ℝ (Fin d))} (hBi : MeasurableSet Bi)
    {Bk : Set (Finset.range k → EuclideanSpace ℝ (Fin d))} (hBk : MeasurableSet Bk) :
    ∫ ω, ⟪((fun ω' (j : Finset.range i) ↦ X j ω') ⁻¹' Bi).indicator (X i) ω,
      ((fun ω' (j : Finset.range k) ↦ X j ω') ⁻¹' Bk).indicator (X k) ω⟫ ∂μ = 0 := by
  set Ai : Set Ω := (fun ω' (j : Finset.range i) ↦ X j ω') ⁻¹' Bi
  set Ak : Set Ω := (fun ω' (j : Finset.range k) ↦ X j ω') ⁻¹' Bk
  let S : Set (Finset.range k → EuclideanSpace ℝ (Fin d)) :=
    {x | (fun j : Finset.range i ↦ x ⟨j.1, Finset.mem_range.mpr
      (lt_trans (Finset.mem_range.mp j.2) hik)⟩) ∈ Bi ∧ x ∈ Bk}
  let G : (Finset.range k → EuclideanSpace ℝ (Fin d)) → EuclideanSpace ℝ (Fin d) :=
    S.indicator fun x ↦ x ⟨i, Finset.mem_range.mpr hik⟩
  have h_proj : Measurable (fun x : Finset.range k → EuclideanSpace ℝ (Fin d) ↦
      fun j : Finset.range i ↦ x ⟨j.1, Finset.mem_range.mpr
        (lt_trans (Finset.mem_range.mp j.2) hik)⟩) :=
    Measurable.of_eval fun _ ↦ measurable_pi_apply _
  have hG_meas : Measurable G := (measurable_pi_apply _).indicator ((hBi.preimage h_proj).inter hBk)
  let U : Ω → EuclideanSpace ℝ (Fin d) := G ∘ (fun ω' (j : Finset.range k) ↦ X j ω')
  have h_ind_UX : IndepFun U (X k) μ :=
    (indepFun_prefix_tuple hX_meas hind k).comp hG_meas measurable_id
  have hU_int : Integrable U μ := by
    refine ((hLp i).integrable one_le_two).norm.mono'
      (hG_meas.comp (Measurable.of_eval fun j ↦ hX_meas j)).aestronglyMeasurable ?_
    filter_upwards with ω; simp only [U, Function.comp_apply, G]
    by_cases hS : (fun j : Finset.range k ↦ X j ω) ∈ S <;> simp [hS, norm_nonneg]
  have h_pt : (fun ω ↦ ⟪Ai.indicator (X i) ω, Ak.indicator (X k) ω⟫) =
      fun ω ↦ innerSL ℝ (U ω) (X k ω) := by
    ext ω; simp only [innerSL_apply_apply, U, Function.comp_apply, G]
    by_cases h1 : (fun j : Finset.range i ↦ X j ω) ∈ Bi <;>
      by_cases h2 : (fun j : Finset.range k ↦ X j ω) ∈ Bk <;> simp [S, Ai, Ak, h1, h2]
  rw [h_pt, h_ind_UX.integral_bilin hU_int ((hLp k).integrable one_le_two) (innerSL ℝ),
    hmean k, map_zero]

private lemma integral_norm_sq_sum_indicator_prefix {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hX_meas : ∀ j, Measurable (X j))
    (hind : iIndepFun X μ) (hLp : ∀ j, MemLp (X j) 2 μ) (hmean : ∀ j, ∫ ω, X j ω ∂μ = 0)
    (B : ∀ k, Set (Finset.range k → EuclideanSpace ℝ (Fin d)))
    (hB : ∀ k, MeasurableSet (B k)) (N : ℕ) :
    ∫ ω, ‖∑ k ∈ Finset.range N,
      ((fun ω' (j : Finset.range k) ↦ X j ω') ⁻¹' B k).indicator (X k) ω‖ ^ 2 ∂μ =
      ∑ k ∈ Finset.range N,
        μ.real ((fun ω' (j : Finset.range k) ↦ X j ω') ⁻¹' B k) * ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  let Z : ℕ → Ω → EuclideanSpace ℝ (Fin d) :=
    fun k ↦ ((fun ω' (j : Finset.range k) ↦ X j ω') ⁻¹' B k).indicator (X k)
  have hZ_Lp : ∀ k, MemLp (Z k) 2 μ := fun k ↦
    (hLp k).indicator ((hB k).preimage (Measurable.of_eval fun j ↦ hX_meas j)).nullMeasurableSet
  induction N with
  | zero => simp
  | succ N ih =>
    have hsum_Lp : MemLp (fun ω ↦ ∑ k ∈ Finset.range N, Z k ω) 2 μ := by
      rw [show (fun ω ↦ ∑ k ∈ Finset.range N, Z k ω) = ∑ k ∈ Finset.range N, Z k by ext; simp]
      exact memLp_finsetSum' _ fun k _ ↦ hZ_Lp k
    have hS2 : Integrable (fun ω ↦ ‖∑ k ∈ Finset.range N, Z k ω‖ ^ 2) μ :=
      hsum_Lp.integrable_norm_pow (by norm_num)
    have hZN2 : Integrable (fun ω ↦ ‖Z N ω‖ ^ 2) μ := (hZ_Lp N).integrable_norm_pow (by norm_num)
    have hS2_add : Integrable (fun ω ↦ ‖∑ k ∈ Finset.range N, Z k ω‖ ^ 2 + ‖Z N ω‖ ^ 2) μ :=
      hS2.add hZN2
    have h_inner_int : Integrable (fun ω ↦ ⟪∑ k ∈ Finset.range N, Z k ω, Z N ω⟫) μ :=
      hsum_Lp.integrable_inner (hZ_Lp N)
    have h_cross : ∫ ω, ⟪∑ k ∈ Finset.range N, Z k ω, Z N ω⟫ ∂μ = 0 := by
      rw [show (fun ω ↦ ⟪∑ k ∈ Finset.range N, Z k ω, Z N ω⟫) =
          fun ω ↦ ∑ k ∈ Finset.range N, ⟪Z k ω, Z N ω⟫ from funext fun _ ↦ sum_inner _ _ _,
        integral_finsetSum _ fun k _ ↦ (hZ_Lp k).integrable_inner (hZ_Lp N)]
      exact Finset.sum_eq_zero fun k hk ↦ integral_inner_indicator_prefix_eq_zero
        hX_meas hind hLp hmean (Finset.mem_range.mp hk) (hB k) (hB N)
    change ∫ ω, ‖∑ k ∈ Finset.range (N + 1), Z k ω‖ ^ 2 ∂μ = _
    rw [show (fun ω ↦ ‖∑ k ∈ Finset.range (N + 1), Z k ω‖ ^ 2) =
        fun ω ↦ (‖∑ k ∈ Finset.range N, Z k ω‖ ^ 2 + ‖Z N ω‖ ^ 2) +
          2 * ⟪∑ k ∈ Finset.range N, Z k ω, Z N ω⟫ by
        ext ω; rw [Finset.sum_range_succ, norm_add_sq_real]; ring,
      integral_add hS2_add (h_inner_int.const_mul 2), integral_add hS2 hZN2,
      integral_const_mul, h_cross, mul_zero, add_zero, Finset.sum_range_succ, ih,
      integral_norm_sq_indicator_prefix hX_meas hind hLp N (hB N)]

/-- Product form of **Kolmogorov's Maximal Inequality** in $\mathbb{R}^d$: for mutually independent,
mean-zero, square-integrable random vectors $X_0, \dots, X_{N - 1}$ and any $\varepsilon \ge 0$,
$\varepsilon^2\,\mu_{\mathbb{R}}(\{\exists k \le N,\; \|\sum_{i < k} X_i\| \ge \varepsilon\})
\le \sum_{k < N} \int_\Omega \|X_k\|^2\,\mathrm{d}\mu$. -/
theorem mul_measureReal_exists_le_norm_sum_range_le {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hind : iIndepFun X μ) (hLp : ∀ k, MemLp (X k) 2 μ)
    (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) (N : ℕ) {ε : ℝ} (hε : 0 ≤ ε) :
    ε ^ 2 * μ.real {ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, X i ω‖} ≤
      ∑ k ∈ Finset.range N, ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  obtain ⟨X', hX'_meas, hX'_eq, hind'⟩ :=
    exists_measurable_ae_eq_indepFun (fun k ↦ (hLp k).aemeasurable) hind
  have hLp' : ∀ k, MemLp (X' k) 2 μ := fun k ↦ (hLp k).ae_eq (hX'_eq k).symm
  have hmean' : ∀ k, ∫ ω, X' k ω ∂μ = 0 := fun k ↦ integral_congr_ae (hX'_eq k) ▸ hmean k
  have hnorm_eq : ∀ k, ∫ ω, ‖X' k ω‖ ^ 2 ∂μ = ∫ ω, ‖X k ω‖ ^ 2 ∂μ := fun k ↦
    integral_congr_ae (by filter_upwards [hX'_eq k] with _ hω; rw [hω])
  rw [measureReal_congr (by filter_upwards [ae_all_iff.mpr hX'_eq] with ω hω; simp only [hω] :
    ({ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, X i ω‖} : Set Ω) =ᵐ[μ]
      {ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, X' i ω‖})]; simp_rw [← hnorm_eq]
  let B : ∀ k, Set (Finset.range k → EuclideanSpace ℝ (Fin d)) := fun k ↦
    ⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → EuclideanSpace ℝ (Fin d) |
        ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ < ε}
  let A : ℕ → Set Ω := fun k ↦ (fun ω' (j : Finset.range k) ↦ X' j ω') ⁻¹' B k
  have hA_eq : ∀ k, A k = preExitLt X' ε k := fun k ↦
    (preExit_eq_preimage (· < ε) X' k).symm.trans (preExitLt_def X' ε k).symm
  let E : Set Ω := {ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, X' i ω‖}
  have hE_meas : MeasurableSet E := by
    rw [show E = (A N)ᶜ by ext ω; simp [E, hA_eq N], hA_eq N]
    exact (measurableSet_preExitLt hX'_meas ε N).compl
  let W : Ω → EuclideanSpace ℝ (Fin d) := fun ω ↦ ∑ k ∈ Finset.range N, (A k).indicator (X' k) ω
  have hW_norm : ∀ ω ∈ E, ε ^ 2 ≤ ‖W ω‖ ^ 2 := by
    intro ω hω; classical
    let τ := Nat.find hω
    have hτ_spec : τ ≤ N ∧ ε ≤ ‖∑ i ∈ Finset.range τ, X' i ω‖ := Nat.find_spec hω
    have hτ_min : ∀ j < τ, ‖∑ i ∈ Finset.range j, X' i ω‖ < ε := fun j hj ↦ by
      by_contra h_ge; exact Nat.find_min hω hj ⟨hj.le.trans hτ_spec.1, le_of_not_gt h_ge⟩
    rw [show W ω = ∑ i ∈ Finset.range τ, X' i ω from sum_range_stopped_eq hτ_spec.1
      (fun k hk ↦ by rw [hA_eq k, mem_preExitLt_iff]; exact fun j hj ↦ hτ_min j (hj.trans_lt hk))
      (fun k hτk _ ↦ by rw [hA_eq k, mem_preExitLt_iff]; push Not; exact ⟨τ, hτk, hτ_spec.2⟩)]
    exact pow_le_pow_left₀ hε hτ_spec.2 2
  have hW_Lp : MemLp W 2 μ := by
    rw [show W = ∑ k ∈ Finset.range N, (A k).indicator (X' k) by ext ω; simp [W]]
    exact memLp_finsetSum' _ fun k _ ↦
      (hLp' k).indicator (hA_eq k ▸ measurableSet_preExitLt hX'_meas ε k).nullMeasurableSet
  calc ε ^ 2 * μ.real E
      = ∫ ω, E.indicator (fun _ ↦ ε ^ 2) ω ∂μ := by
        rw [integral_indicator_const _ hE_meas, smul_eq_mul, mul_comm]
    _ ≤ ∫ ω, ‖W ω‖ ^ 2 ∂μ :=
        integral_mono (integrable_const (ε ^ 2) |>.indicator hE_meas)
          (hW_Lp.integrable_norm_pow (by norm_num)) fun ω ↦ by
            by_cases hω : ω ∈ E
            · simpa [hω] using hW_norm ω hω
            · simp [hω]
    _ = ∑ k ∈ Finset.range N, μ.real (A k) * ∫ ω, ‖X' k ω‖ ^ 2 ∂μ :=
        integral_norm_sq_sum_indicator_prefix hX'_meas hind' hLp' hmean' B
          (fun k ↦ measurableSet_preExitLt_prefix ε k) N
    _ ≤ ∑ k ∈ Finset.range N, ∫ ω, ‖X' k ω‖ ^ 2 ∂μ :=
        Finset.sum_le_sum fun k _ ↦ by
          have hprob : μ.real (A k) ≤ 1 :=
            (measureReal_mono (Set.subset_univ (A k))).trans_eq probReal_univ
          have hnonneg : 0 ≤ ∫ ω, ‖X' k ω‖ ^ 2 ∂μ := integral_nonneg fun _ ↦ sq_nonneg _
          nlinarith

/-- Ratio form of **Kolmogorov's Maximal Inequality** in $\mathbb{R}^d$: for mutually independent,
mean-zero, square-integrable random vectors $X_0, \dots, X_{N - 1}$ and any $\varepsilon > 0$,
$\mu_{\mathbb{R}}(\{\exists k \le N,\; \|\sum_{i < k} X_i\| \ge \varepsilon\}) \le
\varepsilon^{-2} \sum_{k < N} \int_\Omega \|X_k\|^2\,\mathrm{d}\mu$. -/
theorem measureReal_exists_le_norm_sum_range_le {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hind : iIndepFun X μ) (hLp : ∀ k, MemLp (X k) 2 μ)
    (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) (N : ℕ) {ε : ℝ} (hε : 0 < ε) :
    μ.real {ω : Ω | ∃ k ≤ N, ε ≤ ‖∑ i ∈ Finset.range k, X i ω‖} ≤
      ε⁻¹ ^ 2 * ∑ k ∈ Finset.range N, ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  have h := mul_le_mul_of_nonneg_left
    (mul_measureReal_exists_le_norm_sum_range_le hind hLp hmean N hε.le)
    (by positivity : (0 : ℝ) ≤ ε⁻¹ ^ 2)
  rwa [inv_pow, ← mul_assoc, inv_mul_cancel₀ (sq_pos_of_pos hε).ne', one_mul, ← inv_pow] at h

/-- Interval product form of **Kolmogorov's Maximal Inequality** over $[n, n + M]$ for any
$\varepsilon \ge 0$:
$\varepsilon^2\,\mu_{\mathbb{R}}(\{\exists j \le M,\; \|\sum_{i = n}^{n + j} X_i\| \ge
\varepsilon\}) \le \sum_{k = n}^{n + M} \int_\Omega \|X_k\|^2\,\mathrm{d}\mu$. -/
theorem mul_measureReal_exists_le_norm_sum_Icc_le {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hind : iIndepFun X μ) (hLp : ∀ k, MemLp (X k) 2 μ)
    (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) (n M : ℕ) {ε : ℝ} (hε : 0 ≤ ε) :
    ε ^ 2 * μ.real {ω : Ω | ∃ j ≤ M, ε ≤ ‖∑ i ∈ Finset.Icc n (n + j), X i ω‖} ≤
      ∑ k ∈ Finset.Icc n (n + M), ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  by_cases hε0 : ε = 0
  · subst hε0; simpa using Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _
  · have hε_pos : 0 < ε := lt_of_le_of_ne hε (Ne.symm hε0)
    let Y : ℕ → Ω → EuclideanSpace ℝ (Fin d) := fun i ↦ X (n + i)
    have h := mul_measureReal_exists_le_norm_sum_range_le (X := Y)
      (hind.precomp (add_right_injective n)) (fun i ↦ hLp (n + i)) (fun i ↦ hmean (n + i))
      (M + 1) hε
    have hset : {ω : Ω | ∃ j ≤ M, ε ≤ ‖∑ i ∈ Finset.Icc n (n + j), X i ω‖} =
        {ω : Ω | ∃ k ≤ M + 1, ε ≤ ‖∑ i ∈ Finset.range k, Y i ω‖} := by
      ext ω; simp only [Set.mem_ofPred_eq, Y]; constructor
      · rintro ⟨j, hj, hnorm⟩
        exact ⟨j + 1, by omega, by rwa [sum_range_succ_add_eq_sum_Icc (fun i ↦ X i ω) n j]⟩
      · rintro ⟨_ | j, hk, hnorm⟩
        · simp only [Finset.range_zero, Finset.sum_empty, norm_zero] at hnorm; linarith
        · exact ⟨j, by omega, by rwa [← sum_range_succ_add_eq_sum_Icc (fun i ↦ X i ω) n j]⟩
    rwa [← hset, sum_range_succ_add_eq_sum_Icc (fun k ↦ ∫ ω, ‖X k ω‖ ^ 2 ∂μ) n M] at h

/-- Interval ratio form of **Kolmogorov's Maximal Inequality** over $[n, n + M]$ for any
$\varepsilon > 0$:
$\mu_{\mathbb{R}}(\{\exists j \le M,\; \|\sum_{i = n}^{n + j} X_i\| \ge \varepsilon\}) \le
\varepsilon^{-2} \sum_{k = n}^{n + M} \int_\Omega \|X_k\|^2\,\mathrm{d}\mu$. -/
theorem measureReal_exists_le_norm_sum_Icc_le {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hind : iIndepFun X μ) (hLp : ∀ k, MemLp (X k) 2 μ)
    (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) (n M : ℕ) {ε : ℝ} (hε : 0 < ε) :
    μ.real {ω : Ω | ∃ j ≤ M, ε ≤ ‖∑ i ∈ Finset.Icc n (n + j), X i ω‖} ≤
      ε⁻¹ ^ 2 * ∑ k ∈ Finset.Icc n (n + M), ∫ ω, ‖X k ω‖ ^ 2 ∂μ := by
  have h := mul_le_mul_of_nonneg_left
    (mul_measureReal_exists_le_norm_sum_Icc_le hind hLp hmean n M hε.le)
    (by positivity : (0 : ℝ) ≤ ε⁻¹ ^ 2)
  rwa [inv_pow, ← mul_assoc, inv_mul_cancel₀ (sq_pos_of_pos hε).ne', one_mul, ← inv_pow] at h

/-- **Khinchin–Kolmogorov One-Series Theorem** in $\mathbb{R}^d$: if $(X_k)_{k \in \mathbb{N}}$ are
mutually independent, mean-zero, square-integrable random vectors with summable second moments
$\sum_{k = 0}^\infty \int_\Omega \|X_k\|^2\,\mathrm{d}\mu < \infty$, then the partial sums
$\sum_{k < N} X_k(\omega)$ converge in $\mathbb{R}^d$ almost surely. -/
theorem ae_exists_tendsto_sum_range_of_summable_norm_sq {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hind : iIndepFun X μ) (hLp : ∀ k, MemLp (X k) 2 μ)
    (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) (hsum : Summable (fun k ↦ ∫ ω, ‖X k ω‖ ^ 2 ∂μ)) :
    ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S) := by
  obtain ⟨X', _, hX'_eq, hind'⟩ :=
    exists_measurable_ae_eq_indepFun (fun k ↦ (hLp k).aemeasurable) hind
  have hLp' : ∀ k, MemLp (X' k) 2 μ := fun k ↦ (hLp k).ae_eq (hX'_eq k).symm
  have hmean' : ∀ k, ∫ ω, X' k ω ∂μ = 0 := fun k ↦ integral_congr_ae (hX'_eq k) ▸ hmean k
  have hsum' : Summable (fun k ↦ ∫ ω, ‖X' k ω‖ ^ 2 ∂μ) :=
    hsum.congr fun k ↦ integral_congr_ae (by filter_upwards [hX'_eq k] with _ hω; rw [← hω])
  have hae_X' : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X' k ω) atTop (𝓝 S) := by
    refine ae_exists_tendsto_of_tail_null fun m ↦ ?_
    set ε : ℝ := ((m : ℝ) + 1)⁻¹; have hε : 0 < ε := by positivity
    let f : ℕ → ℝ := fun k ↦ ∫ ω, ‖X' k ω‖ ^ 2 ∂μ
    let E : ℕ → Set Ω := fun n ↦ {ω : Ω | ∃ j : ℕ, ε ≤ ‖∑ i ∈ Finset.Icc n (n + j), X' i ω‖}
    have hEn_bound : ∀ n, μ.real (E n) ≤ ε⁻¹ ^ 2 * ∑' k, f (k + n) := fun n ↦ by
      rw [show E n = ⋃ M : ℕ, {ω : Ω | ∃ j ≤ M, ε ≤ ‖∑ i ∈ Finset.Icc n (n + j), X' i ω‖} by
        ext ω; simp only [E, mem_iUnion, Set.mem_ofPred_eq]
        exact ⟨fun ⟨j, hj⟩ ↦ ⟨j, j, le_rfl, hj⟩, fun ⟨_, j, _, hj⟩ ↦ ⟨j, hj⟩⟩]
      refine le_of_tendsto (tendsto_measureReal_iUnion_of_monotone (μ := μ)
        fun _ _ h12 _ ⟨j, hj, hn⟩ ↦ ⟨j, hj.trans h12, hn⟩) ?_
      filter_upwards with M
      refine (measureReal_exists_le_norm_sum_Icc_le hind' hLp' hmean' n M hε).trans
        (mul_le_mul_of_nonneg_left ?_ (by positivity))
      rw [← sum_range_succ_add_eq_sum_Icc f n M, Finset.sum_congr rfl
        (fun k _ ↦ Nat.add_comm n k ▸ rfl : ∀ k ∈ Finset.range (M + 1), f (n + k) = f (k + n))]
      exact (hsum'.comp_injective (add_left_injective n)).sum_le_tsum
        (Finset.range (M + 1)) (fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    have h_tail_zero : Tendsto (fun n ↦ ε⁻¹ ^ 2 * ∑' k, f (k + n)) atTop (𝓝 0) := by
      simpa only [mul_zero] using (_root_.tendsto_sum_nat_add f).const_mul (ε⁻¹ ^ 2)
    exact (measureReal_eq_zero_iff (h := measure_ne_top μ _)).mp (le_antisymm
      (le_of_tendsto_of_tendsto' tendsto_const_nhds h_tail_zero fun n ↦
        (measureReal_mono (iInter_subset E n)).trans (hEn_bound n)) measureReal_nonneg)
  filter_upwards [hae_X', ae_all_iff.mpr hX'_eq] with ω ⟨S, hS⟩ h_eq
  exact ⟨S, hS.congr fun N ↦ Finset.sum_congr rfl fun k _ ↦ h_eq k⟩

/-- **Stopped-Variance Bound** for uniformly bounded, centered, mutually independent random vectors
in $\mathbb{R}^d$: if $\|X_k\| \le C$ almost everywhere ($C \ge 0$) and
$\int_\Omega X_k\,\mathrm{d}\mu = 0$, then for every $M \ge 0$ and $N \in \mathbb{N}$,
$\mu_{\mathbb{R}}(\mathrm{preExitLe}\,X\,M\,N) \sum_{k < N} \int_\Omega \|X_k\|^2\,\mathrm{d}\mu
\le (M + C)^2$. -/
theorem measureReal_preExitLe_mul_sum_integral_norm_sq_le
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {C : ℝ} (hC : 0 ≤ C)
    (hbdd : ∀ k, ∀ᵐ ω ∂μ, ‖X k ω‖ ≤ C) (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0)
    {M : ℝ} (hM : 0 ≤ M) (N : ℕ) :
    μ.real (preExitLe X M N) * ∑ k ∈ Finset.range N, ∫ ω, ‖X k ω‖ ^ 2 ∂μ ≤ (M + C) ^ 2 := by
  obtain ⟨X', hX'_meas, hX'_eq, hind'⟩ := exists_measurable_ae_eq_indepFun hX hind
  let Y : ℕ → Ω → EuclideanSpace ℝ (Fin d) := fun k ω ↦ truncClosedBall C (X' k ω)
  have hY_meas : ∀ k, Measurable (Y k) := fun k ↦ (measurable_truncClosedBall C).comp (hX'_meas k)
  have hY_ind : iIndepFun Y μ := hind'.comp _ fun _ ↦ measurable_truncClosedBall C
  have hY_eq_X : ∀ k, Y k =ᵐ[μ] X k := fun k ↦ by
    filter_upwards [hX'_eq k, hbdd k] with ω h1 h2; simp only [Y, h1, truncClosedBall_of_le h2]
  have hY_bdd : ∀ k ω, ‖Y k ω‖ ≤ C := fun k ω ↦ norm_truncClosedBall_le hC (X' k ω)
  have hY_Lp : ∀ k, MemLp (Y k) 2 μ := fun k ↦
    memLp_truncClosedBall_comp (hX'_meas k).aemeasurable C 2
  have hY_mean : ∀ k, ∫ ω, Y k ω ∂μ = 0 := fun k ↦ integral_congr_ae (hY_eq_X k) ▸ hmean k
  rw [measureReal_congr (by filter_upwards [ae_all_iff.mpr hY_eq_X] with ω hω; simp [hω] :
    (preExitLe X M N : Set Ω) =ᵐ[μ] preExitLe Y M N)]
  simp_rw [← fun k ↦ integral_congr_ae (by filter_upwards [hY_eq_X k] with _ hω; rw [hω] :
    (fun ω ↦ ‖Y k ω‖ ^ 2) =ᵐ[μ] fun ω ↦ ‖X k ω‖ ^ 2)]
  let B : ∀ k, Set (Finset.range k → EuclideanSpace ℝ (Fin d)) := fun k ↦
    ⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → EuclideanSpace ℝ (Fin d) |
        ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ ≤ M}
  let A : ℕ → Set Ω := fun k ↦ (fun ω' (j : Finset.range k) ↦ Y j ω') ⁻¹' B k
  have hA_eq : ∀ k, A k = preExitLe Y M k := fun k ↦
    (preExit_eq_preimage (· ≤ M) Y k).symm.trans (preExitLe_def Y M k).symm
  have hW_pointwise : ∀ ω, ‖∑ k ∈ Finset.range N, (A k).indicator (Y k) ω‖ ≤ M + C := by
    intro ω; by_cases hAN : ω ∈ A N
    · rw [Finset.sum_congr rfl fun k hk ↦ Set.indicator_of_mem
        (hA_eq k ▸ preExitLe_antitone Y M (Finset.mem_range.mp hk).le (hA_eq N ▸ hAN)) (Y k)]
      rw [hA_eq N, mem_preExitLe_iff] at hAN; exact (hAN N le_rfl).trans (by linarith)
    · classical
      have hP_ex : ∃ j, j ≤ N ∧ M < ‖∑ i ∈ Finset.range j, Y i ω‖ := by
        rw [hA_eq N, mem_preExitLe_iff] at hAN; push Not at hAN; exact hAN
      let τ := Nat.find hP_ex
      have hτ_spec : τ ≤ N ∧ M < ‖∑ i ∈ Finset.range τ, Y i ω‖ := Nat.find_spec hP_ex
      have hτ_min : ∀ j < τ, ‖∑ i ∈ Finset.range j, Y i ω‖ ≤ M := fun j hj ↦ by
        by_contra h_gt; exact Nat.find_min hP_ex hj ⟨hj.le.trans hτ_spec.1, not_le.mp h_gt⟩
      have hτ_pos : 0 < τ := by
        by_contra h0; have := hτ_spec.2; simp [Nat.eq_zero_of_not_pos h0] at this; linarith
      obtain ⟨m, hm_eq⟩ := Nat.exists_eq_succ_of_ne_zero hτ_pos.ne'
      rw [sum_range_stopped_eq hτ_spec.1
          (fun k hk ↦ by
            rw [hA_eq k, mem_preExitLe_iff]; exact fun j hj ↦ hτ_min j (hj.trans_lt hk))
          (fun k hτk _ ↦ by
            rw [hA_eq k, mem_preExitLe_iff]; push Not; exact ⟨τ, hτk, hτ_spec.2⟩),
        hm_eq, Nat.succ_eq_add_one, Finset.sum_range_succ]
      exact (norm_add_le _ _).trans
        (add_le_add (hτ_min m (hm_eq ▸ Nat.lt_succ_self m)) (hY_bdd m ω))
  have h_id := integral_norm_sq_sum_indicator_prefix hY_meas hY_ind hY_Lp hY_mean B
    (fun k ↦ measurableSet_preExitLe_prefix M k) N
  have h_Lp_sum : MemLp (fun ω ↦ ∑ k ∈ Finset.range N, (A k).indicator (Y k) ω) 2 μ := by
    rw [show (fun ω ↦ ∑ k ∈ Finset.range N, (A k).indicator (Y k) ω) =
        ∑ k ∈ Finset.range N, (A k).indicator (Y k) by ext; simp]
    exact memLp_finsetSum' _ fun k _ ↦
      (hY_Lp k).indicator (hA_eq k ▸ measurableSet_preExitLe hY_meas M k).nullMeasurableSet
  have h_int_bdd : ∫ ω, ‖∑ k ∈ Finset.range N, (A k).indicator (Y k) ω‖ ^ 2 ∂μ ≤ (M + C) ^ 2 := by
    calc ∫ ω, ‖∑ k ∈ Finset.range N, (A k).indicator (Y k) ω‖ ^ 2 ∂μ
        ≤ ∫ _ : Ω, (M + C) ^ 2 ∂μ :=
          integral_mono (h_Lp_sum.integrable_norm_pow (by norm_num)) (integrable_const _)
            fun ω ↦ pow_le_pow_left₀ (norm_nonneg _) (hW_pointwise ω) 2
      _ = (M + C) ^ 2 := by simp
  have h_lower : μ.real (preExitLe Y M N) * ∑ k ∈ Finset.range N, ∫ ω, ‖Y k ω‖ ^ 2 ∂μ ≤
      ∑ k ∈ Finset.range N, μ.real (A k) * ∫ ω, ‖Y k ω‖ ^ 2 ∂μ := by
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun k hk ↦ mul_le_mul_of_nonneg_right
      (measureReal_mono (hA_eq k ▸ preExitLe_antitone Y M (Finset.mem_range.mp hk).le))
      (integral_nonneg fun _ ↦ sq_nonneg _)
  exact h_lower.trans (h_id.symm.trans_le h_int_bdd)

/-- **Uniformly Bounded $L^2$ Converse** to the Khinchin–Kolmogorov One-Series Theorem: if
$(X_k)_{k \in \mathbb{N}}$ are almost-everywhere measurable, mutually independent, centered random
vectors in $\mathbb{R}^d$ uniformly bounded almost everywhere by $C \ge 0$ whose partial sums
$\sum_{k < N} X_k$ converge almost surely, then
$\sum_{k = 0}^\infty \int_\Omega \|X_k\|^2\,\mathrm{d}\mu < \infty$. -/
theorem summable_integral_norm_sq_of_ae_exists_tendsto_sum_range
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {C : ℝ} (hC : 0 ≤ C)
    (hbdd : ∀ k, ∀ᵐ ω ∂μ, ‖X k ω‖ ≤ C) (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0)
    (hconv : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) :
    Summable (fun k ↦ ∫ ω, ‖X k ω‖ ^ 2 ∂μ) := by
  have h_sup_bdd : ∀ᵐ ω ∂μ, ∃ m : ℕ, ∀ j : ℕ, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ (m : ℝ) := by
    filter_upwards [hconv] with ω ⟨S, hS⟩
    obtain ⟨R, hR⟩ := (Metric.isBounded_range_of_tendsto _ hS).subset_closedBall 0
    obtain ⟨m, hm⟩ := exists_nat_ge R; refine ⟨m, fun j ↦ ?_⟩
    have hj := Metric.mem_closedBall.mp (hR (mem_range_self j))
    rw [dist_zero_right] at hj; exact hj.trans hm
  let D : ℕ → Set Ω := fun m ↦ {ω : Ω | ∀ j : ℕ, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ (m : ℝ)}
  have hD_union : μ.real (⋃ m : ℕ, D m) = 1 := by
    have h_null : μ (⋃ m : ℕ, D m)ᶜ = 0 := by
      have h_compl : (⋃ m : ℕ, D m)ᶜ =
          {ω : Ω | ¬∃ m : ℕ, ∀ j : ℕ, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ (m : ℝ)} := by ext; simp [D]
      rw [h_compl]; exact ae_iff.mp h_sup_bdd
    have h_one : μ (⋃ m : ℕ, D m) = 1 := le_antisymm prob_le_one <| by
      calc (1 : ℝ≥0∞) = μ ((⋃ m : ℕ, D m) ∪ (⋃ m : ℕ, D m)ᶜ) := by
            rw [union_compl_self, measure_univ]
        _ ≤ μ (⋃ m : ℕ, D m) + μ (⋃ m : ℕ, D m)ᶜ := measure_union_le _ _
        _ = μ (⋃ m : ℕ, D m) := by rw [h_null, add_zero]
    simp [Measure.real, h_one]
  have h_tendsto_D := tendsto_measureReal_iUnion_of_monotone (μ := μ)
    (A := D) fun _ _ h12 _ hω j ↦ (hω j).trans (Nat.cast_le.mpr h12)
  rw [hD_union] at h_tendsto_D
  obtain ⟨M₀, hM₀⟩ := (h_tendsto_D.eventually (Ioi_mem_nhds (by norm_num : (2⁻¹ : ℝ) < 1))).exists
  refine summable_of_sum_range_le (fun _ ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    (c := 2 * ((M₀ : ℝ) + C) ^ 2) fun N ↦ ?_
  have h_le_pre : (2⁻¹ : ℝ) ≤ μ.real (preExitLe X (M₀ : ℝ) N) :=
    hM₀.le.trans (measureReal_mono fun _ hω ↦ mem_preExitLe_iff.mpr fun j _ ↦ hω j)
  have h_mul := (mul_le_mul_of_nonneg_right h_le_pre
    (Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _)).trans
    (measureReal_preExitLe_mul_sum_integral_norm_sq_le hX hind hC hbdd hmean (Nat.cast_nonneg M₀) N)
  linarith

/-- Necessary-and-sufficient variance summability characterization for uniformly bounded, centered,
mutually independent random vectors in $\mathbb{R}^d$. -/
theorem ae_exists_tendsto_sum_range_iff_summable_norm_sq_of_ae_le
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {C : ℝ} (hC : 0 ≤ C)
    (hbdd : ∀ k, ∀ᵐ ω ∂μ, ‖X k ω‖ ≤ C) (hmean : ∀ k, ∫ ω, X k ω ∂μ = 0) :
    (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) ↔
      Summable (fun k ↦ ∫ ω, ‖X k ω‖ ^ 2 ∂μ) :=
  ⟨summable_integral_norm_sq_of_ae_exists_tendsto_sum_range hX hind hC hbdd hmean,
   ae_exists_tendsto_sum_range_of_summable_norm_sq hind
     (fun k ↦ MemLp.of_bound (hX k).aestronglyMeasurable C (hbdd k)) hmean⟩

end ProbabilityTheory
end KolmogorovMaximalAndOneSeries
