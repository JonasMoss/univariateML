module

public import PaperLib.Probability.Independence.KolmogorovMaximal.Basic
public import Mathlib.Probability.Independence.InfinitePi
public import TauCeti.Probability.Distributions.Rademacher.Basic

import PaperLib.Probability.Independence.KolmogorovMaximal.OneSeries
import Mathlib.Analysis.PSeries
import Mathlib.Probability.BorelCantelli
import Mathlib.Probability.Independence.Integration
import TauCeti.MeasureTheory.Function.L2Space

/-!
# Kolmogorov's Three-Series Theorem and Rademacher Convergence Witnesses

Symmetrization via independent product copies combined with the Khinchin–Kolmogorov one-series
theorem and its uniformly bounded $L^2$ converse yields Kolmogorov's necessary-and-sufficient
three-series characterization in $\mathbb{R}^d$ across arbitrary bounded Borel neighborhoods of
$0$, open balls (`MeasureTheory.truncBall`), and closed balls (`MeasureTheory.truncClosedBall`),
together with explicit convergent harmonic-Rademacher and divergent unscaled-Rademacher witnesses on
$(\mathbb{R}^{\mathbb{N}}, \rho^{\otimes \mathbb{N}})$.

## Main declarations

* `ProbabilityTheory.ae_exists_tendsto_sum_range_of_indicator_threeSeries`,
  `ProbabilityTheory.summable_measureReal_notMem_of_ae_exists_tendsto_sum_range`,
  `ProbabilityTheory.summable_integral_norm_indicator_sub_sq_of_ae_exists_tendsto_sum_range`,
  `ProbabilityTheory.exists_tendsto_sum_integral_indicator_of_ae_exists_tendsto_sum_range`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_iff_indicator_threeSeries`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_of_threeSeries`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_iff_threeSeries`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_of_threeSeries_closedBall`,
  `ProbabilityTheory.ae_exists_tendsto_sum_range_iff_threeSeries_closedBall`: Kolmogorov's
  three-series characterizations for bounded Borel neighborhoods of $0$, open balls, and closed
  balls.
* `ProbabilityTheory.ae_exists_tendsto_harmonic_rademacher_smul`,
  `ProbabilityTheory.not_ae_exists_tendsto_rademacher_smul_of_ne_zero`,
  `ProbabilityTheory.exists_rademacher_ae_tendsto_and_not_ae_tendsto`: nontrivial Rademacher and
  harmonic-Rademacher witnesses separating active three-series convergence from divergence.
-/

public section

section KolmogorovThreeSeriesTheorem
open MeasureTheory Filter Set
open scoped Topology NNReal ENNReal RealInnerProductSpace
namespace ProbabilityTheory
variable {Ω : Type*} [MeasurableSpace Ω] {d : ℕ}

private lemma exists_measurable_ae_eq_indepFun {E : Type*} [MeasurableSpace E] {μ : Measure Ω}
    {X : ℕ → Ω → E} (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) :
    ∃ X' : ℕ → Ω → E, (∀ k, Measurable (X' k)) ∧ (∀ k, X' k =ᵐ[μ] X k) ∧ iIndepFun X' μ :=
  ⟨fun k ↦ (hX k).mk (X k), fun k ↦ (hX k).measurable_mk,
    fun k ↦ (hX k).ae_eq_mk.symm, hind.congr fun k ↦ (hX k).ae_eq_mk⟩

private lemma ae_eventually_not_mem_of_summable_measureReal {μ : Measure Ω} [IsFiniteMeasure μ]
    {E : ℕ → Set Ω} (hsum : Summable (fun k ↦ μ.real (E k))) :
    ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, ω ∉ E k := by
  have h_tsum_ne_top : (∑' k, μ (E k)) ≠ ⊤ := by
    rw [show (fun k ↦ μ (E k)) = fun k ↦ ENNReal.ofReal (μ.real (E k)) from
        funext fun _ ↦ (ofReal_measureReal (measure_ne_top μ _)).symm,
      ← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ measureReal_nonneg) hsum]
    exact ENNReal.ofReal_ne_top
  filter_upwards [compl_mem_ae_iff.mpr
    (by simpa using measure_limsup_atTop_eq_zero h_tsum_ne_top)] with ω hω
  by_contra h_not; rw [Filter.not_eventually] at h_not
  exact hω (mem_limsup_iff_frequently_mem.mpr (h_not.mono fun _ hk ↦ not_not.mp hk))

private lemma iIndepFun_sub_prod {E : Type*} [MeasurableSpace E] [Sub E] [MeasurableSub₂ E]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Y : ℕ → Ω → E}
    (hY : ∀ k, Measurable (Y k)) (hind : iIndepFun Y μ) :
    iIndepFun (fun k (p : Ω × Ω) ↦ Y k p.1 - Y k p.2) (μ.prod μ) := by
  have hpair : iIndepFun (fun k (p : Ω × Ω) ↦ (Y k p.1, Y k p.2)) (μ.prod μ) := by
    rw [iIndepFun_iff_finset]; intro s
    have hm_pair : ∀ i : s,
        AEMeasurable ((s.restrict fun k (p : Ω × Ω) ↦ (Y k p.1, Y k p.2)) i) (μ.prod μ) :=
      fun i ↦ (((hY i).comp measurable_fst).prodMk ((hY i).comp measurable_snd)).aemeasurable
    refine (iIndepFun_iff_map_fun_eq_pi_map hm_pair).mpr ?_
    let Φ : Ω → (s → E) := fun ω i ↦ Y i ω
    have hΦ_meas : Measurable Φ := Measurable.of_eval fun i ↦ hY i
    have hΦ_pi : μ.map Φ = Measure.pi (fun i : s ↦ μ.map (Y i)) :=
      (iIndepFun_iff_map_fun_eq_pi_map (f := fun i : s ↦ Y i) (fun i ↦ (hY i).aemeasurable)).mp
        (hind.precomp Subtype.val_injective)
    let e := (MeasurableEquiv.arrowProdEquivProdArrow E E s).symm
    have h_mp := (measurePreserving_arrowProdEquivProdArrow E E s
      (fun i : s ↦ μ.map (Y i)) (fun i : s ↦ μ.map (Y i))).symm
    rw [show (fun (p : Ω × Ω) (i : s) ↦ (s.restrict fun k (q : Ω × Ω) ↦ (Y k q.1, Y k q.2)) i p) =
        e ∘ Prod.map Φ Φ from rfl, ← Measure.map_map e.measurable (hΦ_meas.prodMap hΦ_meas),
      ← Measure.map_prod_map μ μ hΦ_meas hΦ_meas, hΦ_pi, h_mp.map_eq]
    congr 1; ext i : 1; exact Measure.map_prod_map μ μ (hY i) (hY i)
  exact hpair.comp _ fun _ ↦ measurable_sub

private lemma integral_norm_sub_prod_sq_eq_two_mul_var {μ : Measure Ω} [IsProbabilityMeasure μ]
    {Y : Ω → EuclideanSpace ℝ (Fin d)} (hLp : MemLp Y 2 μ) :
    ∫ p : Ω × Ω, ‖Y p.1 - Y p.2‖ ^ 2 ∂(μ.prod μ) =
      2 * ∫ ω, ‖Y ω - ∫ ω', Y ω' ∂μ‖ ^ 2 ∂μ := by
  set m : EuclideanSpace ℝ (Fin d) := ∫ ω', Y ω' ∂μ
  let Z : Ω → EuclideanSpace ℝ (Fin d) := fun ω ↦ Y ω - m
  have hZ_Lp : MemLp Z 2 μ := hLp.sub (memLp_const m)
  have hZ_int : Integrable Z μ := hZ_Lp.integrable one_le_two
  have hZ_mean : ∫ ω, Z ω ∂μ = 0 := by
    simp [Z, integral_sub (hLp.integrable one_le_two) (integrable_const m), m]
  have mp1 := measurePreserving_fst (μ := μ) (ν := μ)
  have mp2 := measurePreserving_snd (μ := μ) (ν := μ)
  have h1 : Integrable (fun p : Ω × Ω ↦ ‖Z p.1‖ ^ 2) (μ.prod μ) :=
    (hZ_Lp.comp_measurePreserving mp1).integrable_norm_pow (by norm_num)
  have h2 : Integrable (fun p : Ω × Ω ↦ ‖Z p.2‖ ^ 2) (μ.prod μ) :=
    (hZ_Lp.comp_measurePreserving mp2).integrable_norm_pow (by norm_num)
  have h12 : Integrable (fun p : Ω × Ω ↦ ‖Z p.1‖ ^ 2 + ‖Z p.2‖ ^ 2) (μ.prod μ) := h1.add h2
  have h_inner_int : Integrable (fun p : Ω × Ω ↦ ⟪Z p.1, Z p.2⟫) (μ.prod μ) :=
    (hZ_Lp.comp_measurePreserving mp1).integrable_inner (hZ_Lp.comp_measurePreserving mp2)
  have h_cross : ∫ p : Ω × Ω, ⟪Z p.1, Z p.2⟫ ∂(μ.prod μ) = 0 := by
    have hZ2_mean : ∫ p : Ω × Ω, Z p.2 ∂(μ.prod μ) = 0 :=
      (integral_map measurable_snd.aemeasurable
        (mp2.map_eq.symm ▸ hZ_int.aestronglyMeasurable)).symm.trans (by rw [mp2.map_eq, hZ_mean])
    change ∫ p : Ω × Ω, innerSL ℝ (Z p.1) (Z p.2) ∂(μ.prod μ) = 0
    rw [(indepFun_prod₀ hZ_Lp.aemeasurable hZ_Lp.aemeasurable).integral_bilin
      (mp1.integrable_comp_of_integrable hZ_int) (mp2.integrable_comp_of_integrable hZ_int)
      (innerSL ℝ), hZ2_mean, map_zero]
  have hZ_sm := (hZ_Lp.integrable_norm_pow (by norm_num)).aestronglyMeasurable
  rw [show (fun p : Ω × Ω ↦ ‖Y p.1 - Y p.2‖ ^ 2) =
      fun p : Ω × Ω ↦ (‖Z p.1‖ ^ 2 + ‖Z p.2‖ ^ 2) - 2 * ⟪Z p.1, Z p.2⟫ by
      ext p; rw [show Y p.1 - Y p.2 = Z p.1 - Z p.2 by simp [Z], norm_sub_sq_real]; ring,
    integral_sub h12 (h_inner_int.const_mul 2), integral_add h1 h2, integral_const_mul, h_cross,
    mul_zero, sub_zero,
    (integral_map (f := fun ω ↦ ‖Z ω‖ ^ 2) measurable_fst.aemeasurable
      (mp1.map_eq.symm ▸ hZ_sm)).symm.trans (by rw [mp1.map_eq]),
    (integral_map (f := fun ω ↦ ‖Z ω‖ ^ 2) measurable_snd.aemeasurable
      (mp2.map_eq.symm ▸ hZ_sm)).symm.trans (by rw [mp2.map_eq])]; ring

private lemma memLp_indicator_comp_of_isBounded {μ : Measure Ω} [IsFiniteMeasure μ]
    {X : Ω → EuclideanSpace ℝ (Fin d)} (hX : AEMeasurable X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (p : ℝ≥0∞) :
    MemLp (fun ω ↦ B.indicator id (X ω)) p μ := by
  obtain ⟨R, hR⟩ := hB_bdd.subset_closedBall 0
  refine MemLp.of_bound
    ((measurable_id.indicator hB_meas).comp_aemeasurable hX).aestronglyMeasurable
    (max R 0) (Eventually.of_forall fun ω ↦ ?_)
  by_cases hx : X ω ∈ B
  · simpa [hx] using (by simpa [dist_zero_right] using Metric.mem_closedBall.mp (hR hx) :
      ‖X ω‖ ≤ R).trans (le_max_left R 0)
  · simp [hx]

private lemma ae_eventually_mem_of_ae_exists_tendsto_sum_range {μ : Measure Ω}
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {B : Set (EuclideanSpace ℝ (Fin d))} (hB_nhds : B ∈ 𝓝 0)
    (hconv : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) :
    ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, X k ω ∈ B := by
  filter_upwards [hconv] with ω ⟨S, hS⟩
  have h_sub := (hS.comp (tendsto_add_atTop_nat 1)).sub hS; rw [sub_self] at h_sub
  exact (h_sub.congr fun k ↦ by simp [Finset.sum_range_succ]).eventually hB_nhds

private lemma ae_exists_tendsto_indicator_iff_of_eventually_mem {μ : Measure Ω}
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {B : Set (EuclideanSpace ℝ (Fin d))}
    (hev : ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, X k ω ∈ B) : (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) ↔
      (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, B.indicator id (X k ω)) atTop (𝓝 S)) := by
  have h_step : ∀ {u v : ℕ → EuclideanSpace ℝ (Fin d)}, (∀ᶠ k in atTop, u k = v k) →
      (∃ S, Tendsto (fun N ↦ ∑ k ∈ Finset.range N, u k) atTop (𝓝 S)) →
      ∃ S, Tendsto (fun N ↦ ∑ k ∈ Finset.range N, v k) atTop (𝓝 S) := by
    intro u v huv ⟨S, hS⟩
    obtain ⟨K, hK⟩ := Filter.eventually_atTop.mp huv
    set c := (∑ k ∈ Finset.range K, v k) - (∑ k ∈ Finset.range K, u k)
    refine ⟨S + c, Tendsto.congr' ?_ (hS.add_const c)⟩
    filter_upwards [Filter.eventually_ge_atTop K] with N hN
    rw [← Finset.sum_range_add_sum_Ico u hN, ← Finset.sum_range_add_sum_Ico v hN,
      Finset.sum_congr rfl fun k hk ↦ (hK k (Finset.mem_Ico.mp hk).1).symm]
    simp only [c]; abel
  exact ⟨fun hconv ↦ by
      filter_upwards [hconv, hev] with ω hω h_ev
      exact h_step (h_ev.mono fun _ hk ↦ (Set.indicator_of_mem hk id).symm) hω,
    fun hconv ↦ by
      filter_upwards [hconv, hev] with ω hω h_ev
      exact h_step (h_ev.mono fun _ hk ↦ Set.indicator_of_mem hk id) hω⟩

private lemma ae_exists_tendsto_centered_indicator {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (hvar : Summable (fun k ↦
      ∫ ω, ‖B.indicator id (X k ω) - ∫ ω', B.indicator id (X k ω') ∂μ‖ ^ 2 ∂μ)) :
    ∀ᵐ ω ∂μ, ∃ z : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N,
        (B.indicator id (X k ω) - ∫ ω', B.indicator id (X k ω') ∂μ)) atTop (𝓝 z) := by
  have hT_Lp (k : ℕ) : MemLp (fun ω ↦ B.indicator id (X k ω)) 2 μ :=
    memLp_indicator_comp_of_isBounded (hX k) hB_meas hB_bdd 2
  exact ae_exists_tendsto_sum_range_of_summable_norm_sq
    (X := fun k ↦ (fun x ↦ B.indicator id x - ∫ ω', B.indicator id (X k ω') ∂μ) ∘ X k)
    (hind.comp _ fun _ ↦ (measurable_id.indicator hB_meas).sub measurable_const)
    (fun k ↦ (hT_Lp k).sub (memLp_const _))
    (fun k ↦ by simp [integral_sub ((hT_Lp k).integrable one_le_two) (integrable_const _)]) hvar

/-- Sufficiency of Kolmogorov's three series for truncation to any bounded Borel-measurable subset
$B \subseteq \mathbb{R}^d$. -/
theorem ae_exists_tendsto_sum_range_of_indicator_threeSeries
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (htail : Summable (fun k ↦ μ.real {ω | X k ω ∉ B}))
    (hmean : ∃ m : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, B.indicator id (X k ω) ∂μ) atTop (𝓝 m))
    (hvar : Summable (fun k ↦
      ∫ ω, ‖B.indicator id (X k ω) - ∫ ω', B.indicator id (X k ω') ∂μ‖ ^ 2 ∂μ)) :
    ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S) := by
  have h_bc : ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, X k ω ∈ B :=
    (ae_eventually_not_mem_of_summable_measureReal htail).mono fun _ hω ↦
      hω.mono fun _ hk ↦ not_not.mp hk
  obtain ⟨m, hm⟩ := hmean
  refine (ae_exists_tendsto_indicator_iff_of_eventually_mem h_bc).mpr ?_
  filter_upwards [ae_exists_tendsto_centered_indicator hX hind hB_meas hB_bdd hvar] with ω ⟨z, hz⟩
  exact ⟨z + m, (hz.add hm).congr fun N ↦ by
    rw [← Finset.sum_add_distrib]; exact Finset.sum_congr rfl fun _ _ ↦ sub_add_cancel _ _⟩

/-- First necessity clause of Kolmogorov's three-series theorem for any Borel neighborhood
$B \in \mathcal{N}(0)$: almost-sure partial-sum convergence forces
$\sum_{k = 0}^\infty \mu_{\mathbb{R}}(\{X_k \notin B\}) < \infty$. -/
theorem summable_measureReal_notMem_of_ae_exists_tendsto_sum_range {μ : Measure Ω}
    {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hX : ∀ k, AEMeasurable (X k) μ)
    (hind : iIndepFun X μ) {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_nhds : B ∈ 𝓝 0) (hconv : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) :
    Summable (fun k ↦ μ.real {ω | X k ω ∉ B}) := by
  obtain ⟨X', hX'_meas, hX'_eq, hind'⟩ := exists_measurable_ae_eq_indepFun hX hind
  have hconv' : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X' k ω) atTop (𝓝 S) := by
    filter_upwards [hconv, ae_all_iff.mpr hX'_eq] with ω ⟨S, hS⟩ h_eq
    exact ⟨S, hS.congr fun N ↦ Finset.sum_congr rfl fun k _ ↦ (h_eq k).symm⟩
  let E' : ℕ → Set Ω := fun k ↦ (X' k) ⁻¹' Bᶜ
  have hE'_meas (k : ℕ) : MeasurableSet (E' k) := hB_meas.compl.preimage (hX'_meas k)
  have hE'_ind : iIndepSet E' μ :=
    (iIndepSet_iff_meas_biInter hE'_meas).mpr fun s ↦
      hind'.measure_inter_preimage_eq_mul s fun _ _ ↦ hB_meas.compl
  have h_ev_mem : ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, ω ∉ E' k :=
    (ae_eventually_mem_of_ae_exists_tendsto_sum_range hB_nhds hconv').mono fun _ hω ↦
      hω.mono fun _ hk hmem ↦ hmem hk
  have h_limsup_zero : μ (limsup E' atTop) = 0 := by
    refine measure_mono_null (fun ω hω ↦ ?_) (ae_iff.mp h_ev_mem)
    simp only [Set.mem_ofPred_eq]; intro h_ev
    exact ((mem_limsup_iff_frequently_mem.mp hω).and_eventually h_ev).exists.elim
      fun _ ⟨h1, h2⟩ ↦ h2 h1
  have h_tsum_ne_top : (∑' k, μ (E' k)) ≠ ⊤ := fun h_top ↦
    zero_ne_one (h_limsup_zero ▸ ProbabilityTheory.measure_limsup_eq_one hE'_meas hE'_ind h_top)
  exact (ENNReal.summable_toReal h_tsum_ne_top).congr fun k ↦
    measureReal_congr ((hX'_eq k).mono fun _ hω ↦ by simp [E', hω])

/-- Third necessity clause of Kolmogorov's three-series theorem for any bounded Borel neighborhood
$B \in \mathcal{N}(0)$: almost-sure partial-sum convergence forces summability of the truncated
variances $\int_\Omega \|\mathbf{1}_B(X_k)\,X_k - \int_\Omega \mathbf{1}_B(X_k)\,X_k\,\mathrm{d}\mu
\|^2\,\mathrm{d}\mu$. -/
theorem summable_integral_norm_indicator_sub_sq_of_ae_exists_tendsto_sum_range
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (hB_nhds : B ∈ 𝓝 0)
    (hconv : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) :
    Summable (fun k ↦
      ∫ ω, ‖B.indicator id (X k ω) - ∫ ω', B.indicator id (X k ω') ∂μ‖ ^ 2 ∂μ) := by
  obtain ⟨R, hR⟩ := hB_bdd.subset_closedBall 0; set C := max R 0
  obtain ⟨X', hX'_meas, hX'_eq, hind'⟩ := exists_measurable_ae_eq_indepFun hX hind
  have hconv' : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X' k ω) atTop (𝓝 S) := by
    filter_upwards [hconv, ae_all_iff.mpr hX'_eq] with ω ⟨S, hS⟩ h_eq
    exact ⟨S, hS.congr fun N ↦ Finset.sum_congr rfl fun k _ ↦ (h_eq k).symm⟩
  have hT_meas : Measurable (B.indicator (id : EuclideanSpace ℝ (Fin d) → _)) :=
    measurable_id.indicator hB_meas
  let Y : ℕ → Ω → EuclideanSpace ℝ (Fin d) := fun k ↦ B.indicator id ∘ X' k
  have hY_meas (k : ℕ) : Measurable (Y k) := hT_meas.comp (hX'_meas k)
  have hY_bdd (k : ℕ) (ω : Ω) : ‖Y k ω‖ ≤ C := by
    change ‖B.indicator id (X' k ω)‖ ≤ C; by_cases hx : X' k ω ∈ B
    · rw [Set.indicator_of_mem hx id]
      exact (by simpa [dist_zero_right] using Metric.mem_closedBall.mp (hR hx) :
        ‖X' k ω‖ ≤ R).trans (le_max_left R 0)
    · simp [hx, C]
  have hY_Lp (k : ℕ) : MemLp (Y k) 2 μ :=
    MemLp.of_bound (hY_meas k).aestronglyMeasurable C (Eventually.of_forall (hY_bdd k))
  have hY_conv := (ae_exists_tendsto_indicator_iff_of_eventually_mem
    (ae_eventually_mem_of_ae_exists_tendsto_sum_range hB_nhds hconv')).mp hconv'
  let W : ℕ → Ω × Ω → EuclideanSpace ℝ (Fin d) := fun k p ↦ Y k p.1 - Y k p.2
  have hW_meas (k : ℕ) : AEMeasurable (W k) (μ.prod μ) :=
    (((hY_meas k).comp measurable_fst).sub ((hY_meas k).comp measurable_snd)).aemeasurable
  have hW_bdd (k : ℕ) : ∀ᵐ p ∂(μ.prod μ), ‖W k p‖ ≤ 2 * C :=
    Eventually.of_forall fun p ↦ (norm_sub_le _ _).trans
      ((add_le_add (hY_bdd k p.1) (hY_bdd k p.2)).trans_eq (two_mul C).symm)
  have mp1 := measurePreserving_fst (μ := μ) (ν := μ)
  have mp2 := measurePreserving_snd (μ := μ) (ν := μ)
  have hW_mean (k : ℕ) : ∫ p, W k p ∂(μ.prod μ) = 0 := by
    have hYk_int : Integrable (Y k) μ := (hY_Lp k).integrable one_le_two
    have hi1 : Integrable (fun p : Ω × Ω ↦ Y k p.1) (μ.prod μ) :=
      mp1.integrable_comp_of_integrable hYk_int
    have hi2 : Integrable (fun p : Ω × Ω ↦ Y k p.2) (μ.prod μ) :=
      mp2.integrable_comp_of_integrable hYk_int
    simp only [W]; rw [integral_sub hi1 hi2,
      (integral_map measurable_fst.aemeasurable (hY_meas k).aestronglyMeasurable).symm.trans
        (by rw [mp1.map_eq]),
      (integral_map measurable_snd.aemeasurable (hY_meas k).aestronglyMeasurable).symm.trans
        (by rw [mp2.map_eq]), sub_self]
  have hW_conv : ∀ᵐ p ∂(μ.prod μ), ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, W k p) atTop (𝓝 S) := by
    filter_upwards [mp1.quasiMeasurePreserving.ae hY_conv,
      mp2.quasiMeasurePreserving.ae hY_conv] with p ⟨s₁, hs₁⟩ ⟨s₂, hs₂⟩
    exact ⟨s₁ - s₂, (hs₁.sub hs₂).congr fun N ↦ (Finset.sum_sub_distrib _ _).symm⟩
  have hW_sum := summable_integral_norm_sq_of_ae_exists_tendsto_sum_range hW_meas
    (iIndepFun_sub_prod hY_meas (hind'.comp _ fun _ ↦ hT_meas)) (by positivity) hW_bdd hW_mean
    hW_conv
  have hY_var_sum : Summable (fun k ↦ ∫ ω, ‖Y k ω - ∫ ω', Y k ω' ∂μ‖ ^ 2 ∂μ) := by
    simpa only [inv_mul_cancel_left₀ (two_ne_zero' ℝ)] using
      (hW_sum.congr fun k ↦ integral_norm_sub_prod_sq_eq_two_mul_var (hY_Lp k)).mul_left (2⁻¹ : ℝ)
  have hY_eq_X (k : ℕ) : Y k =ᵐ[μ] fun ω ↦ B.indicator id (X k ω) :=
    (hX'_eq k).fun_comp (B.indicator id)
  refine hY_var_sum.congr fun k ↦ integral_congr_ae ?_
  have hmean_eq := integral_congr_ae (hY_eq_X k)
  filter_upwards [hY_eq_X k] with _ hω; rw [hω, hmean_eq]

/-- Second necessity clause of Kolmogorov's three-series theorem for any bounded Borel neighborhood
$B \in \mathcal{N}(0)$: almost-sure partial-sum convergence forces convergence in $\mathbb{R}^d$ of
the truncated-mean partial sums $\sum_{k < N} \int_\Omega \mathbf{1}_B(X_k)\,X_k\,\mathrm{d}\mu$. -/
theorem exists_tendsto_sum_integral_indicator_of_ae_exists_tendsto_sum_range
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (hB_nhds : B ∈ 𝓝 0)
    (hconv : ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) :
    ∃ m : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, B.indicator id (X k ω) ∂μ) atTop (𝓝 m) := by
  have hZ_conv := ae_exists_tendsto_centered_indicator hX hind hB_meas hB_bdd
    (summable_integral_norm_indicator_sub_sq_of_ae_exists_tendsto_sum_range
      hX hind hB_meas hB_bdd hB_nhds hconv)
  have hY_conv := (ae_exists_tendsto_indicator_iff_of_eventually_mem
    (ae_eventually_mem_of_ae_exists_tendsto_sum_range hB_nhds hconv)).mp hconv
  obtain ⟨_, ⟨y, hy⟩, ⟨z, hz⟩⟩ := (hY_conv.and hZ_conv).exists
  refine ⟨y - z, (hy.sub hz).congr fun N ↦ ?_⟩
  rw [← Finset.sum_sub_distrib]; exact Finset.sum_congr rfl fun _ _ ↦ sub_sub_cancel _ _

/-- **Kolmogorov's Three-Series Theorem** in $\mathbb{R}^d$ for truncation to any bounded
Borel-measurable neighborhood $B \in \mathcal{N}(0)$: partial sums $\sum_{k < N} X_k(\omega)$
converge almost surely if and only if $\sum_k \mu_{\mathbb{R}}(\{X_k \notin B\})$ is summable,
$\sum_{k < N} \int_\Omega \mathbf{1}_B(X_k)\,X_k\,\mathrm{d}\mu$ converges in $\mathbb{R}^d$, and
$\sum_k \int_\Omega \|\mathbf{1}_B(X_k)\,X_k - \int_\Omega \mathbf{1}_B(X_k)\,X_k\,\mathrm{d}\mu\|^2
\,\mathrm{d}\mu$ is summable. -/
theorem ae_exists_tendsto_sum_range_iff_indicator_threeSeries
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ)
    {B : Set (EuclideanSpace ℝ (Fin d))} (hB_meas : MeasurableSet B)
    (hB_bdd : Bornology.IsBounded B) (hB_nhds : B ∈ 𝓝 0) :
    (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) ↔
      Summable (fun k ↦ μ.real {ω | X k ω ∉ B}) ∧ (∃ m : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, B.indicator id (X k ω) ∂μ) atTop (𝓝 m)) ∧
      Summable (fun k ↦
        ∫ ω, ‖B.indicator id (X k ω) - ∫ ω', B.indicator id (X k ω') ∂μ‖ ^ 2 ∂μ) :=
  ⟨fun h ↦
    ⟨summable_measureReal_notMem_of_ae_exists_tendsto_sum_range hX hind hB_meas hB_nhds h,
     exists_tendsto_sum_integral_indicator_of_ae_exists_tendsto_sum_range
       hX hind hB_meas hB_bdd hB_nhds h,
     summable_integral_norm_indicator_sub_sq_of_ae_exists_tendsto_sum_range
       hX hind hB_meas hB_bdd hB_nhds h⟩,
   fun ⟨h1, h2, h3⟩ ↦ ae_exists_tendsto_sum_range_of_indicator_threeSeries
     hX hind hB_meas hB_bdd h1 h2 h3⟩

/-- Open-ball sufficiency in **Kolmogorov's Three-Series Theorem** (`MeasureTheory.truncBall`). -/
theorem ae_exists_tendsto_sum_range_of_threeSeries
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {r : ℝ}
    (htail : Summable (fun k ↦ μ.real {ω | r ≤ ‖X k ω‖})) (hmean : ∃ m : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, truncBall r (X k ω) ∂μ) atTop (𝓝 m))
    (hvar : Summable (fun k ↦
      ∫ ω, ‖truncBall r (X k ω) - ∫ ω', truncBall r (X k ω') ∂μ‖ ^ 2 ∂μ)) :
    ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S) := by
  have htail' : Summable (fun k ↦ μ.real {ω | X k ω ∉ Metric.ball 0 r}) :=
    htail.congr fun _ ↦ by congr 1; ext ω; simp [Metric.mem_ball, dist_zero_right]
  simp_rw [truncBall_eq_indicator] at hmean hvar
  exact ae_exists_tendsto_sum_range_of_indicator_threeSeries
    hX hind measurableSet_ball Metric.isBounded_ball htail' hmean hvar

/-- **Kolmogorov's Three-Series Theorem** in $\mathbb{R}^d$ at a fixed open-ball truncation radius
$r > 0$ (`MeasureTheory.truncBall`). -/
theorem ae_exists_tendsto_sum_range_iff_threeSeries
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {r : ℝ} (hr : 0 < r) :
    (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) ↔
      Summable (fun k ↦ μ.real {ω | r ≤ ‖X k ω‖}) ∧ (∃ m : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, truncBall r (X k ω) ∂μ) atTop (𝓝 m)) ∧
      Summable (fun k ↦ ∫ ω, ‖truncBall r (X k ω) - ∫ ω', truncBall r (X k ω') ∂μ‖ ^ 2 ∂μ) := by
  have h := ae_exists_tendsto_sum_range_iff_indicator_threeSeries
    hX hind measurableSet_ball Metric.isBounded_ball (Metric.ball_mem_nhds 0 hr)
  have hset : ∀ k, {ω | X k ω ∉ Metric.ball 0 r} = {ω | r ≤ ‖X k ω‖} := fun _ ↦ by
    ext ω; simp [Metric.mem_ball, dist_zero_right]
  simp_rw [hset, ← truncBall_eq_indicator] at h; exact h

/-- Closed-ball sufficiency in **Kolmogorov's Three-Series Theorem**
(`MeasureTheory.truncClosedBall`). -/
theorem ae_exists_tendsto_sum_range_of_threeSeries_closedBall
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {r : ℝ}
    (htail : Summable (fun k ↦ μ.real {ω | r < ‖X k ω‖})) (hmean : ∃ m : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, truncClosedBall r (X k ω) ∂μ) atTop (𝓝 m))
    (hvar : Summable (fun k ↦
      ∫ ω, ‖truncClosedBall r (X k ω) - ∫ ω', truncClosedBall r (X k ω') ∂μ‖ ^ 2 ∂μ)) :
    ∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
      Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S) := by
  have htail' : Summable (fun k ↦ μ.real {ω | X k ω ∉ Metric.closedBall 0 r}) :=
    htail.congr fun _ ↦ by congr 1; ext ω; simp [Metric.mem_closedBall, dist_zero_right]
  simp_rw [truncClosedBall_eq_indicator] at hmean hvar
  exact ae_exists_tendsto_sum_range_of_indicator_threeSeries
    hX hind measurableSet_closedBall Metric.isBounded_closedBall htail' hmean hvar

/-- **Kolmogorov's Three-Series Theorem** in $\mathbb{R}^d$ at a fixed closed-ball truncation
radius $r > 0$ (`MeasureTheory.truncClosedBall`). -/
theorem ae_exists_tendsto_sum_range_iff_threeSeries_closedBall
    {μ : Measure Ω} [IsProbabilityMeasure μ] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) {r : ℝ} (hr : 0 < r) :
    (∀ᵐ ω ∂μ, ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, X k ω) atTop (𝓝 S)) ↔
      Summable (fun k ↦ μ.real {ω | r < ‖X k ω‖}) ∧ (∃ m : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, ∫ ω, truncClosedBall r (X k ω) ∂μ) atTop (𝓝 m)) ∧
      Summable (fun k ↦
        ∫ ω, ‖truncClosedBall r (X k ω) - ∫ ω', truncClosedBall r (X k ω') ∂μ‖ ^ 2 ∂μ) := by
  have h := ae_exists_tendsto_sum_range_iff_indicator_threeSeries
    hX hind measurableSet_closedBall Metric.isBounded_closedBall (Metric.closedBall_mem_nhds 0 hr)
  have hset : ∀ k, {ω | X k ω ∉ Metric.closedBall 0 r} = {ω | r < ‖X k ω‖} := fun _ ↦ by
    ext ω; simp [Metric.mem_closedBall, dist_zero_right]
  simp_rw [hset, ← truncClosedBall_eq_indicator] at h; exact h

end ProbabilityTheory
end KolmogorovThreeSeriesTheorem

section RademacherWitnesses
open MeasureTheory Filter Set TauCeti.Probability
open scoped Topology NNReal ENNReal
namespace ProbabilityTheory
variable {d : ℕ}

private lemma ae_abs_coord_eq_one_infinitePi_rademacher (k : ℕ) :
    ∀ᵐ ω : ℕ → ℝ ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure), |ω k| = 1 := by
  have hmap := Measure.infinitePi_map_eval (fun _ : ℕ ↦ rademacherMeasure) k
  filter_upwards [ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure hmap] with ω hω
  rcases hω with h1 | hm1
  · simp [h1]
  · simp [hm1]

private lemma memLp_scaled_rademacher (c : ℝ) (v : EuclideanSpace ℝ (Fin d)) (k : ℕ) :
    MemLp (fun ω : ℕ → ℝ ↦ (c * ω k) • v) 2
      (Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure) := by
  have hm : Measurable (fun ω : ℕ → ℝ ↦ (c * ω k) • v) := by fun_prop
  refine MemLp.of_bound hm.aestronglyMeasurable (|c| * ‖v‖) ?_
  filter_upwards [ae_abs_coord_eq_one_infinitePi_rademacher k] with ω hω
  simp [norm_smul, Real.norm_eq_abs, hω]

private lemma integral_scaled_rademacher (c : ℝ) (v : EuclideanSpace ℝ (Fin d)) (k : ℕ) :
    ∫ ω : ℕ → ℝ, (c * ω k) • v ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure) = 0 := by
  let g : ℝ → EuclideanSpace ℝ (Fin d) := fun x ↦ (c * x) • v
  have hg_meas : Measurable g := by fun_prop
  have hmap := Measure.infinitePi_map_eval (fun _ : ℕ ↦ rademacherMeasure) k
  have hg_sm : AEStronglyMeasurable g
      ((Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure).map (fun ω : ℕ → ℝ ↦ ω k)) := by
    rw [hmap]; exact hg_meas.aestronglyMeasurable
  have hint := integral_map (μ := Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure)
    (measurable_pi_apply k).aemeasurable hg_sm
  rw [hmap] at hint
  rw [show (∫ ω : ℕ → ℝ, (c * ω k) • v ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure)) =
      ∫ ω, g (ω k) ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure) from rfl,
    ← hint, integral_rademacherMeasure]
  simp only [g, mul_neg, mul_one, neg_smul, smul_neg, neg_add_cancel]

private lemma integral_norm_sq_scaled_rademacher (c : ℝ) (v : EuclideanSpace ℝ (Fin d)) (k : ℕ) :
    ∫ ω : ℕ → ℝ, ‖(c * ω k) • v‖ ^ 2 ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure) =
      c ^ 2 * ‖v‖ ^ 2 := by
  have h_ae : (fun ω : ℕ → ℝ ↦ ‖(c * ω k) • v‖ ^ 2) =ᵐ[Measure.infinitePi
      fun _ : ℕ ↦ rademacherMeasure] fun _ ↦ c ^ 2 * ‖v‖ ^ 2 := by
    filter_upwards [ae_abs_coord_eq_one_infinitePi_rademacher k] with ω hω
    simp only [norm_smul, Real.norm_eq_abs, abs_mul, hω, mul_one, mul_pow, sq_abs]
  rw [integral_congr_ae h_ae, integral_const, probReal_univ, one_smul]

/-- Active convergent Rademacher witness: on $(\mathbb{R}^{\mathbb{N}}, \rho^{\otimes \mathbb{N}})$
with $\rho = \mathrm{rademacherMeasure}$, for every $v \in \mathbb{R}^d$ the harmonic-scaled
Rademacher summands $X_k(\omega) = ((k + 1)^{-1}\,\omega_k)\,v$ converge almost surely. -/
theorem ae_exists_tendsto_harmonic_rademacher_smul (v : EuclideanSpace ℝ (Fin d)) :
    ∀ᵐ ω : ℕ → ℝ ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure),
      ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, (((k : ℝ) + 1)⁻¹ * ω k) • v) atTop (𝓝 S) := by
  have hind : iIndepFun (fun (k : ℕ) (ω : ℕ → ℝ) ↦ (((k : ℝ) + 1)⁻¹ * ω k) • v)
      (Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure) :=
    iIndepFun_infinitePi (P := fun _ : ℕ ↦ rademacherMeasure)
      (X := fun (k : ℕ) (x : ℝ) ↦ (((k : ℝ) + 1)⁻¹ * x) • v) (fun _ ↦ by fun_prop)
  have hsum_inv : Summable (fun k : ℕ ↦ ((k : ℝ) + 1)⁻¹ ^ 2) :=
    ((summable_nat_add_iff 1).mpr (Real.summable_nat_pow_inv.mpr one_lt_two)).congr fun k ↦ by
      push_cast; rw [inv_pow]
  have hsum := (hsum_inv.mul_right (‖v‖ ^ 2)).congr fun k ↦
    (integral_norm_sq_scaled_rademacher ((k : ℝ) + 1)⁻¹ v k).symm
  exact ae_exists_tendsto_sum_range_of_summable_norm_sq hind
    (fun k ↦ memLp_scaled_rademacher ((k : ℝ) + 1)⁻¹ v k)
    (fun k ↦ integral_scaled_rademacher ((k : ℝ) + 1)⁻¹ v k) hsum

/-- Active divergent Rademacher witness: on $(\mathbb{R}^{\mathbb{N}}, \rho^{\otimes \mathbb{N}})$,
for every nonzero vector $v \ne 0$ in $\mathbb{R}^d$, the unscaled Rademacher sequence
$X_k(\omega) = \omega_k\,v$ violates the tail-probability condition of Kolmogorov's three-series
theorem at $r = \|v\| > 0$ and fails to have almost-surely convergent partial sums. -/
theorem not_ae_exists_tendsto_rademacher_smul_of_ne_zero {v : EuclideanSpace ℝ (Fin d)}
    (hv : v ≠ 0) :
    ¬ ∀ᵐ ω : ℕ → ℝ ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure),
      ∃ S : EuclideanSpace ℝ (Fin d),
        Tendsto (fun N ↦ ∑ k ∈ Finset.range N, (ω k) • v) atTop (𝓝 S) := by
  let μR := Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure
  have hind : iIndepFun (fun (k : ℕ) (ω : ℕ → ℝ) ↦ (ω k) • v) μR :=
    iIndepFun_infinitePi (P := fun _ : ℕ ↦ rademacherMeasure)
      (X := fun (_ : ℕ) (x : ℝ) ↦ x • v) (fun _ ↦ by fun_prop)
  have hmeas : ∀ k : ℕ, AEMeasurable (fun ω : ℕ → ℝ ↦ (ω k) • v) μR :=
    fun _ ↦ (by fun_prop : Measurable _).aemeasurable
  intro hconv
  have htail := ((ae_exists_tendsto_sum_range_iff_threeSeries hmeas hind
    (norm_pos_iff.mpr hv)).mp hconv).1
  have h_one : ∀ k : ℕ, μR.real {ω : ℕ → ℝ | ‖v‖ ≤ ‖(ω k) • v‖} = 1 := fun k ↦ by
    have h_eq_univ : ({ω : ℕ → ℝ | ‖v‖ ≤ ‖(ω k) • v‖} : Set (ℕ → ℝ)) =ᵐ[μR] Set.univ := by
      filter_upwards [ae_abs_coord_eq_one_infinitePi_rademacher k] with ω hω
      simp [norm_smul, Real.norm_eq_abs, hω]
    rw [measureReal_congr h_eq_univ, probReal_univ]
  have h_const : Summable (fun _ : ℕ ↦ (1 : ℝ)) := htail.congr fun k ↦ h_one k
  exact zero_ne_one (tendsto_nhds_unique h_const.tendsto_atTop_zero tendsto_const_nhds)

/-- Combined `[NeZero d]` non-vacuity and non-tautology witness on the nontrivial product Rademacher
space $(\mathbb{R}^{\mathbb{N}}, \rho^{\otimes \mathbb{N}})$ and nontrivial target $\mathbb{R}^d$,
exhibiting a nonzero vector $e \in \mathbb{R}^d$ for which $\sum_{k < N} ((k + 1)^{-1}\,\omega_k) e$
converges almost surely whereas $\sum_{k < N} \omega_k\,e$ does not. -/
theorem exists_rademacher_ae_tendsto_and_not_ae_tendsto [NeZero d] :
    Nontrivial (ℕ → ℝ) ∧ Nontrivial (EuclideanSpace ℝ (Fin d)) ∧
      ∃ e : EuclideanSpace ℝ (Fin d), e ≠ 0 ∧
        (∀ᵐ ω : ℕ → ℝ ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure),
          ∃ S : EuclideanSpace ℝ (Fin d),
            Tendsto (fun N ↦ ∑ k ∈ Finset.range N, (((k : ℝ) + 1)⁻¹ * ω k) • e) atTop (𝓝 S)) ∧
        ¬ (∀ᵐ ω : ℕ → ℝ ∂(Measure.infinitePi fun _ : ℕ ↦ rademacherMeasure),
          ∃ S : EuclideanSpace ℝ (Fin d),
            Tendsto (fun N ↦ ∑ k ∈ Finset.range N, (ω k) • e) atTop (𝓝 S)) := by
  let e : EuclideanSpace ℝ (Fin d) := EuclideanSpace.single 0 1
  have he_ne : e ≠ 0 := fun h0 ↦ by
    have h1 : (e.ofLp 0 : ℝ) = 0 := by rw [h0]; rfl
    simp [e] at h1
  exact ⟨inferInstance, ⟨⟨e, 0, he_ne⟩⟩, e, he_ne,
    ae_exists_tendsto_harmonic_rademacher_smul e,
    not_ae_exists_tendsto_rademacher_smul_of_ne_zero he_ne⟩

end ProbabilityTheory
end RademacherWitnesses
