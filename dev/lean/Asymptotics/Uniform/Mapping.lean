module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Topology.UniformSpace.UniformConvergence
import Mathlib.MeasureTheory.Measure.Prokhorov

set_option linter.style.header false

/-! # Continuous mapping with row-dependent functions -/

public section

open Filter MeasureTheory Set Topology
open scoped ENNReal

namespace Asymptotics.Uniform

/-- Joint continuity at a fixed parameter, over a compact set of inputs,
implies uniform convergence there as the parameter approaches that point. -/
theorem tendstoUniformlyOn_of_jointly_continuousAt {T E F : Type*}
    [MetricSpace T] [MetricSpace E] [MetricSpace F] {K : Set E} (hK : IsCompact K)
    {H : T → E → F} {a : ℕ → T} {p : T} (ha : Tendsto a atTop (𝓝 p))
    (hH : ∀ x ∈ K, ContinuousAt (fun u : T × E ↦ H u.1 u.2) (p, x)) :
    TendstoUniformlyOn (fun n ↦ H (a n)) (H p) atTop K := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have hU := ((isCompact_singleton (x := p)).prod hK).uniformContinuousAt_of_continuousAt
    (fun u : T × E ↦ H u.1 u.2) (fun ⟨q, x⟩ hqx ↦ by
      obtain rfl := mem_singleton_iff.mp hqx.1
      exact hH x hqx.2) (Metric.dist_mem_uniformity hε)
  obtain ⟨δ, hδ, hdist⟩ := Metric.mem_uniformity_dist.mp hU
  filter_upwards [Metric.tendsto_nhds.mp ha δ hδ] with n hn
  intro x hx
  exact hdist (a := (p, x)) (b := (a n, x))
    (by simpa [Prod.dist_eq, dist_comm] using hn) ⟨mem_singleton _, hx⟩

variable {E F : Type*} [MetricSpace E] [CompleteSpace E] [SecondCountableTopology E]
  [MeasurableSpace E] [BorelSpace E] [MetricSpace F] [MeasurableSpace F] [BorelSpace F]

/-- Continuous mapping with transformations that converge uniformly on compact sets. -/
theorem continuous_comp_of_uniformOn_compacts {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Q : Measure E} [IsProbabilityMeasure Q] {X : ∀ n, Ω n → E}
    (hX : TendstoInDistribution X atTop id P Q)
    {g : ℕ → E → F} {f : E → F} (hf : Continuous f) (hg : ∀ n, Measurable (g n))
    (hunif : ∀ K : Set E, IsCompact K → TendstoUniformlyOn g f atTop K) :
    TendstoInDistribution (fun n ↦ g n ∘ X n) atTop f P Q := by
  let μ (n : ℕ) : ProbabilityMeasure E := ⟨(P n).map (X n), by
    let := hX.forall_aemeasurable n
    infer_instance⟩
  let ν : ProbabilityMeasure E := ⟨Q, inferInstance⟩
  have hμ : Tendsto μ atTop (𝓝 ν) := by
    simpa only [μ, ν, Measure.map_id] using hX.tendsto
  have htight : IsTightMeasureSet ((fun p : ProbabilityMeasure E ↦ (p : Measure E)) ''
      insert ν (range μ)) := by
    exact isTightMeasureSet_of_isCompact_closure hμ.isCompact_insert_range.closure
  refine ⟨fun n ↦ (hg n).comp_aemeasurable (hX.forall_aemeasurable n),
    hf.measurable.aemeasurable, ?_⟩
  apply tendsto_iff_forall_lipschitz_integral_tendsto.mpr
  rintro H ⟨M, hM⟩ ⟨L, hL⟩
  have hH := hL.continuous
  have hbase := (hX.continuous_comp hf).tendsto
  have hlim := tendsto_iff_forall_lipschitz_integral_tendsto.mp hbase H ⟨M, hM⟩ ⟨L, hL⟩
  let r (n : ℕ) : ℝ :=
    (∫ y, H (g n y) ∂(μ n : Measure E)) - ∫ y, H (f y) ∂(μ n : Measure E)
  have hr : Tendsto r atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero, tendsto_order]
    refine ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le (norm_nonneg _), ?_⟩
    intro b hb
    obtain ⟨y₀⟩ := nonempty_of_isProbabilityMeasure Q
    let δ := b / (2 * ((L : ℝ) + M + 1))
    have hM0 : 0 ≤ M := by
      have x := hM (f y₀) (f y₀)
      simpa using x
    have hδ : δ > 0 := by dsimp [δ]; positivity
    obtain ⟨K, hK, hbound⟩ :=
      isTightMeasureSet_iff_exists_isCompact_measure_compl_le.mp htight
        (ENNReal.ofReal δ) (by positivity)
    have hμK (n : ℕ) : (μ n : Measure E).real Kᶜ ≤ δ := by
      have h := hbound (μ n) ⟨μ n, mem_insert_of_mem _ (mem_range_self n), rfl⟩
      simpa [Measure.real, ENNReal.toReal_ofReal hδ.le] using
        ENNReal.toReal_mono ENNReal.ofReal_ne_top h
    filter_upwards [(Metric.tendstoUniformlyOn_iff.mp (hunif K hK)) δ hδ] with n hn
    let D := fun y ↦ H (g n y) - H (f y)
    have hDm : Measurable D := (hH.measurable.comp (hg n)).sub (hH.measurable.comp hf.measurable)
    have hD (y : E) : ‖D y‖ ≤ M := by rw [← dist_eq_norm]; exact hM _ _
    have hDi : Integrable D (μ n : Measure E) := Integrable.of_bound hDm.aestronglyMeasurable M
      (ae_of_all _ hD)
    have hI {w : E → F} (hw : Measurable w) : Integrable (H ∘ w) (μ n : Measure E) := by
      apply Integrable.of_bound (hH.measurable.comp hw).aestronglyMeasurable (‖H (f y₀)‖ + M)
      apply ae_of_all _
      intro y
      change ‖H (w y)‖ ≤ ‖H (f y₀)‖ + M
      calc
        _ ≤ ‖H (f y₀)‖ + ‖H (w y) - H (f y₀)‖ := norm_le_insert' _ _
        _ ≤ _ := by rw [← dist_eq_norm]; gcongr; exact hM _ _
    have hb' : (L : ℝ) * δ + M * δ < b := by
      dsimp [δ]
      rw [← add_mul, ← mul_div_assoc, div_lt_iff₀ (by positivity)]
      exact mul_lt_mul_of_pos_right (by linarith [L.coe_nonneg]) hb |>.trans_eq (mul_comm _ _)
    calc
      ‖r n‖ = ‖∫ y, D y ∂(μ n : Measure E)‖ := by
        dsimp [r, D]
        exact congrArg (fun a : ℝ ↦ |a|) (integral_sub (hI (hg n)) (hI hf.measurable)).symm
      _ ≤ ∫ y, ‖D y‖ ∂(μ n : Measure E) := norm_integral_le_integral_norm _
      _ = (∫ y in K, ‖D y‖ ∂(μ n : Measure E)) +
          ∫ y in Kᶜ, ‖D y‖ ∂(μ n : Measure E) :=
        (integral_add_compl hK.measurableSet hDi.norm).symm
      _ ≤ (∫ _ in K, (L : ℝ) * δ ∂(μ n : Measure E)) +
          ∫ _ in Kᶜ, M ∂(μ n : Measure E) := by
        apply add_le_add
        · apply setIntegral_mono_on hDi.norm.integrableOn integrableOn_const hK.measurableSet
          intro y hy
          change ‖H (g n y) - H (f y)‖ ≤ _
          rw [← dist_eq_norm, dist_comm]
          exact (hL.dist_le_mul _ _).trans (mul_le_mul_of_nonneg_left (hn y hy).le L.coe_nonneg)
        · exact setIntegral_mono hDi.norm.integrableOn integrableOn_const hD
      _ ≤ (L : ℝ) * δ + M * δ := by
        simp only [setIntegral_const, smul_eq_mul]
        calc
          _ ≤ 1 * ((L : ℝ) * δ) + δ * M := by
            exact add_le_add (mul_le_mul_of_nonneg_right measureReal_le_one (by positivity))
              (mul_le_mul_of_nonneg_right (hμK n) hM0)
          _ = _ := by ring
      _ < b := hb'
  have he (n : ℕ) :
      (∫ y, H y ∂((P n).map (g n ∘ X n))) =
        r n + ∫ y, H y ∂((P n).map (f ∘ X n)) := by
    rw [← AEMeasurable.map_map_of_aemeasurable (hg n).aemeasurable (hX.forall_aemeasurable n),
      ← AEMeasurable.map_map_of_aemeasurable hf.measurable.aemeasurable (hX.forall_aemeasurable n),
      integral_map (hg n).aemeasurable hH.aestronglyMeasurable,
      integral_map hf.measurable.aemeasurable hH.aestronglyMeasurable]
    dsimp [r, μ, Function.comp_def]
    ring
  refine (show Tendsto (fun n ↦ r n + ∫ y, H y ∂((P n).map (f ∘ X n))) atTop
    (𝓝 (∫ y, H y ∂(Q.map f))) from ?_).congr (fun n ↦ (he n).symm)
  simpa only [ProbabilityMeasure.coe_mk, zero_add, Function.comp_id] using hr.add hlim

end Asymptotics.Uniform

end
