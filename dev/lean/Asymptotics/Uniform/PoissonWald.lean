module

public import Asymptotics.Uniform.Poisson
public import Asymptotics.Uniform.Mapping
public import Asymptotics.Uniform.Coverage

set_option linter.style.header false

/-! # Uniform coverage of the Poisson plug-in Wald interval -/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology
open scoped Real NNReal

namespace Asymptotics.Uniform.Poisson

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- Membership event for the two-sided plug-in Wald interval. -/
@[expose] def waldEvent {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (z : ℝ) (n : ℕ) : Set (Ω n) :=
  {x | |estimate sample n x - r n| ≤ z * √(estimate sample n x / n)}

private theorem wald_equiv {n : ℕ} (hn : n ≠ 0) {e r z : ℝ}
    (he : 0 ≤ e) (hr : 0 < r) (hz : 0 ≤ z) :
    |e - r| ≤ z * √(e / n) ↔
      (√(n : ℝ) * (e - r) - z^2 / (2 * √(n : ℝ))) / √(r + (z / (2 * √(n : ℝ)))^2)
        ∈ Icc (-z) z := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast Nat.pos_of_ne_zero hn
  have hs : 0 < √(n : ℝ) := Real.sqrt_pos.2 hn'
  have hq : 0 < √(r + (z / (2 * √(n : ℝ)))^2) := by positivity
  rw [mem_Icc, ← abs_le, abs_div, abs_of_pos hq, div_le_iff₀ hq]
  rw [← sq_le_sq₀ (abs_nonneg _) (mul_nonneg hz (Real.sqrt_nonneg _)),
    ← sq_le_sq₀ (abs_nonneg _) (mul_nonneg hz hq.le)]
  rw [sq_abs, sq_abs, mul_pow, mul_pow, Real.sq_sqrt (by positivity), Real.sq_sqrt (by positivity)]
  have hsq := Real.sq_sqrt hn'.le
  have h :
      (√(n : ℝ) * (e - r) - z ^ 2 / (2 * √(n : ℝ))) ^ 2 -
        z ^ 2 * (r + (z / (2 * √(n : ℝ))) ^ 2) =
        (n : ℝ) * ((e - r)^2 - z ^ 2 * (e / n)) := by
    conv_rhs => rw [← hsq]
    field_simp
    ring
  constructor
  · intro hle
    apply sub_nonpos.mp
    rw [h]
    exact mul_nonpos_of_nonneg_of_nonpos hn'.le (sub_nonpos.mpr hle)
  · intro hle
    apply sub_nonpos.mp
    by_contra! hpos
    exact (not_lt_of_ge (h ▸ sub_nonpos.mpr hle)) (mul_pos hn' hpos)

/-- Coverage along a convergent sequence of positive Poisson rates. -/
theorem wald_coverage_tendsto {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) (hpos : ∀ n, 0 < r n) (hr₀ : 0 < r₀)
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ (P n).real (waldEvent sample z n)) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let g (n : ℕ) (x : ℝ) :=
    (x - z^2 / (2 * √(n : ℝ))) / √((r n : ℝ) + (z / (2 * √(n : ℝ)))^2)
  let f (x : ℝ) := x / √(r₀ : ℝ)
  let X (n : ℕ) (x : Ω n) := √(n : ℝ) * (estimate sample n x - r n)
  have hX : TendstoInDistribution X atTop id P (gaussianReal 0 r₀) := mle_limit sample hr
  have hf : Continuous f := continuous_id.div_const _
  have hg (n : ℕ) : Measurable (g n) := by unfold g; fun_prop
  have hunif (K : Set ℝ) (hK : IsCompact K) : TendstoUniformlyOn g f atTop K := by
    let v (n : ℕ) := (2 * √(n : ℝ))⁻¹
    have hv : Tendsto v atTop (𝓝 0) := by
      simpa only [v, mul_inv, mul_zero, Function.comp_apply] using (tendsto_inv_atTop_zero.comp
        (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).const_mul (2 : ℝ)⁻¹
    let H (u : ℝ × ℝ) (x : ℝ) := (x - z^2 * u.2) / √(u.1 + (z * u.2)^2)
    have hv' : Tendsto (fun n ↦ ((r n : ℝ), v n)) atTop (𝓝 ((r₀ : ℝ), 0)) :=
      (NNReal.continuous_coe.continuousAt.tendsto.comp hr).prodMk_nhds hv
    have hcont : ∀ x ∈ K, ContinuousAt (fun p : (ℝ × ℝ) × ℝ ↦ H p.1 p.2) (((r₀ : ℝ), 0), x) := by
      intro x _
      apply ContinuousAt.div (by fun_prop) (by fun_prop)
      simp only [mul_zero, zero_pow (by decide : 2 ≠ 0), add_zero]
      positivity
    have ht := tendstoUniformlyOn_of_jointly_continuousAt hK hv' (H := H) (fun x hx ↦ hcont x hx)
    simpa [H, v, g, f, div_eq_mul_inv] using ht
  have h := continuous_comp_of_uniformOn_compacts hX hf hg hunif
  have hmap : (gaussianReal 0 r₀).map f = gaussianReal 0 1 := by
    unfold f
    rw [gaussianReal_map_div_const, zero_div]
    congr 1
    ext
    simpa only [NNReal.coe_div, NNReal.coe_mk, NNReal.coe_one, Real.sq_sqrt r₀.coe_nonneg] using
      div_self (show (r₀ : ℝ) ≠ 0 by exact_mod_cast hr₀.ne')
  have hZ : TendstoInDistribution (fun n ↦ g n ∘ X n) atTop id P (gaussianReal 0 1) := by
    refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, hmap] using h.tendsto
  let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
  have hQ : gaussianReal 0 1 (frontier (Icc (-z) z)) = 0 := by
    rw [frontier_Icc (by linarith)]
    exact Set.Countable.measure_zero (by simp) _
  have hC := coverage_tendsto hZ measurableSet_Icc hQ
  refine hC.congr' ((eventually_ne_atTop (0 : ℕ)).mono fun n hn ↦ ?_)
  congr 1
  ext x
  apply (wald_equiv hn _ _ hz).symm
  · exact div_nonneg (Finset.sum_nonneg fun _ _ ↦ Nat.cast_nonneg _) (Nat.cast_nonneg _)
  · exact_mod_cast hpos n

/-- Plug-in Wald coverage converges uniformly on compact sets of positive rates.
A standard normal central mass of 1 - α gives limiting coverage 1 - α. -/
theorem wald_coverage_uniform
    (laws : ℝ≥0 → ∀ n, Measure (Ω n))
    [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real (waldEvent (r := fun _ ↦ r) (samples r) z n))
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K := by
  apply uniformOn_of_drifting hK
  intro r p hr hp hlim
  exact wald_coverage_tendsto (P := fun n ↦ laws (r n) n) (fun n ↦ samples (r n) n)
    hlim (fun n ↦ hpos (hr n)) (hpos hp) hz

end Asymptotics.Uniform.Poisson

end
