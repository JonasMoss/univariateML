module

public import TauCeti.Probability.Quantile

import TauCeti.Probability.Distributions.Gaussian.Cdf

/-!
# Functional Cumulative Distribution Functions, Generalized Quantiles, and Horizontal Plateaus

This module develops the functional interface for real cumulative distribution functions and their
generalized inverse quantile operators, bridged directly to `ProbabilityTheory.cdf`,
`MeasureTheory.Measure.quantile`, and `MeasureTheory.Measure.upperQuantile` from `TauCeti`:

1. **Functional CDF mixin and Lebesgue–Stieltjes bijection**: the predicate class
   `ProbabilityTheory.IsCdf` characterizing functions `F : ℝ → ℝ` that are monotone,
   right-continuous, and satisfy `lim_{x → -∞} F x = 0` and `lim_{x → +∞} F x = 1`; its
   `StieltjesFunction` bundling `ProbabilityTheory.IsCdf.toStieltjesFunction`; the probability
   measure recovery `ProbabilityTheory.IsCdf.cdf_measure`; non-vacuity and non-tautology witnesses;
   and closure under positive affine rescaling.
2. **Lower generalized inverse (`genInvCdf`) and `TauCeti` quantile bridge**: the functional lower
   quantile `ProbabilityTheory.genInvCdf`, its exact bridges `ProbabilityTheory.genInvCdf_cdf` and
   `ProbabilityTheory.IsCdf.quantile_measure` to `MeasureTheory.Measure.quantile`, Galois
   characterization on `(0, 1)`, left-continuity, and positive affine equivariance.
3. **Upper generalized inverse (`upperInvCdf`) and level-set lower inverse (`levelLowerInvCdf`)**:
   the sublevel supremum `ProbabilityTheory.upperInvCdf` and fiber infimum
   `ProbabilityTheory.levelLowerInvCdf`, the strict-superlevel representation
   `ProbabilityTheory.IsCdf.upperInvCdf_eq_sInf_lt` bridging to
   `MeasureTheory.Measure.upperQuantile`, continuous sublevel Galois connections, compact fiber
   intervals `{z | F z = u} = [genInvCdf F u, upperInvCdf F u]`, strict monotonicity on `(0, 1)`,
   and coincidence of all three generalized inverses when `F` is continuous and strictly
   increasing.
4. **Horizontal plateau transform (`plateauCdf`) and strict quantile gap witnesses**: the plateau
   insertion operator `ProbabilityTheory.plateauCdf` and continuous cumulative distribution
   witnesses constructed from `cdf (gaussianReal 0 1)` exhibiting strict quantile gaps
   `genInvCdf F u < upperInvCdf F u` and `levelLowerInvCdf F u < upperInvCdf F u`.

## Main declarations

* `ProbabilityTheory.IsCdf`, `ProbabilityTheory.IsCdf.toStieltjesFunction`,
  `ProbabilityTheory.IsCdf.cdf_measure`: functional CDF class and Lebesgue–Stieltjes correspondence.
* `ProbabilityTheory.genInvCdf`, `ProbabilityTheory.genInvCdf_cdf`,
  `ProbabilityTheory.IsCdf.quantile_measure`, `ProbabilityTheory.IsCdf.genInvCdf_le_iff`: lower
  quantile function, `TauCeti` quantile bridge, and Galois connection.
* `ProbabilityTheory.upperInvCdf`, `ProbabilityTheory.levelLowerInvCdf`,
  `ProbabilityTheory.IsCdf.upperQuantile_measure`, `ProbabilityTheory.IsCdf.le_upperInvCdf_iff`,
  `ProbabilityTheory.IsCdf.setOf_eq_eq_Icc`: upper and level-set quantiles, `TauCeti` upper-quantile
  bridge, continuous sublevel Galois connection, and compact fiber interval characterization.
* `ProbabilityTheory.upperInvCdf_eq_genInvCdf_of_strictMono`,
  `ProbabilityTheory.levelLowerInvCdf_eq_upperInvCdf_of_strictMono`: coincidence of generalized
  inverses under continuity and strict monotonicity.
* `ProbabilityTheory.plateauCdf`, `ProbabilityTheory.IsCdf.plateauCdf`,
  `ProbabilityTheory.exists_continuous_genInvCdf_lt_upperInvCdf`,
  `ProbabilityTheory.exists_continuous_levelLowerInvCdf_lt_upperInvCdf`: horizontal plateau
  transform and strict quantile-gap witnesses.
-/

public section

open Filter MeasureTheory Set
open scoped NNReal Topology

namespace ProbabilityTheory

/-! ### Functional cumulative distribution functions and Stieltjes bijection -/

section IsCdf

/-- Mixin predicate asserting that `F : ℝ → ℝ` is a cumulative distribution function: monotone
non-decreasing, right-continuous at every real point, with limit `0` at `-∞` and limit `1` at
`+∞`. -/
class IsCdf (F : ℝ → ℝ) : Prop where
  /-- Every cumulative distribution function is monotone non-decreasing on `ℝ`. -/
  monotone : Monotone F
  /-- Every cumulative distribution function is right-continuous at every point of `ℝ`. -/
  continuousWithinAt_Ici : ∀ x, ContinuousWithinAt F (Set.Ici x) x
  /-- Every cumulative distribution function tends to `0` at `-∞`. -/
  tendsto_atBot : Filter.Tendsto F Filter.atBot (nhds 0)
  /-- Every cumulative distribution function tends to `1` at `+∞`. -/
  tendsto_atTop : Filter.Tendsto F Filter.atTop (nhds 1)

/-- Characterization of `ProbabilityTheory.IsCdf` by monotonicity, right-continuity, and the
asymptotic limits `0` at `-∞` and `1` at `+∞`. -/
@[simp, grind =]
theorem isCdf_iff {F : ℝ → ℝ} :
    IsCdf F ↔ Monotone F ∧ (∀ x, ContinuousWithinAt F (Set.Ici x) x) ∧
      Filter.Tendsto F Filter.atBot (nhds 0) ∧ Filter.Tendsto F Filter.atTop (nhds 1) :=
  ⟨fun h ↦ ⟨h.monotone, h.continuousWithinAt_Ici, h.tendsto_atBot, h.tendsto_atTop⟩,
    fun ⟨hm, hc, hb, ht⟩ ↦ ⟨hm, hc, hb, ht⟩⟩

/-- Every cumulative distribution function is nonnegative everywhere on `ℝ`. -/
theorem IsCdf.nonneg {F : ℝ → ℝ} (hF : IsCdf F) (x : ℝ) : 0 ≤ F x :=
  le_of_tendsto hF.tendsto_atBot (eventually_atBot.mpr ⟨x, fun _ hy ↦ hF.monotone hy⟩)

/-- Every cumulative distribution function is bounded above by `1` on `ℝ`. -/
theorem IsCdf.le_one {F : ℝ → ℝ} (hF : IsCdf F) (x : ℝ) : F x ≤ 1 :=
  ge_of_tendsto hF.tendsto_atTop (eventually_atTop.mpr ⟨x, fun _ hy ↦ hF.monotone hy⟩)

/-- Every cumulative distribution function takes values in the unit interval `[0, 1]`. -/
theorem IsCdf.mem_Icc {F : ℝ → ℝ} (hF : IsCdf F) (x : ℝ) : F x ∈ Set.Icc 0 1 :=
  ⟨hF.nonneg x, hF.le_one x⟩

/-- For every Borel measure `μ` on `ℝ`, `ProbabilityTheory.cdf μ` satisfies
`ProbabilityTheory.IsCdf`. -/
instance instIsCdfCdf (μ : Measure ℝ) : IsCdf (cdf μ) where
  monotone := monotone_cdf μ
  continuousWithinAt_Ici := (cdf μ).right_continuous
  tendsto_atBot := tendsto_cdf_atBot μ
  tendsto_atTop := tendsto_cdf_atTop μ

/-- Explicit cumulative distribution function witness for `ProbabilityTheory.cdf μ`. -/
theorem isCdf_cdf (μ : Measure ℝ) : IsCdf (cdf μ) :=
  inferInstance

/-- Canonical `StieltjesFunction ℝ` bundled from a cumulative distribution function. -/
noncomputable def IsCdf.toStieltjesFunction {F : ℝ → ℝ} (hF : IsCdf F) : StieltjesFunction ℝ where
  toFun := F
  mono' := hF.monotone
  right_continuous' := hF.continuousWithinAt_Ici

/-- Structural unfolding of `ProbabilityTheory.IsCdf.toStieltjesFunction`. -/
theorem IsCdf.toStieltjesFunction_def {F : ℝ → ℝ} (hF : IsCdf F) :
    hF.toStieltjesFunction = ⟨F, hF.monotone, hF.continuousWithinAt_Ici⟩ :=
  (rfl)

/-- Coercing `ProbabilityTheory.IsCdf.toStieltjesFunction` to a function recovers `F`. -/
@[simp, grind =]
theorem IsCdf.coe_toStieltjesFunction {F : ℝ → ℝ} (hF : IsCdf F) :
    (hF.toStieltjesFunction : ℝ → ℝ) = F :=
  (rfl)

/-- The Lebesgue–Stieltjes Borel measure induced by a cumulative distribution function is a
probability measure on `ℝ`. -/
theorem IsCdf.isProbabilityMeasure_measure {F : ℝ → ℝ} (hF : IsCdf F) :
    IsProbabilityMeasure hF.toStieltjesFunction.measure :=
  ⟨by simpa using hF.toStieltjesFunction.measure_univ hF.tendsto_atBot hF.tendsto_atTop⟩

/-- The bundled `StieltjesFunction` cumulative distribution function of the Lebesgue–Stieltjes
measure induced by `F` equals `hF.toStieltjesFunction`. -/
theorem IsCdf.cdf_measure_eq {F : ℝ → ℝ} (hF : IsCdf F) :
    cdf hF.toStieltjesFunction.measure = hF.toStieltjesFunction :=
  cdf_measure_stieltjesFunction hF.toStieltjesFunction hF.tendsto_atBot hF.tendsto_atTop

/-- Every cumulative distribution function equals `ProbabilityTheory.cdf` of its associated
Lebesgue–Stieltjes probability measure on `ℝ`. -/
@[simp, grind =]
theorem IsCdf.cdf_measure {F : ℝ → ℝ} (hF : IsCdf F) :
    (cdf hF.toStieltjesFunction.measure : ℝ → ℝ) = F := by
  rw [hF.cdf_measure_eq, hF.coe_toStieltjesFunction]

/-- Positive non-vacuity witness for `ProbabilityTheory.IsCdf`, realized by the standard Gaussian
cumulative distribution function `cdf (gaussianReal 0 1)`. -/
theorem exists_isCdf : ∃ F : ℝ → ℝ, IsCdf F :=
  ⟨cdf (gaussianReal 0 1), isCdf_cdf (gaussianReal 0 1)⟩

/-- Negative non-tautology witness for `ProbabilityTheory.IsCdf`, realized by the constant zero
function on `ℝ`. -/
theorem exists_not_isCdf : ∃ F : ℝ → ℝ, ¬ IsCdf F :=
  ⟨fun _ ↦ 0, fun h ↦ zero_ne_one (tendsto_nhds_unique tendsto_const_nhds h.tendsto_atTop)⟩

/-- Positive affine rescaling `x ↦ F ((x - μ) / σ)` with `σ > 0` preserves
`ProbabilityTheory.IsCdf`. -/
theorem IsCdf.comp_sub_div {F : ℝ → ℝ} (hF : IsCdf F) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    IsCdf (fun x ↦ F ((x - μ) / σ)) := by
  let g : ℝ → ℝ := fun x ↦ (x - μ) / σ
  have hg_mono : Monotone g := fun _ _ hxy ↦
    div_le_div_of_nonneg_right (sub_le_sub_right hxy μ) hσ.le
  have hg_cont : Continuous g := by fun_prop
  exact ⟨hF.monotone.comp hg_mono,
    fun x ↦ (hF.continuousWithinAt_Ici (g x)).comp hg_cont.continuousWithinAt fun _ hy ↦
      hg_mono hy,
    hF.tendsto_atBot.comp
      ((tendsto_atBot_add_const_right _ (-μ) tendsto_id).atBot_mul_const (inv_pos.mpr hσ)),
    hF.tendsto_atTop.comp
      ((tendsto_atTop_add_const_right _ (-μ) tendsto_id).atTop_mul_const (inv_pos.mpr hσ))⟩

end IsCdf

/-! ### Lower generalized inverse (`genInvCdf`) and `TauCeti` quantile bridge -/

section GenInvCdf

/-- Lower generalized inverse cumulative distribution function (quantile function)
`inf {x ∈ ℝ | u ≤ F x}`. -/
noncomputable def genInvCdf (F : ℝ → ℝ) (u : ℝ) : ℝ :=
  sInf {x : ℝ | u ≤ F x}

/-- Function-level unfolding of `ProbabilityTheory.genInvCdf`. -/
theorem genInvCdf_def (F : ℝ → ℝ) :
    genInvCdf F = fun u ↦ sInf {x : ℝ | u ≤ F x} :=
  (rfl)

/-- Pointwise evaluation of `ProbabilityTheory.genInvCdf` as a superlevel infimum. -/
theorem genInvCdf_apply (F : ℝ → ℝ) (u : ℝ) :
    genInvCdf F u = sInf {x : ℝ | u ≤ F x} :=
  (rfl)

/-- The lower generalized inverse of any constant function vanishes everywhere under the real
infimum convention. -/
@[simp]
theorem genInvCdf_const (c u : ℝ) : genInvCdf (fun _ ↦ c) u = 0 := by
  rw [genInvCdf_apply]
  by_cases h : u ≤ c
  · simp only [h, ofPred_true, Real.sInf_univ]
  · simp only [h, ofPred_false, Real.sInf_empty]

/-- For every Borel measure `μ` on `ℝ`, `ProbabilityTheory.genInvCdf (cdf μ)` coincides with
`MeasureTheory.Measure.quantile μ`. -/
@[simp, grind =]
theorem genInvCdf_cdf (μ : Measure ℝ) (u : ℝ) : genInvCdf (cdf μ) u = μ.quantile u := by
  rw [genInvCdf_apply, Measure.quantile_def]

/-- The `TauCeti` quantile of the Lebesgue–Stieltjes measure induced by `hF : IsCdf F` recovers
`ProbabilityTheory.genInvCdf F`. -/
@[simp, grind =]
theorem IsCdf.quantile_measure {F : ℝ → ℝ} (hF : IsCdf F) (u : ℝ) :
    hF.toStieltjesFunction.measure.quantile u = genInvCdf F u := by
  rw [← genInvCdf_cdf, hF.cdf_measure]

/-- For any cumulative distribution function `F` and level `u < 1`, the superlevel set
`{x : ℝ | u ≤ F x}` is nonempty. -/
theorem IsCdf.nonempty_setOf_le {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu : u < 1) :
    {x : ℝ | u ≤ F x}.Nonempty := by
  simpa only [hF.cdf_measure] using hF.toStieltjesFunction.measure.nonempty_setOf_le_cdf hu

/-- For any cumulative distribution function `F` and positive level `0 < u`, the superlevel set
`{x : ℝ | u ≤ F x}` is bounded below. -/
theorem IsCdf.bddBelow_setOf_le {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu : 0 < u) :
    BddBelow {x : ℝ | u ≤ F x} := by
  simpa only [hF.cdf_measure] using hF.toStieltjesFunction.measure.bddBelow_setOf_le_cdf hu

/-- At any nonpositive level `u ≤ 0`, `ProbabilityTheory.genInvCdf F u` takes the value `0`. -/
theorem IsCdf.genInvCdf_of_nonpos {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu : u ≤ 0) :
    genInvCdf F u = 0 := by
  rw [← hF.quantile_measure, Measure.quantile_of_nonpos _ hu]

/-- Above level `1`, `ProbabilityTheory.genInvCdf F u` takes the value `0`. -/
theorem IsCdf.genInvCdf_of_one_lt {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu : 1 < u) :
    genInvCdf F u = 0 := by
  rw [← hF.quantile_measure, Measure.quantile_of_one_lt _ hu]

/-- If `0 < u` and `u ≤ F x`, then `genInvCdf F u ≤ x`. -/
theorem IsCdf.genInvCdf_le_of_le {F : ℝ → ℝ} (hF : IsCdf F) {u x : ℝ} (hu : 0 < u)
    (hx : u ≤ F x) : genInvCdf F u ≤ x :=
  csInf_le (hF.bddBelow_setOf_le hu) hx

/-- If `u < 1` and `F x < u`, then `x ≤ genInvCdf F u`. -/
theorem IsCdf.le_genInvCdf_of_lt {F : ℝ → ℝ} (hF : IsCdf F) {u x : ℝ} (hu : u < 1)
    (hx : F x < u) : x ≤ genInvCdf F u :=
  le_csInf (hF.nonempty_setOf_le hu) fun _ hy ↦
    le_of_not_gt fun hxy ↦ not_le_of_gt ((hF.monotone hxy.le).trans_lt hx) hy

/-- Right-continuous superlevel attainment: for every `u < 1`, `u ≤ F (genInvCdf F u)`. -/
theorem IsCdf.le_apply_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu : u < 1) :
    u ≤ F (genInvCdf F u) := by
  simpa only [hF.cdf_measure, hF.quantile_measure] using
    hF.toStieltjesFunction.measure.le_cdf_quantile hu

/-- Galois connection for `ProbabilityTheory.genInvCdf` at interior levels `u ∈ (0, 1)`:
`genInvCdf F u ≤ x ↔ u ≤ F x`. -/
theorem IsCdf.genInvCdf_le_iff {F : ℝ → ℝ} (hF : IsCdf F) {u x : ℝ} (hu0 : 0 < u)
    (hu1 : u < 1) : genInvCdf F u ≤ x ↔ u ≤ F x := by
  simpa only [hF.cdf_measure, hF.quantile_measure] using
    hF.toStieltjesFunction.measure.quantile_le_iff hu0 hu1

/-- Contrapositive Galois connection for `ProbabilityTheory.genInvCdf` at interior levels
`u ∈ (0, 1)`: `x < genInvCdf F u ↔ F x < u`. -/
theorem IsCdf.lt_genInvCdf_iff {F : ℝ → ℝ} (hF : IsCdf F) {u x : ℝ} (hu0 : 0 < u)
    (hu1 : u < 1) : x < genInvCdf F u ↔ F x < u := by
  simpa only [hF.cdf_measure, hF.quantile_measure] using
    hF.toStieltjesFunction.measure.lt_quantile_iff hu0 hu1

/-- For any cumulative distribution function `F`, `ProbabilityTheory.genInvCdf F` is monotone on
`Set.Ioo 0 1`. -/
theorem IsCdf.monotoneOn_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) :
    MonotoneOn (genInvCdf F) (Set.Ioo 0 1) := by
  have h := hF.toStieltjesFunction.measure.monotoneOn_quantile
  rwa [funext hF.quantile_measure] at h

/-- Monotonicity of `ProbabilityTheory.genInvCdf F` for `0 < u₁ ≤ u₂ < 1`. -/
theorem IsCdf.genInvCdf_mono {F : ℝ → ℝ} (hF : IsCdf F) {u₁ u₂ : ℝ} (hu₁ : 0 < u₁)
    (h : u₁ ≤ u₂) (hu₂ : u₂ < 1) : genInvCdf F u₁ ≤ genInvCdf F u₂ :=
  hF.monotoneOn_genInvCdf ⟨hu₁, h.trans_lt hu₂⟩ ⟨hu₁.trans_le h, hu₂⟩ h

/-- For any cumulative distribution function `F`, `ProbabilityTheory.genInvCdf F` is
left-continuous at every interior level `u ∈ (0, 1)`. -/
theorem IsCdf.continuousWithinAt_Iio_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : ContinuousWithinAt (genInvCdf F) (Set.Iio u) u := by
  let _ := hu0
  have h := hF.toStieltjesFunction.measure.continuousWithinAt_Iio_quantile hu1
  rwa [funext hF.quantile_measure] at h

/-- Positive affine equivariance of `ProbabilityTheory.genInvCdf` on `(0, 1)`: rescaling a
cumulative distribution function by `x ↦ F ((x - μ) / σ)` with `σ > 0` maps quantiles to
`σ * genInvCdf F u + μ`. -/
theorem IsCdf.genInvCdf_comp_sub_div {F : ℝ → ℝ} (hF : IsCdf F) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    genInvCdf (fun x ↦ F ((x - μ) / σ)) u = σ * genInvCdf F u + μ := by
  refine eq_of_forall_ge_iff fun x ↦ ?_
  rw [(hF.comp_sub_div μ hσ).genInvCdf_le_iff hu0 hu1, ← hF.genInvCdf_le_iff hu0 hu1,
    le_div_iff₀ hσ]
  exact ⟨fun h ↦ by linarith, fun h ↦ by linarith⟩

end GenInvCdf

/-! ### Upper generalized inverse and level-set lower inverse -/

section UpperAndLevelInvCdf

/-- Upper generalized inverse `sup (F ⁻¹' (-∞, u])` of a real function `F : ℝ → ℝ` at level `u`. -/
noncomputable def upperInvCdf (F : ℝ → ℝ) (u : ℝ) : ℝ :=
  sSup (F ⁻¹' Set.Iic u)

/-- Function-level unfolding of `ProbabilityTheory.upperInvCdf` as a sublevel preimage supremum. -/
theorem upperInvCdf_def (F : ℝ → ℝ) :
    upperInvCdf F = fun u ↦ sSup (F ⁻¹' Set.Iic u) :=
  (rfl)

/-- Pointwise evaluation of `ProbabilityTheory.upperInvCdf` at `(F, u)`. -/
theorem upperInvCdf_apply (F : ℝ → ℝ) (u : ℝ) :
    upperInvCdf F u = sSup (F ⁻¹' Set.Iic u) :=
  (rfl)

/-- The upper generalized inverse of any constant function vanishes everywhere under the real
supremum convention. -/
@[simp]
theorem upperInvCdf_const (c u : ℝ) : upperInvCdf (fun _ ↦ c) u = 0 := by
  rw [upperInvCdf_apply]
  by_cases h : c ≤ u
  · have hset : (fun _ : ℝ ↦ c) ⁻¹' Set.Iic u = Set.univ := eq_univ_of_forall fun _ ↦ h
    rw [hset, Real.sSup_univ]
  · have hset : (fun _ : ℝ ↦ c) ⁻¹' Set.Iic u = ∅ := eq_empty_of_forall_notMem fun _ ↦ h
    rw [hset, Real.sSup_empty]

/-- Level-set lower inverse `inf {z ∈ ℝ | F z = u}` of a real function `F : ℝ → ℝ` at level `u`. -/
noncomputable def levelLowerInvCdf (F : ℝ → ℝ) (u : ℝ) : ℝ :=
  sInf {z : ℝ | F z = u}

/-- Function-level unfolding of `ProbabilityTheory.levelLowerInvCdf` as a fiber infimum. -/
theorem levelLowerInvCdf_def (F : ℝ → ℝ) :
    levelLowerInvCdf F = fun u ↦ sInf {z : ℝ | F z = u} :=
  (rfl)

/-- Pointwise evaluation of `ProbabilityTheory.levelLowerInvCdf` at `(F, u)`. -/
theorem levelLowerInvCdf_apply (F : ℝ → ℝ) (u : ℝ) :
    levelLowerInvCdf F u = sInf {z : ℝ | F z = u} :=
  (rfl)

/-- The level-set lower inverse of any constant function vanishes everywhere under the real
infimum convention. -/
@[simp]
theorem levelLowerInvCdf_const (c u : ℝ) : levelLowerInvCdf (fun _ ↦ c) u = 0 := by
  rw [levelLowerInvCdf_apply]
  by_cases h : c = u
  · simp only [h, ofPred_true, Real.sInf_univ]
  · simp only [h, ofPred_false, Real.sInf_empty]

/-- For a cumulative distribution function `F` and positive level `0 < u`, the sublevel preimage
`F ⁻¹' Set.Iic u` is nonempty. -/
theorem IsCdf.nonempty_preimage_Iic {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu0 : 0 < u) :
    (F ⁻¹' Set.Iic u).Nonempty := by
  obtain ⟨x, hx⟩ := eventually_atBot.mp (hF.tendsto_atBot.eventually (gt_mem_nhds hu0))
  exact ⟨x, (hx x le_rfl).le⟩

/-- For a cumulative distribution function `F` and level `u < 1`, the sublevel preimage
`F ⁻¹' Set.Iic u` is bounded above. -/
theorem IsCdf.bddAbove_preimage_Iic {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu1 : u < 1) :
    BddAbove (F ⁻¹' Set.Iic u) := by
  obtain ⟨M, hM⟩ := eventually_atTop.mp (hF.tendsto_atTop.eventually (lt_mem_nhds hu1))
  exact ⟨M, fun y (hy : F y ≤ u) ↦ le_of_not_gt fun hMy ↦ hy.not_gt (hM y hMy.le)⟩

/-- If `u < 1` and `F z ≤ u`, then `z ≤ upperInvCdf F u`. -/
theorem IsCdf.le_upperInvCdf_of_le {F : ℝ → ℝ} (hF : IsCdf F) {u z : ℝ} (hu1 : u < 1)
    (hz : F z ≤ u) : z ≤ upperInvCdf F u :=
  le_csSup (hF.bddAbove_preimage_Iic hu1) hz

/-- If `F ⁻¹' Set.Iic u` is nonempty and `u < F z`, then `upperInvCdf F u ≤ z`. -/
theorem IsCdf.upperInvCdf_le_of_lt_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) {u z : ℝ}
    (hne : (F ⁻¹' Set.Iic u).Nonempty) (hz : u < F z) : upperInvCdf F u ≤ z :=
  csSup_le hne fun _ (hy : F _ ≤ u) ↦
    le_of_not_gt fun hzy ↦ not_lt_of_ge hy (hz.trans_le (hF.monotone hzy.le))

/-- If `0 < u` and `u < F z`, then `upperInvCdf F u ≤ z`. -/
theorem IsCdf.upperInvCdf_le_of_lt {F : ℝ → ℝ} (hF : IsCdf F) {u z : ℝ} (hu0 : 0 < u)
    (hz : u < F z) : upperInvCdf F u ≤ z :=
  hF.upperInvCdf_le_of_lt_of_nonempty (hF.nonempty_preimage_Iic hu0) hz

/-- Dual representation of `ProbabilityTheory.upperInvCdf` on `(0, 1)` as the infimum of strict
superlevel points `{x : ℝ | u < F x}`. -/
theorem IsCdf.upperInvCdf_eq_sInf_lt {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu0 : 0 < u)
    (hu1 : u < 1) : upperInvCdf F u = sInf {x : ℝ | u < F x} := by
  have hne : {x : ℝ | u < F x}.Nonempty :=
    (hF.tendsto_atTop.eventually (eventually_gt_nhds hu1)).exists
  have hbdd : BddBelow {x : ℝ | u < F x} :=
    (hF.bddBelow_setOf_le hu0).mono (ofPred_subset_ofPred.2 fun _ ↦ le_of_lt)
  refine le_antisymm (le_csInf hne fun x hx ↦ hF.upperInvCdf_le_of_lt hu0 hx) ?_
  refine le_of_forall_gt_imp_ge_of_dense fun y hy ↦ csInf_le hbdd ?_
  exact lt_of_not_ge fun hFy ↦ hy.not_ge (hF.le_upperInvCdf_of_le hu1 hFy)

/-- On `(0, 1)`, `MeasureTheory.Measure.upperQuantile` of the Lebesgue–Stieltjes measure induced by
`hF : IsCdf F` agrees with `ProbabilityTheory.upperInvCdf F`. -/
theorem IsCdf.upperQuantile_measure {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu0 : 0 < u)
    (hu1 : u < 1) : hF.toStieltjesFunction.measure.upperQuantile u = upperInvCdf F u := by
  rw [Measure.upperQuantile_def, hF.upperInvCdf_eq_sInf_lt hu0 hu1]
  simp only [hF.cdf_measure]

/-- For every Borel measure `μ` on `ℝ` and interior level `u ∈ (0, 1)`,
`ProbabilityTheory.upperInvCdf (cdf μ) u` equals `μ.upperQuantile u`. -/
theorem upperInvCdf_cdf_eq_upperQuantile (μ : Measure ℝ) {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    upperInvCdf (cdf μ) u = μ.upperQuantile u := by
  rw [(isCdf_cdf μ).upperInvCdf_eq_sInf_lt hu0 hu1, Measure.upperQuantile_def]

/-- Right-continuous superlevel bound at the upper generalized inverse: for every `u < 1`,
`u ≤ F (upperInvCdf F u)`. -/
theorem IsCdf.le_apply_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu1 : u < 1) :
    u ≤ F (upperInvCdf F u) := by
  rcases le_or_gt u 0 with hu0 | hu0
  · exact hu0.trans (hF.nonneg _)
  · simpa only [hF.cdf_measure, hF.upperQuantile_measure hu0 hu1] using
      hF.toStieltjesFunction.measure.le_cdf_upperQuantile hu1

/-- Monotonicity of `ProbabilityTheory.upperInvCdf F` when `F ⁻¹' Set.Iic u₁` is nonempty and
`u₁ ≤ u₂ < 1`. -/
theorem IsCdf.upperInvCdf_mono_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) {u₁ u₂ : ℝ}
    (hne : (F ⁻¹' Set.Iic u₁).Nonempty) (h : u₁ ≤ u₂) (hu₂ : u₂ < 1) :
    upperInvCdf F u₁ ≤ upperInvCdf F u₂ :=
  csSup_le_csSup (hF.bddAbove_preimage_Iic hu₂) hne (preimage_mono (Iic_subset_Iic.mpr h))

/-- Monotonicity of `ProbabilityTheory.upperInvCdf F` for `0 < u₁ ≤ u₂ < 1`. -/
theorem IsCdf.upperInvCdf_mono {F : ℝ → ℝ} (hF : IsCdf F) {u₁ u₂ : ℝ} (hu₁ : 0 < u₁)
    (h : u₁ ≤ u₂) (hu₂ : u₂ < 1) : upperInvCdf F u₁ ≤ upperInvCdf F u₂ :=
  hF.upperInvCdf_mono_of_nonempty (hF.nonempty_preimage_Iic hu₁) h hu₂

/-- For any cumulative distribution function `F`, `ProbabilityTheory.upperInvCdf F` is monotone on
`Set.Ioo 0 1`. -/
theorem IsCdf.monotoneOn_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) :
    MonotoneOn (upperInvCdf F) (Set.Ioo 0 1) :=
  fun _ hu₁ _ hu₂ h ↦ hF.upperInvCdf_mono hu₁.1 h hu₂.2

/-- For any cumulative distribution function `F` and `u ∈ (0, 1)`,
`ProbabilityTheory.upperInvCdf F` is right-continuous at `u`. -/
theorem IsCdf.continuousWithinAt_upperInvCdf_Ici {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : ContinuousWithinAt (upperInvCdf F) (Set.Ici u) u := by
  rw [← continuousWithinAt_Ioi_iff_Ici]
  refine (hF.toStieltjesFunction.measure.continuousWithinAt_Ioi_upperQuantile
      hu0).congr_of_eventuallyEq ?_ (hF.upperQuantile_measure hu0 hu1).symm
  filter_upwards [Ioo_mem_nhdsGT hu1] with v hv
  exact (hF.upperQuantile_measure (hu0.trans hv.1) hv.2).symm

/-- At every interior level `u ∈ (0, 1)`, the lower generalized inverse does not exceed the upper
generalized inverse: `genInvCdf F u ≤ upperInvCdf F u`. -/
theorem IsCdf.genInvCdf_le_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) {u : ℝ} (hu0 : 0 < u)
    (hu1 : u < 1) : genInvCdf F u ≤ upperInvCdf F u := by
  simpa only [hF.quantile_measure, hF.upperQuantile_measure hu0 hu1] using
    hF.toStieltjesFunction.measure.quantile_le_upperQuantile hu0 hu1

/-- Interleaving of upper and lower generalized inverses: if `0 < u₁ < u₂ < 1`, then
`upperInvCdf F u₁ ≤ genInvCdf F u₂`. -/
theorem IsCdf.upperInvCdf_le_genInvCdf_of_lt {F : ℝ → ℝ} (hF : IsCdf F) {u₁ u₂ : ℝ}
    (hu₁ : 0 < u₁) (h : u₁ < u₂) (hu₂ : u₂ < 1) : upperInvCdf F u₁ ≤ genInvCdf F u₂ :=
  csSup_le (hF.nonempty_preimage_Iic hu₁) fun _ (hy : F _ ≤ u₁) ↦
    hF.le_genInvCdf_of_lt hu₂ (hy.trans_lt h)

/-- Positive affine equivariance of `ProbabilityTheory.upperInvCdf` for `u < 1` whenever
`F ⁻¹' Set.Iic u` is nonempty. -/
theorem IsCdf.upperInvCdf_comp_sub_div_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) (μ : ℝ) {σ : ℝ}
    (hσ : 0 < σ) {u : ℝ} (hne : (F ⁻¹' Set.Iic u).Nonempty) (hu1 : u < 1) :
    upperInvCdf (fun x ↦ F ((x - μ) / σ)) u = σ * upperInvCdf F u + μ := by
  have hG : IsCdf (fun x ↦ F ((x - μ) / σ)) := hF.comp_sub_div μ hσ
  rcases hne with ⟨z₀, hz₀⟩
  have hneG : ((fun x ↦ F ((x - μ) / σ)) ⁻¹' Set.Iic u).Nonempty :=
    ⟨σ * z₀ + μ, by simpa [add_sub_cancel_right, mul_div_cancel_left₀ z₀ hσ.ne'] using hz₀⟩
  refine le_antisymm ?_ ?_
  · refine csSup_le hneG fun x hx ↦ ?_
    have hz : (x - μ) / σ ≤ upperInvCdf F u := hF.le_upperInvCdf_of_le hu1 hx
    have hz' : x - μ ≤ upperInvCdf F u * σ := (div_le_iff₀ hσ).mp hz
    linarith
  · have h_le : ∀ z ∈ F ⁻¹' Set.Iic u, z ≤ (upperInvCdf (fun x ↦ F ((x - μ) / σ)) u - μ) / σ := by
      intro z hz
      have hx : σ * z + μ ≤ upperInvCdf (fun x ↦ F ((x - μ) / σ)) u :=
        hG.le_upperInvCdf_of_le hu1
          (by simpa [add_sub_cancel_right, mul_div_cancel_left₀ z hσ.ne'] using hz)
      exact (le_div_iff₀ hσ).mpr (by linarith)
    have hsup : upperInvCdf F u ≤ (upperInvCdf (fun x ↦ F ((x - μ) / σ)) u - μ) / σ :=
      csSup_le ⟨z₀, hz₀⟩ h_le
    have hsup' : upperInvCdf F u * σ ≤ upperInvCdf (fun x ↦ F ((x - μ) / σ)) u - μ :=
      (le_div_iff₀ hσ).mp hsup
    linarith

/-- Positive affine equivariance of `ProbabilityTheory.upperInvCdf` at interior levels
`u ∈ (0, 1)`. -/
theorem IsCdf.upperInvCdf_comp_sub_div {F : ℝ → ℝ} (hF : IsCdf F) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    upperInvCdf (fun x ↦ F ((x - μ) / σ)) u = σ * upperInvCdf F u + μ :=
  hF.upperInvCdf_comp_sub_div_of_nonempty μ hσ (hF.nonempty_preimage_Iic hu0) hu1

end UpperAndLevelInvCdf

/-! ### Continuous sublevel Galois connection, compact fibers, and strict monotonicity -/

section ContinuousAndStrictMono

/-- For a continuous cumulative distribution function `F` and level `u < 1` with nonempty sublevel
preimage `F ⁻¹' Set.Iic u`, `F (upperInvCdf F u) = u`. -/
theorem IsCdf.apply_upperInvCdf_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u : ℝ} (hne : (F ⁻¹' Set.Iic u).Nonempty) (hu1 : u < 1) :
    F (upperInvCdf F u) = u := by
  have hmem : upperInvCdf F u ∈ F ⁻¹' Set.Iic u :=
    (isClosed_Iic.preimage hF_cont).csSup_mem hne (hF.bddAbove_preimage_Iic hu1)
  exact le_antisymm hmem (hF.le_apply_upperInvCdf hu1)

/-- Exact right-inverse attainment for `ProbabilityTheory.upperInvCdf` of a continuous cumulative
distribution function on `(0, 1)`. -/
theorem IsCdf.apply_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : F (upperInvCdf F u) = u :=
  hF.apply_upperInvCdf_of_nonempty hF_cont (hF.nonempty_preimage_Iic hu0) hu1

/-- Sublevel Galois connection `z ≤ upperInvCdf F u ↔ F z ≤ u` for continuous `F` whenever
`F ⁻¹' Set.Iic u` is nonempty and `u < 1`. -/
theorem IsCdf.le_upperInvCdf_iff_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u z : ℝ} (hne : (F ⁻¹' Set.Iic u).Nonempty) (hu1 : u < 1) :
    z ≤ upperInvCdf F u ↔ F z ≤ u :=
  ⟨fun h ↦ (hF.monotone h).trans_eq (hF.apply_upperInvCdf_of_nonempty hF_cont hne hu1),
    hF.le_upperInvCdf_of_le hu1⟩

/-- Sublevel Galois connection `z ≤ upperInvCdf F u ↔ F z ≤ u` for a continuous cumulative
distribution function at interior levels `u ∈ (0, 1)`. -/
theorem IsCdf.le_upperInvCdf_iff {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u z : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : z ≤ upperInvCdf F u ↔ F z ≤ u :=
  hF.le_upperInvCdf_iff_of_nonempty hF_cont (hF.nonempty_preimage_Iic hu0) hu1

/-- Contrapositive sublevel Galois connection `upperInvCdf F u < z ↔ u < F z` whenever `F` is
continuous, `F ⁻¹' Set.Iic u` is nonempty, and `u < 1`. -/
theorem IsCdf.upperInvCdf_lt_iff_of_nonempty {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u z : ℝ} (hne : (F ⁻¹' Set.Iic u).Nonempty) (hu1 : u < 1) :
    upperInvCdf F u < z ↔ u < F z := by
  rw [← not_le, hF.le_upperInvCdf_iff_of_nonempty hF_cont hne hu1, not_le]

/-- Contrapositive sublevel Galois connection `upperInvCdf F u < z ↔ u < F z` for continuous `F`
at interior levels `u ∈ (0, 1)`. -/
theorem IsCdf.upperInvCdf_lt_iff {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u z : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : upperInvCdf F u < z ↔ u < F z :=
  hF.upperInvCdf_lt_iff_of_nonempty hF_cont (hF.nonempty_preimage_Iic hu0) hu1

/-- For continuous `F` and `u ∈ (0, 1)`, `F z < u` implies `z < upperInvCdf F u`. -/
theorem IsCdf.lt_upperInvCdf_of_lt {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u z : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) (hz : F z < u) : z < upperInvCdf F u := by
  by_contra! hle
  exact hz.not_ge ((hF.apply_upperInvCdf hF_cont hu0 hu1).symm.trans_le (hF.monotone hle))

/-- Exact right-inverse attainment for `ProbabilityTheory.genInvCdf` of a continuous cumulative
distribution function on `(0, 1)`. -/
theorem IsCdf.apply_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : F (genInvCdf F u) = u := by
  have hcont : Continuous (cdf hF.toStieltjesFunction.measure) := by
    simpa only [hF.cdf_measure] using hF_cont
  simpa only [hF.cdf_measure, hF.quantile_measure] using
    hF.toStieltjesFunction.measure.cdf_quantile hcont hu0 hu1

/-- For a continuous cumulative distribution function `F` and `u ∈ (0, 1)`, the level-set lower
inverse `levelLowerInvCdf F u` coincides with `genInvCdf F u`. -/
theorem IsCdf.levelLowerInvCdf_eq_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) : levelLowerInvCdf F u = genInvCdf F u := by
  have hmem : genInvCdf F u ∈ {z : ℝ | F z = u} := hF.apply_genInvCdf hF_cont hu0 hu1
  have hbdd : BddBelow {z : ℝ | F z = u} :=
    (hF.bddBelow_setOf_le hu0).mono fun _ (hz : F _ = u) ↦ hz.symm.le
  exact le_antisymm (csInf_le hbdd hmem)
    (le_csInf ⟨genInvCdf F u, hmem⟩ fun _ (hz : F _ = u) ↦
      (hF.genInvCdf_le_iff hu0 hu1).mpr hz.symm.le)

/-- Exact right-inverse attainment for `ProbabilityTheory.levelLowerInvCdf` of a continuous
cumulative distribution function on `(0, 1)`. -/
theorem IsCdf.apply_levelLowerInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) : F (levelLowerInvCdf F u) = u := by
  rw [hF.levelLowerInvCdf_eq_genInvCdf hF_cont hu0 hu1]
  exact hF.apply_genInvCdf hF_cont hu0 hu1

/-- Galois connection `levelLowerInvCdf F u ≤ z ↔ u ≤ F z` for continuous `F` on `(0, 1)`. -/
theorem IsCdf.levelLowerInvCdf_le_iff {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u z : ℝ} (hu0 : 0 < u) (hu1 : u < 1) : levelLowerInvCdf F u ≤ z ↔ u ≤ F z := by
  rw [hF.levelLowerInvCdf_eq_genInvCdf hF_cont hu0 hu1]
  exact hF.genInvCdf_le_iff hu0 hu1

/-- Strict Galois connection `z < levelLowerInvCdf F u ↔ F z < u` for continuous `F` on
`(0, 1)`. -/
theorem IsCdf.lt_levelLowerInvCdf_iff {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u z : ℝ} (hu0 : 0 < u) (hu1 : u < 1) : z < levelLowerInvCdf F u ↔ F z < u := by
  rw [hF.levelLowerInvCdf_eq_genInvCdf hF_cont hu0 hu1]
  exact hF.lt_genInvCdf_iff hu0 hu1

/-- For continuous `F` and `u ∈ (0, 1)`, `levelLowerInvCdf F u ≤ upperInvCdf F u`. -/
theorem IsCdf.levelLowerInvCdf_le_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) : levelLowerInvCdf F u ≤ upperInvCdf F u :=
  (hF.levelLowerInvCdf_le_iff hF_cont hu0 hu1).mpr (hF.apply_upperInvCdf hF_cont hu0 hu1).symm.le

/-- Compact fiber interval characterization: for a continuous cumulative distribution function `F`
and `u ∈ (0, 1)`, the level set `{z : ℝ | F z = u}` is the closed interval
`Set.Icc (genInvCdf F u) (upperInvCdf F u)`. -/
theorem IsCdf.setOf_eq_eq_Icc {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {u : ℝ}
    (hu0 : 0 < u) (hu1 : u < 1) :
    {z : ℝ | F z = u} = Set.Icc (genInvCdf F u) (upperInvCdf F u) := by
  ext z
  simp only [Set.mem_ofPred_eq, Set.mem_Icc, hF.genInvCdf_le_iff hu0 hu1,
    hF.le_upperInvCdf_iff hF_cont hu0 hu1]
  exact ⟨fun h ↦ ⟨h.symm.le, h.le⟩, fun ⟨h1, h2⟩ ↦ le_antisymm h2 h1⟩

/-- For continuous `F` and `u ∈ (0, 1)`, the supremum of the fiber `{z : ℝ | F z = u}` equals
`upperInvCdf F u`. -/
theorem IsCdf.sSup_setOf_eq_eq_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    sSup {z : ℝ | F z = u} = upperInvCdf F u := by
  rw [hF.setOf_eq_eq_Icc hF_cont hu0 hu1, csSup_Icc (hF.genInvCdf_le_upperInvCdf hu0 hu1)]

private lemma strictMonoOn_of_apply_eq {F Q : ℝ → ℝ} (hmono : Monotone F)
    (happly : ∀ u ∈ Set.Ioo (0 : ℝ) 1, F (Q u) = u) : StrictMonoOn Q (Set.Ioo 0 1) := by
  intro u hu v hv huv
  by_contra! hle
  have hFv := hmono hle
  rw [happly v hv, happly u hu] at hFv
  exact huv.not_ge hFv

/-- For a continuous cumulative distribution function `F`, `upperInvCdf F` is strictly increasing
on `Set.Ioo 0 1`. -/
theorem IsCdf.strictMonoOn_upperInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) :
    StrictMonoOn (upperInvCdf F) (Set.Ioo 0 1) :=
  strictMonoOn_of_apply_eq hF.monotone fun _ hu ↦ hF.apply_upperInvCdf hF_cont hu.1 hu.2

/-- For a continuous cumulative distribution function `F`, `genInvCdf F` is strictly increasing on
`Set.Ioo 0 1`. -/
theorem IsCdf.strictMonoOn_genInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) :
    StrictMonoOn (genInvCdf F) (Set.Ioo 0 1) :=
  strictMonoOn_of_apply_eq hF.monotone fun _ hu ↦ hF.apply_genInvCdf hF_cont hu.1 hu.2

/-- For a continuous cumulative distribution function `F`, `levelLowerInvCdf F` is strictly
increasing on `Set.Ioo 0 1`. -/
theorem IsCdf.strictMonoOn_levelLowerInvCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) :
    StrictMonoOn (levelLowerInvCdf F) (Set.Ioo 0 1) :=
  strictMonoOn_of_apply_eq hF.monotone fun _ hu ↦ hF.apply_levelLowerInvCdf hF_cont hu.1 hu.2

/-- For any strictly increasing function `F : ℝ → ℝ`, `upperInvCdf F (F x) = x`. -/
theorem upperInvCdf_apply_self_of_strictMono {F : ℝ → ℝ} (hF_strict : StrictMono F) (x : ℝ) :
    upperInvCdf F (F x) = x := by
  have hset : F ⁻¹' Set.Iic (F x) = Set.Iic x := by
    ext z
    exact hF_strict.le_iff_le
  rw [upperInvCdf_apply, hset, csSup_Iic]

/-- For any strictly increasing function `F : ℝ → ℝ`, `levelLowerInvCdf F (F x) = x`. -/
theorem levelLowerInvCdf_apply_self_of_strictMono {F : ℝ → ℝ} (hF_strict : StrictMono F) (x : ℝ) :
    levelLowerInvCdf F (F x) = x := by
  have hset : {z : ℝ | F z = F x} = {x} := by
    ext z
    exact hF_strict.injective.eq_iff
  rw [levelLowerInvCdf_apply, hset, csInf_singleton]

/-- Every strictly increasing cumulative distribution function is strictly positive everywhere on
`ℝ`. -/
theorem IsCdf.pos_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F) (hF_strict : StrictMono F) (x : ℝ) :
    0 < F x :=
  (hF.nonneg (x - 1)).trans_lt (hF_strict (sub_one_lt x))

/-- Every strictly increasing cumulative distribution function is strictly less than `1` everywhere
on `ℝ`. -/
theorem IsCdf.lt_one_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F) (hF_strict : StrictMono F) (x : ℝ) :
    F x < 1 :=
  (hF_strict (lt_add_one x)).trans_le (hF.le_one (x + 1))

/-- For any strictly increasing cumulative distribution function `F`, `genInvCdf F (F x) = x`. -/
theorem IsCdf.genInvCdf_apply_self_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F)
    (hF_strict : StrictMono F) (x : ℝ) : genInvCdf F (F x) = x := by
  refine le_antisymm (hF.genInvCdf_le_of_le (hF.pos_of_strictMono hF_strict x) le_rfl) ?_
  rw [genInvCdf_apply]
  exact le_csInf (hF.nonempty_setOf_le (hF.lt_one_of_strictMono hF_strict x)) fun _ hy ↦
    hF_strict.le_iff_le.mp hy

/-- For a continuous strictly increasing cumulative distribution function `F`, `upperInvCdf F`
agrees with `genInvCdf F` on `(0, 1)`. -/
theorem upperInvCdf_eq_genInvCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    (hF_strict : StrictMono F) {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    upperInvCdf F u = genInvCdf F u := by
  apply hF_strict.injective
  rw [hF.apply_upperInvCdf hF_cont hu0 hu1, hF.apply_genInvCdf hF_cont hu0 hu1]

/-- For a continuous strictly increasing cumulative distribution function `F`, `levelLowerInvCdf F`
agrees with `upperInvCdf F` on `(0, 1)`. -/
theorem levelLowerInvCdf_eq_upperInvCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F)
    (hF_cont : Continuous F) (hF_strict : StrictMono F) {u : ℝ} (hu0 : 0 < u) (hu1 : u < 1) :
    levelLowerInvCdf F u = upperInvCdf F u := by
  rw [hF.levelLowerInvCdf_eq_genInvCdf hF_cont hu0 hu1,
    upperInvCdf_eq_genInvCdf_of_strictMono hF hF_cont hF_strict hu0 hu1]

end ContinuousAndStrictMono

/-! ### Horizontal plateau transform (`plateauCdf`) and strict quantile-gap witnesses -/

section PlateauCdf

/-- Horizontal plateau transform `F (min x a + max (x - b) 0)`, inserting a constant segment of
height `F a` across `[a, b]` when `a ≤ b`. -/
def plateauCdf (F : ℝ → ℝ) (a b x : ℝ) : ℝ :=
  F (min x a + max (x - b) 0)

/-- Function-level unfolding of `ProbabilityTheory.plateauCdf` at `(F, a, b)`. -/
theorem plateauCdf_def (F : ℝ → ℝ) (a b : ℝ) :
    plateauCdf F a b = fun x ↦ F (min x a + max (x - b) 0) :=
  (rfl)

/-- Pointwise evaluation of `ProbabilityTheory.plateauCdf` at `(F, a, b, x)`. -/
@[simp, grind =]
theorem plateauCdf_apply (F : ℝ → ℝ) (a b x : ℝ) :
    plateauCdf F a b x = F (min x a + max (x - b) 0) :=
  (rfl)

/-- Below the left endpoint (`x ≤ a ≤ b`), `plateauCdf F a b x` equals `F x`. -/
theorem plateauCdf_of_le_left (F : ℝ → ℝ) {a b x : ℝ} (hab : a ≤ b) (hx : x ≤ a) :
    plateauCdf F a b x = F x := by
  rw [plateauCdf_apply, min_eq_left hx, max_eq_right (sub_nonpos.mpr (hx.trans hab)), add_zero]

/-- On the plateau interval `x ∈ Set.Icc a b`, `plateauCdf F a b x` is constant with value
`F a`. -/
theorem plateauCdf_of_mem_Icc (F : ℝ → ℝ) {a b x : ℝ} (hx : x ∈ Set.Icc a b) :
    plateauCdf F a b x = F a := by
  rw [plateauCdf_apply, min_eq_right hx.1, max_eq_right (sub_nonpos.mpr hx.2), add_zero]

/-- Above the right endpoint (`a ≤ b ≤ x`), `plateauCdf F a b x` equals the shifted evaluation
`F (a + x - b)`. -/
theorem plateauCdf_of_le_right (F : ℝ → ℝ) {a b x : ℝ} (hab : a ≤ b) (hx : b ≤ x) :
    plateauCdf F a b x = F (a + x - b) := by
  rw [plateauCdf_apply, min_eq_right (hab.trans hx), max_eq_left (sub_nonneg.mpr hx), add_sub_assoc]

/-- Continuity of `F` is preserved under horizontal plateau insertion `plateauCdf F a b`. -/
theorem continuous_plateauCdf {F : ℝ → ℝ} (hF_cont : Continuous F) (a b : ℝ) :
    Continuous (plateauCdf F a b) :=
  hF_cont.comp ((continuous_id.min continuous_const).add
    ((continuous_id.sub continuous_const).max continuous_const))

/-- Horizontal plateau insertion preserves `ProbabilityTheory.IsCdf` for all `a b : ℝ`. -/
theorem IsCdf.plateauCdf {F : ℝ → ℝ} (hF : IsCdf F) (a b : ℝ) :
    IsCdf (ProbabilityTheory.plateauCdf F a b) := by
  let g : ℝ → ℝ := fun x ↦ min x a + max (x - b) 0
  have hsub_mono : Monotone fun x : ℝ ↦ x - b := fun _ _ h ↦ sub_le_sub_right h b
  have hg_mono : Monotone g :=
    (monotone_id.min monotone_const).add (hsub_mono.max monotone_const)
  have hg_cont : Continuous g :=
    (continuous_id.min continuous_const).add
      ((continuous_id.sub continuous_const).max continuous_const)
  refine ⟨hF.monotone.comp hg_mono,
    fun x ↦ (hF.continuousWithinAt_Ici (g x)).comp hg_cont.continuousWithinAt fun _ hy ↦
      hg_mono hy,
    ?_, ?_⟩
  · refine hF.tendsto_atBot.congr' ?_
    filter_upwards [eventually_le_atBot (min a b)] with x hx
    rw [plateauCdf_apply, min_eq_left (hx.trans (min_le_left a b)),
      max_eq_right (sub_nonpos.mpr (hx.trans (min_le_right a b))), add_zero]
  · have hshift : Tendsto (fun x : ℝ ↦ x + (a - b)) atTop atTop :=
      tendsto_atTop_add_const_right atTop (a - b) tendsto_id
    refine (hF.tendsto_atTop.comp hshift).congr' ?_
    filter_upwards [eventually_ge_atTop (max a b)] with x hx
    rw [Function.comp_apply, plateauCdf_apply, min_eq_right ((le_max_left a b).trans hx),
      max_eq_left (sub_nonneg.mpr ((le_max_right a b).trans hx))]
    congr 1
    ring

/-- Typeclass instance witnessing that `ProbabilityTheory.plateauCdf F a b` satisfies
`ProbabilityTheory.IsCdf` whenever `F` does. -/
instance instIsCdfPlateauCdf {F : ℝ → ℝ} [hF : IsCdf F] (a b : ℝ) :
    IsCdf (plateauCdf F a b) :=
  hF.plateauCdf a b

/-- If `F` is a continuous cumulative distribution function with `a ≤ b`, `0 < F a < 1`, and
`F x < F a` for all `x < a`, then `genInvCdf (plateauCdf F a b) (F a) = a`. -/
theorem IsCdf.genInvCdf_plateauCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {a b : ℝ}
    (hab : a ≤ b) (ha0 : 0 < F a) (ha1 : F a < 1) (hlt : ∀ x < a, F x < F a) :
    genInvCdf (ProbabilityTheory.plateauCdf F a b) (F a) = a := by
  let G := ProbabilityTheory.plateauCdf F a b
  have hG : IsCdf G := hF.plateauCdf a b
  have hG_cont : Continuous G := continuous_plateauCdf hF_cont a b
  have hGa : G a = F a := plateauCdf_of_mem_Icc F ⟨le_rfl, hab⟩
  refine le_antisymm (hG.genInvCdf_le_of_le ha0 hGa.symm.le) ?_
  by_contra! hz
  have hz_eq : ProbabilityTheory.plateauCdf F a b (genInvCdf G (F a)) = F a :=
    hG.apply_genInvCdf hG_cont ha0 ha1
  rw [plateauCdf_of_le_left F hab hz.le] at hz_eq
  exact (hlt (genInvCdf G (F a)) hz).ne hz_eq

/-- If `F` is a continuous cumulative distribution function with `a ≤ b`, `0 < F a < 1`, and
`F x < F a` for all `x < a`, then `levelLowerInvCdf (plateauCdf F a b) (F a) = a`. -/
theorem IsCdf.levelLowerInvCdf_plateauCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    {a b : ℝ} (hab : a ≤ b) (ha0 : 0 < F a) (ha1 : F a < 1) (hlt : ∀ x < a, F x < F a) :
    levelLowerInvCdf (ProbabilityTheory.plateauCdf F a b) (F a) = a := by
  rw [(hF.plateauCdf a b).levelLowerInvCdf_eq_genInvCdf (continuous_plateauCdf hF_cont a b) ha0 ha1,
    hF.genInvCdf_plateauCdf hF_cont hab ha0 ha1 hlt]

/-- If `F` is a continuous cumulative distribution function with `a ≤ b`, `0 < F a < 1`, and
`F a < F y` for all `y > a`, then `upperInvCdf (plateauCdf F a b) (F a) = b`. -/
theorem IsCdf.upperInvCdf_plateauCdf {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F) {a b : ℝ}
    (hab : a ≤ b) (ha0 : 0 < F a) (ha1 : F a < 1) (hgt : ∀ y > a, F a < F y) :
    upperInvCdf (ProbabilityTheory.plateauCdf F a b) (F a) = b := by
  let G := ProbabilityTheory.plateauCdf F a b
  have hG : IsCdf G := hF.plateauCdf a b
  have hG_cont : Continuous G := continuous_plateauCdf hF_cont a b
  have hGb : G b = F a := plateauCdf_of_mem_Icc F ⟨hab, le_rfl⟩
  refine le_antisymm ?_ (hG.le_upperInvCdf_of_le ha1 hGb.le)
  by_contra! hz
  have hz_eq : ProbabilityTheory.plateauCdf F a b (upperInvCdf G (F a)) = F a :=
    hG.apply_upperInvCdf hG_cont ha0 ha1
  rw [plateauCdf_of_le_right F hab hz.le] at hz_eq
  exact (hgt (a + upperInvCdf G (F a) - b) (by linarith)).ne' hz_eq

/-- For a continuous strictly increasing cumulative distribution function `F` and `a ≤ b`,
`genInvCdf (plateauCdf F a b) (F a) = a`. -/
theorem genInvCdf_plateauCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    (hF_strict : StrictMono F) {a b : ℝ} (hab : a ≤ b) :
    genInvCdf (plateauCdf F a b) (F a) = a :=
  hF.genInvCdf_plateauCdf hF_cont hab (hF.pos_of_strictMono hF_strict a)
    (hF.lt_one_of_strictMono hF_strict a) fun _ hx ↦ hF_strict hx

/-- For a continuous strictly increasing cumulative distribution function `F` and `a ≤ b`,
`levelLowerInvCdf (plateauCdf F a b) (F a) = a`. -/
theorem levelLowerInvCdf_plateauCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F)
    (hF_cont : Continuous F) (hF_strict : StrictMono F) {a b : ℝ} (hab : a ≤ b) :
    levelLowerInvCdf (plateauCdf F a b) (F a) = a :=
  hF.levelLowerInvCdf_plateauCdf hF_cont hab (hF.pos_of_strictMono hF_strict a)
    (hF.lt_one_of_strictMono hF_strict a) fun _ hx ↦ hF_strict hx

/-- For a continuous strictly increasing cumulative distribution function `F` and `a ≤ b`,
`upperInvCdf (plateauCdf F a b) (F a) = b`. -/
theorem upperInvCdf_plateauCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F) (hF_cont : Continuous F)
    (hF_strict : StrictMono F) {a b : ℝ} (hab : a ≤ b) :
    upperInvCdf (plateauCdf F a b) (F a) = b :=
  hF.upperInvCdf_plateauCdf hF_cont hab (hF.pos_of_strictMono hF_strict a)
    (hF.lt_one_of_strictMono hF_strict a) fun _ hy ↦ hF_strict hy

/-- For a continuous strictly increasing cumulative distribution function `F` and `a < b`, the
plateau distribution `plateauCdf F a b` exhibits a strict gap between its lower and upper
generalized inverses at level `F a`. -/
theorem genInvCdf_lt_upperInvCdf_plateauCdf_of_strictMono {F : ℝ → ℝ} (hF : IsCdf F)
    (hF_cont : Continuous F) (hF_strict : StrictMono F) {a b : ℝ} (hab : a < b) :
    genInvCdf (plateauCdf F a b) (F a) < upperInvCdf (plateauCdf F a b) (F a) := by
  rw [genInvCdf_plateauCdf_of_strictMono hF hF_cont hF_strict hab.le,
    upperInvCdf_plateauCdf_of_strictMono hF hF_cont hF_strict hab.le]
  exact hab

/-- Active witness from `cdf (gaussianReal 0 1)` showing that continuity of a cumulative
distribution function does not force equality of `genInvCdf` and `upperInvCdf` on `(0, 1)`. -/
theorem exists_continuous_genInvCdf_lt_upperInvCdf :
    ∃ F : ℝ → ℝ, IsCdf F ∧ Continuous F ∧
      ∃ u ∈ Set.Ioo (0 : ℝ) 1, genInvCdf F u < upperInvCdf F u := by
  have hΦ : IsCdf (cdf (gaussianReal 0 1)) := isCdf_cdf (gaussianReal 0 1)
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  have hΦ_cont : Continuous (cdf (gaussianReal 0 1)) := Measure.continuous_cdf_of_noAtoms _
  refine ⟨plateauCdf (cdf (gaussianReal 0 1)) 0 1, hΦ.plateauCdf 0 1,
    continuous_plateauCdf hΦ_cont 0 1, 1 / 2, ⟨by norm_num, by norm_num⟩, ?_⟩
  rw [← TauCeti.Probability.cdf_gaussianReal_self 0 one_ne_zero]
  exact genInvCdf_lt_upperInvCdf_plateauCdf_of_strictMono hΦ hΦ_cont
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) zero_lt_one

/-- Active witness from `cdf (gaussianReal 0 1)` showing that continuity of a cumulative
distribution function does not force equality of `levelLowerInvCdf` and `upperInvCdf` on
`(0, 1)`. -/
theorem exists_continuous_levelLowerInvCdf_lt_upperInvCdf :
    ∃ F : ℝ → ℝ, IsCdf F ∧ Continuous F ∧
      ∃ u ∈ Set.Ioo (0 : ℝ) 1, levelLowerInvCdf F u < upperInvCdf F u := by
  obtain ⟨F, hF, hF_cont, u, hu, hlt⟩ := exists_continuous_genInvCdf_lt_upperInvCdf
  refine ⟨F, hF, hF_cont, u, hu, ?_⟩
  rwa [hF.levelLowerInvCdf_eq_genInvCdf hF_cont hu.1 hu.2]

end PlateauCdf

end ProbabilityTheory
