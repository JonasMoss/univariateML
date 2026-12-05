module

public import PaperLib.Probability.FunctionalLimit.BrownianGluing
public import PaperLib.Probability.FunctionalLimit.PathFunctionals

import PaperLib.Probability.FunctionalLimit.MarginalConvergence
import PaperLib.Probability.FunctionalLimit.WalkTightness
import Mathlib.MeasureTheory.Measure.Prokhorov
import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Map
import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Separable
import TauCeti.Probability.Independence.InfinitePi

/-!
# Wiener Measure, Standard Brownian Motion, and Donsker's Invariance Principles

This module synthesizes path-space Prokhorov tightness, finite-dimensional central limit
convergence, countable path gluing, and continuous/almost-sure continuous mapping to establish:

1. **Wiener measure (`ProbabilityTheory.wienerMeasure`, `ProbabilityTheory.stdWienerMeasure`)**:
   existence and uniqueness via Prokhorov compactness of Gaussian Donsker walks and
   finite-dimensional convergence, with Gaussian evaluations and independent increments.
2. **Standard Brownian motion on `[0, ∞)` (`ProbabilityTheory.stdWienerInfinitePi`,
   `ProbabilityTheory.exists_standard_brownian_motion`)**: countable product of `stdWienerMeasure`
   turning `gluedWienerProcess` into a pathwise-continuous standard Brownian motion starting at `0`.
3. **Donsker's Functional Central Limit Theorem (`ProbabilityTheory.tendsto_donskerWalk_sub_mean`,
   `ProbabilityTheory.tendstoInDistribution_donskerWalk_sub_mean_unitIntervalRestrict`)**: weak
   convergence of centered normalized polygonal walks for arbitrary i.i.d. `L²` innovations to
   `wienerMeasure Var[X 0; P].toNNReal` and convergence in distribution to `unitIntervalRestrict`.
4. **Invariance principles for extrema, integrated area, and positive occupation time**: weak limits
   for discrete partial-sum maxima, minima, ranges, and maximum absolute excursions; exact
   `gaussianReal 0 (v / 3)` law of `ContinuousMap.unitIntegral` under `wienerMeasure v` and discrete
   partial-sum area limits; and Wiener almost-sure continuity and weak convergence of
   `ContinuousMap.posOccupation`.

## Main declarations

* `ProbabilityTheory.existsUnique_wienerMeasure`, `ProbabilityTheory.existsUnique_isWienerMeasure`,
  `ProbabilityTheory.wienerMeasure`, `ProbabilityTheory.stdWienerMeasure`,
  `ProbabilityTheory.isWienerMeasure_wienerMeasure`,
  `ProbabilityTheory.eq_wienerMeasure_of_isWienerMeasure`, `ProbabilityTheory.wienerMeasure_eq_iff`,
  `ProbabilityTheory.map_evalFinset_wienerMeasure`, `ProbabilityTheory.coe_wienerMeasure_zero`,
  `ProbabilityTheory.wienerMeasure_zero`, `ProbabilityTheory.wienerMeasure_eval_zero_eq_one`,
  `ProbabilityTheory.ae_eval_zero_wienerMeasure`, `ProbabilityTheory.map_eval_wienerMeasure`,
  `ProbabilityTheory.hasLaw_eval_wienerMeasure`, `ProbabilityTheory.hasLaw_sub_eval_wienerMeasure`,
  `ProbabilityTheory.indepFun_sub_eval_evalFinset_wienerMeasure`.
* `ProbabilityTheory.stdWienerInfinitePi`, `ProbabilityTheory.isPreBrownianReal_gluedWienerProcess`,
  `ProbabilityTheory.isBrownianReal_gluedWienerProcess`,
  `ProbabilityTheory.hasIndepIncrements_gluedWienerProcess`,
  `ProbabilityTheory.hasLaw_sub_gluedWienerProcess`,
  `ProbabilityTheory.exists_standard_brownian_motion`.
* `ProbabilityTheory.tendsto_donskerWalk_wienerMeasure`,
  `ProbabilityTheory.tendsto_donskerWalk_sub_mean`,
  `ProbabilityTheory.tendsto_donskerWalk_sub_mean_of_variance`,
  `ProbabilityTheory.hasLaw_unitIntervalRestrict_stdWienerMeasure`,
  `ProbabilityTheory.tendstoInDistribution_donskerWalk_sub_mean_unitIntervalRestrict`,
  `ProbabilityTheory.tendstoInDistribution_donskerWalk_unitIntervalRestrict`.
* `ProbabilityTheory.tendsto_sup'_sum_range_wienerMeasure`,
  `ProbabilityTheory.tendsto_inf'_sum_range_wienerMeasure`,
  `ProbabilityTheory.tendsto_osc_sum_range_wienerMeasure`,
  `ProbabilityTheory.tendsto_sup'_abs_sum_range_wienerMeasure`,
  `ProbabilityTheory.map_unitIntegral_wienerMeasure`,
  `ProbabilityTheory.map_unitIntegral_stdWienerMeasure`,
  `ProbabilityTheory.tendsto_unitIntegral_donskerWalk`,
  `ProbabilityTheory.tendsto_mul_sqrt_inv_sum_Icc_sum_range`,
  `ProbabilityTheory.tendsto_rpow_three_halves_inv_sum_Icc_sum_range`,
  `ProbabilityTheory.ae_volume_zero_set_wienerMeasure`,
  `ProbabilityTheory.ae_continuousAt_posOccupation_wienerMeasure`,
  `ProbabilityTheory.not_ae_continuousAt_posOccupation_wienerMeasure_zero`,
  `ProbabilityTheory.tendsto_posOccupation_donskerWalk`,
  `ProbabilityTheory.tendsto_posOccupation_donskerWalk_stdWienerMeasure`,
  `ProbabilityTheory.exists_iid_donsker_and_path_functionals_witness`.
-/
public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### Existence, uniqueness, and marginal API for Wiener measure on `C(unitInterval, ℝ)` -/

section WienerExistence

private lemma iid_sqrt_mul_infinitePi_gaussianReal (v : ℝ≥0) :
    let P₀ : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
    let X : ℕ → (ℕ → ℝ) → ℝ := fun k ω ↦ √(v : ℝ) * ω k
    iIndepFun X P₀ ∧ (∀ k, IdentDistrib (X k) (X 0) P₀ P₀) ∧
      MemLp (X 0) 2 P₀ ∧ P₀[X 0] = 0 ∧ Var[X 0; P₀] = v := by
  intro P₀ X
  have hmp0 : MeasurePreserving (fun ω : ℕ → ℝ ↦ ω 0) P₀ (gaussianReal 0 1) :=
    measurePreserving_eval_infinitePi (fun _ : ℕ ↦ gaussianReal 0 1) 0
  have hindep : iIndepFun X P₀ :=
    (TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ gaussianReal 0 1).comp
      (fun _ x ↦ √(v : ℝ) * x) fun _ ↦ measurable_const_mul _
  have hident (k : ℕ) : IdentDistrib (X k) (X 0) P₀ P₀ :=
    ((gaussianReal 0 1).identDistrib_eval_infinitePi k 0).comp (measurable_const_mul √(v : ℝ))
  have hL2 : MemLp (X 0) 2 P₀ :=
    ((memLp_id_gaussianReal (μ := 0) (v := 1) 2).comp_measurePreserving hmp0).const_mul √(v : ℝ)
  have hmean : P₀[X 0] = 0 := by
    dsimp only [X]
    rw [integral_const_mul]
    have hmap : ∫ x, x ∂P₀.map (fun ω : ℕ → ℝ ↦ ω 0) = ∫ ω, ω 0 ∂P₀ :=
      integral_map (measurable_pi_apply 0).aemeasurable measurable_id'.aestronglyMeasurable
    rw [← hmap, hmp0.map_eq, integral_id_gaussianReal, mul_zero]
  have hvar : Var[X 0; P₀] = v := by
    dsimp only [X]
    have hvar0 : Var[fun ω : ℕ → ℝ ↦ ω 0; P₀] = 1 := by
      simpa only [id_eq, variance_id_gaussianReal, NNReal.coe_one] using
        hmp0.variance_fun_comp (f := id) measurable_id'.aemeasurable
    rw [variance_const_mul, hvar0, mul_one, Real.sq_sqrt v.coe_nonneg]
  exact ⟨hindep, hident, hL2, hmean, hvar⟩

/-- **Existence and uniqueness of variance-`v` Wiener probability measure.**
For every `v : ℝ≥0`, there exists a unique `W : ProbabilityMeasure C(unitInterval, ℝ)` whose
pushforward along `ContinuousMap.evalFinset J` equals `wienerFDD v J` for every `J`. -/
theorem existsUnique_wienerMeasure (v : ℝ≥0) :
    ∃! W : ProbabilityMeasure C(unitInterval, ℝ),
      ∀ J : Finset unitInterval,
        (W : Measure C(unitInterval, ℝ)).map (ContinuousMap.evalFinset J) = wienerFDD v J := by
  let P₀ : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
  let X : ℕ → (ℕ → ℝ) → ℝ := fun k ω ↦ √(v : ℝ) * ω k
  obtain ⟨hindep, hident, hL2, hmean, hvar⟩ := iid_sqrt_mul_infinitePi_gaussianReal v
  let Ps : ℕ → ProbabilityMeasure C(unitInterval, ℝ) :=
    fun n ↦ (P₀.map (donskerWalk n X)).toProbabilityMeasure
  have hTight : IsTightMeasureSet {(μ : Measure C(unitInterval, ℝ)) | μ ∈ Set.range Ps} := by
    refine (isTightMeasureSet_range_map_donskerWalk hindep hident hL2 hmean).subset ?_
    rintro - ⟨_, ⟨n, rfl⟩, rfl⟩; exact ⟨n, rfl⟩
  obtain ⟨W, -, φ, hφ, hlim⟩ :=
    (isCompact_closure_of_isTightMeasureSet hTight).isSeqCompact
      fun n ↦ subset_closure (mem_range_self n)
  have hW_fdd : ∀ J : Finset unitInterval,
      (W : Measure C(unitInterval, ℝ)).map (ContinuousMap.evalFinset J) = wienerFDD v J := by
    intro J
    have hpush_W := ((ProbabilityMeasure.continuous_map_of_measurable
      (ContinuousMap.continuous_evalFinset J)
      (ContinuousMap.measurable_evalFinset J)).tendsto W).comp hlim
    have hpush_fdd :=
      (tendsto_map_evalFinset_donskerWalk_of_variance hindep hident hL2 hmean hvar J).comp
        hφ.tendsto_atTop
    have hseq_eq : ((fun μ : ProbabilityMeasure C(unitInterval, ℝ) ↦
        μ.map (ContinuousMap.evalFinset J)) ∘ Ps ∘ φ) =
        fun k ↦ ⟨P₀.map (ContinuousMap.evalFinset J ∘ donskerWalk (φ k) X), inferInstance⟩ := by
      ext1 k
      refine ProbabilityMeasure.toMeasure_injective ?_
      change (P₀.map (donskerWalk (φ k) X)).map (ContinuousMap.evalFinset J) =
        P₀.map (ContinuousMap.evalFinset J ∘ donskerWalk (φ k) X)
      exact AEMeasurable.map_map_of_aemeasurable
        (ContinuousMap.measurable_evalFinset J).aemeasurable
        (aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst)
    rw [hseq_eq] at hpush_W
    exact congrArg ProbabilityMeasure.toMeasure (tendsto_nhds_unique hpush_W hpush_fdd)
  refine ⟨W, hW_fdd, fun W' hW' ↦ ProbabilityMeasure.toMeasure_injective ?_⟩
  exact (isWienerMeasure_iff.mpr hW').eq_of_isWienerMeasure (isWienerMeasure_iff.mpr hW_fdd)

/-- **Existence and uniqueness of variance-`v` Wiener measure on `C(unitInterval, ℝ)`.** -/
theorem existsUnique_isWienerMeasure (v : ℝ≥0) :
    ∃! W : Measure C(unitInterval, ℝ), IsWienerMeasure v W := by
  obtain ⟨W, hW, _⟩ := existsUnique_wienerMeasure v
  have hWiener : IsWienerMeasure v (W : Measure C(unitInterval, ℝ)) := isWienerMeasure_iff.mpr hW
  exact ⟨(W : Measure C(unitInterval, ℝ)), hWiener, fun _ hW' ↦ hW'.eq_of_isWienerMeasure hWiener⟩

/-- Centered variance-`v` Wiener probability measure on `C(unitInterval, ℝ)`, uniquely
characterized by `(wienerMeasure v).map (ContinuousMap.evalFinset J) = wienerFDD v J`. -/
noncomputable def wienerMeasure (v : ℝ≥0) : ProbabilityMeasure C(unitInterval, ℝ) :=
  (existsUnique_wienerMeasure v).choose

/-- Definitional expansion of `ProbabilityTheory.wienerMeasure`. -/
theorem wienerMeasure_def (v : ℝ≥0) :
    wienerMeasure v = (existsUnique_wienerMeasure v).choose := by rfl

/-- Standard unit-variance Wiener probability measure `wienerMeasure 1` on `C(unitInterval, ℝ)`. -/
noncomputable abbrev stdWienerMeasure : ProbabilityMeasure C(unitInterval, ℝ) :=
  wienerMeasure 1

/-- `wienerMeasure v` satisfies `IsWienerMeasure v` as a Borel measure on `C(unitInterval, ℝ)`. -/
theorem isWienerMeasure_wienerMeasure (v : ℝ≥0) :
    IsWienerMeasure v (wienerMeasure v : Measure C(unitInterval, ℝ)) :=
  isWienerMeasure_iff.mpr (existsUnique_wienerMeasure v).choose_spec.1

/-- Any Borel measure satisfying `IsWienerMeasure v W` equals `wienerMeasure v`. -/
theorem eq_wienerMeasure_of_isWienerMeasure {v : ℝ≥0} {W : Measure C(unitInterval, ℝ)}
    (hW : IsWienerMeasure v W) :
    W = (wienerMeasure v : Measure C(unitInterval, ℝ)) :=
  hW.eq_of_isWienerMeasure (isWienerMeasure_wienerMeasure v)

/-- `IsWienerMeasure v W` holds if and only if `W` equals `(wienerMeasure v : Measure _)`. -/
theorem isWienerMeasure_iff_eq_wienerMeasure {v : ℝ≥0} {W : Measure C(unitInterval, ℝ)} :
    IsWienerMeasure v W ↔ W = (wienerMeasure v : Measure C(unitInterval, ℝ)) :=
  ⟨eq_wienerMeasure_of_isWienerMeasure, fun h ↦ h ▸ isWienerMeasure_wienerMeasure v⟩

/-- `wienerMeasure v = W` holds if and only if `W` satisfies `IsWienerMeasure v`. -/
theorem wienerMeasure_eq_iff {v : ℝ≥0} {W : ProbabilityMeasure C(unitInterval, ℝ)} :
    wienerMeasure v = W ↔ IsWienerMeasure v (W : Measure C(unitInterval, ℝ)) :=
  ⟨fun h ↦ h ▸ isWienerMeasure_wienerMeasure v,
    fun hW ↦ ProbabilityMeasure.toMeasure_injective (eq_wienerMeasure_of_isWienerMeasure hW).symm⟩

/-- Finite-dimensional pushforward of `wienerMeasure v` along `ContinuousMap.evalFinset J`. -/
@[simp, grind =]
theorem map_evalFinset_wienerMeasure (v : ℝ≥0) (J : Finset unitInterval) :
    (wienerMeasure v : Measure C(unitInterval, ℝ)).map (ContinuousMap.evalFinset J) =
      wienerFDD v J :=
  (isWienerMeasure_wienerMeasure v).map_evalFinset J

/-- Under `wienerMeasure v`, `ContinuousMap.evalFinset J` has law `wienerFDD v J`. -/
theorem hasLaw_evalFinset_wienerMeasure (v : ℝ≥0) (J : Finset unitInterval) :
    HasLaw (ContinuousMap.evalFinset J) (wienerFDD v J) (wienerMeasure v) :=
  (isWienerMeasure_wienerMeasure v).hasLaw_evalFinset J

/-- As a Borel measure, `wienerMeasure 0` is the Dirac mass at the zero path. -/
@[simp, grind =]
theorem coe_wienerMeasure_zero :
    (wienerMeasure 0 : Measure C(unitInterval, ℝ)) = Measure.dirac 0 :=
  isWienerMeasure_zero_iff.mp (isWienerMeasure_wienerMeasure 0)

/-- At `v = 0`, `wienerMeasure 0` is the Dirac probability measure at the zero path. -/
theorem wienerMeasure_zero :
    wienerMeasure 0 = ⟨Measure.dirac 0, inferInstance⟩ :=
  ProbabilityMeasure.toMeasure_injective coe_wienerMeasure_zero

/-- Non-degeneracy: `stdWienerMeasure` is distinct from the Dirac mass at the zero path. -/
theorem stdWienerMeasure_ne_dirac_zero :
    stdWienerMeasure ≠ ⟨Measure.dirac 0, inferInstance⟩ := fun h ↦ by
  have hc : (stdWienerMeasure : Measure C(unitInterval, ℝ)) = Measure.dirac 0 :=
    congrArg ProbabilityMeasure.toMeasure h
  exact not_isWienerMeasure_one_dirac_zero (hc ▸ isWienerMeasure_wienerMeasure 1)

/-- `wienerMeasure v` assigns full measure `1` to paths vanishing at time `0`. -/
theorem wienerMeasure_eval_zero_eq_one (v : ℝ≥0) :
    (wienerMeasure v : Measure C(unitInterval, ℝ)) {γ : C(unitInterval, ℝ) | γ 0 = 0} = 1 :=
  (isWienerMeasure_wienerMeasure v).eval_zero_eq_one

/-- Almost every path under `wienerMeasure v` satisfies `γ 0 = 0`. -/
theorem ae_eval_zero_wienerMeasure (v : ℝ≥0) :
    ∀ᵐ γ ∂(wienerMeasure v : Measure C(unitInterval, ℝ)), γ 0 = 0 :=
  (isWienerMeasure_wienerMeasure v).ae_eval_zero

/-- One-dimensional marginal of `wienerMeasure v` at `t : unitInterval`. -/
theorem map_eval_wienerMeasure (v : ℝ≥0) (t : unitInterval) :
    (wienerMeasure v : Measure C(unitInterval, ℝ)).map (fun γ : C(unitInterval, ℝ) ↦ γ t) =
      gaussianReal 0 (v * ⟨t.1, t.2.1⟩) :=
  (isWienerMeasure_wienerMeasure v).map_eval t

/-- Under `wienerMeasure v`, `γ ↦ γ t` has Gaussian law `gaussianReal 0 (v * ⟨t.1, t.2.1⟩)`. -/
theorem hasLaw_eval_wienerMeasure (v : ℝ≥0) (t : unitInterval) :
    HasLaw (fun γ : C(unitInterval, ℝ) ↦ γ t) (gaussianReal 0 (v * ⟨t.1, t.2.1⟩))
      (wienerMeasure v) :=
  (isWienerMeasure_wienerMeasure v).hasLaw_eval t

/-- Under `wienerMeasure v`, for `s ≤ t` in `unitInterval`, `γ ↦ γ t - γ s` has centered Gaussian
law of variance `v * (t - s)`. -/
theorem hasLaw_sub_eval_wienerMeasure (v : ℝ≥0) {s t : unitInterval} (hst : s ≤ t) :
    HasLaw (fun γ : C(unitInterval, ℝ) ↦ γ t - γ s)
      (gaussianReal 0
        (v * ⟨(t : ℝ) - (s : ℝ), sub_nonneg.mpr (Subtype.coe_le_coe.mpr hst)⟩))
      (wienerMeasure v) :=
  (isWienerMeasure_wienerMeasure v).hasLaw_sub_eval hst

/-- Under `wienerMeasure v`, for `s ≤ t` and `J ⊆ [0, s]`, `γ ↦ γ t - γ s` is independent of
`ContinuousMap.evalFinset J`. -/
theorem indepFun_sub_eval_evalFinset_wienerMeasure (v : ℝ≥0) {s t : unitInterval} (hst : s ≤ t)
    (J : Finset unitInterval) (hJs : ∀ u ∈ J, u ≤ s) :
    IndepFun (fun γ : C(unitInterval, ℝ) ↦ γ t - γ s) (ContinuousMap.evalFinset J)
      (wienerMeasure v) :=
  (isWienerMeasure_wienerMeasure v).indepFun_sub_eval_evalFinset hst J hJs

end WienerExistence

/-! ### Unconditional construction of standard Brownian motion on `[0, ∞)` -/

section StandardBrownianMotion

/-- Countable product of `stdWienerMeasure` on `ℕ → C(unitInterval, ℝ)`, serving as the canonical
probability measure for `gluedWienerProcess`. -/
noncomputable def stdWienerInfinitePi : Measure (ℕ → C(unitInterval, ℝ)) :=
  Measure.infinitePi fun _ : ℕ ↦ (stdWienerMeasure : Measure C(unitInterval, ℝ))

/-- Definitional expansion of `ProbabilityTheory.stdWienerInfinitePi`. -/
theorem stdWienerInfinitePi_def :
    stdWienerInfinitePi =
      Measure.infinitePi fun _ : ℕ ↦ (stdWienerMeasure : Measure C(unitInterval, ℝ)) := by rfl

/-- `stdWienerInfinitePi` is a probability measure on `ℕ → C(unitInterval, ℝ)`. -/
instance isProbabilityMeasure_stdWienerInfinitePi : IsProbabilityMeasure stdWienerInfinitePi := by
  rw [stdWienerInfinitePi_def]; infer_instance

/-- Under `stdWienerInfinitePi`, `gluedWienerProcess` is a real pre-Brownian motion on `ℝ≥0`. -/
theorem isPreBrownianReal_gluedWienerProcess :
    IsPreBrownianReal gluedWienerProcess stdWienerInfinitePi :=
  (isWienerMeasure_wienerMeasure 1).isPreBrownianReal_gluedWienerProcess

/-- Under `stdWienerInfinitePi`, `gluedWienerProcess` is a standard real Brownian motion on
`ℝ≥0`. -/
theorem isBrownianReal_gluedWienerProcess :
    IsBrownianReal gluedWienerProcess stdWienerInfinitePi :=
  (isWienerMeasure_wienerMeasure 1).isBrownianReal_gluedWienerProcess

/-- Under `stdWienerInfinitePi`, `gluedWienerProcess` has independent increments on `ℝ≥0`. -/
theorem hasIndepIncrements_gluedWienerProcess :
    HasIndepIncrements gluedWienerProcess stdWienerInfinitePi :=
  (isWienerMeasure_wienerMeasure 1).hasIndepIncrements_gluedWienerProcess

/-- Under `stdWienerInfinitePi`, for `s ≤ t`, `gluedWienerProcess t - gluedWienerProcess s` has law
`gaussianReal 0 (t - s)`. -/
theorem hasLaw_sub_gluedWienerProcess {s t : ℝ≥0} (hst : s ≤ t) :
    HasLaw (gluedWienerProcess t - gluedWienerProcess s) (gaussianReal 0 (t - s))
      stdWienerInfinitePi :=
  (isWienerMeasure_wienerMeasure 1).hasLaw_sub_gluedWienerProcess hst

/-- **Unconditional existence of standard Brownian motion on `[0, ∞)`.**
There exist a probability space `(Ω, mΩ, P)` and a process `B : ℝ≥0 → Ω → ℝ` satisfying
`IsBrownianReal B P` whose paths start identically at `0` and are everywhere continuous, with
`gaussianReal 0 (t - s)` increments and mutually independent increments over strictly increasing
grids. -/
theorem exists_standard_brownian_motion :
    ∃ (Ω : Type) (mΩ : MeasurableSpace Ω) (P : @Measure Ω mΩ)
      (_ : @IsProbabilityMeasure Ω mΩ P) (B : ℝ≥0 → Ω → ℝ),
      @IsBrownianReal Ω mΩ B P ∧
      (∀ ω, B 0 ω = 0 ∧ Continuous (fun t ↦ B t ω)) ∧
      (∀ ⦃s t : ℝ≥0⦄, s ≤ t → @HasLaw Ω ℝ mΩ _ (B t - B s) (gaussianReal 0 (t - s)) P) ∧
      (∀ (r : ℕ) (t : Fin (r + 1) → ℝ≥0), StrictMono t →
        @iIndepFun Ω (Fin r) mΩ _ _ (fun i ω ↦ B (t i.succ) ω - B (t i.castSucc) ω) P) :=
  ⟨ℕ → C(unitInterval, ℝ), inferInstance, stdWienerInfinitePi, inferInstance, gluedWienerProcess,
    isBrownianReal_gluedWienerProcess,
    fun ω ↦ ⟨gluedWienerProcess_zero ω, continuous_gluedWienerProcess ω⟩,
    fun _ _ hst ↦ hasLaw_sub_gluedWienerProcess hst,
    fun r t ht ↦ hasIndepIncrements_gluedWienerProcess r t ht.monotone⟩

end StandardBrownianMotion

/-! ### Donsker's Functional Central Limit Theorem -/

section DonskerCLT

section WalkWeakConvergence

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ}

/-- **Donsker's Functional Central Limit Theorem (centered form).**
For i.i.d. real random variables `X` with `MemLp (X 0) 2 P`, `P[X 0] = 0`, and `Var[X 0; P] = v`,
the laws of `donskerWalk n X` converge weakly in `ProbabilityMeasure C(unitInterval, ℝ)` to
`wienerMeasure v`. -/
theorem tendsto_donskerWalk_wienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) {v : ℝ≥0} (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨P.map (donskerWalk n X), inferInstance⟩)
      atTop (𝓝 (wienerMeasure v)) := by
  let Ps : ℕ → ProbabilityMeasure C(unitInterval, ℝ) :=
    fun n ↦ (P.map (donskerWalk n X)).toProbabilityMeasure
  change Tendsto Ps atTop (𝓝 (wienerMeasure v))
  rw [ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_forall_finset]
  refine ⟨isTightMeasureSet_range_map_donskerWalk hindep hident hL2 hmean, fun I ↦ ?_⟩
  have hfdd := tendsto_map_evalFinset_donskerWalk_of_variance hindep hident hL2 hmean hv I
  have htarget : (wienerMeasure v).map (ContinuousMap.evalFinset I) =
      ⟨wienerFDD v I, inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective (map_evalFinset_wienerMeasure v I)
  rw [htarget]
  refine hfdd.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
  change P.map (ContinuousMap.evalFinset I ∘ donskerWalk n X) =
    (P.map (donskerWalk n X)).map (ContinuousMap.evalFinset I)
  exact (AEMeasurable.map_map_of_aemeasurable
    (ContinuousMap.measurable_evalFinset I).aemeasurable
    (aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst)).symm

/-- **Donsker's Functional Central Limit Theorem.**
For i.i.d. real random variables `X` with `MemLp (X 0) 2 P`, the laws of the mean-centered walks
`donskerWalk n (fun k ω ↦ X k ω - P[X 0])` converge weakly in
`ProbabilityMeasure C(unitInterval, ℝ)` to `wienerMeasure Var[X 0; P].toNNReal`. -/
theorem tendsto_donskerWalk_sub_mean
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨P.map (donskerWalk n (fun k ω ↦ X k ω - P[X 0])), inferInstance⟩)
      atTop (𝓝 (wienerMeasure Var[X 0; P].toNNReal)) := by
  let μ₀ : ℝ := ∫ ω, X 0 ω ∂P
  let Y : ℕ → Ω → ℝ := fun k ω ↦ X k ω - μ₀
  have hY_indep : iIndepFun Y P :=
    hindep.comp (fun _ x ↦ x - μ₀) fun _ ↦ measurable_sub_const μ₀
  have hY_ident (k : ℕ) : IdentDistrib (Y k) (Y 0) P P :=
    (hident k).comp (measurable_sub_const μ₀)
  have hY_L2 : MemLp (Y 0) 2 P := hL2.sub (memLp_const μ₀)
  have hY_mean : P[Y 0] = 0 := by
    dsimp only [Y]
    rw [integral_sub (hL2.integrable one_le_two) (integrable_const μ₀), integral_const,
      probReal_univ, one_smul, sub_self]
  have hY_var : Var[Y 0; P] = (Var[X 0; P].toNNReal : ℝ) := by
    dsimp only [Y]
    rw [variance_sub_const hL2.aestronglyMeasurable, Real.coe_toNNReal _ (variance_nonneg _ _)]
  exact tendsto_donskerWalk_wienerMeasure hY_indep hY_ident hY_L2 hY_mean hY_var

/-- Explicit variance-parameter form of `tendsto_donskerWalk_sub_mean` when `Var[X 0; P] = v`. -/
theorem tendsto_donskerWalk_sub_mean_of_variance
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) {v : ℝ≥0} (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨P.map (donskerWalk n (fun k ω ↦ X k ω - P[X 0])), inferInstance⟩)
      atTop (𝓝 (wienerMeasure v)) := by
  have hv_nn : Var[X 0; P].toNNReal = v := by rw [hv, Real.toNNReal_coe]
  simpa only [hv_nn] using tendsto_donskerWalk_sub_mean hindep hident hL2

end WalkWeakConvergence

section BrownianRestrictionLimit

/-- Restricting any pathwise-continuous pre-Brownian motion `B` to `unitInterval` induces
`stdWienerMeasure` on `C(unitInterval, ℝ)`. -/
theorem hasLaw_unitIntervalRestrict_stdWienerMeasure
    {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'} {B : ℝ≥0 → Ω' → ℝ}
    (hB : IsPreBrownianReal B P') (hcont : ∀ ω, Continuous (fun t ↦ B t ω)) :
    HasLaw (unitIntervalRestrict B hcont) stdWienerMeasure P' :=
  hB.hasLaw_unitIntervalRestrict hcont (isWienerMeasure_wienerMeasure 1)

/-- **Donsker's invariance principle into restricted Brownian motion.**
For i.i.d. `X` with `MemLp (X 0) 2 P` and `Var[X 0; P] = 1`, and any pathwise-continuous
pre-Brownian motion `B : ℝ≥0 → Ω' → ℝ` on `(Ω', P')`, `donskerWalk n (fun k ω ↦ X k ω - P[X 0])`
converges in distribution on `C(unitInterval, ℝ)` to `unitIntervalRestrict B hcont`. -/
theorem tendstoInDistribution_donskerWalk_sub_mean_unitIntervalRestrict
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → ℝ} {B : ℝ≥0 → Ω' → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hv : Var[X 0; P] = 1)
    (hB : IsPreBrownianReal B P') (hcont : ∀ ω, Continuous (fun t ↦ B t ω)) :
    TendstoInDistribution
      (fun n : ℕ ↦ donskerWalk n (fun k ω ↦ X k ω - P[X 0]))
      atTop (unitIntervalRestrict B hcont) (fun _ ↦ P) P' where
  forall_aemeasurable _ :=
    aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst.sub_const _
  aemeasurable_limit := hB.aemeasurable_unitIntervalRestrict hcont
  tendsto := by
    have hlaw := hasLaw_unitIntervalRestrict_stdWienerMeasure hB hcont
    have htarget : (P'.map (unitIntervalRestrict B hcont)).toProbabilityMeasure =
        stdWienerMeasure :=
      ProbabilityMeasure.toMeasure_injective hlaw.map_eq
    change Tendsto _ atTop (𝓝 (P'.map (unitIntervalRestrict B hcont)).toProbabilityMeasure)
    rw [htarget]
    exact tendsto_donskerWalk_sub_mean_of_variance hindep hident hL2 (v := 1) (by simpa using hv)

/-- Centered specialization of
`tendstoInDistribution_donskerWalk_sub_mean_unitIntervalRestrict` when `P[X 0] = 0`. -/
theorem tendstoInDistribution_donskerWalk_unitIntervalRestrict
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → ℝ} {B : ℝ≥0 → Ω' → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = 1)
    (hB : IsPreBrownianReal B P') (hcont : ∀ ω, Continuous (fun t ↦ B t ω)) :
    TendstoInDistribution (fun n : ℕ ↦ donskerWalk n X)
      atTop (unitIntervalRestrict B hcont) (fun _ ↦ P) P' := by
  simpa only [hmean, sub_zero] using
    tendstoInDistribution_donskerWalk_sub_mean_unitIntervalRestrict hindep hident hL2 hv hB hcont

end BrownianRestrictionLimit

end DonskerCLT

/-! ### Invariance principles for discrete partial-sum extrema -/

section ExtremaInvariance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ} {v : ℝ≥0}

private lemma tendsto_map_donskerWalk_statistic_of_continuous
    {F : C(unitInterval, ℝ) → ℝ} {S : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v)
    (hF : Continuous F) (hS : ∀ ⦃n : ℕ⦄, 1 ≤ n → ∀ ω, F (donskerWalk n X ω) = S n ω) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (S n), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map F)) := by
  have hwalk := tendsto_donskerWalk_wienerMeasure hindep hident hL2 hmean hv
  have hpush := ProbabilityMeasure.tendsto_map_of_tendsto_of_continuous _ _ hwalk hF
  refine hpush.congr' ?_
  filter_upwards [Filter.Ici_mem_atTop 1] with n hn
  refine ProbabilityMeasure.toMeasure_injective ?_
  have hW_ae : AEMeasurable (donskerWalk n X) P :=
    aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst
  have hcomp : F ∘ donskerWalk n X = S n := funext (hS hn)
  change (P.map (donskerWalk n X)).map F = P.map (S n)
  rw [AEMeasurable.map_map_of_aemeasurable hF.measurable.aemeasurable hW_ae, hcomp]

/-- **Invariance principle for normalized partial-sum maxima.**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(√n)⁻¹ * sup'_{k ≤ n} ∑_{j < k} X_j` converge weakly to
`(wienerMeasure v).map ContinuousMap.supVal`. -/
theorem tendsto_sup'_sum_range_wienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
          (fun k ↦ ∑ j ∈ Finset.range k, X j ω)), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.supVal)) :=
  tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hv
    ContinuousMap.continuous_supVal fun _ hn ω ↦ supVal_donskerWalk hn X ω

/-- **Invariance principle for normalized partial-sum minima.**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(√n)⁻¹ * inf'_{k ≤ n} ∑_{j < k} X_j` converge weakly to
`(wienerMeasure v).map ContinuousMap.infVal`. -/
theorem tendsto_inf'_sum_range_wienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
          (fun k ↦ ∑ j ∈ Finset.range k, X j ω)), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.infVal)) :=
  tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hv
    ContinuousMap.continuous_infVal fun _ hn ω ↦ infVal_donskerWalk hn X ω

/-- **Invariance principle for normalized partial-sum range (oscillation).**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(√n)⁻¹ * (sup'_{k ≤ n} S_k - inf'_{k ≤ n} S_k)` converge weakly to
`(wienerMeasure v).map ContinuousMap.oscVal`. -/
theorem tendsto_osc_sum_range_wienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        (√(n : ℝ))⁻¹ *
          ((Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
              (fun k ↦ ∑ j ∈ Finset.range k, X j ω) -
            (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
              (fun k ↦ ∑ j ∈ Finset.range k, X j ω))), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.oscVal)) :=
  tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hv
    ContinuousMap.continuous_oscVal fun _ hn ω ↦ oscVal_donskerWalk hn X ω

/-- **Invariance principle for normalized maximum absolute partial sums.**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(√n)⁻¹ * sup'_{k ≤ n} |∑_{j < k} X_j|` converge weakly to `(wienerMeasure v).map norm`. -/
theorem tendsto_sup'_abs_sum_range_wienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
          (fun k ↦ |∑ j ∈ Finset.range k, X j ω|)), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map norm)) :=
  tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hv
    continuous_norm fun _ hn ω ↦ norm_donskerWalk_eq_mul_sup'_abs hn X ω

end ExtremaInvariance

/-! ### Gaussian law of integrated Wiener paths and discrete partial-sum area limit -/

section AreaGaussianLimit

/-- **Gaussian law of integrated Wiener paths.**
For every `v : ℝ≥0`, pushing `wienerMeasure v` forward along `ContinuousMap.unitIntegral` yields
`gaussianReal 0 (v / 3)`. -/
theorem map_unitIntegral_wienerMeasure (v : ℝ≥0) :
    (wienerMeasure v : Measure C(unitInterval, ℝ)).map ContinuousMap.unitIntegral =
      gaussianReal 0 (v / 3) := by
  obtain ⟨hindep, hident, hL2, hmean, hvar⟩ := iid_sqrt_mul_infinitePi_gaussianReal v
  let P₀ : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
  let A : ℕ → (ℕ → ℝ) → ℝ := fun n ω ↦ (√(n : ℝ))⁻¹ * ((n : ℝ)⁻¹ *
    ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) * (√(v : ℝ) * ω j))
  have hlim1 : Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ (P₀.map (A n)).toProbabilityMeasure)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.unitIntegral)) := by
    refine tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hvar
      ContinuousMap.continuous_unitIntegral fun n hn ω ↦ ?_
    rw [ContinuousMap.unitIntegral_def, integral_donskerWalk_eq_sum_range hn]
    dsimp only [A]; ring
  exact congrArg ProbabilityMeasure.toMeasure
    (tendsto_nhds_unique hlim1 (tendsto_gaussian_trapezoidal_sum v))

/-- Under `wienerMeasure v`, `ContinuousMap.unitIntegral` has law `gaussianReal 0 (v / 3)`. -/
theorem hasLaw_unitIntegral_wienerMeasure (v : ℝ≥0) :
    HasLaw ContinuousMap.unitIntegral (gaussianReal 0 (v / 3)) (wienerMeasure v) :=
  ⟨ContinuousMap.measurable_unitIntegral.aemeasurable, map_unitIntegral_wienerMeasure v⟩

/-- Under `stdWienerMeasure`, `ContinuousMap.unitIntegral` has law `gaussianReal 0 (1 / 3)`. -/
@[simp, grind =]
theorem map_unitIntegral_stdWienerMeasure :
    (stdWienerMeasure : Measure C(unitInterval, ℝ)).map ContinuousMap.unitIntegral =
      gaussianReal 0 (1 / 3) :=
  map_unitIntegral_wienerMeasure 1

section DiscreteArea

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ} {v : ℝ≥0}

/-- **Asymptotic normality of integrated Donsker walks.**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`ContinuousMap.unitIntegral ∘ donskerWalk n X` converge weakly to `gaussianReal 0 (v / 3)`. -/
theorem tendsto_unitIntegral_donskerWalk
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (ContinuousMap.unitIntegral ∘ donskerWalk n X), inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 (v / 3), inferInstance⟩) := by
  have hlim := tendsto_map_donskerWalk_statistic_of_continuous hindep hident hL2 hmean hv
    ContinuousMap.continuous_unitIntegral fun _ _ _ ↦ rfl
  have htarget : (wienerMeasure v).map ContinuousMap.unitIntegral =
      ⟨gaussianReal 0 (v / 3), inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective (map_unitIntegral_wienerMeasure v)
  rwa [htarget] at hlim

private lemma tendstoInMeasure_area_remainder
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    TendstoInMeasure P
      (fun (n : ℕ) ω ↦ (2 * (n : ℝ) * √(n : ℝ))⁻¹ * ∑ j ∈ Finset.range n, X j ω)
      atTop 0 := by
  let R : ℕ → Ω → ℝ := fun n ω ↦ (2 * (n : ℝ) * √(n : ℝ))⁻¹ * ∑ j ∈ Finset.range n, X j ω
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hlim0 : Tendsto (fun n : ℕ ↦ ENNReal.ofReal ((v : ℝ) / (4 * (n : ℝ) ^ 2 * ε ^ 2)))
      atTop (𝓝 0) := by
    have hreal : Tendsto (fun n : ℕ ↦ (v : ℝ) / (4 * ε ^ 2) * ((n : ℝ)⁻¹ ^ 2))
        atTop (𝓝 0) := by
      have hinv : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ ^ 2) atTop (𝓝 0) := by
        simpa using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))).pow 2
      simpa using hinv.const_mul ((v : ℝ) / (4 * ε ^ 2))
    rw [← ENNReal.ofReal_zero]
    exact (ENNReal.tendsto_ofReal hreal).congr fun n ↦ congrArg ENNReal.ofReal (by ring)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim0
    (.of_forall fun _ ↦ zero_le) ?_
  filter_upwards [Filter.Ici_mem_atTop 1] with n hn
  have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hXi_L2 (j : ℕ) : MemLp (X j) 2 P := (hident j).memLp_iff.mpr hL2
  have hS_L2 : MemLp (∑ j ∈ Finset.range n, X j) 2 P :=
    memLp_finsetSum' _ fun j _ ↦ hXi_L2 j
  have hR_eq : R n = fun ω ↦ (2 * (n : ℝ) * √(n : ℝ))⁻¹ * (∑ j ∈ Finset.range n, X j) ω := by
    ext ω; simp [R]
  have hR_L2 : MemLp (R n) 2 P := by rw [hR_eq]; exact hS_L2.const_mul _
  have hR_mean : P[R n] = 0 := by
    dsimp only [R]
    rw [integral_const_mul, integral_finsetSum _ fun j _ ↦ (hXi_L2 j).integrable one_le_two,
      Finset.sum_eq_zero fun j _ ↦ ((hident j).integral_eq).trans hmean, mul_zero]
  have hS_var : Var[∑ j ∈ Finset.range n, X j; P] = (n : ℝ) * v := by
    rw [IndepFun.variance_sum (fun j _ ↦ hXi_L2 j) (fun i _ j _ hij ↦ hindep.indepFun hij)]
    have hconst : ∀ j ∈ Finset.range n, Var[X j; P] = v :=
      fun j _ ↦ ((hident j).variance_eq).trans hv
    rw [Finset.sum_congr rfl hconst, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  have hR_var : Var[R n; P] = (v : ℝ) / (4 * (n : ℝ) ^ 2) := by
    rw [hR_eq, variance_const_mul, hS_var, inv_pow, mul_pow, mul_pow, Real.sq_sqrt hn_pos.le]
    field_simp; ring
  have hcheb := meas_ge_le_variance_div_sq hR_L2 hε
  simp only [hR_mean, sub_zero, hR_var, div_div] at hcheb
  simpa only [Pi.sub_apply, Pi.zero_apply, sub_zero, Real.norm_eq_abs] using hcheb

/-- **Asymptotic normality of normalized discrete partial-sum areas (`(n * √n)⁻¹` form).**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(n * √n)⁻¹ * ∑_{k = 1}^n ∑_{j < k} X_j` converge weakly to `gaussianReal 0 (v / 3)`. -/
theorem tendsto_mul_sqrt_inv_sum_Icc_sum_range
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        ((n : ℝ) * √(n : ℝ))⁻¹ * ∑ k ∈ Finset.Icc 1 n, ∑ j ∈ Finset.range k, X j ω),
        inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 (v / 3), inferInstance⟩) := by
  have hX_meas (j : ℕ) : AEMeasurable (X j) P := (hident j).aemeasurable_fst
  let U : ℕ → Ω → ℝ := fun n ↦ ContinuousMap.unitIntegral ∘ donskerWalk n X
  let S : ℕ → Ω → ℝ := fun n ω ↦
    ((n : ℝ) * √(n : ℝ))⁻¹ * ∑ k ∈ Finset.Icc 1 n, ∑ j ∈ Finset.range k, X j ω
  have hU_td : TendstoInDistribution U atTop (id : ℝ → ℝ)
      (fun _ ↦ P) (gaussianReal 0 (v / 3)) :=
    { forall_aemeasurable := fun _ ↦
        ContinuousMap.measurable_unitIntegral.comp_aemeasurable (aemeasurable_donskerWalk hX_meas)
      aemeasurable_limit := measurable_id.aemeasurable
      tendsto := by
        have h := tendsto_unitIntegral_donskerWalk hindep hident hL2 hmean hv
        have hid : ((gaussianReal 0 (v / 3)).map (id : ℝ → ℝ)).toProbabilityMeasure =
            ⟨gaussianReal 0 (v / 3), inferInstance⟩ :=
          ProbabilityMeasure.toMeasure_injective Measure.map_id
        change Tendsto _ atTop (𝓝 ((gaussianReal 0 (v / 3)).map id).toProbabilityMeasure)
        rwa [hid] }
  have hS_meas (n : ℕ) : AEMeasurable (S n) P :=
    (Finset.aemeasurable_fun_sum _ fun _ _ ↦
      Finset.aemeasurable_fun_sum _ fun j _ ↦ hX_meas j).const_mul _
  have hdiff : S - U =
      fun (n : ℕ) ω ↦ (2 * (n : ℝ) * √(n : ℝ))⁻¹ * ∑ j ∈ Finset.range n, X j ω := by
    ext n ω
    rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
    · simp [S, U]
    · simp only [Pi.sub_apply, S, U, Function.comp_apply, ContinuousMap.unitIntegral_def,
        integral_donskerWalk_eq_sum_Icc_sub hn, mul_inv_rev]
      ring
  have hS_td := tendstoInDistribution_of_tendstoInMeasure_sub S (id : ℝ → ℝ) hU_td
    (hdiff ▸ tendstoInMeasure_area_remainder hindep hident hL2 hmean hv) hS_meas
  have ht := hS_td.tendsto
  have hid : ((gaussianReal 0 (v / 3)).map (id : ℝ → ℝ)).toProbabilityMeasure =
      ⟨gaussianReal 0 (v / 3), inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective Measure.map_id
  change Tendsto (fun n ↦ (P.map (S n)).toProbabilityMeasure) atTop
    (𝓝 ((gaussianReal 0 (v / 3)).map id).toProbabilityMeasure) at ht
  rwa [hid] at ht

/-- **Asymptotic normality of normalized discrete partial-sum areas (`(n ^ (3 / 2))⁻¹` form).**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v`, the laws of
`(n ^ (3 / 2))⁻¹ * ∑_{k = 1}^n ∑_{j < k} X_j` converge weakly to `gaussianReal 0 (v / 3)`. -/
theorem tendsto_rpow_three_halves_inv_sum_Icc_sum_range
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (fun ω ↦
        ((n : ℝ) ^ (3 / 2 : ℝ))⁻¹ * ∑ k ∈ Finset.Icc 1 n, ∑ j ∈ Finset.range k, X j ω),
        inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 (v / 3), inferInstance⟩) := by
  have hrpow (n : ℕ) : (n : ℝ) ^ (3 / 2 : ℝ) = (n : ℝ) * √(n : ℝ) := by
    rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
    · norm_num
    · have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
      rw [show (3 / 2 : ℝ) = 1 + 1 / 2 by norm_num, Real.rpow_add hn0, Real.rpow_one,
        Real.sqrt_eq_rpow]
  simpa only [hrpow] using tendsto_mul_sqrt_inv_sum_Icc_sum_range hindep hident hL2 hmean hv

end DiscreteArea

end AreaGaussianLimit

/-! ### Wiener almost-sure continuity and invariance principle for positive occupation time -/

section OccupationTimeInvariance

/-- For `0 < v`, `wienerMeasure v`-almost every path spends zero Lebesgue time at `0`. -/
theorem ae_volume_zero_set_wienerMeasure {v : ℝ≥0} (hv : 0 < v) :
    ∀ᵐ γ ∂(wienerMeasure v : Measure C(unitInterval, ℝ)),
      (volume : Measure unitInterval) {t : unitInterval | γ t = 0} = 0 :=
  (ae_continuousAt_posOccupation_of_map_eval_gaussianReal hv (map_eval_wienerMeasure v)).1

/-- For `0 < v`, `ContinuousMap.posOccupation` is continuous `wienerMeasure v`-almost everywhere. -/
theorem ae_continuousAt_posOccupation_wienerMeasure {v : ℝ≥0} (hv : 0 < v) :
    ∀ᵐ γ ∂(wienerMeasure v : Measure C(unitInterval, ℝ)),
      ContinuousAt ContinuousMap.posOccupation γ :=
  (ae_continuousAt_posOccupation_of_map_eval_gaussianReal hv (map_eval_wienerMeasure v)).2

/-- Under `stdWienerMeasure`, almost every path spends zero Lebesgue time at `0`. -/
theorem ae_volume_zero_set_stdWienerMeasure :
    ∀ᵐ γ ∂(stdWienerMeasure : Measure C(unitInterval, ℝ)),
      (volume : Measure unitInterval) {t : unitInterval | γ t = 0} = 0 :=
  ae_volume_zero_set_wienerMeasure zero_lt_one

/-- Under `stdWienerMeasure`, `ContinuousMap.posOccupation` is continuous almost everywhere. -/
theorem ae_continuousAt_posOccupation_stdWienerMeasure :
    ∀ᵐ γ ∂(stdWienerMeasure : Measure C(unitInterval, ℝ)),
      ContinuousAt ContinuousMap.posOccupation γ :=
  ae_continuousAt_posOccupation_wienerMeasure zero_lt_one

/-- Sharpness of `0 < v`: at `v = 0`, `ContinuousMap.posOccupation` is not almost-everywhere
continuous under `wienerMeasure 0 = Measure.dirac 0`. -/
theorem not_ae_continuousAt_posOccupation_wienerMeasure_zero :
    ¬ (∀ᵐ γ ∂(wienerMeasure 0 : Measure C(unitInterval, ℝ)),
      ContinuousAt ContinuousMap.posOccupation γ) := by
  rw [coe_wienerMeasure_zero]
  intro hae
  have hnull : (Measure.dirac (0 : C(unitInterval, ℝ)))
      {γ | ¬ ContinuousAt ContinuousMap.posOccupation γ} = 0 := ae_iff.mp hae
  have hone : (Measure.dirac (0 : C(unitInterval, ℝ)))
      {γ | ¬ ContinuousAt ContinuousMap.posOccupation γ} = 1 :=
    Measure.dirac_apply_of_mem ContinuousMap.not_continuousAt_posOccupation_zero
  exact one_ne_zero (hone.symm.trans hnull)

section WalkOccupation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ} {v : ℝ≥0}

/-- **Invariance principle for positive occupation times (`0 < v`).**
Under centered i.i.d. `L²(P)` innovations `X` with `Var[X 0; P] = v` and `0 < v`, the laws of
`ContinuousMap.posOccupation ∘ donskerWalk n X` converge weakly to
`(wienerMeasure v).map ContinuousMap.posOccupation`. -/
theorem tendsto_posOccupation_donskerWalk
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v) (hv_pos : 0 < v) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (ContinuousMap.posOccupation ∘ donskerWalk n X), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.posOccupation)) := by
  have hlim := tendsto_map_posOccupation_of_tendsto
    (ae_continuousAt_posOccupation_wienerMeasure hv_pos)
    (tendsto_donskerWalk_wienerMeasure hindep hident hL2 hmean hv)
  refine hlim.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
  change (P.map (donskerWalk n X)).map ContinuousMap.posOccupation =
    P.map (ContinuousMap.posOccupation ∘ donskerWalk n X)
  exact AEMeasurable.map_map_of_aemeasurable
    ContinuousMap.measurable_posOccupation.aemeasurable
    (aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst)

/-- Unit-variance specialization of `tendsto_posOccupation_donskerWalk` converging weakly to
`stdWienerMeasure.map ContinuousMap.posOccupation`. -/
theorem tendsto_posOccupation_donskerWalk_stdWienerMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = 1) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n : ℕ ↦ ⟨P.map (ContinuousMap.posOccupation ∘ donskerWalk n X), inferInstance⟩)
      atTop (𝓝 (stdWienerMeasure.map ContinuousMap.posOccupation)) :=
  tendsto_posOccupation_donskerWalk hindep hident hL2 hmean (v := 1) (by simpa using hv) zero_lt_one

end WalkOccupation

end OccupationTimeInvariance

/-! ### Domain-authentic non-vacuity witness -/

section Witnesses

/-- **Active non-vacuity witness on the nontrivial sequence space `ℕ → ℝ`.**
Coordinate evaluations on `Measure.infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)` simultaneously
witness non-degeneracy of `stdWienerMeasure`, Donsker's functional central limit theorem, Gaussian
area convergence, and positive occupation-time convergence. -/
theorem exists_iid_donsker_and_path_functionals_witness :
    Nontrivial (ℕ → ℝ) ∧
      stdWienerMeasure ≠ ⟨Measure.dirac 0, inferInstance⟩ ∧
      ∃ (P : Measure (ℕ → ℝ)) (_ : IsProbabilityMeasure P) (X : ℕ → (ℕ → ℝ) → ℝ),
        iIndepFun X P ∧ (∀ k, IdentDistrib (X k) (X 0) P P) ∧
        MemLp (X 0) 2 P ∧ P[X 0] = 0 ∧ Var[X 0; P] = 1 ∧
        Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
          (fun n : ℕ ↦ ⟨P.map (donskerWalk n X), inferInstance⟩)
          atTop (𝓝 stdWienerMeasure) ∧
        Tendsto (β := ProbabilityMeasure ℝ)
          (fun n : ℕ ↦ ⟨P.map (fun ω ↦
            ((n : ℝ) ^ (3 / 2 : ℝ))⁻¹ * ∑ k ∈ Finset.Icc 1 n, ∑ j ∈ Finset.range k, X j ω),
            inferInstance⟩)
          atTop (𝓝 ⟨gaussianReal 0 (1 / 3), inferInstance⟩) ∧
        Tendsto (β := ProbabilityMeasure ℝ)
          (fun n : ℕ ↦ ⟨P.map (ContinuousMap.posOccupation ∘ donskerWalk n X), inferInstance⟩)
          atTop (𝓝 (stdWienerMeasure.map ContinuousMap.posOccupation)) := by
  refine ⟨inferInstance, stdWienerMeasure_ne_dirac_zero, ?_⟩
  obtain ⟨hindep, hident, hL2, hmean, hvar⟩ := iid_sqrt_mul_infinitePi_gaussianReal 1
  have hvar1 : Var[fun ω : ℕ → ℝ ↦ √((1 : ℝ≥0) : ℝ) * ω 0;
      Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1] = 1 := by simpa using hvar
  exact ⟨Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1, inferInstance,
    fun k ω ↦ √((1 : ℝ≥0) : ℝ) * ω k, hindep, hident, hL2, hmean, hvar1,
    tendsto_donskerWalk_wienerMeasure hindep hident hL2 hmean hvar,
    tendsto_rpow_three_halves_inv_sum_Icc_sum_range hindep hident hL2 hmean hvar,
    tendsto_posOccupation_donskerWalk_stdWienerMeasure hindep hident hL2 hmean hvar1⟩

end Witnesses

end ProbabilityTheory
