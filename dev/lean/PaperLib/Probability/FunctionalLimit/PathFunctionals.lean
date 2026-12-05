module

public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.MeasureTheory.Constructions.UnitInterval
public import Mathlib.Probability.Independence.InfinitePi

import Mathlib.MeasureTheory.Measure.LevyConvergence
import TauCeti.Probability.Independence.InfinitePi

/-!
# Path Extrema, Time Integrals, and Lévy's Positive Occupation Functional

This module develops deterministic and measure-theoretic regularity for canonical pathwise
functionals on `C(T, ℝ)` and `C(unitInterval, ℝ)` together with the Gaussian trapezoidal area
limit and Tonelli almost-sure continuity machinery underlying functional limit theorems:

1. **Path extrema, oscillation, and time integral**: for compact nonempty `T`, `supVal`, `infVal`,
   and `oscVal` on `C(T, ℝ)` are attained, characterized by pointwise bounds (`supVal_le_iff`,
   `le_infVal_iff`), positively homogeneous, `1`- or `2`-Lipschitz, and satisfy
   `max γ.supVal (-γ.infVal) = ‖γ‖`; on `C(unitInterval, ℝ)`, `unitIntegral` is a `1`-Lipschitz
   continuous linear functional (`unitIntegralCLM`).
2. **Gaussian trapezoidal area limit engine**: exact evaluation of
   `∑_{j < n} (n - j - 1/2)^2 = n (4 n^2 - 1) / 12`, convergence of the trapezoidal variance to
   `v / 3`, and exact Gaussian law and weak convergence to `gaussianReal 0 (v / 3)` of the
   scaled Gaussian trapezoidal linear combination under `Measure.infinitePi`.
3. **Lévy positive occupation functional (`posOccupation`)**: Borel measurability on
   `C(unitInterval, ℝ)`, discontinuity at `0`, continuity at every path whose zero locus has
   Lebesgue measure `0`, Tonelli's theorem deducing almost-everywhere continuity from vanishing
   pointwise zero-hit probabilities for `t > 0` (specialized to centered Gaussian marginals), and
   weak pushforward convergence via the Mann–Wald–Rubin continuous mapping theorem.

## Main declarations

* `ContinuousMap.supVal`, `ContinuousMap.infVal`, `ContinuousMap.oscVal`,
  `ContinuousMap.unitIntegral`, `ContinuousMap.unitIntegralCLM`, `ContinuousMap.posOccupation`.
* `ContinuousMap.supVal_le_iff`, `ContinuousMap.le_infVal_iff`,
  `ContinuousMap.lipschitzWith_one_supVal`, `ContinuousMap.lipschitzWith_one_infVal`,
  `ContinuousMap.lipschitzWith_two_oscVal`, `ContinuousMap.lipschitzWith_one_unitIntegral`,
  `ContinuousMap.max_supVal_neg_infVal_eq_norm`.
* `ProbabilityTheory.sum_range_sub_half_sq`, `ProbabilityTheory.tendsto_trapezoidal_variance`,
  `ProbabilityTheory.hasLaw_gaussian_trapezoidal_sum`,
  `ProbabilityTheory.tendsto_gaussian_trapezoidal_sum`.
* `ContinuousMap.measurable_posOccupation`, `ContinuousMap.not_continuousAt_posOccupation_zero`,
  `ContinuousMap.continuousAt_posOccupation_of_volume_zero`,
  `MeasureTheory.ae_volume_zero_set_eq_zero_of_eval_null`,
  `MeasureTheory.ae_continuousAt_posOccupation_of_eval_null`,
  `ProbabilityTheory.ae_continuousAt_posOccupation_of_map_eval_gaussianReal`,
  `ProbabilityTheory.tendsto_map_posOccupation_of_tendsto`.
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

/-! ### Path extrema, oscillation, time integral, and positive occupation functional -/

namespace ContinuousMap

section ExtremaDefs

variable {T : Type*} [TopologicalSpace T]

/-- Maximum value `sSup (Set.range γ)` of a continuous real-valued path on `T`. -/
noncomputable def supVal (γ : C(T, ℝ)) : ℝ := sSup (Set.range γ)

/-- Minimum value `sInf (Set.range γ)` of a continuous real-valued path on `T`. -/
noncomputable def infVal (γ : C(T, ℝ)) : ℝ := sInf (Set.range γ)

/-- Oscillation (range) `γ.supVal - γ.infVal` of a continuous real-valued path on `T`. -/
noncomputable def oscVal (γ : C(T, ℝ)) : ℝ := γ.supVal - γ.infVal

/-- Definitional expansion of `ContinuousMap.supVal`. -/
theorem supVal_def (γ : C(T, ℝ)) : γ.supVal = sSup (Set.range γ) := by rfl

/-- Definitional expansion of `ContinuousMap.infVal`. -/
theorem infVal_def (γ : C(T, ℝ)) : γ.infVal = sInf (Set.range γ) := by rfl

/-- Definitional expansion of `ContinuousMap.oscVal`. -/
theorem oscVal_def (γ : C(T, ℝ)) : γ.oscVal = γ.supVal - γ.infVal := by rfl

end ExtremaDefs

section ExtremaCompact

variable {T : Type*} [TopologicalSpace T] [CompactSpace T]

/-- Pointwise upper bound `γ t ≤ γ.supVal` on a compact space `T`. -/
theorem apply_le_supVal (γ : C(T, ℝ)) (t : T) : γ t ≤ γ.supVal :=
  le_csSup (isCompact_range γ.continuous).bddAbove (Set.mem_range_self t)

/-- Pointwise lower bound `γ.infVal ≤ γ t` on a compact space `T`. -/
theorem infVal_le_apply (γ : C(T, ℝ)) (t : T) : γ.infVal ≤ γ t :=
  csInf_le (isCompact_range γ.continuous).bddBelow (Set.mem_range_self t)

end ExtremaCompact

section ExtremaCompactNonempty

variable {T : Type*} [TopologicalSpace T] [CompactSpace T] [Nonempty T]

/-- On a compact nonempty domain, `γ.supVal` is attained at some point `t : T`. -/
theorem exists_apply_eq_supVal (γ : C(T, ℝ)) : ∃ t : T, γ t = γ.supVal :=
  (isCompact_range γ.continuous).sSup_mem (Set.range_nonempty γ)

/-- On a compact nonempty domain, `γ.infVal` is attained at some point `t : T`. -/
theorem exists_apply_eq_infVal (γ : C(T, ℝ)) : ∃ t : T, γ t = γ.infVal :=
  (isCompact_range γ.continuous).sInf_mem (Set.range_nonempty γ)

/-- Characterization of upper bounds on `γ.supVal` on a compact nonempty space `T`. -/
theorem supVal_le_iff (γ : C(T, ℝ)) (c : ℝ) : γ.supVal ≤ c ↔ ∀ t : T, γ t ≤ c := by
  refine ⟨fun h t ↦ (γ.apply_le_supVal t).trans h, fun h ↦ ?_⟩
  obtain ⟨t, ht⟩ := γ.exists_apply_eq_supVal
  exact ht ▸ h t

/-- Characterization of lower bounds on `γ.infVal` on a compact nonempty space `T`. -/
theorem le_infVal_iff (γ : C(T, ℝ)) (c : ℝ) : c ≤ γ.infVal ↔ ∀ t : T, c ≤ γ t := by
  refine ⟨fun h t ↦ h.trans (γ.infVal_le_apply t), fun h ↦ ?_⟩
  obtain ⟨t, ht⟩ := γ.exists_apply_eq_infVal
  exact ht ▸ h t

/-- The minimum value of a continuous path on a compact nonempty space does not exceed its maximum
value. -/
theorem infVal_le_supVal (γ : C(T, ℝ)) : γ.infVal ≤ γ.supVal := by
  obtain ⟨t⟩ := ‹Nonempty T›
  exact (γ.infVal_le_apply t).trans (γ.apply_le_supVal t)

/-- Path oscillation on a compact nonempty space is always nonnegative. -/
theorem oscVal_nonneg (γ : C(T, ℝ)) : 0 ≤ γ.oscVal :=
  sub_nonneg.mpr γ.infVal_le_supVal

/-- The maximum value of the constant path `ContinuousMap.const T c` is `c`. -/
@[simp, grind =]
theorem supVal_const (c : ℝ) : (ContinuousMap.const T c).supVal = c := by
  obtain ⟨t, ht⟩ := (ContinuousMap.const T c).exists_apply_eq_supVal
  simpa using ht.symm

/-- The minimum value of the constant path `ContinuousMap.const T c` is `c`. -/
@[simp, grind =]
theorem infVal_const (c : ℝ) : (ContinuousMap.const T c).infVal = c := by
  obtain ⟨t, ht⟩ := (ContinuousMap.const T c).exists_apply_eq_infVal
  simpa using ht.symm

/-- The oscillation of the constant path `ContinuousMap.const T c` vanishes. -/
@[simp, grind =]
theorem oscVal_const (c : ℝ) : (ContinuousMap.const T c).oscVal = 0 := by
  rw [oscVal_def, supVal_const, infVal_const, sub_self]

/-- The maximum value of the zero path on a compact nonempty space is `0`. -/
@[simp, grind =]
theorem supVal_zero : (0 : C(T, ℝ)).supVal = 0 := by
  simpa using supVal_const (T := T) 0

/-- The minimum value of the zero path on a compact nonempty space is `0`. -/
@[simp, grind =]
theorem infVal_zero : (0 : C(T, ℝ)).infVal = 0 := by
  simpa using infVal_const (T := T) 0

/-- The oscillation of the zero path on a compact nonempty space is `0`. -/
@[simp, grind =]
theorem oscVal_zero : (0 : C(T, ℝ)).oscVal = 0 := by
  rw [oscVal_def, supVal_zero, infVal_zero, sub_self]

/-- Negating a path swaps maximum and negated minimum: `(-γ).supVal = -γ.infVal`. -/
theorem supVal_neg (γ : C(T, ℝ)) : (-γ).supVal = -γ.infVal := by
  obtain ⟨t₁, ht₁⟩ := (-γ).exists_apply_eq_supVal
  obtain ⟨t₂, ht₂⟩ := γ.exists_apply_eq_infVal
  refine le_antisymm ?_ ?_
  · rw [← ht₁, ContinuousMap.neg_apply, neg_le_neg_iff]
    exact γ.infVal_le_apply t₁
  · rw [← ht₂, ← ContinuousMap.neg_apply]
    exact (-γ).apply_le_supVal t₂

/-- Negating a path swaps minimum and negated maximum: `(-γ).infVal = -γ.supVal`. -/
theorem infVal_neg (γ : C(T, ℝ)) : (-γ).infVal = -γ.supVal := by
  have h := (-γ).supVal_neg
  rw [neg_neg] at h
  linarith

/-- Path oscillation is invariant under negation. -/
theorem oscVal_neg (γ : C(T, ℝ)) : (-γ).oscVal = γ.oscVal := by
  rw [oscVal_def, oscVal_def, supVal_neg, infVal_neg]
  ring

/-- Positive homogeneity of `supVal` for nonnegative scalars `0 ≤ c`. -/
theorem supVal_smul_of_nonneg (γ : C(T, ℝ)) {c : ℝ} (hc : 0 ≤ c) :
    (c • γ).supVal = c * γ.supVal := by
  obtain ⟨t₁, ht₁⟩ := (c • γ).exists_apply_eq_supVal
  obtain ⟨t₂, ht₂⟩ := γ.exists_apply_eq_supVal
  refine le_antisymm ?_ ?_
  · rw [← ht₁, ContinuousMap.smul_apply, smul_eq_mul]
    exact mul_le_mul_of_nonneg_left (γ.apply_le_supVal t₁) hc
  · rw [← ht₂, ← smul_eq_mul, ← ContinuousMap.smul_apply]
    exact (c • γ).apply_le_supVal t₂

/-- Positive homogeneity of `infVal` for nonnegative scalars `0 ≤ c`. -/
theorem infVal_smul_of_nonneg (γ : C(T, ℝ)) {c : ℝ} (hc : 0 ≤ c) :
    (c • γ).infVal = c * γ.infVal := by
  have h : -(c • γ).infVal = -(c * γ.infVal) := by
    rw [← supVal_neg, ← smul_neg, supVal_smul_of_nonneg (-γ) hc, supVal_neg, mul_neg]
  exact neg_inj.mp h

/-- Positive homogeneity of `oscVal` for nonnegative scalars `0 ≤ c`. -/
theorem oscVal_smul_of_nonneg (γ : C(T, ℝ)) {c : ℝ} (hc : 0 ≤ c) :
    (c • γ).oscVal = c * γ.oscVal := by
  rw [oscVal_def, oscVal_def, supVal_smul_of_nonneg γ hc, infVal_smul_of_nonneg γ hc, mul_sub]

/-- The uniform norm `‖γ‖` equals `max γ.supVal (-γ.infVal)`. -/
theorem max_supVal_neg_infVal_eq_norm (γ : C(T, ℝ)) : max γ.supVal (-γ.infVal) = ‖γ‖ := by
  obtain ⟨t₁, ht₁⟩ := γ.exists_apply_eq_supVal
  obtain ⟨t₂, ht₂⟩ := γ.exists_apply_eq_infVal
  refine le_antisymm (max_le ?_ ?_) ?_
  · calc γ.supVal = γ t₁ := ht₁.symm
      _ ≤ |γ t₁| := le_abs_self _
      _ ≤ ‖γ‖ := ContinuousMap.norm_coe_le_norm γ t₁
  · calc -γ.infVal = -γ t₂ := congrArg Neg.neg ht₂.symm
      _ ≤ |γ t₂| := neg_le_abs _
      _ ≤ ‖γ‖ := ContinuousMap.norm_coe_le_norm γ t₂
  · have h0 : 0 ≤ max γ.supVal (-γ.infVal) := by
      have := γ.infVal_le_supVal
      rcases le_total 0 γ.supVal with h | h
      · exact h.trans (le_max_left _ _)
      · exact (by linarith : 0 ≤ -γ.infVal).trans (le_max_right _ _)
    refine (ContinuousMap.norm_le γ h0).mpr fun t ↦ ?_
    rw [Real.norm_eq_abs, abs_le]
    exact ⟨neg_le.mp ((neg_le_neg (γ.infVal_le_apply t)).trans (le_max_right _ _)),
      (γ.apply_le_supVal t).trans (le_max_left _ _)⟩

/-- `ContinuousMap.supVal` is `1`-Lipschitz with respect to the uniform metric on `C(T, ℝ)`. -/
theorem lipschitzWith_one_supVal : LipschitzWith 1 (ContinuousMap.supVal (T := T)) := by
  refine LipschitzWith.of_dist_le_mul fun γ₁ γ₂ ↦ ?_
  rw [NNReal.coe_one, one_mul, Real.dist_eq, dist_eq_norm, abs_sub_le_iff]
  refine ⟨?_, ?_⟩
  · obtain ⟨t₁, ht₁⟩ := γ₁.exists_apply_eq_supVal
    calc γ₁.supVal - γ₂.supVal ≤ γ₁ t₁ - γ₂ t₁ := by linarith [γ₂.apply_le_supVal t₁]
      _ ≤ ‖(γ₁ - γ₂) t₁‖ := le_abs_self _
      _ ≤ ‖γ₁ - γ₂‖ := ContinuousMap.norm_coe_le_norm (γ₁ - γ₂) t₁
  · obtain ⟨t₂, ht₂⟩ := γ₂.exists_apply_eq_supVal
    calc γ₂.supVal - γ₁.supVal ≤ γ₂ t₂ - γ₁ t₂ := by linarith [γ₁.apply_le_supVal t₂]
      _ ≤ ‖(γ₂ - γ₁) t₂‖ := le_abs_self _
      _ ≤ ‖γ₂ - γ₁‖ := ContinuousMap.norm_coe_le_norm (γ₂ - γ₁) t₂
      _ = ‖γ₁ - γ₂‖ := norm_sub_rev γ₂ γ₁

/-- `ContinuousMap.infVal` is `1`-Lipschitz with respect to the uniform metric on `C(T, ℝ)`. -/
theorem lipschitzWith_one_infVal : LipschitzWith 1 (ContinuousMap.infVal (T := T)) := by
  refine LipschitzWith.of_dist_le_mul fun γ₁ γ₂ ↦ ?_
  have h := lipschitzWith_one_supVal.dist_le_mul (-γ₁) (-γ₂)
  rw [supVal_neg, supVal_neg, dist_neg_neg, dist_neg_neg] at h
  exact h

/-- `ContinuousMap.oscVal` is `2`-Lipschitz with respect to the uniform metric on `C(T, ℝ)`. -/
theorem lipschitzWith_two_oscVal : LipschitzWith 2 (ContinuousMap.oscVal (T := T)) := by
  refine LipschitzWith.of_dist_le_mul fun γ₁ γ₂ ↦ ?_
  have hsup := lipschitzWith_one_supVal.dist_le_mul γ₁ γ₂
  have hinf := lipschitzWith_one_infVal.dist_le_mul γ₁ γ₂
  rw [NNReal.coe_one, one_mul, Real.dist_eq] at hsup hinf
  rw [NNReal.coe_ofNat, Real.dist_eq, oscVal_def, oscVal_def]
  calc |γ₁.supVal - γ₁.infVal - (γ₂.supVal - γ₂.infVal)|
      = |(γ₁.supVal - γ₂.supVal) - (γ₁.infVal - γ₂.infVal)| := by ring_nf
    _ ≤ |γ₁.supVal - γ₂.supVal| + |γ₁.infVal - γ₂.infVal| := abs_sub _ _
    _ ≤ dist γ₁ γ₂ + dist γ₁ γ₂ := add_le_add hsup hinf
    _ = 2 * dist γ₁ γ₂ := (two_mul _).symm

/-- `ContinuousMap.supVal` is continuous on `C(T, ℝ)`. -/
@[continuity, fun_prop]
theorem continuous_supVal : Continuous (ContinuousMap.supVal (T := T)) :=
  lipschitzWith_one_supVal.continuous

/-- `ContinuousMap.infVal` is continuous on `C(T, ℝ)`. -/
@[continuity, fun_prop]
theorem continuous_infVal : Continuous (ContinuousMap.infVal (T := T)) :=
  lipschitzWith_one_infVal.continuous

/-- `ContinuousMap.oscVal` is continuous on `C(T, ℝ)`. -/
@[continuity, fun_prop]
theorem continuous_oscVal : Continuous (ContinuousMap.oscVal (T := T)) :=
  lipschitzWith_two_oscVal.continuous

/-- `ContinuousMap.supVal` is Borel measurable on `C(T, ℝ)`. -/
@[fun_prop]
theorem measurable_supVal : Measurable (ContinuousMap.supVal (T := T)) :=
  continuous_supVal.measurable

/-- `ContinuousMap.infVal` is Borel measurable on `C(T, ℝ)`. -/
@[fun_prop]
theorem measurable_infVal : Measurable (ContinuousMap.infVal (T := T)) :=
  continuous_infVal.measurable

/-- `ContinuousMap.oscVal` is Borel measurable on `C(T, ℝ)`. -/
@[fun_prop]
theorem measurable_oscVal : Measurable (ContinuousMap.oscVal (T := T)) :=
  continuous_oscVal.measurable

end ExtremaCompactNonempty

section UnitIntervalFunctionals

/-- Time-integral functional `∫ t : unitInterval, γ t` on `C(unitInterval, ℝ)`. -/
noncomputable def unitIntegral (γ : C(unitInterval, ℝ)) : ℝ := ∫ t : unitInterval, γ t

/-- Lévy's positive occupation-time functional `∫ t : unitInterval, 𝟙_{(0, ∞)}(γ t)` on
`C(unitInterval, ℝ)`. -/
noncomputable def posOccupation (γ : C(unitInterval, ℝ)) : ℝ :=
  ∫ t : unitInterval, Set.indicator (Set.Ioi (0 : ℝ)) 1 (γ t)

/-- Definitional expansion of `ContinuousMap.unitIntegral`. -/
theorem unitIntegral_def (γ : C(unitInterval, ℝ)) :
    γ.unitIntegral = ∫ t : unitInterval, γ t := by rfl

/-- Definitional expansion of `ContinuousMap.posOccupation`. -/
theorem posOccupation_def (γ : C(unitInterval, ℝ)) :
    γ.posOccupation = ∫ t : unitInterval, Set.indicator (Set.Ioi (0 : ℝ)) 1 (γ t) := by rfl

/-- The time integral of the zero path on `unitInterval` is `0`. -/
@[simp, grind =]
theorem unitIntegral_zero : (0 : C(unitInterval, ℝ)).unitIntegral = 0 := by
  simp [unitIntegral]

/-- The time integral of the constant path `ContinuousMap.const unitInterval c` is `c`. -/
@[simp, grind =]
theorem unitIntegral_const (c : ℝ) : (ContinuousMap.const unitInterval c).unitIntegral = c := by
  simp [unitIntegral]

/-- Additivity of `ContinuousMap.unitIntegral`. -/
theorem unitIntegral_add (γ₁ γ₂ : C(unitInterval, ℝ)) :
    (γ₁ + γ₂).unitIntegral = γ₁.unitIntegral + γ₂.unitIntegral :=
  integral_add (γ₁.continuous.integrable_of_hasCompactSupport (.of_compactSpace _))
    (γ₂.continuous.integrable_of_hasCompactSupport (.of_compactSpace _))

/-- Scalar linearity of `ContinuousMap.unitIntegral`. -/
theorem unitIntegral_smul (c : ℝ) (γ : C(unitInterval, ℝ)) :
    (c • γ).unitIntegral = c * γ.unitIntegral :=
  integral_const_mul c _

/-- `ContinuousMap.unitIntegral` is `1`-Lipschitz on `C(unitInterval, ℝ)`. -/
theorem lipschitzWith_one_unitIntegral : LipschitzWith 1 ContinuousMap.unitIntegral := by
  refine LipschitzWith.of_dist_le_mul fun γ₁ γ₂ ↦ ?_
  rw [NNReal.coe_one, one_mul, Real.dist_eq, dist_eq_norm, unitIntegral_def, unitIntegral_def,
    ← integral_sub (γ₁.continuous.integrable_of_hasCompactSupport (.of_compactSpace _))
      (γ₂.continuous.integrable_of_hasCompactSupport (.of_compactSpace _)),
    ← Real.norm_eq_abs]
  calc ‖∫ t : unitInterval, (γ₁ t - γ₂ t)‖
      ≤ ∫ t : unitInterval, ‖(γ₁ - γ₂) t‖ := norm_integral_le_integral_norm _
    _ ≤ ∫ _ : unitInterval, ‖γ₁ - γ₂‖ :=
        integral_mono
          ((γ₁ - γ₂).continuous.norm.integrable_of_hasCompactSupport (.of_compactSpace _))
          (integrable_const _) fun t ↦ ContinuousMap.norm_coe_le_norm (γ₁ - γ₂) t
    _ = ‖γ₁ - γ₂‖ := by simp

/-- `ContinuousMap.unitIntegral` bundled as a continuous linear functional
`C(unitInterval, ℝ) →L[ℝ] ℝ`. -/
noncomputable def unitIntegralCLM : C(unitInterval, ℝ) →L[ℝ] ℝ :=
  LinearMap.mkContinuous
    { toFun := unitIntegral
      map_add' := unitIntegral_add
      map_smul' := fun c γ ↦ by simp [unitIntegral_smul] }
    1 (fun γ ↦ by
      change ‖γ.unitIntegral‖ ≤ 1 * ‖γ‖
      simpa only [NNReal.coe_one, dist_zero_right, unitIntegral_zero] using
        lipschitzWith_one_unitIntegral.dist_le_mul γ 0)

/-- Definitional expansion of `ContinuousMap.unitIntegralCLM`. -/
theorem unitIntegralCLM_def :
    unitIntegralCLM = LinearMap.mkContinuous
      { toFun := unitIntegral
        map_add' := unitIntegral_add
        map_smul' := fun c γ ↦ by simp [unitIntegral_smul] }
      1 (fun γ ↦ by
        change ‖γ.unitIntegral‖ ≤ 1 * ‖γ‖
        simpa only [NNReal.coe_one, dist_zero_right, unitIntegral_zero] using
          lipschitzWith_one_unitIntegral.dist_le_mul γ 0) := by rfl

/-- Applying `ContinuousMap.unitIntegralCLM` evaluates `ContinuousMap.unitIntegral`. -/
@[simp, grind =]
theorem unitIntegralCLM_apply (γ : C(unitInterval, ℝ)) :
    unitIntegralCLM γ = γ.unitIntegral := by rfl

/-- `ContinuousMap.unitIntegral` is continuous on `C(unitInterval, ℝ)`. -/
@[continuity, fun_prop]
theorem continuous_unitIntegral : Continuous ContinuousMap.unitIntegral :=
  lipschitzWith_one_unitIntegral.continuous

/-- `ContinuousMap.unitIntegral` is Borel measurable on `C(unitInterval, ℝ)`. -/
@[fun_prop]
theorem measurable_unitIntegral : Measurable ContinuousMap.unitIntegral :=
  continuous_unitIntegral.measurable

/-- `γ.posOccupation` equals the Lebesgue measure of `{t ∈ [0, 1] | 0 < γ t}`. -/
theorem posOccupation_eq_measureReal (γ : C(unitInterval, ℝ)) :
    γ.posOccupation = (volume : Measure unitInterval).real {t : unitInterval | 0 < γ t} := by
  let S : Set unitInterval := {t : unitInterval | 0 < γ t}
  have hS : MeasurableSet S := (isOpen_Ioi.preimage γ.continuous).measurableSet
  have hind : (fun t : unitInterval ↦ Set.indicator (Set.Ioi (0 : ℝ)) (1 : ℝ → ℝ) (γ t)) =
      S.indicator (1 : unitInterval → ℝ) := by
    ext t; by_cases ht : 0 < γ t <;> simp [S, ht]
  rw [posOccupation_def, hind, integral_indicator_one hS]

/-- The positive occupation time of the zero path on `unitInterval` vanishes. -/
@[simp, grind =]
theorem posOccupation_zero : (0 : C(unitInterval, ℝ)).posOccupation = 0 := by
  simp [posOccupation]

/-- `posOccupation` is Borel measurable on `C(unitInterval, ℝ)`. -/
@[fun_prop]
theorem measurable_posOccupation : Measurable ContinuousMap.posOccupation := by
  have hjoint : Measurable (fun p : C(unitInterval, ℝ) × unitInterval ↦
      Set.indicator (Set.Ioi (0 : ℝ)) (1 : ℝ → ℝ) (p.1 p.2)) :=
    (measurable_const.indicator measurableSet_Ioi).comp continuous_eval.measurable
  exact hjoint.stronglyMeasurable.integral_prod_right'.measurable

/-- `γ.posOccupation` is nonnegative for every path `γ`. -/
theorem posOccupation_nonneg (γ : C(unitInterval, ℝ)) : 0 ≤ γ.posOccupation := by
  rw [posOccupation_eq_measureReal]
  exact measureReal_nonneg

/-- `γ.posOccupation` is at most `1` for every path `γ`. -/
theorem posOccupation_le_one (γ : C(unitInterval, ℝ)) : γ.posOccupation ≤ 1 := by
  rw [posOccupation_eq_measureReal]
  exact measureReal_le_one

/-- Every strictly positive constant path has positive occupation time `1`. -/
theorem posOccupation_const_of_pos {c : ℝ} (hc : 0 < c) :
    (ContinuousMap.const unitInterval c).posOccupation = 1 := by
  rw [posOccupation_eq_measureReal]
  have huniv : {t : unitInterval | 0 < (ContinuousMap.const unitInterval c) t} = Set.univ := by
    ext t; simp [hc]
  rw [huniv, probReal_univ]

/-- `ContinuousMap.posOccupation` is not continuous at the identically zero path `0`. -/
theorem not_continuousAt_posOccupation_zero : ¬ ContinuousAt ContinuousMap.posOccupation 0 := by
  intro hcont
  let u : ℕ → C(unitInterval, ℝ) := fun n ↦ ContinuousMap.const unitInterval (1 / (n + 1 : ℝ))
  have hu : Tendsto u atTop (𝓝 0) := by
    rw [tendsto_iff_norm_sub_tendsto_zero]
    refine tendsto_one_div_add_atTop_nhds_zero_nat.congr fun n ↦ ?_
    have hpos : (0 : ℝ) ≤ 1 / (n + 1 : ℝ) := by positivity
    rw [sub_zero, ← max_supVal_neg_infVal_eq_norm, supVal_const, infVal_const, max_eq_left]
    linarith
  have hlim0 : Tendsto (ContinuousMap.posOccupation ∘ u) atTop (𝓝 0) := by
    simpa only [posOccupation_zero] using hcont.tendsto.comp hu
  have hlim1 : Tendsto (ContinuousMap.posOccupation ∘ u) atTop (𝓝 1) :=
    tendsto_const_nhds.congr fun n ↦ (posOccupation_const_of_pos (by positivity)).symm
  exact zero_ne_one (tendsto_nhds_unique hlim0 hlim1)

/-- `ContinuousMap.posOccupation` is not globally continuous on `C(unitInterval, ℝ)`. -/
theorem not_continuous_posOccupation : ¬ Continuous ContinuousMap.posOccupation :=
  fun h ↦ not_continuousAt_posOccupation_zero h.continuousAt

/-- If `{t ∈ [0, 1] | γ t = 0}` has Lebesgue measure `0`, then `posOccupation` is continuous at
`γ`. -/
theorem continuousAt_posOccupation_of_volume_zero {γ : C(unitInterval, ℝ)}
    (h0 : (volume : Measure unitInterval) {t : unitInterval | γ t = 0} = 0) :
    ContinuousAt ContinuousMap.posOccupation γ := by
  rw [ContinuousAt, tendsto_nhds_iff_seq_tendsto]
  intro u hu
  have hae : ∀ᵐ t ∂(volume : Measure unitInterval), γ t ≠ 0 :=
    ae_iff.mpr (by simpa only [not_ne_iff] using h0)
  let g : ℝ → ℝ := Set.indicator (Set.Ioi (0 : ℝ)) 1
  have hg : Measurable g := measurable_const.indicator measurableSet_Ioi
  refine tendsto_integral_of_dominated_convergence (fun _ : unitInterval ↦ (1 : ℝ))
    (fun n ↦ (hg.comp (u n).continuous.measurable).aestronglyMeasurable) (integrable_const 1)
    (fun n ↦ .of_forall fun t ↦ ?_) (hae.mono fun t ht ↦ ?_)
  · by_cases h : 0 < u n t <;> simp [h]
  · have hut : Tendsto (fun n ↦ u n t) atTop (𝓝 (γ t)) :=
      ((continuous_eval_const t).tendsto γ).comp hu
    rcases ht.lt_or_gt with hlt | hgt
    · refine (tendsto_const_nhds (x := g (γ t))).congr' ?_
      filter_upwards [hut.eventually (Iio_mem_nhds hlt)] with n hn
      simp [g, not_lt.mpr hlt.le, not_lt.mpr hn.le]
    · refine (tendsto_const_nhds (x := g (γ t))).congr' ?_
      filter_upwards [hut.eventually (Ioi_mem_nhds hgt)] with n hn
      simp [g, hgt, hn]

end UnitIntervalFunctionals

end ContinuousMap

/-! ### Gaussian trapezoidal area limit helper -/

namespace ProbabilityTheory

/-- Exact sum of half-integer shifted squares:
`∑_{j < n} (n - j - 1 / 2) ^ 2 = n * (4 * n ^ 2 - 1) / 12`. -/
theorem sum_range_sub_half_sq (n : ℕ) :
    ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) ^ 2 =
      (n : ℝ) * (4 * (n : ℝ) ^ 2 - 1) / 12 := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [Finset.sum_range_succ']
    have hshift : ∑ k ∈ Finset.range n, ((↑(n + 1) : ℝ) - ↑(k + 1) - 1 / 2) ^ 2 =
        ∑ k ∈ Finset.range n, ((n : ℝ) - (k : ℝ) - 1 / 2) ^ 2 := by
      refine Finset.sum_congr rfl fun k _ ↦ ?_
      push_cast; ring
    rw [hshift, ih]
    push_cast; ring

/-- The trapezoidal area variance `(v / n^3) * ∑_{j < n} (n - j - 1/2)^2` converges to `v / 3` as
`n → ∞`. -/
theorem tendsto_trapezoidal_variance (v : ℝ) :
    Tendsto (fun n : ℕ ↦ v / (n : ℝ) ^ 3 * ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) ^ 2)
      atTop (𝓝 (v / 3)) := by
  have hlim : Tendsto (fun n : ℕ ↦ v / 3 - v / 12 * ((n : ℝ)⁻¹ ^ 2)) atTop (𝓝 (v / 3)) := by
    have h0 : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ ^ 2) atTop (𝓝 0) := by
      simpa using
        (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))).pow 2
    simpa using tendsto_const_nhds.sub (h0.const_mul (v / 12))
  refine hlim.congr' ?_
  filter_upwards [Filter.Ici_mem_atTop 1] with n hn
  have hn0 : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.one_le_iff_ne_zero.mp hn)
  rw [sum_range_sub_half_sq n]
  field_simp
  ring

private lemma hasLaw_sum_range_mul_infinitePi_gaussianReal (c : ℕ → ℝ) (n : ℕ) :
    HasLaw (fun ω : ℕ → ℝ ↦ ∑ j ∈ Finset.range n, c j * ω j)
      (gaussianReal 0 (∑ j ∈ Finset.range n, NNReal.mk (c j ^ 2) (sq_nonneg _)))
      (Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1) := by
  let P₀ : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
  let f (j : ℕ) (ω : ℕ → ℝ) : ℝ := c j * ω j
  have hf_meas (j : ℕ) : Measurable (f j) := measurable_const.mul (measurable_pi_apply j)
  have hindep : iIndepFun f P₀ :=
    (TauCeti.Probability.iIndepFun_eval_infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)).comp
      (fun j x ↦ c j * x) (fun _ ↦ by fun_prop)
  have hlaw_coord (j : ℕ) :
      HasLaw (f j) (gaussianReal 0 (NNReal.mk (c j ^ 2) (sq_nonneg _))) P₀ := by
    have heval : HasLaw (fun ω : ℕ → ℝ ↦ ω j) (gaussianReal 0 1) P₀ :=
      ⟨(measurable_pi_apply j).aemeasurable,
        (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ gaussianReal 0 1) j).map_eq⟩
    simpa only [mul_zero, mul_one] using gaussianReal_const_mul heval (c j)
  induction n with
  | zero =>
    refine ⟨aemeasurable_const, ?_⟩
    simp
  | succ k ih =>
    have hsum_meas : AEMeasurable (fun ω : ℕ → ℝ ↦ ∑ j ∈ Finset.range (k + 1), f j ω) P₀ :=
      (Finset.measurable_sum _ fun j _ ↦ hf_meas j).aemeasurable
    refine ⟨hsum_meas, ?_⟩
    have hfun : (fun ω : ℕ → ℝ ↦ ∑ j ∈ Finset.range (k + 1), c j * ω j) =
        (fun ω ↦ ∑ j ∈ Finset.range k, c j * ω j) + f k := by
      ext ω; simp [f, Finset.sum_range_succ]
    have hind_step : IndepFun (fun ω ↦ ∑ j ∈ Finset.range k, c j * ω j) (f k) P₀ := by
      have h := hindep.indepFun_sum_range_succ hf_meas k
      have hsum_eq : (∑ j ∈ Finset.range k, f j) = fun ω ↦ ∑ j ∈ Finset.range k, c j * ω j := by
        ext ω; simp [f]
      rwa [hsum_eq] at h
    change P₀.map (fun ω ↦ ∑ j ∈ Finset.range (k + 1), c j * ω j) = _
    rw [hfun, gaussianReal_add_gaussianReal_of_indepFun hind_step ih (hlaw_coord k), zero_add,
      Finset.sum_range_succ]

/-- For every `v : ℝ≥0` and `1 ≤ n`, the scaled Gaussian trapezoidal sum on
`Measure.infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)` has exact centered Gaussian law of variance
`v * (4 * n^2 - 1) / (12 * n^2)`. -/
theorem hasLaw_gaussian_trapezoidal_sum (v : ℝ≥0) {n : ℕ} (hn : 1 ≤ n) :
    HasLaw
      (fun ω : ℕ → ℝ ↦ (√(n : ℝ))⁻¹ * ((n : ℝ)⁻¹ *
        ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) * (√(v : ℝ) * ω j)))
      (gaussianReal 0 (NNReal.mk ((v : ℝ) * (4 * (n : ℝ) ^ 2 - 1) / (12 * (n : ℝ) ^ 2))
        (div_nonneg (mul_nonneg v.coe_nonneg (by
          have hn1 : (1 : ℝ) ≤ n := Nat.one_le_cast.mpr hn
          nlinarith)) (by positivity))))
      (Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1) := by
  let c (j : ℕ) : ℝ := (√(n : ℝ))⁻¹ * ((n : ℝ)⁻¹ * (((n : ℝ) - (j : ℝ) - 1 / 2) * √(v : ℝ)))
  have hlin : (fun ω : ℕ → ℝ ↦ (√(n : ℝ))⁻¹ * ((n : ℝ)⁻¹ *
      ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) * (√(v : ℝ) * ω j))) =
      fun ω ↦ ∑ j ∈ Finset.range n, c j * ω j := by
    ext ω
    simp only [Finset.mul_sum, c]
    refine Finset.sum_congr rfl fun j _ ↦ by ring
  rw [hlin]
  have hlaw := hasLaw_sum_range_mul_infinitePi_gaussianReal c n
  suffices hvar : (∑ j ∈ Finset.range n, NNReal.mk (c j ^ 2) (sq_nonneg _)) =
      NNReal.mk ((v : ℝ) * (4 * (n : ℝ) ^ 2 - 1) / (12 * (n : ℝ) ^ 2))
        (div_nonneg (mul_nonneg v.coe_nonneg (by
          have hn1 : (1 : ℝ) ≤ n := Nat.one_le_cast.mpr hn
          nlinarith)) (by positivity)) by
    rwa [hvar] at hlaw
  ext
  push_cast
  have hn0 : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.one_le_iff_ne_zero.mp hn)
  have hsum : ∑ j ∈ Finset.range n, c j ^ 2 =
      (v : ℝ) / (n : ℝ) ^ 3 * ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) ^ 2 := by
    rw [Finset.mul_sum]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    dsimp only [c]
    rw [mul_pow, mul_pow, mul_pow, inv_pow, inv_pow, Real.sq_sqrt (Nat.cast_nonneg n),
      Real.sq_sqrt v.coe_nonneg]
    ring
  rw [hsum, sum_range_sub_half_sq n]
  field_simp

/-- Weak convergence of the laws of the scaled Gaussian trapezoidal sums on
`Measure.infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)` to `gaussianReal 0 (v / 3)` as `n → ∞`. -/
theorem tendsto_gaussian_trapezoidal_sum (v : ℝ≥0) :
    let P₀ : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
    let A : ℕ → (ℕ → ℝ) → ℝ := fun n ω ↦ (√(n : ℝ))⁻¹ * ((n : ℝ)⁻¹ *
      ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) * (√(v : ℝ) * ω j))
    Tendsto (fun n : ℕ ↦ (P₀.map (A n)).toProbabilityMeasure)
      atTop (𝓝 (gaussianReal 0 (v / 3)).toProbabilityMeasure) := by
  intro P₀ A
  refine ProbabilityMeasure.tendsto_iff_tendsto_charFun.mpr fun t ↦ ?_
  have hlim : Tendsto
      (fun n : ℕ ↦ Complex.exp (-(((v : ℝ) / (n : ℝ) ^ 3 *
        ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) ^ 2 : ℝ) * (t : ℂ) ^ 2 / 2)))
      atTop (𝓝 (charFun (gaussianReal 0 (v / 3)) t)) := by
    rw [charFun_gaussianReal]
    simp only [Complex.ofReal_zero, mul_zero, zero_mul, zero_sub, NNReal.coe_div,
      NNReal.coe_ofNat, Complex.ofReal_div, Complex.ofReal_ofNat]
    have hv_tend :=
      (Complex.continuous_ofReal.tendsto _).comp (tendsto_trapezoidal_variance (v : ℝ))
    simpa only [Function.comp_def, Complex.ofReal_div, Complex.ofReal_ofNat] using
      Complex.continuous_exp.continuousAt.tendsto.comp
        (((hv_tend.mul_const ((t : ℂ) ^ 2)).div_const 2).neg)
  refine hlim.congr' ?_
  filter_upwards [Filter.Ici_mem_atTop 1] with n (hn : 1 ≤ n)
  have hlaw := (hasLaw_gaussian_trapezoidal_sum v hn).map_eq
  change Complex.exp _ = charFun (P₀.map (A n)) t
  rw [hlaw, charFun_gaussianReal]
  have hn0 : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.one_le_iff_ne_zero.mp hn)
  have hvar_eq : (v : ℝ) / (n : ℝ) ^ 3 *
      ∑ j ∈ Finset.range n, ((n : ℝ) - (j : ℝ) - 1 / 2) ^ 2 =
      (v : ℝ) * (4 * (n : ℝ) ^ 2 - 1) / (12 * (n : ℝ) ^ 2) := by
    rw [sum_range_sub_half_sq n]
    field_simp
  simp only [hvar_eq, NNReal.coe_mk, Complex.ofReal_zero, mul_zero, zero_mul, zero_sub]

end ProbabilityTheory

/-! ### Tonelli zero-set nullity, a.e. continuity, and Rubin bridge for positive occupation -/

namespace MeasureTheory

/-- **Tonelli zero-set theorem on `C(unitInterval, ℝ)`.**
For any `SFinite` measure `W` on `C(unitInterval, ℝ)`, if `W {γ | γ t = 0} = 0` for every
`t ∈ (0, 1]`, then `{t ∈ [0, 1] | γ t = 0}` has Lebesgue measure `0` for `W`-almost every `γ`. -/
theorem ae_volume_zero_set_eq_zero_of_eval_null {W : Measure C(unitInterval, ℝ)} [SFinite W]
    (hnull : ∀ t : unitInterval, 0 < (t : ℝ) → W {γ : C(unitInterval, ℝ) | γ t = 0} = 0) :
    ∀ᵐ γ ∂W, (volume : Measure unitInterval) {t : unitInterval | γ t = 0} = 0 := by
  let Z : Set (C(unitInterval, ℝ) × unitInterval) := {p | p.1 p.2 = 0}
  have hZ : MeasurableSet Z :=
    continuous_eval.measurable (measurableSet_singleton (0 : ℝ))
  let φ : C(unitInterval, ℝ) × unitInterval → ℝ≥0∞ := Z.indicator 1
  have hφ : Measurable φ := measurable_const.indicator hZ
  have hsec_γ (γ : C(unitInterval, ℝ)) :
      (∫⁻ t : unitInterval, φ (γ, t)) =
        (volume : Measure unitInterval) {t : unitInterval | γ t = 0} := by
    have hpre (t : unitInterval) : φ (γ, t) = {t : unitInterval | γ t = 0}.indicator 1 t := by
      by_cases h : γ t = 0 <;> simp [φ, Z, h]
    have hmeas_γ : MeasurableSet {t : unitInterval | γ t = 0} :=
      γ.continuous.measurable (measurableSet_singleton 0)
    rw [lintegral_congr hpre, lintegral_indicator_one hmeas_γ]
  have hsec_t (t : unitInterval) :
      (∫⁻ γ : C(unitInterval, ℝ), φ (γ, t) ∂W) = W {γ | γ t = 0} := by
    have hpre (γ : C(unitInterval, ℝ)) :
        φ (γ, t) = {γ : C(unitInterval, ℝ) | γ t = 0}.indicator 1 γ := by
      by_cases h : γ t = 0 <;> simp [φ, Z, h]
    have hmeas_t : MeasurableSet {γ : C(unitInterval, ℝ) | γ t = 0} :=
      (ContinuousMap.measurable_eval t) (measurableSet_singleton 0)
    rw [lintegral_congr hpre, lintegral_indicator_one hmeas_t]
  have htonelli : ∫⁻ γ, (volume : Measure unitInterval) {t | γ t = 0} ∂W =
      ∫⁻ t : unitInterval, W {γ | γ t = 0} := by
    simp_rw [← hsec_γ, ← hsec_t]
    rw [← lintegral_prod φ hφ.aemeasurable, lintegral_prod_symm φ hφ.aemeasurable]
  have hrhs : (∫⁻ t : unitInterval, W {γ | γ t = 0}) = 0 := by
    have hae_pos : ∀ᵐ t : unitInterval ∂volume, 0 < (t : ℝ) := by
      have hne0 : ∀ᵐ t : unitInterval ∂volume, t ≠ 0 := by
        rw [ae_iff]; simp
      exact hne0.mono fun t ht ↦ lt_of_le_of_ne t.2.1 (Subtype.coe_ne_coe.mpr ht).symm
    exact lintegral_eq_zero_of_ae_eq_zero (hae_pos.mono fun t ht ↦ hnull t ht)
  have hlhs : ∫⁻ γ, (volume : Measure unitInterval) {t | γ t = 0} ∂W = 0 :=
    htonelli.trans hrhs
  have hmeas_vol : Measurable (fun γ : C(unitInterval, ℝ) ↦
      (volume : Measure unitInterval) {t | γ t = 0}) := by
    simp_rw [← hsec_γ]
    exact hφ.lintegral_prod_right'
  exact (lintegral_eq_zero_iff hmeas_vol).mp hlhs

/-- **Tonelli almost-everywhere continuity of `ContinuousMap.posOccupation`.**
For any `SFinite` measure `W` on `C(unitInterval, ℝ)` assigning zero mass to `{γ | γ t = 0}` for
all `t ∈ (0, 1]`, `ContinuousMap.posOccupation` is continuous `W`-almost everywhere. -/
theorem ae_continuousAt_posOccupation_of_eval_null {W : Measure C(unitInterval, ℝ)} [SFinite W]
    (hnull : ∀ t : unitInterval, 0 < (t : ℝ) → W {γ : C(unitInterval, ℝ) | γ t = 0} = 0) :
    ∀ᵐ γ ∂W, ContinuousAt ContinuousMap.posOccupation γ :=
  (ae_volume_zero_set_eq_zero_of_eval_null hnull).mono fun _ h0 ↦
    ContinuousMap.continuousAt_posOccupation_of_volume_zero h0

end MeasureTheory

namespace ProbabilityTheory

/-- Specialization of Tonelli's zero-set and almost-sure continuity theorems to path measures `W`
whose one-dimensional marginals at `t ∈ [0, 1]` are `gaussianReal 0 (v * t)` with `0 < v`. -/
theorem ae_continuousAt_posOccupation_of_map_eval_gaussianReal
    {W : Measure C(unitInterval, ℝ)} [SFinite W] {v : ℝ≥0} (hv : 0 < v)
    (hlaw : ∀ t : unitInterval, W.map (fun γ ↦ γ t) =
      gaussianReal 0 (v * NNReal.mk t.1 t.2.1)) :
    (∀ᵐ γ ∂W, (volume : Measure unitInterval) {t : unitInterval | γ t = 0} = 0) ∧
      (∀ᵐ γ ∂W, ContinuousAt ContinuousMap.posOccupation γ) := by
  have hnull (t : unitInterval) (ht : 0 < (t : ℝ)) :
      W {γ : C(unitInterval, ℝ) | γ t = 0} = 0 := by
    have hpre : {γ : C(unitInterval, ℝ) | γ t = 0} = (fun γ ↦ γ t) ⁻¹' {(0 : ℝ)} := rfl
    rw [hpre, ← Measure.map_apply (ContinuousMap.measurable_eval t) (measurableSet_singleton 0),
      hlaw t]
    have ht_nn : NNReal.mk t.1 t.2.1 ≠ 0 := fun h ↦ ht.ne' (congrArg NNReal.toReal h)
    have hvt : v * NNReal.mk t.1 t.2.1 ≠ 0 := mul_ne_zero hv.ne' ht_nn
    have : NullSingletonClass (gaussianReal 0 (v * NNReal.mk t.1 t.2.1)) :=
      nullSingletonClass_gaussianReal hvt
    exact measure_singleton (0 : ℝ)
  exact ⟨ae_volume_zero_set_eq_zero_of_eval_null hnull,
    ae_continuousAt_posOccupation_of_eval_null hnull⟩

/-- **Rubin weak convergence bridge for `ContinuousMap.posOccupation`.**
If `Ps : ℕ → ProbabilityMeasure C(unitInterval, ℝ)` converges weakly to `W` and
`ContinuousMap.posOccupation` is continuous `W`-almost everywhere, then the pushforwards
`(Ps n).map ContinuousMap.posOccupation` converge weakly to `W.map ContinuousMap.posOccupation`. -/
theorem tendsto_map_posOccupation_of_tendsto
    {Ps : ℕ → ProbabilityMeasure C(unitInterval, ℝ)} {W : ProbabilityMeasure C(unitInterval, ℝ)}
    (hcont : ∀ᵐ γ ∂(W : Measure C(unitInterval, ℝ)), ContinuousAt ContinuousMap.posOccupation γ)
    (hlim : Tendsto Ps atTop (𝓝 W)) :
    Tendsto (fun n ↦ (Ps n).map ContinuousMap.posOccupation)
      atTop (𝓝 (W.map ContinuousMap.posOccupation)) :=
  ProbabilityMeasure.tendsto_map_of_tendsto_of_measurable_of_ae_continuousAt
    hlim ContinuousMap.measurable_posOccupation hcont

end ProbabilityTheory
