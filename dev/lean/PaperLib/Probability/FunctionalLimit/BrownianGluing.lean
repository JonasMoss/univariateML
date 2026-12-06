module

public import PaperLib.Probability.FunctionalLimit.BrokenLine
public import Mathlib.Probability.BrownianMotion.Basic
public import Mathlib.Probability.ProductMeasure

import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
import TauCeti.Probability.Independence.InfinitePi

/-!
# Wiener Measures, Countable Path Gluing into Brownian Motion, and Unit-Interval Restriction

This module characterizes centered Wiener Borel probability measures on `C(unitInterval, ℝ)`,
constructs standard real Brownian motion on `[0, ∞)` by pathwise gluing of a countable product of
unit-interval Wiener copies, and proves that restricting any pathwise-continuous pre-Brownian
motion to `[0, 1]` induces standard Wiener measure:

1. **Wiener measures on `C(unitInterval, ℝ)` (`ProbabilityTheory.IsWienerMeasure`)**: finite-set
   marginal characterization `W.map (ContinuousMap.evalFinset J) = wienerFDD v J`, probability-law
   and finite-dimensional uniqueness, degenerate zero-variance characterization
   `W = Measure.dirac 0` with domain-authentic positive and negative witnesses on
   `C(unitInterval, ℝ)`, Gaussian evaluations, starting-at-zero `W {γ | γ 0 = 0} = 1`, Gaussian
   increments `γ t - γ s`, and independence of `γ t - γ s` from `ContinuousMap.evalFinset J`
   whenever `J ⊆ [0, s]`.
2. **Countable Wiener gluing (`ProbabilityTheory.gluedWienerProcess`)**: pathwise concatenation
   `∑ k < ⌊t⌋₊, (ω k 1 - ω k 0) + (ω ⌊t⌋₊ (t - ⌊t⌋₊) - ω ⌊t⌋₊ 0)` on `ℕ → C(unitInterval, ℝ)`,
   vanishing at `0`, integer-node partial sums, deterministic pathwise continuity on `ℝ≥0`, joint
   Gaussianity, zero expectation, covariance `v * min s t` under `Measure.infinitePi fun _ : ℕ ↦ W`,
   and deduction at `v = 1` of `IsPreBrownianReal`, `IsBrownianReal`, `HasIndepIncrements`, and
   Gaussian increment laws `gaussianReal 0 (t - s)`.
3. **Unit-interval restriction (`ProbabilityTheory.unitIntervalRestrict`)**: restricting a
   pathwise-continuous process `B : ℝ≥0 → Ω' → ℝ` to `C(unitInterval, ℝ)`, almost-everywhere
   measurability, and identification of `P'.map (unitIntervalRestrict B hcont)` as a standard Wiener
   measure whenever `IsPreBrownianReal B P'`.

## Main declarations

* `ProbabilityTheory.IsWienerMeasure`, `ProbabilityTheory.isWienerMeasure_def`,
  `ProbabilityTheory.isWienerMeasure_iff`, `ProbabilityTheory.IsWienerMeasure.isProbabilityMeasure`,
  `ProbabilityTheory.IsWienerMeasure.eq_of_isWienerMeasure`,
  `ProbabilityTheory.isWienerMeasure_zero_iff`, `ProbabilityTheory.isWienerMeasure_zero_dirac`,
  `ProbabilityTheory.not_isWienerMeasure_zero_dirac_const_one`,
  `ProbabilityTheory.not_isWienerMeasure_one_dirac_zero`.
* `ProbabilityTheory.IsWienerMeasure.hasGaussianLaw_evalFinset`,
  `ProbabilityTheory.IsWienerMeasure.map_eval`, `ProbabilityTheory.IsWienerMeasure.hasLaw_eval`,
  `ProbabilityTheory.IsWienerMeasure.integral_eval`,
  `ProbabilityTheory.IsWienerMeasure.covariance_eval`,
  `ProbabilityTheory.IsWienerMeasure.eval_zero_eq_one`,
  `ProbabilityTheory.IsWienerMeasure.ae_eval_zero`,
  `ProbabilityTheory.IsWienerMeasure.hasLaw_sub_eval`,
  `ProbabilityTheory.IsWienerMeasure.indepFun_sub_eval_evalFinset`.
* `ProbabilityTheory.gluedWienerProcess`, `ProbabilityTheory.gluedWienerProcess_def`,
  `ProbabilityTheory.gluedWienerProcess_zero`, `ProbabilityTheory.gluedWienerProcess_natCast`,
  `ProbabilityTheory.gluedWienerProcess_eq_on_Icc`,
  `ProbabilityTheory.continuous_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.isGaussianProcess_eval_infinitePi`,
  `ProbabilityTheory.IsWienerMeasure.isGaussianProcess_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.integral_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.covariance_gluedWienerProcess_of_le`,
  `ProbabilityTheory.IsWienerMeasure.isPreBrownianReal_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.isBrownianReal_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.hasIndepIncrements_gluedWienerProcess`,
  `ProbabilityTheory.IsWienerMeasure.hasLaw_sub_gluedWienerProcess`.
* `ProbabilityTheory.unitIntervalRestrict`, `ProbabilityTheory.unitIntervalRestrict_def`,
  `ProbabilityTheory.unitIntervalRestrict_apply`,
  `ProbabilityTheory.aemeasurable_unitIntervalRestrict`,
  `ProbabilityTheory.IsPreBrownianReal.aemeasurable_unitIntervalRestrict`,
  `ProbabilityTheory.IsPreBrownianReal.isWienerMeasure_map_unitIntervalRestrict`,
  `ProbabilityTheory.IsPreBrownianReal.hasLaw_unitIntervalRestrict`.
-/

public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### Characterization and properties of Wiener measures on `C(unitInterval, ℝ)` -/

section WienerMeasure

variable {v : ℝ≥0} {W W₁ W₂ : Measure C(unitInterval, ℝ)}

/-- `IsWienerMeasure v W` states that `W` is the centered Wiener Borel measure of variance
parameter `v : ℝ≥0` on `C(unitInterval, ℝ)`, meaning that its finite-dimensional marginal along
`ContinuousMap.evalFinset J` equals `wienerFDD v J` for every `J : Finset unitInterval`. -/
def IsWienerMeasure (v : ℝ≥0) (W : Measure C(unitInterval, ℝ)) : Prop :=
  ∀ J : Finset unitInterval, W.map (ContinuousMap.evalFinset J) = wienerFDD v J

/-- Definitional expansion of `ProbabilityTheory.IsWienerMeasure`. -/
theorem isWienerMeasure_def (v : ℝ≥0) (W : Measure C(unitInterval, ℝ)) :
    IsWienerMeasure v W =
      ∀ J : Finset unitInterval, W.map (ContinuousMap.evalFinset J) = wienerFDD v J := by rfl

/-- Characterization of `ProbabilityTheory.IsWienerMeasure v W` via finite-dimensional marginals
`W.map (ContinuousMap.evalFinset J) = wienerFDD v J`. -/
@[grind =]
theorem isWienerMeasure_iff :
    IsWienerMeasure v W ↔
      ∀ J : Finset unitInterval, W.map (ContinuousMap.evalFinset J) = wienerFDD v J := by rfl

/-- Finite-dimensional marginal equation for a Wiener measure `W` of variance `v`. -/
theorem IsWienerMeasure.map_evalFinset (hW : IsWienerMeasure v W) (J : Finset unitInterval) :
    W.map (ContinuousMap.evalFinset J) = wienerFDD v J :=
  hW J

/-- Under `IsWienerMeasure v W`, `ContinuousMap.evalFinset J` has law `wienerFDD v J`. -/
theorem IsWienerMeasure.hasLaw_evalFinset (hW : IsWienerMeasure v W) (J : Finset unitInterval) :
    HasLaw (ContinuousMap.evalFinset J) (wienerFDD v J) W :=
  ⟨(ContinuousMap.measurable_evalFinset J).aemeasurable, hW J⟩

/-- Every Wiener measure `W` on `C(unitInterval, ℝ)` is a probability measure. -/
theorem IsWienerMeasure.isProbabilityMeasure (hW : IsWienerMeasure v W) :
    IsProbabilityMeasure W := by
  have h0 : HasLaw (ContinuousMap.evalFinset (∅ : Finset unitInterval)) (Measure.dirac 0) W := by
    rw [← wienerFDD_empty v]
    exact hW.hasLaw_evalFinset ∅
  exact h0.isProbabilityMeasure

/-- **Uniqueness of Wiener measure**: at any variance parameter `v : ℝ≥0`, at most one Borel
measure on `C(unitInterval, ℝ)` satisfies `IsWienerMeasure v`. -/
theorem IsWienerMeasure.eq_of_isWienerMeasure (hW₁ : IsWienerMeasure v W₁)
    (hW₂ : IsWienerMeasure v W₂) : W₁ = W₂ := by
  have := hW₁.isProbabilityMeasure
  exact Measure.eq_iff_forall_finset_map_evalFinset_eq.mpr fun J ↦ (hW₁ J).trans (hW₂ J).symm

/-- Positive witness: `Measure.dirac 0` is the variance-`0` Wiener measure on
`C(unitInterval, ℝ)`. -/
theorem isWienerMeasure_zero_dirac :
    IsWienerMeasure 0 (Measure.dirac (0 : C(unitInterval, ℝ))) := fun J ↦ by
  rw [Measure.map_dirac' (ContinuousMap.measurable_evalFinset J), wienerFDD_zero]
  congr 1
  ext
  simp

/-- At `v = 0`, `IsWienerMeasure 0 W` holds if and only if `W = Measure.dirac 0`. -/
@[simp]
theorem isWienerMeasure_zero_iff : IsWienerMeasure 0 W ↔ W = Measure.dirac 0 :=
  ⟨fun hW ↦ hW.eq_of_isWienerMeasure isWienerMeasure_zero_dirac,
    fun h ↦ h ▸ isWienerMeasure_zero_dirac⟩

/-- Negative witness at `v = 0`: the Dirac mass at the constant path `1` is not a variance-`0`
Wiener measure on `C(unitInterval, ℝ)`. -/
theorem not_isWienerMeasure_zero_dirac_const_one :
    ¬ IsWienerMeasure 0 (Measure.dirac (ContinuousMap.const unitInterval 1)) := by
  rw [isWienerMeasure_zero_iff]
  intro h
  have h0 : (Measure.dirac (ContinuousMap.const unitInterval (1 : ℝ)))
      {(0 : C(unitInterval, ℝ))} = (Measure.dirac (0 : C(unitInterval, ℝ))) {0} :=
    congrArg (fun μ : Measure C(unitInterval, ℝ) ↦ μ {0}) h
  have hne : ContinuousMap.const unitInterval (1 : ℝ) ≠ 0 := fun hc ↦
    one_ne_zero (DFunLike.congr_fun hc 0)
  rw [Measure.dirac_apply' _ (measurableSet_singleton 0),
    Measure.dirac_apply_of_mem (mem_singleton 0),
    Set.indicator_of_notMem (mem_singleton_iff.not.mpr hne)] at h0
  exact zero_ne_one h0

/-- Negative witness at `v = 1`: `Measure.dirac 0` is not a standard Wiener measure on
`C(unitInterval, ℝ)`. -/
theorem not_isWienerMeasure_one_dirac_zero :
    ¬ IsWienerMeasure 1 (Measure.dirac (0 : C(unitInterval, ℝ))) := by
  intro h
  have h1 := h.map_evalFinset ({1} : Finset unitInterval)
  rw [Measure.map_dirac' (ContinuousMap.measurable_evalFinset _),
    show ContinuousMap.evalFinset ({1} : Finset unitInterval) 0 = 0 by ext; simp] at h1
  exact exists_wienerFDD_ne_dirac_and_integral_brokenLine_pos.1 h1.symm

/-- Under `IsWienerMeasure v W`, `ContinuousMap.evalFinset J` has a Gaussian law. -/
theorem IsWienerMeasure.hasGaussianLaw_evalFinset (hW : IsWienerMeasure v W)
    (J : Finset unitInterval) : HasGaussianLaw (ContinuousMap.evalFinset J) W :=
  (hW.hasLaw_evalFinset J).hasGaussianLaw

/-- Under `IsWienerMeasure v W`, point evaluation `γ ↦ γ t` pushes `W` forward to
`gaussianReal 0 (v * ⟨t.1, t.2.1⟩)`. -/
theorem IsWienerMeasure.map_eval (hW : IsWienerMeasure v W) (t : unitInterval) :
    W.map (fun γ : C(unitInterval, ℝ) ↦ γ t) = gaussianReal 0 (v * ⟨t.1, t.2.1⟩) := by
  let s : ({t} : Finset unitInterval) := ⟨t, Finset.mem_singleton_self t⟩
  have hcomp : (fun γ : C(unitInterval, ℝ) ↦ γ t) =
      (fun x : ({t} : Finset unitInterval) → ℝ ↦ x s) ∘ ContinuousMap.evalFinset {t} := by
    ext γ; simp [s]
  rw [hcomp, ← Measure.map_map (measurable_pi_apply s) (ContinuousMap.measurable_evalFinset {t}),
    hW {t}, map_eval_wienerFDD]
  rfl

/-- Under `IsWienerMeasure v W`, point evaluation `γ ↦ γ t` has law
`gaussianReal 0 (v * ⟨t.1, t.2.1⟩)`. -/
theorem IsWienerMeasure.hasLaw_eval (hW : IsWienerMeasure v W) (t : unitInterval) :
    HasLaw (fun γ : C(unitInterval, ℝ) ↦ γ t) (gaussianReal 0 (v * ⟨t.1, t.2.1⟩)) W :=
  ⟨(ContinuousMap.measurable_eval t).aemeasurable, hW.map_eval t⟩

/-- Under `IsWienerMeasure v W`, point evaluation `γ ↦ γ t` has a Gaussian law. -/
theorem IsWienerMeasure.hasGaussianLaw_eval (hW : IsWienerMeasure v W) (t : unitInterval) :
    HasGaussianLaw (fun γ : C(unitInterval, ℝ) ↦ γ t) W :=
  (hW.hasLaw_eval t).hasGaussianLaw

/-- Under `IsWienerMeasure v W`, every coordinate evaluation `γ ↦ γ t` has zero expectation. -/
theorem IsWienerMeasure.integral_eval (hW : IsWienerMeasure v W) (t : unitInterval) :
    ∫ γ, γ t ∂W = 0 := by
  rw [(hW.hasLaw_eval t).integral_eq, integral_id_gaussianReal]

/-- Under `IsWienerMeasure v W`, `cov[γ ↦ γ s, γ ↦ γ t; W] = v * min s t`. -/
theorem IsWienerMeasure.covariance_eval (hW : IsWienerMeasure v W) (s t : unitInterval) :
    cov[fun γ : C(unitInterval, ℝ) ↦ γ s, fun γ ↦ γ t; W] = (v : ℝ) * min (s : ℝ) (t : ℝ) := by
  classical
  let s' : ({s, t} : Finset unitInterval) := ⟨s, by simp⟩
  let t' : ({s, t} : Finset unitInterval) := ⟨t, by simp⟩
  have hcov := ((hW.hasLaw_evalFinset {s, t}).covariance_fun_comp
    (measurable_pi_apply s').aemeasurable (measurable_pi_apply t').aemeasurable).trans
    (covariance_eval_wienerFDD v {s, t} s' t')
  simpa [s', t'] using hcov

/-- A Wiener measure `W` assigns full measure `1` to paths starting at `0`. -/
theorem IsWienerMeasure.eval_zero_eq_one (hW : IsWienerMeasure v W) :
    W {γ : C(unitInterval, ℝ) | γ 0 = 0} = 1 := by
  have h0 : v * ⟨(0 : unitInterval).1, (0 : unitInterval).2.1⟩ = 0 := mul_zero v
  have hlaw := hW.hasLaw_eval 0
  rw [h0, gaussianReal_zero_var] at hlaw
  rw [hlaw.measure_eq (measurableSet_singleton 0)]
  exact Measure.dirac_apply_of_mem (rfl : (0 : ℝ) ∈ {x : ℝ | x = 0})

/-- Under `IsWienerMeasure v W`, `γ 0 = 0` holds `W`-almost everywhere. -/
theorem IsWienerMeasure.ae_eval_zero (hW : IsWienerMeasure v W) : ∀ᵐ γ ∂W, γ 0 = 0 := by
  have h0 : v * ⟨(0 : unitInterval).1, (0 : unitInterval).2.1⟩ = 0 := mul_zero v
  have hlaw := hW.hasLaw_eval 0
  rw [h0, gaussianReal_zero_var] at hlaw
  exact hlaw.ae_eq_of_dirac

/-- Under `IsWienerMeasure v W`, for `s ≤ t` in `unitInterval`, the increment `γ ↦ γ t - γ s` has
law `gaussianReal 0 (v * ⟨t - s, _⟩)`. -/
theorem IsWienerMeasure.hasLaw_sub_eval (hW : IsWienerMeasure v W) {s t : unitInterval}
    (hst : s ≤ t) :
    HasLaw (fun γ : C(unitInterval, ℝ) ↦ γ t - γ s)
      (gaussianReal 0
        (v * ⟨(t : ℝ) - (s : ℝ), sub_nonneg.mpr (Subtype.coe_le_coe.mpr hst)⟩)) W := by
  classical
  let s' : ({s, t} : Finset unitInterval) := ⟨s, by simp⟩
  let t' : ({s, t} : Finset unitInterval) := ⟨t, by simp⟩
  have hst_real : (s : ℝ) ≤ (t : ℝ) := Subtype.coe_le_coe.mpr hst
  have hnndist : nndist t s = (⟨(t : ℝ) - (s : ℝ), sub_nonneg.mpr hst_real⟩ : ℝ≥0) := by
    ext
    rw [coe_nndist, Subtype.dist_eq, Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hst_real)]
    rfl
  rw [← hnndist]
  exact ((measurePreserving_sub_eval_wienerFDD v {s, t} t' s').hasLaw.comp
    (hW.hasLaw_evalFinset {s, t})).congr (.of_forall fun γ ↦ by simp [s', t'])

/-- Pushforward form of `IsWienerMeasure.hasLaw_sub_eval` for `s ≤ t` in `unitInterval`. -/
theorem IsWienerMeasure.map_sub_eval (hW : IsWienerMeasure v W) {s t : unitInterval}
    (hst : s ≤ t) :
    W.map (fun γ : C(unitInterval, ℝ) ↦ γ t - γ s) =
      gaussianReal 0 (v * ⟨(t : ℝ) - (s : ℝ), sub_nonneg.mpr (Subtype.coe_le_coe.mpr hst)⟩) :=
  (hW.hasLaw_sub_eval hst).map_eq

/-- Under `IsWienerMeasure v W`, for `s ≤ t` in `unitInterval` and `J : Finset unitInterval` with
`∀ u ∈ J, u ≤ s`, the increment `γ ↦ γ t - γ s` is independent of `ContinuousMap.evalFinset J`. -/
theorem IsWienerMeasure.indepFun_sub_eval_evalFinset (hW : IsWienerMeasure v W)
    {s t : unitInterval} (hst : s ≤ t) (J : Finset unitInterval) (hJs : ∀ u ∈ J, u ≤ s) :
    IndepFun (fun γ : C(unitInterval, ℝ) ↦ γ t - γ s) (ContinuousMap.evalFinset J) W := by
  have := hW.isProbabilityMeasure
  classical
  let K : Finset unitInterval := J ∪ {s, t}
  have hsK : s ∈ K := by simp [K]
  have htK : t ∈ K := by simp [K]
  have huK (u : J) : u.1 ∈ K := Finset.mem_union_left _ u.2
  let L : (K → ℝ) →L[ℝ] (Unit → ℝ) × (J → ℝ) :=
    { toFun x := (fun _ ↦ x ⟨t, htK⟩ - x ⟨s, hsK⟩, fun u ↦ x ⟨u.1, huK u⟩)
      map_add' _ _ := Prod.ext (funext fun _ ↦ by dsimp; abel) rfl
      map_smul' _ _ := Prod.ext (funext fun _ ↦ by dsimp; ring) rfl }
  have hjoint : HasGaussianLaw
      (fun γ : C(unitInterval, ℝ) ↦
        (fun _ : Unit ↦ γ t - γ s, ContinuousMap.evalFinset J γ)) W := by
    refine ((hW.hasGaussianLaw_evalFinset K).map L).congr (.of_forall fun γ ↦ ?_)
    ext <;> simp [L]
  have hind : IndepFun (fun (γ : C(unitInterval, ℝ)) (_ : Unit) ↦ γ t - γ s)
      (ContinuousMap.evalFinset J) W := by
    refine HasGaussianLaw.indepFun_of_covariance_eval hjoint fun _ u ↦ ?_
    have hus : (u.1 : ℝ) ≤ (s : ℝ) := Subtype.coe_le_coe.mpr (hJs u.1 u.2)
    have hut : (u.1 : ℝ) ≤ (t : ℝ) := hus.trans (Subtype.coe_le_coe.mpr hst)
    have hcov_u : (fun γ : C(unitInterval, ℝ) ↦ ContinuousMap.evalFinset J γ u) =
        fun γ ↦ γ u.1 := by ext; simp
    rw [hcov_u, covariance_fun_sub_left (hW.hasGaussianLaw_eval t).memLp_two
      (hW.hasGaussianLaw_eval s).memLp_two (hW.hasGaussianLaw_eval u.1).memLp_two,
      hW.covariance_eval t u.1, hW.covariance_eval s u.1, min_eq_right hut, min_eq_right hus,
      sub_self]
  exact hind.comp (measurable_pi_apply ()) measurable_id

end WienerMeasure

/-! ### Gluing countable Wiener copies into standard Brownian motion on `[0, ∞)` -/

section GluedWienerProcess

/-- Pathwise glued process on `[0, ∞)` built from a sequence `ω : ℕ → C(unitInterval, ℝ)` by
concatenating increments `(ω k · - ω k 0)` across successive unit intervals `[k, k + 1]`. -/
noncomputable def gluedWienerProcess (t : ℝ≥0) (ω : ℕ → C(unitInterval, ℝ)) : ℝ :=
  ∑ k ∈ Finset.range ⌊(t : ℝ)⌋₊, (ω k 1 - ω k 0) +
    (ω ⌊(t : ℝ)⌋₊ ⟨(t : ℝ) - (⌊(t : ℝ)⌋₊ : ℝ),
      ⟨sub_nonneg.mpr (Nat.floor_le t.coe_nonneg),
        sub_le_iff_le_add'.mpr (Nat.lt_floor_add_one (t : ℝ)).le⟩⟩ - ω ⌊(t : ℝ)⌋₊ 0)

/-- Definitional expansion of `ProbabilityTheory.gluedWienerProcess`. -/
theorem gluedWienerProcess_def (t : ℝ≥0) (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerProcess t ω =
      ∑ k ∈ Finset.range ⌊(t : ℝ)⌋₊, (ω k 1 - ω k 0) +
        (ω ⌊(t : ℝ)⌋₊ ⟨(t : ℝ) - (⌊(t : ℝ)⌋₊ : ℝ),
          ⟨sub_nonneg.mpr (Nat.floor_le t.coe_nonneg),
            sub_le_iff_le_add'.mpr (Nat.lt_floor_add_one (t : ℝ)).le⟩⟩ -
          ω ⌊(t : ℝ)⌋₊ 0) := by rfl

/-- At `t = 0`, `ProbabilityTheory.gluedWienerProcess 0 ω` vanishes. -/
@[simp, grind =]
theorem gluedWienerProcess_zero (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerProcess 0 ω = 0 := by simp [gluedWienerProcess_def]

/-- At integer times `n : ℕ`, `gluedWienerProcess n ω` equals
`∑ k ∈ Finset.range n, (ω k 1 - ω k 0)`. -/
@[simp, grind =]
theorem gluedWienerProcess_natCast (n : ℕ) (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerProcess (n : ℝ≥0) ω = ∑ k ∈ Finset.range n, (ω k 1 - ω k 0) := by
  simp [gluedWienerProcess_def]

/-- On `[K, K + 1]` (`K : ℕ`), `gluedWienerProcess t ω` agrees with
`∑ k ∈ Finset.range K, (ω k 1 - ω k 0) + (ω K (t - K) - ω K 0)`. -/
theorem gluedWienerProcess_eq_on_Icc (K : ℕ) {t : ℝ≥0}
    (ht : t ∈ Set.Icc (K : ℝ≥0) ((K : ℝ≥0) + 1)) (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerProcess t ω =
      ∑ k ∈ Finset.range K, (ω k 1 - ω k 0) +
        (ω K ⟨(t : ℝ) - (K : ℝ),
          ⟨sub_nonneg.mpr (NNReal.coe_le_coe.mpr ht.1),
            sub_le_iff_le_add'.mpr (by exact_mod_cast ht.2)⟩⟩ - ω K 0) := by
  rcases eq_or_lt_of_le ht.2 with heq | hlt
  · have ht_nat : t = ((K + 1 : ℕ) : ℝ≥0) := by rw [heq, Nat.cast_add_one]
    have hlhs : gluedWienerProcess t ω = ∑ k ∈ Finset.range (K + 1), (ω k 1 - ω k 0) := by
      rw [ht_nat, gluedWienerProcess_natCast]
    rw [hlhs, Finset.sum_range_succ]
    refine congrArg _ (congrArg (· - ω K 0) (congrArg (ω K) (Subtype.ext ?_)))
    simp [heq]
  · have hlt_real : (t : ℝ) < (K : ℝ) + 1 := by exact_mod_cast hlt
    have hfl : ⌊(t : ℝ)⌋₊ = K :=
      (Nat.floor_eq_iff t.coe_nonneg).mpr ⟨NNReal.coe_le_coe.mpr ht.1, hlt_real⟩
    rw [gluedWienerProcess_def]
    congr 1
    · rw [hfl]
    · cases hfl; rfl

/-- Active deterministic witness: gluing identical unit-slope paths `u ↦ u` recovers `t ↦ (t : ℝ)`
across all integer nodes on `ℝ≥0`. -/
theorem gluedWienerProcess_const_coe (t : ℝ≥0) :
    gluedWienerProcess t (fun _ : ℕ ↦ ⟨fun u : unitInterval ↦ (u : ℝ), continuous_subtype_val⟩) =
      (t : ℝ) := by
  simp [gluedWienerProcess_def]

private lemma continuousOn_gluedWienerProcess_Icc (ω : ℕ → C(unitInterval, ℝ)) :
    ∀ K : ℕ, ContinuousOn (fun t : ℝ≥0 ↦ gluedWienerProcess t ω) (Set.Icc 0 (K : ℝ≥0))
  | 0 => by rw [Nat.cast_zero, Set.Icc_self]; exact continuousOn_singleton _ _
  | K + 1 => by
      rw [Nat.cast_add_one, ← Set.Icc_union_Icc_eq_Icc (zero_le : (0 : ℝ≥0) ≤ K) le_self_add]
      refine (continuousOn_gluedWienerProcess_Icc ω K).union_of_isClosed ?_
        isClosed_Icc isClosed_Icc
      let g (t : ℝ≥0) : ℝ :=
        ∑ k ∈ Finset.range K, (ω k 1 - ω k 0) +
          (ω K (Set.projIcc 0 1 zero_le_one ((t : ℝ) - (K : ℝ))) - ω K 0)
      have hg : Continuous g := by fun_prop
      refine hg.continuousOn.congr fun t ht ↦ ?_
      rw [gluedWienerProcess_eq_on_Icc K ht ω]
      refine congrArg _ (congrArg (· - ω K 0) (congrArg (ω K) (Subtype.ext ?_)))
      have ht1 : 0 ≤ (t : ℝ) - (K : ℝ) := sub_nonneg.mpr (NNReal.coe_le_coe.mpr ht.1)
      have ht2 : (t : ℝ) - (K : ℝ) ≤ 1 := sub_le_iff_le_add'.mpr (by exact_mod_cast ht.2)
      simp [Set.coe_projIcc, ht1, ht2]

/-- Every sample path `t ↦ gluedWienerProcess t ω` is continuous on `ℝ≥0`. -/
@[fun_prop]
theorem continuous_gluedWienerProcess (ω : ℕ → C(unitInterval, ℝ)) :
    Continuous (fun t : ℝ≥0 ↦ gluedWienerProcess t ω) := by
  rw [continuous_iff_continuousAt]
  intro t
  let K : ℕ := ⌊(t : ℝ)⌋₊ + 1
  have htK : t < (K : ℝ≥0) := by
    rw [← NNReal.coe_lt_coe]
    simpa [K, Nat.cast_add_one] using Nat.lt_floor_add_one (t : ℝ)
  have hmem : Set.Icc (0 : ℝ≥0) (K : ℝ≥0) ∈ 𝓝 t :=
    Filter.mem_of_superset (isOpen_Iio.mem_nhds htK) fun _ hs ↦ ⟨zero_le, hs.out.le⟩
  exact (continuousOn_gluedWienerProcess_Icc ω K).continuousAt hmem

/-- For every `t : ℝ≥0`, `gluedWienerProcess t` is Borel measurable on `ℕ → C(unitInterval, ℝ)`. -/
@[fun_prop]
theorem measurable_gluedWienerProcess (t : ℝ≥0) :
    Measurable (gluedWienerProcess t) := by
  have heval (k : ℕ) (u : unitInterval) :
      Measurable (fun ω : ℕ → C(unitInterval, ℝ) ↦ ω k u) :=
    (ContinuousMap.measurable_eval u : Measurable fun γ : C(unitInterval, ℝ) ↦ γ u).comp
      (measurable_pi_apply k)
  rw [show gluedWienerProcess t = _ from funext (gluedWienerProcess_def t)]
  exact (Finset.measurable_sum _ fun k _ ↦ (heval k 1).sub (heval k 0)).add
    ((heval _ _).sub (heval _ 0))

private noncomputable def gluedLocalTime (k : ℕ) (t : ℝ≥0) : unitInterval :=
  Set.projIcc 0 1 zero_le_one ((t : ℝ) - (k : ℝ))

private lemma gluedLocalTime_of_lt {k : ℕ} {t : ℝ≥0} (hk : k < ⌊(t : ℝ)⌋₊) :
    gluedLocalTime k t = 1 := by
  have h1 : (1 : ℝ) ≤ (t : ℝ) - (k : ℝ) := by
    have hk1 : (k : ℝ) + 1 ≤ (⌊(t : ℝ)⌋₊ : ℝ) := by exact_mod_cast Nat.succ_le_of_lt hk
    have hfl : (⌊(t : ℝ)⌋₊ : ℝ) ≤ (t : ℝ) := Nat.floor_le t.coe_nonneg
    linarith
  exact Set.projIcc_of_right_le zero_le_one h1

private lemma gluedLocalTime_floor (t : ℝ≥0) :
    gluedLocalTime ⌊(t : ℝ)⌋₊ t =
      ⟨(t : ℝ) - (⌊(t : ℝ)⌋₊ : ℝ),
        ⟨sub_nonneg.mpr (Nat.floor_le t.coe_nonneg),
          sub_le_iff_le_add'.mpr (Nat.lt_floor_add_one (t : ℝ)).le⟩⟩ := by
  ext
  have h0 : 0 ≤ (t : ℝ) - (⌊(t : ℝ)⌋₊ : ℝ) := sub_nonneg.mpr (Nat.floor_le t.coe_nonneg)
  have h1 : (t : ℝ) - (⌊(t : ℝ)⌋₊ : ℝ) ≤ 1 :=
    sub_le_iff_le_add'.mpr (Nat.lt_floor_add_one (t : ℝ)).le
  simp [gluedLocalTime, Set.coe_projIcc, h0, h1]

private lemma gluedLocalTime_of_gt {k : ℕ} {t : ℝ≥0} (hk : ⌊(t : ℝ)⌋₊ < k) :
    gluedLocalTime k t = 0 := by
  have h0 : (t : ℝ) - (k : ℝ) ≤ 0 := by
    have hk1 : (⌊(t : ℝ)⌋₊ : ℝ) + 1 ≤ (k : ℝ) := by exact_mod_cast Nat.succ_le_of_lt hk
    linarith [Nat.lt_floor_add_one (t : ℝ)]
  exact Set.projIcc_of_le_left zero_le_one h0

private lemma gluedLocalTime_mono (k : ℕ) : Monotone (gluedLocalTime k) := fun _ _ hst ↦
  Set.monotone_projIcc zero_le_one (sub_le_sub_right (NNReal.coe_le_coe.mpr hst) (k : ℝ))

private lemma gluedWienerProcess_eq_sum_localTime {N : ℕ} {t : ℝ≥0} (hN : ⌊(t : ℝ)⌋₊ < N)
    (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerProcess t ω =
      ∑ k ∈ Finset.range N, (ω k (gluedLocalTime k t) - ω k 0) := by
  rw [← Finset.sum_range_add_sum_Ico _ (Nat.succ_le_of_lt hN), Finset.sum_range_succ]
  have hlt : ∑ k ∈ Finset.range ⌊(t : ℝ)⌋₊, (ω k (gluedLocalTime k t) - ω k 0) =
      ∑ k ∈ Finset.range ⌊(t : ℝ)⌋₊, (ω k 1 - ω k 0) :=
    Finset.sum_congr rfl fun k hk ↦ by rw [gluedLocalTime_of_lt (Finset.mem_range.mp hk)]
  have hgt : ∑ k ∈ Finset.Ico (⌊(t : ℝ)⌋₊ + 1) N, (ω k (gluedLocalTime k t) - ω k 0) = 0 :=
    Finset.sum_eq_zero fun k hk ↦ by
      rw [gluedLocalTime_of_gt (Nat.lt_of_succ_le (Finset.mem_Ico.mp hk).1), sub_self]
  rw [hlt, gluedLocalTime_floor, hgt, add_zero, gluedWienerProcess_def]

private lemma sum_coe_gluedLocalTime {N : ℕ} {t : ℝ≥0} (hN : ⌊(t : ℝ)⌋₊ < N) :
    ∑ k ∈ Finset.range N, (gluedLocalTime k t : ℝ) = (t : ℝ) := by
  rw [← Finset.sum_range_add_sum_Ico _ (Nat.succ_le_of_lt hN), Finset.sum_range_succ]
  have hlt : ∑ k ∈ Finset.range ⌊(t : ℝ)⌋₊, (gluedLocalTime k t : ℝ) = (⌊(t : ℝ)⌋₊ : ℝ) := by
    rw [Finset.sum_congr rfl fun k hk ↦ congrArg Subtype.val
      (gluedLocalTime_of_lt (Finset.mem_range.mp hk))]
    simp
  have hgt : ∑ k ∈ Finset.Ico (⌊(t : ℝ)⌋₊ + 1) N, (gluedLocalTime k t : ℝ) = 0 :=
    Finset.sum_eq_zero fun k hk ↦ by
      rw [gluedLocalTime_of_gt (Nat.lt_of_succ_le (Finset.mem_Ico.mp hk).1)]
      rfl
  rw [hlt, gluedLocalTime_floor, hgt]
  simp

section InfinitePi

variable {v : ℝ≥0} {W : Measure C(unitInterval, ℝ)}

/-- Under `Measure.infinitePi fun _ : ℕ ↦ W` for any Wiener measure `W`, the joint coordinate
evaluation process `(k, u) ↦ (ω ↦ ω k u)` indexed by `ℕ × unitInterval` is a Gaussian process. -/
theorem IsWienerMeasure.isGaussianProcess_eval_infinitePi (hW : IsWienerMeasure v W) :
    IsGaussianProcess (fun (p : ℕ × unitInterval) (ω : ℕ → C(unitInterval, ℝ)) ↦ ω p.1 p.2)
      (Measure.infinitePi fun _ : ℕ ↦ W) where
  hasGaussianLaw I := by
    have := hW.isProbabilityMeasure
    classical
    let A : Finset ℕ := I.image Prod.fst
    let J : Finset unitInterval := I.image Prod.snd
    let Y (k : A) (ω : ℕ → C(unitInterval, ℝ)) : J → ℝ := ContinuousMap.evalFinset J (ω k.1)
    have hY_gauss (k : A) : HasGaussianLaw (Y k) (Measure.infinitePi fun _ : ℕ ↦ W) :=
      ((hW.hasLaw_evalFinset J).comp
        (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ W) k.1).hasLaw).hasGaussianLaw
    have hY_indep : iIndepFun Y (Measure.infinitePi fun _ : ℕ ↦ W) :=
      ((TauCeti.Probability.iIndepFun_eval_infinitePi (fun _ : ℕ ↦ W)).precomp
        Subtype.val_injective).comp (fun _ ↦ ContinuousMap.evalFinset J)
        (fun _ ↦ ContinuousMap.measurable_evalFinset J)
    let L : (A → J → ℝ) →L[ℝ] I → ℝ :=
      { toFun z p := z ⟨p.1.1, Finset.mem_image_of_mem Prod.fst p.2⟩
          ⟨p.1.2, Finset.mem_image_of_mem Prod.snd p.2⟩
        map_add' _ _ := rfl
        map_smul' _ _ := rfl }
    refine ((hY_indep.hasGaussianLaw hY_gauss).map L).congr (.of_forall fun ω ↦ ?_)
    ext p; simp [L, Y]

/-- Under `Measure.infinitePi fun _ : ℕ ↦ W` for any Wiener measure `W`, `gluedWienerProcess` is
a Gaussian process on `ℝ≥0`. -/
theorem IsWienerMeasure.isGaussianProcess_gluedWienerProcess (hW : IsWienerMeasure v W) :
    IsGaussianProcess gluedWienerProcess (Measure.infinitePi fun _ : ℕ ↦ W) := by
  classical
  refine hW.isGaussianProcess_eval_infinitePi.of_isGaussianProcess fun t ↦ ?_
  let N : ℕ := ⌊(t : ℝ)⌋₊ + 1
  let I : Finset (ℕ × unitInterval) :=
    (Finset.range N).image (fun k ↦ (k, gluedLocalTime k t)) ∪
      (Finset.range N).image (fun k ↦ (k, (0 : unitInterval)))
  have hmem_t (k : Finset.range N) : (k.1, gluedLocalTime k.1 t) ∈ I :=
    Finset.mem_union_left _ (Finset.mem_image_of_mem _ k.2)
  have hmem_0 (k : Finset.range N) : (k.1, (0 : unitInterval)) ∈ I :=
    Finset.mem_union_right _ (Finset.mem_image_of_mem _ k.2)
  let L : (I → ℝ) →L[ℝ] ℝ :=
    { toFun x := ∑ k ∈ (Finset.range N).attach,
        (x ⟨(k.1, gluedLocalTime k.1 t), hmem_t k⟩ - x ⟨(k.1, 0), hmem_0 k⟩)
      map_add' x y := by
        simp only [Pi.add_apply, ← Finset.sum_add_distrib]
        exact Finset.sum_congr rfl fun _ _ ↦ by ring
      map_smul' c x := by
        simp only [Pi.smul_apply, smul_eq_mul, RingHom.id_apply, Finset.mul_sum]
        exact Finset.sum_congr rfl fun _ _ ↦ by ring }
  refine ⟨I, L, fun ω ↦ ?_⟩
  rw [gluedWienerProcess_eq_sum_localTime (Nat.lt_succ_self _) ω,
    ← Finset.sum_attach (Finset.range N) (fun k ↦ ω k (gluedLocalTime k t) - ω k 0)]
  rfl

/-- Under `Measure.infinitePi fun _ : ℕ ↦ W`, `gluedWienerProcess t` has zero expectation for
every `t : ℝ≥0`. -/
theorem IsWienerMeasure.integral_gluedWienerProcess (hW : IsWienerMeasure v W) (t : ℝ≥0) :
    ∫ ω, gluedWienerProcess t ω ∂(Measure.infinitePi fun _ : ℕ ↦ W) = 0 := by
  have := hW.isProbabilityMeasure
  let P : Measure (ℕ → C(unitInterval, ℝ)) := Measure.infinitePi fun _ : ℕ ↦ W
  let N : ℕ := ⌊(t : ℝ)⌋₊ + 1
  let Z (k : ℕ) (ω : ℕ → C(unitInterval, ℝ)) : ℝ := ω k (gluedLocalTime k t) - ω k 0
  have hZ_law (k : ℕ) :=
    (hW.hasLaw_sub_eval (zero_le : (0 : unitInterval) ≤ gluedLocalTime k t)).fun_comp
      (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ W) k).hasLaw
  have heq (ω : ℕ → C(unitInterval, ℝ)) : gluedWienerProcess t ω = ∑ k ∈ Finset.range N, Z k ω :=
    gluedWienerProcess_eq_sum_localTime (Nat.lt_succ_self _) ω
  simp_rw [heq]
  rw [integral_finsetSum _ fun k _ ↦ (hZ_law k).hasGaussianLaw.integrable]
  exact Finset.sum_eq_zero fun k _ ↦ ((hZ_law k).integral_eq).trans integral_id_gaussianReal

/-- Under `Measure.infinitePi fun _ : ℕ ↦ W`, for `s ≤ t` in `ℝ≥0`,
`cov[gluedWienerProcess s, gluedWienerProcess t; P] = v * s`. -/
theorem IsWienerMeasure.covariance_gluedWienerProcess_of_le (hW : IsWienerMeasure v W)
    {s t : ℝ≥0} (hst : s ≤ t) :
    cov[gluedWienerProcess s, gluedWienerProcess t; Measure.infinitePi fun _ : ℕ ↦ W] =
      (v : ℝ) * (s : ℝ) := by
  have := hW.isProbabilityMeasure
  let P : Measure (ℕ → C(unitInterval, ℝ)) := Measure.infinitePi fun _ : ℕ ↦ W
  let N : ℕ := ⌊(t : ℝ)⌋₊ + 1
  have htN : ⌊(t : ℝ)⌋₊ < N := Nat.lt_succ_self _
  have hsN : ⌊(s : ℝ)⌋₊ < N := (Nat.floor_mono (NNReal.coe_le_coe.mpr hst)).trans_lt htN
  let Z (r : ℝ≥0) (k : ℕ) (ω : ℕ → C(unitInterval, ℝ)) : ℝ := ω k (gluedLocalTime k r) - ω k 0
  have hZ_mem (r : ℝ≥0) (k : ℕ) : MemLp (Z r k) 2 P :=
    (((hW.hasLaw_sub_eval (zero_le : (0 : unitInterval) ≤ gluedLocalTime k r)).comp
      (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ W) k).hasLaw).hasGaussianLaw).memLp_two
  have hind := TauCeti.Probability.iIndepFun_eval_infinitePi (fun _ : ℕ ↦ W)
  have heq_s : gluedWienerProcess s = fun ω ↦ ∑ k ∈ Finset.range N, Z s k ω :=
    funext fun ω ↦ gluedWienerProcess_eq_sum_localTime hsN ω
  have heq_t : gluedWienerProcess t = fun ω ↦ ∑ j ∈ Finset.range N, Z t j ω :=
    funext fun ω ↦ gluedWienerProcess_eq_sum_localTime htN ω
  rw [heq_s, heq_t, covariance_fun_sum_fun_sum' (fun k _ ↦ hZ_mem s k) (fun j _ ↦ hZ_mem t j)]
  have hinner (k : ℕ) (hk : k ∈ Finset.range N) :
      ∑ j ∈ Finset.range N, cov[Z s k, Z t j; P] = (v : ℝ) * (gluedLocalTime k s : ℝ) := by
    rw [Finset.sum_eq_single k]
    · have hlaw_k := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ W) k).hasLaw
      have hm_u (r : ℝ≥0) : Measurable (fun γ : C(unitInterval, ℝ) ↦
          γ (gluedLocalTime k r) - γ 0) :=
        (ContinuousMap.measurable_eval _).sub (ContinuousMap.measurable_eval 0)
      rw [hlaw_k.covariance_fun_comp (hm_u s).aemeasurable (hm_u t).aemeasurable,
        covariance_fun_sub_fun_sub (hW.hasGaussianLaw_eval _).memLp_two
          (hW.hasGaussianLaw_eval 0).memLp_two (hW.hasGaussianLaw_eval _).memLp_two
          (hW.hasGaussianLaw_eval 0).memLp_two,
        hW.covariance_eval, hW.covariance_eval, hW.covariance_eval, hW.covariance_eval,
        min_eq_left (Subtype.coe_le_coe.mpr (gluedLocalTime_mono k hst))]
      simp [(gluedLocalTime k s).2.1, (gluedLocalTime k t).2.1]
    · intro j _ hjk
      have hind_kj : IndepFun (Z s k) (Z t j) P :=
        (hind.indepFun hjk.symm).comp
          ((ContinuousMap.measurable_eval _).sub (ContinuousMap.measurable_eval 0))
          ((ContinuousMap.measurable_eval _).sub (ContinuousMap.measurable_eval 0))
      exact hind_kj.covariance_eq_zero (hZ_mem s k) (hZ_mem t j)
    · exact fun hk_not ↦ absurd hk hk_not
  rw [Finset.sum_congr rfl hinner, ← Finset.mul_sum, sum_coe_gluedLocalTime hsN]

/-- Symmetric covariance formula `cov[gluedWienerProcess s, gluedWienerProcess t; P] = v * min s t`
for all `s t : ℝ≥0`. -/
theorem IsWienerMeasure.covariance_gluedWienerProcess (hW : IsWienerMeasure v W) (s t : ℝ≥0) :
    cov[gluedWienerProcess s, gluedWienerProcess t; Measure.infinitePi fun _ : ℕ ↦ W] =
      (v : ℝ) * min (s : ℝ) (t : ℝ) := by
  rcases le_total s t with hst | hts
  · rw [hW.covariance_gluedWienerProcess_of_le hst, min_eq_left (NNReal.coe_le_coe.mpr hst)]
  · rw [covariance_comm, hW.covariance_gluedWienerProcess_of_le hts,
      min_eq_right (NNReal.coe_le_coe.mpr hts)]

/-- Given a standard Wiener measure `W` (`IsWienerMeasure 1 W`), `gluedWienerProcess` is a
pre-Brownian motion on `ℝ≥0` under `Measure.infinitePi fun _ : ℕ ↦ W`. -/
theorem IsWienerMeasure.isPreBrownianReal_gluedWienerProcess (hW : IsWienerMeasure 1 W) :
    IsPreBrownianReal gluedWienerProcess (Measure.infinitePi fun _ : ℕ ↦ W) :=
  hW.isGaussianProcess_gluedWienerProcess.isPreBrownianReal_of_covariance
    hW.integral_gluedWienerProcess fun _ _ hst ↦ by
      simpa using hW.covariance_gluedWienerProcess_of_le hst

/-- **Standard Brownian motion on `[0, ∞)` by countable Wiener gluing**: given
`IsWienerMeasure 1 W`, `gluedWienerProcess` is a standard real Brownian motion under
`Measure.infinitePi fun _ : ℕ ↦ W`. -/
theorem IsWienerMeasure.isBrownianReal_gluedWienerProcess (hW : IsWienerMeasure 1 W) :
    IsBrownianReal gluedWienerProcess (Measure.infinitePi fun _ : ℕ ↦ W) where
  toIsPreBrownianReal := hW.isPreBrownianReal_gluedWienerProcess
  cont := .of_forall continuous_gluedWienerProcess

/-- Given `IsWienerMeasure 1 W`, `gluedWienerProcess` has independent increments on `ℝ≥0` under
`Measure.infinitePi fun _ : ℕ ↦ W`. -/
theorem IsWienerMeasure.hasIndepIncrements_gluedWienerProcess (hW : IsWienerMeasure 1 W) :
    HasIndepIncrements gluedWienerProcess (Measure.infinitePi fun _ : ℕ ↦ W) :=
  hW.isPreBrownianReal_gluedWienerProcess.hasIndepIncrements

/-- Given `IsWienerMeasure 1 W` and `s ≤ t` in `ℝ≥0`, the increment
`gluedWienerProcess t - gluedWienerProcess s` has law `gaussianReal 0 (t - s)` under
`Measure.infinitePi fun _ : ℕ ↦ W`. -/
theorem IsWienerMeasure.hasLaw_sub_gluedWienerProcess (hW : IsWienerMeasure 1 W) {s t : ℝ≥0}
    (hst : s ≤ t) :
    HasLaw (gluedWienerProcess t - gluedWienerProcess s) (gaussianReal 0 (t - s))
      (Measure.infinitePi fun _ : ℕ ↦ W) := by
  have hnndist : nndist t.1 s.1 = t - s := by
    apply NNReal.eq
    change dist (t : ℝ) (s : ℝ) = ((t - s : ℝ≥0) : ℝ)
    rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr (NNReal.coe_le_coe.mpr hst)),
      NNReal.coe_sub hst]
  rw [← hnndist]
  exact hW.isPreBrownianReal_gluedWienerProcess.hasLaw_sub t s

end InfinitePi

end GluedWienerProcess

/-! ### Unit-interval restriction of pathwise-continuous Brownian motion -/

section UnitIntervalRestrict

variable {Ω' : Type*}

/-- Restrict a pathwise-continuous process `B : ℝ≥0 → Ω' → ℝ` to `[0, 1]`, producing a random
continuous path `unitIntervalRestrict B hcont : Ω' → C(unitInterval, ℝ)`. -/
def unitIntervalRestrict (B : ℝ≥0 → Ω' → ℝ) (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (ω : Ω') : C(unitInterval, ℝ) :=
  ⟨fun t : unitInterval ↦ B ⟨t.1, t.2.1⟩ ω, (hcont ω).comp unitInterval.toNNReal_continuous⟩

/-- Definitional expansion of `ProbabilityTheory.unitIntervalRestrict`. -/
theorem unitIntervalRestrict_def (B : ℝ≥0 → Ω' → ℝ) (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (ω : Ω') :
    unitIntervalRestrict B hcont ω =
      ⟨fun t : unitInterval ↦ B ⟨t.1, t.2.1⟩ ω,
        (hcont ω).comp unitInterval.toNNReal_continuous⟩ := by rfl

/-- Pointwise evaluation of `ProbabilityTheory.unitIntervalRestrict B hcont ω` at
`t : unitInterval`. -/
@[simp, grind =]
theorem unitIntervalRestrict_apply (B : ℝ≥0 → Ω' → ℝ) (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (ω : Ω') (t : unitInterval) :
    unitIntervalRestrict B hcont ω t = B ⟨t.1, t.2.1⟩ ω := by rfl

section Measurable

variable [MeasurableSpace Ω'] {P' : Measure Ω'} {B : ℝ≥0 → Ω' → ℝ}

/-- Borel measurability of `unitIntervalRestrict B hcont` when all marginals `B t` are
measurable. -/
@[fun_prop]
theorem measurable_unitIntervalRestrict (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (hmeas : ∀ t, Measurable (B t)) :
    Measurable (unitIntervalRestrict B hcont) :=
  (ContinuousMap.measurable_iff_eval_of_dense dense_univ).mpr fun t _ ↦ hmeas ⟨t.1, t.2.1⟩

/-- `P'`-almost everywhere measurability of `unitIntervalRestrict B hcont` when all marginals `B t`
are `P'`-almost everywhere measurable. -/
@[fun_prop]
theorem aemeasurable_unitIntervalRestrict (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (hmeas : ∀ t, AEMeasurable (B t) P') :
    AEMeasurable (unitIntervalRestrict B hcont) P' :=
  (ContinuousMap.aemeasurable_iff_eval_of_dense dense_univ).mpr fun t _ ↦ hmeas ⟨t.1, t.2.1⟩

/-- If `IsPreBrownianReal B P'` and every path `t ↦ B t ω` is continuous, then
`unitIntervalRestrict B hcont` is `P'`-almost everywhere measurable into `C(unitInterval, ℝ)`. -/
theorem IsPreBrownianReal.aemeasurable_unitIntervalRestrict (hB : IsPreBrownianReal B P')
    (hcont : ∀ ω, Continuous (fun t ↦ B t ω)) :
    AEMeasurable (unitIntervalRestrict B hcont) P' :=
  ProbabilityTheory.aemeasurable_unitIntervalRestrict hcont fun t ↦ hB.aemeasurable t

/-- **Wiener law of unit-interval Brownian restriction**: if `IsPreBrownianReal B P'` and every
sample path `t ↦ B t ω` is continuous, then `P'.map (unitIntervalRestrict B hcont)` is a standard
Wiener measure (`IsWienerMeasure 1`) on `C(unitInterval, ℝ)`. -/
theorem IsPreBrownianReal.isWienerMeasure_map_unitIntervalRestrict (hB : IsPreBrownianReal B P')
    (hcont : ∀ ω, Continuous (fun t ↦ B t ω)) :
    IsWienerMeasure 1 (P'.map (unitIntervalRestrict B hcont)) := by
  intro J
  let I : Finset ℝ≥0 := J.image unitInterval.toNNReal
  let ψ : (I → ℝ) → (J → ℝ) :=
    fun y (s : J) ↦ y ⟨unitInterval.toNNReal s.1, Finset.mem_image_of_mem _ s.2⟩
  have hψ : Measurable ψ := Measurable.of_eval fun _ ↦ measurable_pi_apply _
  rw [AEMeasurable.map_map_of_aemeasurable (ContinuousMap.measurable_evalFinset J).aemeasurable
      (hB.aemeasurable_unitIntervalRestrict hcont),
    wienerFDD_one_eq_map_projectiveFamily J, ← (hB.hasLaw I).map_eq,
    AEMeasurable.map_map_of_aemeasurable hψ.aemeasurable (hB.hasLaw I).aemeasurable]
  congr 1
  ext ω s
  simp only [Function.comp_apply, ContinuousMap.evalFinset_apply, unitIntervalRestrict_apply,
    Finset.restrict_def, ψ]
  rfl

/-- If `IsPreBrownianReal B P'` has continuous paths and `IsWienerMeasure 1 W`, then
`unitIntervalRestrict B hcont` has law `W` under `P'`. -/
theorem IsPreBrownianReal.hasLaw_unitIntervalRestrict {W : Measure C(unitInterval, ℝ)}
    (hB : IsPreBrownianReal B P') (hcont : ∀ ω, Continuous (fun t ↦ B t ω))
    (hW : IsWienerMeasure 1 W) :
    HasLaw (unitIntervalRestrict B hcont) W P' :=
  ⟨hB.aemeasurable_unitIntervalRestrict hcont,
    (hB.isWienerMeasure_map_unitIntervalRestrict hcont).eq_of_isWienerMeasure hW⟩

end Measurable

end UnitIntervalRestrict

end ProbabilityTheory
