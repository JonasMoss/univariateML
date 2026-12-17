module

public import Asymptotics.Families.NIGSideFit
public import Asymptotics.Families.NIGIGOrientation
import Asymptotics.ExpFamily.DataTransform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Either skew-Cauchy orientation and arbitrary location

The signed distance from the reference location has the oriented law.
The transformation preserves the likelihood of every trial, including
the opposite side and the Cauchy seam. It transports the entire set of
global maximizers with the chosen holds.

## Deviations

The sign and translation are fixed in advance. The unsigned public gap
agrees with the oriented gap when the fitted tilt has the matching sign.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse

namespace Asymptotics.NIGSide
open NIGDistinctEscape (nigLog observationDensity observationLaw closedCone_density_continuous)
open NIGIGOrientation (orient orient_restore restore_orient)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {σ μ : ℝ} {p : V}

noncomputable abbrev raw (σ μ : ℝ) (q : Param) : Param := NIGIGOrientation.restore σ μ q

theorem raw_point (σ μ : ℝ) (hp : p 2 = 0) :
    raw σ μ (point p 0) = (p 0, σ * p 0, p 1, μ) := by
  simp [raw, NIGIGOrientation.restore, point, hp]

theorem raw_gap (hs : σ = 1 ∨ σ = -1) (μ : ℝ) {q : Param} (hq : 0 ≤ q.2.1) :
    (raw σ μ q).1 - |(raw σ μ q).2.1| = gap q := by
  rcases hs with rfl | rfl <;> simp [raw, NIGIGOrientation.restore, gap, abs_of_nonneg hq]

theorem raw_density (hs : σ = 1 ∨ σ = -1) (μ : ℝ) (q : Param) (x : ℝ) :
    observationDensity (raw σ μ q) x = observationDensity q (σ * (x - μ)) := by
  have hx : x - (μ + σ * q.2.2.2) = σ * (σ * (x - μ) - q.2.2.2) := by
    rcases hs with rfl | rfl <;> ring
  simp only [observationDensity, raw, NIGIGOrientation.restore, hx]
  rcases hs with rfl | rfl <;> simp only [one_mul, neg_one_mul, density_reflect]

theorem raw_hasLaw (hp : p ∈ domain) (hs : σ = 1 ∨ σ = -1) (μ : ℝ) :
    HasLaw (fun x : ℝ ↦ σ * (x - μ)) (law p) (observationLaw (raw σ μ (point p 0))) := by
  let e : ℝ ≃ᵐ ℝ := {
    toFun := fun x ↦ σ * (x - μ)
    invFun := fun y ↦ μ + σ * y
    left_inv := by intro x; rcases hs with rfl | rfl <;> simp
    right_inv := by intro y; rcases hs with rfl | rfl <;> simp
    measurable_toFun := show Measurable (fun x : ℝ ↦ σ * (x - μ)) by fun_prop
    measurable_invFun := show Measurable (fun y : ℝ ↦ μ + σ * y) by fun_prop }
  have hv : volume.map e = (volume : Measure ℝ) := by
    change volume.map (fun x : ℝ ↦ σ * (x - μ)) = _
    rcases hs with rfl | rfl
    · simp only [one_mul, sub_eq_add_neg]
      exact (measurePreserving_add_right volume (-μ)).map_eq
    · simp only [neg_one_mul, neg_sub]
      exact (volume.measurePreserving_sub_left μ).map_eq
  have hc : Continuous (observationDensity (point p 0)) := by
    simp only [point, add_zero]
    exact (closedCone_density_continuous hp.1.le hp.2).comp (continuous_id.sub continuous_const)
  have hm : Measurable (observationDensity (raw σ μ (point p 0))) := by
    simp_rw [show observationDensity (raw σ μ (point p 0)) =
      observationDensity (point p 0) ∘ e from funext (raw_density hs μ _)]
    exact hc.measurable.comp e.measurable
  refine ⟨e.measurable.aemeasurable, ?_⟩
  change (observationLaw _).map e = _
  rw [law_eq hp, observationLaw, observationLaw, IIDSample.map_withDensity_equiv e
    hm.ennreal_ofReal, hv]
  congr 1
  funext y
  simp only [Function.comp_apply, raw_density hs]
  change ENNReal.ofReal (observationDensity (point p 0) (e (e.symm y))) = _
  rw [e.apply_symm_apply]

noncomputable def sample (hp : p ∈ domain) (hs : σ = 1 ∨ σ = -1)
    (s : IIDSample P (observationLaw (raw σ μ (point p 0)))) : IIDSample P (law p) where
  obs i ω := σ * (s.obs i ω - μ)
  independent := s.independent.comp (fun _ x ↦ σ * (x - μ)) (fun _ ↦ by fun_prop)
  law i := (raw_hasLaw hp hs μ).comp (s.law i)

def RawWins (s : IIDSample P (observationLaw (raw σ μ (point p 0))))
    (U : Submodule ℝ V) (side : Bool) (n : ℕ) (ω : Ω) (q : Param) : Prop :=
  q ∈ raw σ μ '' feasibleSet p U side ∧
    IsMaxOn (sampleLogLikelihood s nigLog n ω) (raw σ μ '' feasibleSet p U side) q

theorem raw_mem_iff (hs : σ = 1 ∨ σ = -1) (μ : ℝ) (p : V) (U : Submodule ℝ V)
    (side : Bool) (q : Param) :
    q ∈ raw σ μ '' feasibleSet p U side ↔
      0 < q.2.2.1 ∧ |q.2.1| ≤ q.1 ∧ base (orient σ μ q) - p ∈ U ∧
        (side = true → q.1 = σ * q.2.1) := by
  have h : q ∈ raw σ μ '' feasibleSet p U side ↔ orient σ μ q ∈ feasibleSet p U side := by
    constructor
    · rintro ⟨r, hr, rfl⟩
      rwa [raw, orient_restore hs]
    · exact fun hq ↦ ⟨_, hq, restore_orient hs μ _⟩
  rw [h]
  rcases hs with rfl | rfl <;> simp [feasibleSet, orient]

variable (hp : p ∈ domain) (hs : σ = 1 ∨ σ = -1)
  (s : IIDSample P (observationLaw (raw σ μ (point p 0))))

theorem raw_likelihood_eq (n : ℕ) (ω : Ω) (q : Param) :
    sampleLogLikelihood s nigLog n ω (raw σ μ q) =
      sampleLogLikelihood (sample hp hs s) nigLog n ω q := by
  simp only [sampleLogLikelihood, sample, nigLog, raw_density hs]

theorem raw_wins_iff (U : Submodule ℝ V) (side : Bool) (n : ℕ) (ω : Ω) (q : Param) :
    RawWins s U side n ω (raw σ μ q) ↔ Wins (sample hp hs s) U side n ω q := by
  have hi : Function.Injective (raw σ μ) :=
    Function.LeftInverse.injective (orient_restore hs μ)
  have hmem : raw σ μ q ∈ raw σ μ '' feasibleSet p U side ↔ q ∈ feasibleSet p U side :=
    ⟨fun ⟨_, hv, he⟩ ↦ hi he ▸ hv, fun hv ↦ ⟨_, hv, rfl⟩⟩
  rw [RawWins, Wins, hmem, isMaxOn_iff, isMaxOn_iff]
  apply and_congr_right
  intro _
  rw [Set.forall_mem_image]
  simp only [raw_likelihood_eq hp hs s]

theorem wins_orient_iff (U : Submodule ℝ V) (side : Bool) (n : ℕ) (ω : Ω) (q : Param) :
    Wins (sample hp hs s) U side n ω (orient σ μ q) ↔ RawWins s U side n ω q := by
  rw [← raw_wins_iff hp hs s, raw, restore_orient hs]

end Asymptotics.NIGSide
