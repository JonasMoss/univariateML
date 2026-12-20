module

public import Asymptotics.Basic.SmoothCutoff
public import Asymptotics.Basic.SmoothProduct

set_option linter.style.header false

/-! # Lower orthant inequalities from smooth tests

The same cutoff constant works for every finite number of coordinates.
The inequalities shift all thresholds by the chosen strip width and need
no assumptions on the probability of hitting a threshold exactly.

## Deviations

The compared vectors must be measurable on a common probability space.
The smooth comparison bound is an explicit input.
-/

@[expose] public section
open Set MeasureTheory
namespace Asymptotics.LindebergReplace
noncomputable section

variable {J : Type*}

private def orthant (b : J → ℝ) := {x : J → ℝ | ∀ j, x j ≤ b j}

theorem orthant_measurable [Countable J] (b : J → ℝ) :
    MeasurableSet {x : J → ℝ | ∀ j, x j ≤ b j} := by
  rw [ofPred_forall]
  exact MeasurableSet.iInter fun j ↦ measurableSet_le (measurable_pi_apply j) measurable_const

variable [Fintype J]

private def smoothOrthant (b : J → ℝ) (h : ℝ) (x : J → ℝ) :=
  ∏ j, cutoff (b j) h (x j)

private theorem orthant_lower {b : J → ℝ} {h : ℝ} (hh : 0 < h) :
    (orthant b).indicator (1 : (J → ℝ) → ℝ) ≤ smoothOrthant b h := by
  intro x
  by_cases hx : x ∈ orthant b
  · rw [indicator_of_mem hx, Pi.one_apply, smoothOrthant,
      Finset.prod_eq_one (fun j _ ↦ cutoff_one hh (hx j))]
  rw [indicator_of_notMem hx]
  exact Finset.prod_nonneg fun j _ ↦ (cutoff_unit _ _ _).1

private theorem orthant_majorized {b c : J → ℝ} {h : ℝ} (hh : 0 < h)
    (he : ∀ j, b j + h ≤ c j) : smoothOrthant b h ≤ (orthant c).indicator 1 := by
  intro x
  by_cases hx : x ∈ orthant c
  · rw [indicator_of_mem hx, Pi.one_apply]
    exact Finset.prod_le_one₀ (fun _ _ ↦ (cutoff_unit _ _ _).1)
      (fun _ _ ↦ (cutoff_unit _ _ _).2)
  rw [indicator_of_notMem hx]
  change ¬ ∀ j, x j ≤ c j at hx
  push Not at hx
  obtain ⟨j,hj⟩ := hx
  exact (Finset.prod_eq_zero (Finset.mem_univ j) (cutoff_zero hh ((he j).trans hj.le))).le

theorem orthant_sandwich :
    ∃ D > (0 : ℝ), ∀ {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
      {J : Type*} [Fintype J] {X Y : Ω → J → ℝ}, Measurable X → Measurable Y →
      ∀ b : J → ℝ, ∀ h : ℝ, 0 < h → ∀ ε : ℝ,
        (∀ F, SmoothTest F ((D / h) ^ 2) ((D / h) ^ 3) →
          |(∫ ω, F (X ω) ∂P) - ∫ ω, F (Y ω) ∂P| ≤ ε) →
        P.real {ω | ∀ j, Y ω j ≤ b j - h} - ε ≤ P.real {ω | ∀ j, X ω j ≤ b j} ∧
          P.real {ω | ∀ j, X ω j ≤ b j} ≤ P.real {ω | ∀ j, Y ω j ≤ b j + h} + ε := by
  obtain ⟨D, hd, hs⟩ := cutoff_smooth
  refine ⟨D, hd, ?_⟩
  intro Ω _ P _ J _ X Y hx hy b h hh ε hc
  have ht (c : J → ℝ) : SmoothTest (smoothOrthant c h) ((D / h) ^ 2) ((D / h) ^ 3) :=
    smooth_product (f := fun j ↦ cutoff (c j) h) (by positivity) (fun j ↦ hs (c j) h hh)
  exact probability_sandwich hx hy (orthant_measurable (fun j ↦ b j - h))
    (orthant_measurable b) (orthant_measurable (fun j ↦ b j + h))
    (ht _) (ht _) (orthant_lower hh) (orthant_majorized hh (fun j ↦ (sub_add_cancel _ _).le))
    (orthant_lower hh) (orthant_majorized hh (fun _ ↦ le_rfl)) hc

end
end Asymptotics.LindebergReplace
end
