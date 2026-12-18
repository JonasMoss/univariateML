module

public import Asymptotics.Families.GB2EdgeLaw
public import Asymptotics.Basic.EnvelopeSlope
import TauCeti.Probability.Independence.InfinitePi
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Supporting slopes along an exponential spacing

Separate a spacing from all the remaining coordinates. Atomlessness of
its law gives agreement of supporting slopes almost surely, simultaneously
for every spacing. No measurable choice of a maximizing trial is required.

## Deviations

The envelope is assumed lower semicontinuous on the full product space.
The result compares differentiable lower supports and does not assert
differentiability of the envelope itself.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

def restore (j : ℕ) (z : ({k : ℕ | k ≠ j} → ℝ) × ℝ) (k : ℕ) : ℝ :=
  if h : k = j then z.2 else z.1 ⟨k,h⟩

theorem restore_continuous (j : ℕ) : Continuous (restore j) := by
  apply continuous_pi
  intro k
  by_cases h : k = j
  · simpa only [restore, dite_eq_left h] using
      (continuous_snd : Continuous fun z : ({k : ℕ | k ≠ j} → ℝ) × ℝ ↦ z.2)
  simp only [restore, dite_eq_right h]
  exact (continuous_apply _).comp continuous_fst

def others (j : ℕ) (x : Path) := {k : ℕ | k ≠ j}.domRestrict x

theorem others_measurable (j : ℕ) : Measurable (others j) :=
  Set.measurable_restrict _

theorem restore_update (j : ℕ) (x : Path) (t : ℝ) :
    restore j (others j x,t) = Function.update x j t := by
  funext k
  by_cases hk : k = j
  · subst k
    simp [restore]
  simp [restore,others,hk,Set.domRestrict]

theorem spacing_split (j : ℕ) :
    stdExpSpace.map (fun x : Path ↦ (others j x,x j)) =
      (stdExpSpace.map (others j)).prod (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let A := {k : ℕ | k ≠ j}
  let B : Set ℕ := {j}
  have hd : Disjoint A B := by simp [A,B,Set.disjoint_left]
  have hi : IndepFun (fun x : Path ↦ A.domRestrict x) (fun x ↦ x j) stdExpSpace := by
    rw [stdExpSpace_def]
    have he := TauCeti.Probability.indepFun_domRestrict_infinitePi
      (fun _ : ℕ ↦ expMeasure 1) hd
    exact he.comp measurable_id (measurable_pi_apply (⟨j,by simp [B]⟩ : B))
  have hr := A.measurable_restrict (X := fun _ ↦ ℝ)
  have he : Measurable (fun x : Path ↦ x j) := measurable_pi_apply _
  have hprod := hi.map_prod_eq_prod_map_map hr.aemeasurable he.aemeasurable
  rw [show stdExpSpace.map (fun x : Path ↦ x j) = expMeasure 1 by
    rw [stdExpSpace_def, Measure.infinitePi_map_eval]] at hprod
  exact hprod

/-- At every spacing all differentiable lower supports have the same slope. -/
theorem ae_spacings {V : Path → ℝ} (hv : LowerSemicontinuous V) :
    ∀ᵐ x ∂stdExpSpace, ∀ j : ℕ, Envelope.SameSlope (fun t ↦ V (Function.update x j t)) (x j) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let _ : NullSingletonClass (expMeasure 1) := by
    rw [TauCeti.Probability.expMeasure_eq_withDensity]
    infer_instance
  rw [ae_all_iff]
  intro j
  have hs := Envelope.ae_sameSlope (stdExpSpace.map (others j)) (expMeasure 1)
    (hv.comp (restore_continuous j))
  rw [← spacing_split] at hs
  have hr := (others_measurable j).prodMk (measurable_pi_apply j)
  filter_upwards [ae_of_ae_map hr.aemeasurable hs] with x hx
  simp only [Function.comp_apply,restore_update] at hx
  exact @hx

end Asymptotics.GB2Edge
end
