module

public import Mathlib.Dynamics.Ergodic.MeasurePreserving
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.MeasureTheory.Constructions.Pi
public import UnivariateML.Family.Endpoint
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Reflection in the sample midrange

## Deviations

Lebesgue measure is preserved even on pieces where the extrema are tied.
No distributional assumptions enter this change of variables.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

theorem lo_meas (hn : 0 < n) : Measurable (sampleMin hn) := by
  have e : sampleMin hn = fun x ↦ ⨅ i, x i := by
    funext x
    obtain ⟨i, hi⟩ := (min_spec hn x).2
    let : Nonempty (Fin n) := ⟨i⟩
    exact le_antisymm (le_ciInf (min_spec hn x).1)
      ((ciInf_le (Set.finite_range x).bddBelow i).trans hi.le)
  rw [e]
  exact Measurable.iInf fun i ↦ measurable_pi_apply i

theorem hi_meas (hn : 0 < n) : Measurable (sampleMax hn) := by
  have e : sampleMax hn = fun x ↦ ⨆ i, x i := by
    funext x
    obtain ⟨i, hi⟩ := (max_spec hn x).2
    let : Nonempty (Fin n) := ⟨i⟩
    exact le_antisymm (hi.ge.trans (le_ciSup (Set.finite_range x).bddAbove i))
      (ciSup_le (max_spec hn x).1)
  rw [e]
  exact Measurable.iSup fun i ↦ measurable_pi_apply i

def flip (hn : 0 < n) (x : Fin n → ℝ) (i : Fin n) :=
  sampleMin hn x + sampleMax hn x - x i

theorem flip_meas (hn : 0 < n) : Measurable (flip hn) :=
  Measurable.of_eval fun i ↦ ((lo_meas hn).add (hi_meas hn)).sub (measurable_pi_apply i)

theorem extrema_flip (hn : 0 < n) (x : Fin n → ℝ) :
    sampleMin hn (flip hn x) = sampleMin hn x ∧ sampleMax hn (flip hn x) = sampleMax hn x := by
  obtain ⟨i, hi⟩ := (min_spec hn x).2
  obtain ⟨j, hj⟩ := (max_spec hn x).2
  obtain ⟨k, hk⟩ := (min_spec hn (flip hn x)).2
  obtain ⟨r, hr⟩ := (max_spec hn (flip hn x)).2
  have h := (min_spec hn (flip hn x)).1 j
  have g := (max_spec hn (flip hn x)).1 i
  unfold flip at *
  constructor
  · linarith [(max_spec hn x).1 k]
  · linarith [(min_spec hn x).1 r]

theorem flip_flip (hn : 0 < n) : Function.Involutive (flip hn) := by
  intro x
  funext i
  rw [flip, (extrema_flip hn x).1, (extrema_flip hn x).2, flip, sub_sub_cancel]

def swapLine (p : Fin n × Fin n) : (Fin n → ℝ) →ₗ[ℝ] (Fin n → ℝ) where
  toFun x k := x p.1 + x p.2 - x k
  map_add' x y := by ext; simp; ring
  map_smul' a x := by ext; simp; ring

theorem swap_twice (p : Fin n × Fin n) : Function.Involutive (swapLine p) := by
  intro x
  ext
  simp [swapLine]
  ring

theorem swap_preserving (p : Fin n × Fin n) : MeasurePreserving (swapLine p) := by
  have hh : (swapLine p).comp (swapLine p) = LinearMap.id := LinearMap.ext (swap_twice p)
  have h := LinearMap.det_comp (swapLine p) (swapLine p)
  rw [hh, LinearMap.det_id] at h
  have hd : |LinearMap.det (swapLine p)| = 1 := by
    nlinarith [sq_abs (LinearMap.det (swapLine p)), abs_nonneg (LinearMap.det (swapLine p))]
  refine ⟨(swapLine p).continuous_of_finiteDimensional.measurable, ?_⟩
  rw [Real.map_linearMap_volume_pi_eq_smul_volume_pi (by exact abs_pos.mp (hd ▸ by norm_num)),
    abs_inv, hd]
  simp

theorem flip_preserving (hn : 0 < n) : MeasurePreserving (flip hn) := by
  refine ⟨flip_meas hn, Measure.ext fun A hA ↦ ?_⟩
  rw [Measure.map_apply (flip_meas hn) hA]
  let S (p : Fin n × Fin n) := {x | sampleMin hn x + sampleMax hn x = x p.1 + x p.2}
  have hS (p) : MeasurableSet (S p) := measurableSet_eq_fun ((lo_meas hn).add (hi_meas hn))
    ((measurable_pi_apply p.1).add (measurable_pi_apply p.2))
  have aux (t : Finset (Fin n × Fin n)) (B : Set (Fin n → ℝ)) (hB : MeasurableSet B)
      (hc : ∀ x ∈ B, ∃ p ∈ t, x ∈ S p) : volume (flip hn ⁻¹' B) = volume B := by
    induction t using Finset.induction_on generalizing B with
    | empty =>
      have : B = ∅ := Set.eq_empty_iff_forall_notMem.mpr fun x hx ↦ by simpa using hc x hx
      simp [this]
    | @insert p t _ ih =>
      have he (x) (hx : x ∈ S p) : flip hn x = swapLine p x := by
        funext i
        exact congrArg (· - x i) (show sampleMin hn x + sampleMax hn x = _ from hx)
      have eq : flip hn ⁻¹' (B ∩ S p) = swapLine p ⁻¹' (B ∩ S p) := by
        ext x
        constructor
        · intro hx
          have e := he _ hx.2
          rw [flip_flip hn x] at e
          rwa [mem_preimage, e, swap_twice]
        · intro hx
          have e := he _ hx.2
          rw [swap_twice p x] at e
          rwa [mem_preimage, ← e, flip_flip]
      have hu : B = B \ S p ∪ (B ∩ S p) := by grind
      have hd : Disjoint (B \ S p) (B ∩ S p) := by grind
      rw [hu, preimage_union, measure_union (hd.preimage _)
        ((hB.inter (hS p)).preimage (flip_meas hn)),
        measure_union hd (hB.inter (hS p)), eq,
        (swap_preserving p).measure_preimage (hB.inter (hS p)).nullMeasurableSet,
        ih _ (hB.diff (hS p))]
      intro x hx
      obtain ⟨q, hq, hxq⟩ := hc x hx.1
      exact ⟨q, (Finset.mem_insert.mp hq).resolve_left (by rintro rfl; exact hx.2 hxq), hxq⟩
  apply aux Finset.univ _ hA
  intro x _
  obtain ⟨i, hi⟩ := (min_spec hn x).2
  obtain ⟨j, hj⟩ := (max_spec hn x).2
  exact ⟨(i, j), Finset.mem_univ _, congrArg₂ (· + ·) hi.symm hj.symm⟩

end Asymptotics.TukeyLambdaRegular.Contact
end
end
