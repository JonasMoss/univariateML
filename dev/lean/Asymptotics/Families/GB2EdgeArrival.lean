module

public import Asymptotics.Families.GB2EdgeExperiment
public import Asymptotics.Families.LeftGammaJointRace

set_option linter.style.header false

/-! # Exact exponential order coupling for the GB2 edge

The common unit-rate exponential space supplies both the limiting
arrival marks and the centered finite-row depths. The first scaled
order statistic and all centered depths are transferred jointly.

## Deviations

The sample consists of standardized exponential excesses, and indices
begin at zero. The finite equality is in law, while the strong law for
the arrivals holds on the spacing space.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open OrderedArrivals
noncomputable section

abbrev marks := OrderedArrivals.times

theorem arrival_ae : ∀ᵐ x ∂stdExpSpace, Arrival (marks x) := by
  filter_upwards [Twopiece4GedPathLaw.raw_positive, LeftGammaJointRace.raw_mean_ae]
    with x hpos hm
  refine ⟨?_, times_pos hpos 0, ?_⟩
  · apply strictMono_nat_of_lt_succ
    intro i
    unfold marks times
    rw [Finset.sum_range_succ x (i+1)]
    exact lt_add_of_pos_right _ (hpos _)
  · have ht : Tendsto (fun n : ℕ ↦ (((n+1:ℕ) : ℝ) / n)) atTop (𝓝 1) := by
      have hu := (tendsto_natCast_atTop_atTop (R := ℝ)).inv_tendsto_atTop
      rw [← add_zero (1:ℝ)]
      apply (hu.const_add 1).congr'
      filter_upwards [eventually_gt_atTop 0] with n hn
      have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
      simp only [Nat.cast_add, Nat.cast_one, Pi.inv_apply]
      field_simp
    have hl := (hm.comp (tendsto_add_atTop_nat 1)).mul ht
    rw [mul_one] at hl
    apply hl.congr
    intro n
    simp only [Function.comp_apply, marks, times]
    have hn : 0 < ((n+1:ℕ) : ℝ) := by positivity
    field_simp

theorem marks_measurable : Measurable marks := by
  apply Measurable.of_eval
  intro i
  exact Finset.measurable_fun_sum (Finset.range (i+1)) fun j _ ↦ measurable_pi_apply j

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem ordered_law (s : IIDSample P (expMeasure 1)) (n : ℕ) :
    IdentDistrib (OrderedArrivals.ordered s n)
      (fun x : ℕ → ℝ ↦ expSpacingVector n (fun i ↦ x i)) P stdExpSpace := by
  have he := identDistrib_orderStatistic_expSpacingVector (E := fun i : Fin n ↦ s.obs i)
    (s.independent.precomp Fin.val_injective) (fun i ↦ s.law i)
  have hs : HasLaw (fun ω (i : Fin n) ↦ s.obs i ω) (Measure.pi fun _ ↦ expMeasure 1) P :=
    (s.independent.precomp Fin.val_injective).hasLaw_pi
      (fun i : Fin n ↦ s.law i)
  have hm : Measurable (expSpacingVector n) := by
    apply Measurable.of_eval
    intro i
    simp only [expSpacingVector_apply]
    fun_prop
  have hp : Measurable (fun x : ℕ → ℝ ↦ fun i : Fin n ↦ x i) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  exact he.trans (IdentDistrib.comp ⟨hs.aemeasurable, hp.aemeasurable,
    hs.map_eq.trans (Twopiece4GedPathLaw.prefix_law n).symm⟩ hm)

/-- The scaled minimum and all n scaled distances from the minimum. -/
def ranks {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) : ℝ × (Fin n → ℝ) :=
  ((n : ℝ) * y ⟨0, hn⟩, fun i ↦ (n : ℝ) * (y i - y ⟨0, hn⟩))

theorem ranks_eq (x : ℕ → ℝ) {n : ℕ} (hn : 0 < n) :
    ranks hn (expSpacingVector n (fun i ↦ x i)) =
      (x 0, fun i : Fin n ↦ depth (marks x) n i) := by
  have hz := coupled_zero (marks x) hn
  rw [marks, spacing_times, coupled_eq hn] at hz
  simp only [times,zero_add,Finset.range_one,Finset.sum_singleton] at hz
  refine Prod.ext hz ?_
  funext i
  simp only [ranks, depth, marks, spacing_times, coupled_eq i.isLt, coupled_eq hn, mul_sub]

theorem depth_law (s : IIDSample P (expMeasure 1)) {n : ℕ} (hn : 0 < n) :
    IdentDistrib (fun ω ↦ ranks hn (OrderedArrivals.ordered s n ω))
      (fun x : ℕ → ℝ ↦ (x 0, fun i : Fin n ↦ depth (marks x) n i)) P stdExpSpace := by
  have hm : Measurable (ranks hn) := by unfold ranks; fun_prop
  simpa only [Function.comp_def, ranks_eq _ hn] using (ordered_law s n).comp hm

end
end Asymptotics.GB2Edge
end
