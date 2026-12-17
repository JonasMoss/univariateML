module

public import Asymptotics.Families.SkewTHalfUnique
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import TauCeti.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # First arrival and exact hard selection

The first exponential clock is independent of the entire smoothing
decision. The threshold at one half also converts weak convergence of
the binary decision into convergence of exact selection probabilities.

## Deviations

The probability result requires weak convergence of the indicator.
Weak convergence of the transition width alone would be insufficient
at a limit with positive mass at zero.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfIndependence
open SkewTHalfUnique SkewTHalfWindow
open LeftEMGEdgeWinner (Path)
open LeftEMGEdgeWindow (gap_upper_ae)
open Twopiece4GedPathLaw Twopiece4UniformSoftmin

variable {t : ℝ}

/-- The winning displacement, width, improvement and hard decision
depend only on the spacings after the first arrival, almost surely. -/
theorem first_independent (ht : t ∈ Icc (0 : ℝ) 1) :
    IndepFun (fun x : Path ↦ x 0) (fun x ↦ (winner ht x, value ht x,
      if winner ht x = 0 then (1 : ℝ) else 0)) stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let e : Unit → ℕ := fun _ ↦ 0
  let g : ℕ → ℕ := fun j ↦ j + 1
  let a (x : Path) (i : Unit) := x (e i)
  let tail (x : Path) (j : ℕ) := x (g j)
  have ha : Measurable a := Measurable.of_eval fun i ↦ measurable_pi_apply (e i)
  have htail : Measurable tail := Measurable.of_eval fun i ↦ measurable_pi_apply (g i)
  have hd : Disjoint (range e) (range g) := by
    rw [Set.disjoint_left]
    rintro _ ⟨i,rfl⟩ ⟨j,hj⟩
    exact Nat.succ_ne_zero j hj
  have hI : IndepFun a tail stdExpSpace := by
    rw [indepFun_iff_map_prod_eq_prod_map_map ha.aemeasurable htail.aemeasurable,
      stdExpSpace_def]
    have hg : Function.Injective g := add_left_injective 1
    have he := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ expMeasure 1)
      (e := e) (g := g) hg hd
    unfold a tail
    rw [Measure.map_infinitePi_infinitePi_of_inj hg]
    exact he
  let B (x : Path) : Path := fun j ↦ Nat.casesOn j 1 x
  have hB : Measurable B := by
    apply Measurable.of_eval
    rintro (_ | j)
    · exact measurable_const
    · exact measurable_pi_apply j
  have hi : Measurable (fun x ↦ if winner ht x = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun (measurable_winner ht) measurable_const)
      measurable_const measurable_const
  have h := hI.comp (measurable_pi_apply ())
    (((measurable_winner ht).prodMk ((measurable_value ht).prodMk hi)).comp hB)
  refine h.congr (ae_of_all _ fun _ ↦ rfl) ?_
  filter_upwards [raw_positive, tail_good, gap_upper_ae, unique_winner ht] with x hx hg hu hw
  have hpos : ∀ j, 0 < B (tail x) j := by
    rintro (_ | j)
    · exact one_pos
    · exact hx (j+1)
  have hwin := winner_spec ht (B (tail x)) ⟨hpos,hg,hu⟩
  have he : winner ht (B (tail x)) = winner ht x := (hw _).mp hwin
  simp only [Function.comp_apply, value, he]
  rfl

variable {Ω Ξ : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} [IsProbabilityMeasure P]

/-- Weak convergence of binary decisions determines the probability
of each decision even if the corresponding parameter has an atom. -/
theorem indicator_tendsto {μ : Measure Ξ} [IsProbabilityMeasure μ]
    (A : ℕ → Ω → Prop) (B : Ξ → Prop) [∀ n, DecidablePred (A n)] [DecidablePred B]
    (h : TendstoInDistribution (fun n ω ↦ if A n ω then (1 : ℝ) else 0)
      atTop (fun z ↦ if B z then (1 : ℝ) else 0) (fun _ ↦ P) μ) :
    Tendsto (fun n ↦ P {ω | A n ω}) atTop (𝓝 (μ {z | B z})) := by
  let I (z : Ξ) := if B z then (1 : ℝ) else 0
  have hnull : μ.map I (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable h.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := μ)]
    apply congrArg μ
    ext z
    change (if B z then (1 : ℝ) else 0) = 1 / 2 ↔ z ∈ (∅ : Set Ξ)
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he : μ.map I (Ioi (1/2 : ℝ)) = μ {z | B z} := by
    rw [Measure.map_apply_of_aemeasurable h.aemeasurable_limit measurableSet_Ioi]
    apply congrArg μ
    ext z
    change 1 / 2 < (if B z then (1 : ℝ) else 0) ↔ B z
    split <;> norm_num <;> assumption
  change Tendsto _ _ (𝓝 (μ.map I (Ioi (1 / 2 : ℝ)))) at hp
  rw [he] at hp
  refine hp.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  change 1 / 2 < (if A n ω then (1 : ℝ) else 0) ↔ A n ω
  split <;> norm_num <;> assumption

theorem selection (ht : t ∈ Icc (0 : ℝ) 1)
    (A : ℕ → Ω → Prop) [∀ n, DecidablePred (A n)] {ν : Measure Ξ} [IsProbabilityMeasure ν]
    (h : TendstoInDistribution (fun n ω ↦ if A n ω then (1 : ℝ) else 0) atTop
      (fun z : Path × Ξ ↦ if winner ht z.1 = 0 then (1 : ℝ) else 0)
      (fun _ ↦ P) (stdExpSpace.prod ν)) :
    Tendsto (fun n ↦ P {ω | A n ω}) atTop (𝓝 (stdExpSpace {x | winner ht x = 0})) := by
  have hp := indicator_tendsto A (fun z : Path × Ξ ↦ winner ht z.1 = 0) h
  have he : stdExpSpace.prod ν {z : Path × Ξ | winner ht z.1 = 0} =
      stdExpSpace {x | winner ht x = 0} := by
    change stdExpSpace.prod ν (Prod.fst ⁻¹' {x | winner ht x = 0}) = _
    rw [← Measure.map_apply measurable_fst
      (measurableSet_eq_fun (measurable_winner ht) measurable_const)]
    simp
  rwa [he] at hp

end Asymptotics.SkewTHalfIndependence
