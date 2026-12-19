module

public import Asymptotics.Families.GenBetaRidgeDecouple
public import Asymptotics.Families.GenBetaRidgeGumbel
public import Asymptotics.Families.GenBetaRidgeLayout
public import Asymptotics.Families.GenBetaRidgeLattice
public import Asymptotics.Families.GenBetaRidgePadded

set_option linter.style.header false

/-! # Gumbel limit for the empirical ridge scan on the retained grid

This combines the sharp block intensity with two finite comparisons.
The blocks are taken from one sample. Their separation is a property
of the deterministic layout.

## Deviations

This grid omits gaps and a terminal remainder. The conclusion concerns
the height only. The location, sign and bulk marks need joint control.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def retainedPower (n : ℕ) (i : Fin (blockCount n)) (j : Fin (points n)) :=
  exp (lattice n j + origin n i)

def retained (x : Fin n → ℝ) (u : ℝ) :=
  ∀ i j, |scan x (retainedPower n i j)| ≤ u

private theorem lattice_limit (x : ℝ) :
    Tendsto (fun n ↦ (copies Bool (lattice n) (blockCount n)).real
      {w | ∀ j, signs j.1 * w j ≤ level x n}) atTop (𝓝 (exp (-exp (-x)))) := by
  simp_rw [copies_prob]
  apply independent_gumbel
  · exact lattice_spec.mono fun _ hn ↦ hn.1
  filter_upwards [lattice_spec, mesh_level x] with n hn hmesh y hy
  obtain ⟨j, hj⟩ := hn.2.1 y hy
  exact ⟨j, hj.trans hmesh⟩

theorem retained_limit (s : IIDSample P (expMeasure 1)) (x : ℝ) :
    Tendsto (fun n ↦ P.real {w | retained (fun i : Fin n ↦ s.obs i w) (level x n)})
      atTop (𝓝 (exp (-exp (-x)))) := by
  obtain ⟨e, he, he'⟩ := split_comparison s 4
  refine padded_limit
    (q := fun n u ↦ (copies Bool (lattice n) (blockCount n)).real
      {w | ∀ j, signs j.1 * w j ≤ u})
    (x := x) (F := fun y ↦ exp (-exp (-y))) (by fun_prop) lattice_limit ?_ he ?_
  · exact fun n _ _ hab ↦ measureReal_mono fun _ hw j ↦ (hw j).trans hab
  filter_upwards [he', layout, lattice_spec] with n hen hly hn
  obtain ⟨hv, hsep⟩ := hly (lattice n) hn.1
  have h := hen (lattice n) (origin n) hn.2.2 hv hsep signs signs_abs (fun _ ↦ level x n)
  have hset : {w | retained (fun i : Fin n ↦ s.obs i w) (level x n)} =
      {w | ∀ j, signs j.1 * scan (fun i : Fin n ↦ s.obs i w)
        (blockPower Bool (lattice n) (origin n) j) ≤ level x n} := by
    ext w
    simp only [retained, retainedPower, blockPower, mem_ofPred_eq, Prod.forall,
      Bool.forall_bool, signs, abs_le]
    simp only [Bool.false_eq_true, ↓reduceIte, one_mul, neg_mul, neg_le]
    grind
  rw [hset]
  exact h

theorem retained_gumbel (s : IIDSample P (expMeasure 1)) (x : ℝ) :
    Tendsto (fun n ↦ P.real {w | ∀ i j,
      (scan (fun k : Fin n ↦ s.obs k w) (retainedPower n i j)) ^ 2 / 2 -
        log (log n * frequency / π) ≤ x})
      atTop (𝓝 (exp (-exp (-x)))) := by
  refine (retained_limit s x).congr' ?_
  filter_upwards [level_sq x, (level_top x).eventually (eventually_gt_atTop 0)] with n hn hu
  congr 1
  ext w
  simp only [mem_ofPred_eq, retained]
  refine forall_congr' fun i ↦ forall_congr' fun j ↦ ?_
  rw [← sq_le_sq₀ (abs_nonneg _) hu.le, sq_abs, hn]
  constructor <;> intro h <;> linarith

#print axioms retained_gumbel

end
end Asymptotics.GenBetaRidge
end
