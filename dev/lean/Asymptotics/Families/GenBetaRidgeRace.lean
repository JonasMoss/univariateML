module

public import Asymptotics.Basic.GumbelIncrement
public import Asymptotics.Families.GenBetaRidgeTag
import Asymptotics.Families.GenBetaRidgeTwoLevel
import all Asymptotics.Families.GenBetaRidgeCopies

set_option linter.style.header false

/-! # Joint limit of two marked ridge maxima on independent blocks

On blocks before the cut, test the selected sign at the first level and
the opposite sign at the second level. Test both signs at the second
level on the remaining blocks. Independence between blocks gives an
exact product whose two factors have known limits.

## Deviations

The product is calculated for independent Gaussian copies. The selected
fraction may be zero, in which case its constraint is vacuous.
-/

public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge

private theorem split_product {A M : Type*} [CommMonoid M] (f : A → M) (a b : A)
    {c m : ℕ} (h : c ≤ m) :
    (∏ i : Fin m, f (if i.val < c then a else b)) = f a ^ c * f b ^ (m - c) := by
  let g (i : ℕ) := f (if i < c then a else b)
  rw [Fin.prod_univ_eq_prod_range g m]
  conv_lhs => arg 1; rw [← Nat.add_sub_of_le h]
  rw [Finset.prod_range_add]
  congr 1
  · refine (Finset.prod_congr rfl (g := fun _ ↦ f a) ?_).trans ?_
    · intro i hi
      simp only [g, Finset.mem_range.mp hi, ↓reduceIte]
    rw [Finset.prod_const, Finset.card_range]
  · simp [g, Nat.not_lt.mpr (Nat.le_add_right c _)]

private theorem race_prob {r : ℝ} (hr : r ∈ Icc (0 : ℝ) 1) (e : Bool) (x y : ℝ) (n : ℕ) :
    (copies Bool (lattice n) (blockCount n)).real
      {w | ∀ j : RaceIndex n, signs j.1 * w j ≤ level (if tag r e n j then x else y) n} =
    ((blockLaw (lattice n)).real (pairSafe n e x y)) ^ cut r n *
      ((blockLaw (lattice n)).real (pairSafe n e y y)) ^ (blockCount n - cut r n) := by
  let E := {w : RaceIndex n → ℝ | ∀ j, signs j.1 * w j ≤ level (if tag r e n j then x else y) n}
  have hm : MeasurableSet E := by
    unfold E
    rw [Set.ofPred_forall]
    exact MeasurableSet.iInter fun j ↦ measurableSet_le (by fun_prop) measurable_const
  have he : {w : Fin (blockCount n) → Fin (points n) → ℝ |
      (fun j : RaceIndex n ↦ w j.2.1 j.2.2) ∈ E} =
      Set.univ.pi (fun i : Fin (blockCount n) ↦
        if i.val < cut r n then pairSafe n e x y else pairSafe n e y y) := by
    ext w
    simp only [E, mem_ofPred_eq, tag, Prod.forall, Set.mem_pi, mem_univ, true_implies]
    rw [forall_comm]
    refine forall_congr' fun i ↦ ?_
    by_cases hi : i.val < cut r n <;> simp [hi, pairSafe]
  rw [← (copies_law (lattice n) (blockCount n)).measureReal_eq hm]
  refine (congrArg (Measure.real _) he).trans ?_
  rw [Measure.real, Measure.pi_pi, split_product _ _ _ (cut_le hr n), ENNReal.toReal_mul,
    ENNReal.toReal_pow, ENNReal.toReal_pow]
  rfl

theorem race_limit {r : ℝ} (hr : r ∈ Icc (0 : ℝ) 1) (e : Bool) (x y : ℝ) :
    Tendsto (fun n ↦ (copies Bool (lattice n) (blockCount n)).real
      {w | ∀ j : RaceIndex n, signs j.1 * w j ≤ level (if tag r e n j then x else y) n})
      atTop (𝓝 (raceCDF (r / 2) x y)) := by
  simp_rw [race_prob hr]
  have h := (pair_limit e x y (cut_fraction hr)).mul (pair_limit e y y (rest_fraction hr))
  rw [← exp_add] at h
  unfold raceCDF
  convert h using 2
  congr 1
  ring

#print axioms race_limit

end Asymptotics.GenBetaRidge
end
