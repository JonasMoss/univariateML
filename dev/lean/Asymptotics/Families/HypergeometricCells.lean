module

public import Asymptotics.Lattice.Cells
import all Asymptotics.Lattice.Atom
public import UnivariateML.Family.Hypergeometric
import Mathlib.Data.Nat.Choose.Vandermonde
import Mathlib.Probability.ProbabilityMassFunction.Constructions

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.Hypergeometric

namespace Asymptotics.HypergeometricCells

theorem mass_nonneg (K N d x : ℕ) : 0 ≤ mass K N d x := by
  unfold mass
  split <;> positivity

theorem mass_pos_iff (K N d x : ℕ) : 0 < mass K N d x ↔ Compatible K N d x := by
  unfold mass
  split
  · simp_all
    positivity
  · simp_all

theorem mass_choose_all {K N d x : ℕ} (hK : K ≤ N) (hd : d ≤ N) (hx : x ≤ d) :
    mass K N d x = (K.choose x : ℝ) * (N-K).choose (d-x) / N.choose d := by
  by_cases hc : Compatible K N d x
  · exact mass_choose hc
  · rw [mass, ite_eq_right hc]
    by_cases hk : x ≤ K
    · have hn : N-K < d-x := by
        unfold Compatible at hc
        omega
      rw [Nat.choose_eq_zero_of_lt hn]
      simp
    · rw [Nat.choose_eq_zero_of_lt (Nat.lt_of_not_ge hk)]
      simp

theorem mass_sum {K N d : ℕ} (hK : K ≤ N) (hd : d ≤ N) :
    ∑ x ∈ Finset.range (d+1), mass K N d x = 1 := by
  have hsum := Nat.add_choose_eq K (N-K) d
  rw [Nat.add_sub_of_le hK, Finset.Nat.sum_antidiagonal_eq_sum_range_succ_mk] at hsum
  have hc : (N.choose d : ℝ) = ∑ x ∈ Finset.range (d+1),
      (K.choose x : ℝ) * (N-K).choose (d-x) := by exact_mod_cast hsum
  calc
    _ = ∑ x ∈ Finset.range (d+1), (K.choose x : ℝ) *
        (N-K).choose (d-x) / N.choose d := by
      apply Finset.sum_congr rfl
      intro x hx
      exact mass_choose_all hK hd (by simpa using hx)
    _ = 1 := by
      rw [← Finset.sum_div, ← hc, div_self]
      exact_mod_cast (Nat.choose_pos hd).ne'

/-- Probability measure for the existence-library hypergeometric mass. -/
noncomputable def law (N : ℕ) (K d : Fin (N+1)) : ProbabilityMeasure ℕ := by
  let f : ℕ → ℝ≥0∞ := fun x ↦ ENNReal.ofReal (mass K.val N d.val x)
  have hsum : ∑ x ∈ Finset.range (d.val+1), f x = 1 := by
    rw [← ENNReal.ofReal_sum_of_nonneg (fun x _ ↦ mass_nonneg _ _ _ _),
      mass_sum (by omega : K.val ≤ N) (by omega : d.val ≤ N), ENNReal.ofReal_one]
  have hout : ∀ x ∉ Finset.range (d.val+1), f x = 0 := by
    intro x hx
    have hh : ¬ Compatible K.val N d.val x := by
      unfold Compatible
      simp at hx
      omega
    simp [f, mass, hh]
  exact ⟨(PMF.ofFinset f (Finset.range (d.val+1)) hsum hout).toMeasure, inferInstance⟩

theorem law_mass (N : ℕ) (K d : Fin (N+1)) (x : ℕ) :
    (law N K d : Measure ℕ).real {x} = mass K.val N d.val x := by
  unfold law
  simp only [ProbabilityMeasure.coe_mk, measureReal_def, PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _),
    PMF.ofFinset_apply]
  exact ENNReal.toReal_ofReal (mass_nonneg _ _ _ _)

/-- On a fixed finite population, every likelihood maximizer eventually belongs
to the true distribution's alias class. Neither margin labels nor aliases
are asserted identifiable. All held-margin subgrids inherit the exclusion. -/
theorem fixedPopulation_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ K' d' : Fin (N+1),
      (∃ x : ℕ, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K'.val N d'.val x) →
      likelihood K'.val N d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω) := by
  classical
  let F := (Finset.range (d.val+1)).filter (fun x ↦ Compatible K.val N d.val x)
  let μ := law N K d
  have hp : ∀ a ∈ F, 0 < (μ : Measure ℕ).real {a} := by
    intro a ha
    rw [law_mass]
    exact (mass_pos_iff _ _ _ _).mpr (Finset.mem_filter.mp ha).2
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ a ∈ F, (law N K d : Measure ℕ).real {a} = 1
    simp_rw [law_mass]
    unfold F
    rw [Finset.sum_filter]
    have he : ∀ x ∈ Finset.range (d.val+1),
        (if Compatible K.val N d.val x then mass K.val N d.val x else 0) =
          mass K.val N d.val x := by
      intro x _
      by_cases h : Compatible K.val N d.val x <;> simp [mass,h]
    rw [Finset.sum_congr rfl he]
    exact mass_sum (by omega) (by omega)
  let C := (Finset.univ : Finset (Fin (N+1) × Fin (N+1))).image
    (fun p ↦ law N p.1 p.2)
  have h := Lattice.finite_grid_recovery μ s F hp hF C
  filter_upwards [h] with ω hw
  filter_upwards [hw] with n hn
  intro K' d' hne
  have hm : law N K' d' ∈ C := Finset.mem_image.mpr ⟨(K',d'),Finset.mem_univ _,rfl⟩
  obtain ⟨x,hx,hneq⟩ := hne
  have hxF : x ∈ F := Finset.mem_filter.mpr
    ⟨Finset.mem_range.mpr (by have := hx.2.2.2.1; omega),hx⟩
  have hh := hn (law N K' d') hm ⟨x,hxF,by rw [law_mass, law_mass]; exact hneq⟩
  unfold Lattice.massLikelihood at hh
  change (∏ i : Fin n, (law N K' d' : Measure ℕ).real {s.obs i ω}) <
    ∏ i : Fin n, (law N K d : Measure ℕ).real {s.obs i ω} at hh
  simp_rw [law_mass] at hh
  exact hh

end Asymptotics.HypergeometricCells
end
