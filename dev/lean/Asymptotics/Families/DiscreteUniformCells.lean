module

public import Asymptotics.Lattice.Cells
public import UnivariateML.Family.Hypergeometric
public import Mathlib.Probability.Distributions.Uniform

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open UnivariateML.DiscreteUniform

namespace Asymptotics.DiscreteUniformCells

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
/-- Exact eventual recovery of both extrema and all three MLE regimes.
The law is the uniform law on the actual finite integer interval. -/
theorem uniform_cell_exact {a b : ℤ} (hab : a ≤ b)
    (s : IIDSample P (Measure.uniformOfFinset (Finset.Icc a b))) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ _hn : 0 < n,
      let x : Fin n → ℤ := fun i ↦ s.obs i ω
      (∀ p : ℤ × ℤ,
        IsMaxOn (fun q : ℤ × ℤ ↦ likelihood x q.1 q.2) univ p ↔ p = (a,b)) ∧
      (∀ v : ℤ, IsMaxOn (likelihood x a) univ v ↔ v = b) ∧
      (∀ u : ℤ, IsMaxOn (fun j ↦ likelihood x j b) univ u ↔ u = a) := by
  classical
  let F := Finset.Icc a b
  have hF : F.Nonempty := ⟨a, Finset.mem_Icc.mpr ⟨le_rfl, hab⟩⟩
  let μ := Measure.uniformOfFinset F
  let : IsProbabilityMeasure μ := ⟨by
    rw [Measure.uniformOfFinset_apply]
    simp only [Set.mem_univ, Finset.filter_true]
    exact ENNReal.div_self (by exact_mod_cast hF.card_ne_zero) (by simp)⟩
  have hpos (c : ℤ) (hc : c ∈ F) : 0 < μ.real {c} := by
    rw [measureReal_def, Measure.uniformOfFinset_apply_singleton_of_mem hc, ENNReal.toReal_inv]
    simp only [ENNReal.toReal_natCast]
    exact inv_pos.mpr (by exact_mod_cast hF.card_pos)
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ∈ F := by
    rw [ae_all_iff]
    intro i
    rw [(s.law i).ae_iff (p := fun c ↦ c ∈ F) (by fun_prop)]
    rw [ae_iff]
    change μ (↑F : Set ℤ)ᶜ = 0
    rw [Measure.uniformOfFinset_apply]
    have hzero : ∀ c ∈ F, ¬ c ∈ (↑F : Set ℤ)ᶜ := by simp
    have hcard : ∀ d : DecidablePred (fun c : ℤ ↦ c ∈ (↑F : Set ℤ)ᶜ),
        (@Finset.filter ℤ (fun c ↦ c ∈ (↑F : Set ℤ)ᶜ) d F).card = 0 := by
      intro d
      exact Finset.card_eq_zero.mpr (Finset.filter_eq_empty_iff.mpr hzero)
    rw [hcard]
    simp
  have hocc := Lattice.eventually_full_occupancy s F hpos
  filter_upwards [hstay, hocc] with ω hs ho
  filter_upwards [ho] with n hnocc
  intro hn
  let x : Fin n → ℤ := fun i ↦ s.obs i ω
  have hc : compatible x a b := fun i ↦ Finset.mem_Icc.mp (hs i)
  have hlimits := (compatible_iff x hn a b).mp hc
  obtain ⟨i, hi, hia⟩ := hnocc a (Finset.mem_Icc.mpr ⟨le_rfl,hab⟩)
  obtain ⟨j, hj, hjb⟩ := hnocc b (Finset.mem_Icc.mpr ⟨hab,le_rfl⟩)
  have hmin : sampleMin x hn = a := by
    apply le_antisymm _ hlimits.1
    rw [← hia]
    exact Finset.min'_le _ _ (Finset.mem_image_of_mem x (Finset.mem_univ ⟨i,Finset.mem_range.mp hi⟩))
  have hmax : sampleMax x hn = b := by
    apply le_antisymm hlimits.2
    rw [← hjb]
    exact Finset.le_max' _ _ (Finset.mem_image_of_mem x (Finset.mem_univ ⟨j,Finset.mem_range.mp hj⟩))
  exact ⟨fun p ↦ by rw [joint_maximizer x hn, hmin, hmax],
    fun v ↦ by rw [held_lower_maximizer x hn hlimits.1, hmax],
    fun u ↦ by rw [held_upper_maximizer x hn hlimits.2, hmin]⟩

end Asymptotics.DiscreteUniformCells
end
