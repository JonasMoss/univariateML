module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Leakage
public import Asymptotics.Families.DiscreteWeibull
public import UnivariateML.Family.Discrete4DWeibull

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteWeibullAtoms

open UnivariateML.DiscreteWeibull

theorem survival_limit {p : ℝ × ℝ} (hp : p ∈ domain) :
    Tendsto (fun k : ℕ ↦ survival k p) atTop (𝓝 0) := by
  have hl := Real.tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun k : ℕ ↦ endpoint k p) atTop atTop := by
    unfold endpoint
    exact tendsto_atTop_add_const_left atTop p.1 (hl.const_mul_atTop hp.2)
  have he := Real.tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
    (Real.tendsto_exp_atTop.comp ht))
  apply he.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with k hk
  simp [survival, hk.ne']

theorem mass_sum {p : ℝ × ℝ} (hp : p ∈ domain) : HasSum (fun k ↦ mass k p) 1 := by
  rw [hasSum_iff_tendsto_nat_of_nonneg (fun k ↦ (DiscreteWeibull.mass_pos_at hp k).le)]
  have he (n : ℕ) : ∑ k ∈ Finset.range n, mass k p = 1-survival n p := by
    induction n with
    | zero => simp [survival]
    | succ n ih =>
      rw [Finset.sum_range_succ, ih, mass]
      ring
  simp_rw [he]
  simpa using (tendsto_const_nhds (x := (1:ℝ))).sub (survival_limit hp)

noncomputable def law (p : ℝ × ℝ) (hp : p ∈ domain) : ProbabilityMeasure ℕ :=
  Lattice.countLaw (fun k ↦ mass k p) (fun k ↦ (DiscreteWeibull.mass_pos_at hp k).le) (mass_sum hp)

theorem law_mass (p : ℝ × ℝ) (hp : p ∈ domain) (k : ℕ) :
    (law p hp : Measure ℕ).real {k} = mass k p :=
  Lattice.countLaw_mass _ _ _ _

/-- Holding the positive exponent, the original survival-probability parameter
is exactly the leakage from the zero atom. -/
theorem zero_leakage_chart {β q : ℝ} (hβ : 0 < β) (hq : q ∈ Ioo 0 1) :
    ∃ a, ∃ hp : (a,β) ∈ domain, (law (a,β) hp : Measure ℕ).real {0} = 1-q := by
  let a := Real.log (-Real.log q)
  have hp : (a,β) ∈ domain := ⟨mem_univ _,hβ⟩
  refine ⟨a,hp,?_⟩
  rw [law_mass, mass_eq_rpow hq.1 hq.2 hβ]
  simp [Real.zero_rpow hβ.ne']

/-- A genuine local leakage chart for any positive collapsed cell. -/
theorem point_leakage_chart (j : ℕ) (c : ℝ) (h₁ : (j:ℝ) < c) (h₂ : c < (j:ℝ)+1) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ p, ∃ hp : p ∈ domain,
      (law p hp : Measure ℕ).real {j} = 1-q := by
  let p (β : ℝ) : ℝ × ℝ := (-β*Real.log c,β)
  let f : ℝ → ℝ := fun β ↦ mass j (p β)
  have hf : Tendsto f atTop (𝓝 1) := by
    simpa [f,p] using (UnivariateML.Discrete4DWeibull.free_point_paths j j h₁ h₂).1
  have h1 : p 1 ∈ domain := ⟨mem_univ _,zero_lt_one⟩
  have hz : f 1 < 1 := by
    let μ := law (p 1) h1
    have hsum : (μ : Measure ℕ).real {j} + (μ : Measure ℕ).real {j+1} ≤ 1 := by
      rw [← measureReal_union (by simp : Disjoint ({j}:Set ℕ) {j+1}) (measurableSet_singleton _)]
      exact measureReal_le_one
    have hmass : (μ : Measure ℕ).real {j+1} > 0 := by
      rw [law_mass]
      exact DiscreteWeibull.mass_pos_at h1 _
    rw [law_mass] at hsum
    change mass j (p 1) < 1
    linarith
  refine ⟨1-f 1,sub_pos.mpr hz,?_⟩
  intro q hq
  obtain ⟨t,ht,hft⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hf.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hpcont : Continuous p := by unfold p; fun_prop
  have hc : Continuous f := by
    unfold f mass
    exact ((DiscreteWeibull.survival_contDiff j).continuous.comp hpcont).sub
      ((DiscreteWeibull.survival_contDiff (j+1)).continuous.comp hpcont)
  obtain ⟨β,hβ,hβf⟩ := intermediate_value_Icc ht.le hc.continuousOn
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  have h : p β ∈ domain := ⟨mem_univ _,zero_lt_one.trans_le hβ.1⟩
  exact ⟨p β,h,(law_mass _ h _).trans hβf⟩

end Asymptotics.DiscreteWeibullAtoms
end
