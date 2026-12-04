module

public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.Discrete3CMB
import Mathlib.Probability.ProbabilityMassFunction.Constructions

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.CMBAtoms

open UnivariateML.Discrete3CMB

noncomputable def cellMass (N : ℕ) (η ν : ℝ) (k : Fin (N+1)) : ℝ :=
  weight N η ν k / ∑ j, weight N η ν j

theorem cellMass_pos (N : ℕ) (η ν : ℝ) (k : Fin (N+1)) :
    0 < cellMass N η ν k := by
  unfold cellMass weight
  positivity

theorem cellMass_sum (N : ℕ) (η ν : ℝ) : ∑ k, cellMass N η ν k = 1 := by
  unfold cellMass
  rw [← Finset.sum_div, div_self]
  exact (Finset.sum_pos (fun k _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'

/-- The normalized finite CMB law is the one whose product likelihood is
already formalized in the existence library. -/
noncomputable def law (N : ℕ) (η ν : ℝ) : Measure (Fin (N+1)) :=
  (PMF.ofFintype (fun k ↦ ENNReal.ofReal (cellMass N η ν k)) (by
    rw [← ENNReal.ofReal_sum_of_nonneg (fun k _ ↦ (cellMass_pos N η ν k).le),
      cellMass_sum, ENNReal.ofReal_one])).toMeasure

instance law_probability (N : ℕ) (η ν : ℝ) : IsProbabilityMeasure (law N η ν) := by
  unfold law
  infer_instance

theorem law_mass (N : ℕ) (η ν : ℝ) (k : Fin (N+1)) :
    (law N η ν).real {k} = cellMass N η ν k := by
  unfold law
  rw [measureReal_def, PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _),
    PMF.ofFintype_apply, ENNReal.toReal_ofReal (cellMass_pos _ _ _ _).le]

theorem cellMass_continuous (N : ℕ) (ν : ℝ) (k : Fin (N+1)) :
    Continuous (fun η ↦ cellMass N η ν k) := by
  unfold cellMass weight
  apply Continuous.div (by fun_prop) (by fun_prop)
  intro η
  exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'

/-- Fixed dispersion, increasing negative log-odds exposes the zero cell. -/
theorem lower_atom_path (N : ℕ) (ν : ℝ) :
    Tendsto (fun t : ℝ ↦ cellMass N (-t) ν 0) atTop (𝓝 1) := by
  have h := exposed_mass (fun k : Fin (N+1) ↦ ν * height N k)
    (fun k : Fin (N+1) ↦ -(k.val : ℝ)) {0} 0 (by simp)
    (by intro j hj; simp at hj; subst j; simp)
    (by intro j hj; simp only [Finset.mem_singleton] at hj
        have hj' : 0 < j.val := by
          by_contra! h
          exact hj (Fin.ext (by change j.val = 0; omega))
        exact neg_lt_zero.mpr (by exact_mod_cast hj'))
  have he (t : ℝ) (k : Fin (N+1)) :
      weight N (-t) ν k = Real.exp (ν * height N k + t * -(k.val : ℝ)) := by
    unfold weight
    congr 1
    ring
  simp only [Finset.sum_singleton, div_self (Real.exp_pos _).ne'] at h
  simpa only [cellMass, rayMass, he] using h

/-- Fixed dispersion, increasing log-odds exposes the upper cell. -/
theorem upper_atom_path (N : ℕ) (ν : ℝ) :
    Tendsto (fun t : ℝ ↦ cellMass N t ν (Fin.last N)) atTop (𝓝 1) := by
  have h := exposed_mass (fun k : Fin (N+1) ↦ ν * height N k)
    (fun k : Fin (N+1) ↦ (k.val : ℝ) - N) {Fin.last N} (Fin.last N) (by simp)
    (by intro j hj; simp at hj; subst j; simp)
    (by intro j hj
        simp only [Finset.mem_singleton] at hj
        have hj' : j.val < N := by
          have hle := j.isLt
          by_contra! h
          exact hj (Fin.ext (by simp; omega))
        exact sub_neg.mpr (by exact_mod_cast hj'))
  simp only [Finset.sum_singleton, div_self (Real.exp_pos _).ne'] at h
  have he (t : ℝ) (k : Fin (N+1)) :
      Real.exp (ν * height N k + t * ((k.val : ℝ) - N)) =
        Real.exp (-t*N) * weight N t ν k := by
    rw [weight, ← Real.exp_add]
    congr 1
    ring
  simpa only [rayMass, he, ← Finset.mul_sum, mul_div_mul_left _ _ (Real.exp_pos _).ne',
    cellMass] using h

/-- Both atom leakage charts are surjective onto (0,1) when size is positive.
Dispersion is arbitrary, so the same paths work in all masks holding it fixed. -/
theorem leakage_charts {N : ℕ} (hN : 0 < N) (ν q : ℝ) (hq : q ∈ Ioo 0 1) :
    (∃ η, (law N η ν).real {0} = 1-q) ∧
    (∃ η, (law N η ν).real {Fin.last N} = 1-q) := by
  have hne : (0 : Fin (N+1)) ≠ Fin.last N := by
    intro h
    have he := congrArg Fin.val h
    simp at he
    omega
  have hsum (η : ℝ) : cellMass N η ν 0 + cellMass N η ν (Fin.last N) ≤ 1 := by
    rw [← cellMass_sum N η ν]
    rw [← Finset.sum_pair hne]
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun k _ _ ↦
      (cellMass_pos N η ν k).le)
  have hlo : ∀ᶠ t : ℝ in atTop, 1-q < cellMass N (-t) ν 0 ∧
      cellMass N (-t) ν (Fin.last N) < 1-q := by
    have h := lower_atom_path N ν
    filter_upwards [h.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])),
      h.eventually (Ioi_mem_nhds hq.2)] with t ht ht'
    exact ⟨ht, by linarith [hsum (-t)]⟩
  have hhi : ∀ᶠ t : ℝ in atTop, cellMass N t ν 0 < 1-q ∧
      1-q < cellMass N t ν (Fin.last N) := by
    have h := upper_atom_path N ν
    filter_upwards [h.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])),
      h.eventually (Ioi_mem_nhds hq.2)] with t ht ht'
    exact ⟨by linarith [hsum t],ht⟩
  obtain ⟨t, ht0, ht1, ht2⟩ := (eventually_gt_atTop (0 : ℝ)).and (hlo.and hhi) |>.exists
  have htl : -t ≤ t := by linarith
  obtain ⟨η, _, he⟩ := intermediate_value_Icc' htl
    (cellMass_continuous N ν 0).continuousOn (show 1-q ∈ Icc
      (cellMass N t ν 0) (cellMass N (-t) ν 0) from ⟨ht2.1.le, ht1.1.le⟩)
  obtain ⟨η', _, he'⟩ := intermediate_value_Icc htl
    (cellMass_continuous N ν (Fin.last N)).continuousOn (show 1-q ∈ Icc
      (cellMass N (-t) ν (Fin.last N)) (cellMass N t ν (Fin.last N)) from
      ⟨ht1.2.le, ht2.2.le⟩)
  exact ⟨⟨η,(law_mass _ _ _ _).trans he⟩,⟨η',(law_mass _ _ _ _).trans he'⟩⟩

/-- Put varying-size cells on one sample space. -/
noncomputable def lawNat (N : ℕ) (η ν : ℝ) : Measure ℕ :=
  (law N η ν).map Fin.val

instance lawNat_probability (N : ℕ) (η ν : ℝ) : IsProbabilityMeasure (lawNat N η ν) := by
  unfold lawNat
  exact ⟨by rw [Measure.map_apply (by fun_prop : Measurable (Fin.val : Fin (N+1) → ℕ)) MeasurableSet.univ]; simp⟩

theorem lawNat_mass (N : ℕ) (η ν : ℝ) (k : Fin (N+1)) :
    (lawNat N η ν).real {k.val} = cellMass N η ν k := by
  unfold lawNat
  rw [map_measureReal_apply (by fun_prop : Measurable (Fin.val : Fin (N+1) → ℕ))
    (measurableSet_singleton _)]
  rw [show (Fin.val : Fin (N+1) → ℕ) ⁻¹' {k.val} = {k} by
    ext j
    simp [Fin.ext_iff]]
  exact law_mass _ _ _ _

theorem lower_atom_path_nat (N : ℕ) (ν : ℝ) :
    Tendsto (fun t : ℝ ↦ (lawNat N (-t) ν).real {0}) atTop (𝓝 1) := by
  convert lower_atom_path N ν using 1
  funext t
  exact lawNat_mass N (-t) ν 0

theorem upper_atom_path_nat (N : ℕ) (ν : ℝ) :
    Tendsto (fun t : ℝ ↦ (lawNat N t ν).real {N}) atTop (𝓝 1) := by
  simpa only [← lawNat_mass N _ ν (Fin.last N), Fin.val_last] using upper_atom_path N ν

theorem leakage_charts_nat {N : ℕ} (hN : 0 < N) (ν q : ℝ) (hq : q ∈ Ioo 0 1) :
    (∃ η, (lawNat N η ν).real {0} = 1-q) ∧
    (∃ η, (lawNat N η ν).real {N} = 1-q) := by
  obtain ⟨⟨η,hη⟩,⟨η',hη'⟩⟩ := leakage_charts hN ν q hq
  rw [law_mass] at hη hη'
  exact ⟨⟨η,(lawNat_mass N η ν 0).trans hη⟩,
    ⟨η',(lawNat_mass N η' ν (Fin.last N)).trans hη'⟩⟩

/-- At a nonendpoint count, both free regular coordinates can approach the
atom and realize every sufficiently small leakage. -/
theorem interior_atom_chart {N : ℕ} (k : Fin (N+1)) (hk₀ : 0 < k.val) (hkN : k.val < N) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ η ν, (lawNat N η ν).real {k.val} = 1-q := by
  let f : ℝ × ℝ → ℝ := fun p ↦ cellMass N p.1 p.2 k
  have h := constant_interior_supremum (n := 1) (by decide) (fun _ ↦ k) hk₀ hkN
    (fun _ ↦ rfl)
  have h' : IsLUB (Set.range f) 1 ∧ ∀ p, f p < 1 := by
    simpa [f, likelihood, cellMass] using h
  have hc : Continuous f := by
    unfold f cellMass weight
    apply Continuous.div (by fun_prop) (by fun_prop)
    intro p
    exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'
  refine ⟨1-f (0,0), sub_pos.mpr (h'.2 _), ?_⟩
  intro q hq
  obtain ⟨p,hp⟩ := Lattice.leakage_chart_of_sup f hc h'.1 (0,0) (h'.2 _) q hq
  exact ⟨p.1,p.2,(lawNat_mass N p.1 p.2 k).trans hp⟩

/-- At even positive size, every fixed interior probability allows the central
point atom as dispersion grows, along an actual leakage chart. -/
theorem heldProb_atom_chart {N c : ℕ} (hN : N = 2*c) (hc : 0 < c) (η : ℝ) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ ν, (lawNat N η ν).real {c} = 1-q := by
  let k : Fin (N+1) := ⟨c, by omega⟩
  let f : ℝ → ℝ := fun ν ↦ cellMass N η ν k
  have h := even_center_supremum hN hc (n := 1) (by decide) η (fun _ ↦ k) (fun _ ↦ rfl)
  have he : likelihood (fun _ : Fin 1 ↦ k) η = f := by
    funext ν
    simp [f, likelihood, cellMass]
  simp only [he] at h
  have h' : IsLUB (Set.range f) 1 ∧ ∀ ν, f ν < 1 := h
  have hf : Continuous f := by
    unfold f cellMass weight
    apply Continuous.div (by fun_prop) (by fun_prop)
    intro ν
    exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'
  refine ⟨1-f 0, sub_pos.mpr (h'.2 _), ?_⟩
  intro q hq
  obtain ⟨ν,hν⟩ := Lattice.leakage_chart_of_sup f hf h'.1 0 (h'.2 _) q hq
  exact ⟨ν,(lawNat_mass N η ν k).trans hν⟩

end Asymptotics.CMBAtoms
end
