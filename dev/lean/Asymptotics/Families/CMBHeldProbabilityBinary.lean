module

public import Asymptotics.Families.SingularDiscreteDesign
import all Asymptotics.Families.CMBAtoms

set_option linter.style.header false

public section

open Real MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal unitInterval

namespace Asymptotics.CMBHeldProbabilityBinary
open CMBAtoms
open UnivariateML.Discrete3CMB

theorem third_cell_bound (η ν : ℝ) (hv : 0 ≤ ν) (N : ℕ) (hN : 2 ≤ N) :
    exp (2*η)*(lawNat N η ν).real {0} ≤ (lawNat N η ν).real {2} := by
  let k : Fin (N+1) := ⟨2,by omega⟩
  change exp (2*η)*(lawNat N η ν).real {(0:Fin (N+1)).val} ≤
    (lawNat N η ν).real {k.val}
  rw [lawNat_mass,lawNat_mass]
  unfold cellMass
  have hden : 0 < ∑ j : Fin (N+1), weight N η ν j :=
    Finset.sum_pos (fun j _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩
  rw [← mul_div_assoc]
  apply (div_le_div_iff_of_pos_right hden).mpr
  unfold weight height
  norm_num [k]
  have hl : 0 ≤ log (N.choose 2 : ℝ) :=
    log_nonneg (by exact_mod_cast Nat.choose_pos hN)
  linarith [mul_nonneg hv hl]

theorem larger_size_separation (η : ℝ) :
    ∃ δ > 0, ∀ N ≥ 2, ∀ ν ≥ 0, ∃ k ∈ Finset.Iic (1:ℕ),
      δ ≤ |(lawNat N η ν).real {k}-(lawNat 1 η 0).real {k}| := by
  let P := lawNat 1 η 0
  let a := P.real {0}
  let b := P.real {1}
  have ha : 0 < a := by
    change 0 < P.real {(0:Fin 2).val}
    rw [show P = lawNat 1 η 0 from rfl,lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hab : a+b=1 := by
    change (lawNat 1 η 0).real {(0:Fin 2).val} +
      (lawNat 1 η 0).real {(1:Fin 2).val}=1
    rw [lawNat_mass,lawNat_mass]
    simpa [Fin.sum_univ_two] using cellMass_sum 1 η 0
  let c := exp (2*η)
  let δ := min (a/2) (c*a/8)
  have hc : 0 < c := exp_pos _
  refine ⟨δ,lt_min (by positivity) (by positivity),?_⟩
  intro N hN ν hv
  by_contra! h
  let Q := lawNat N η ν
  have h0 := h 0 (by simp)
  have h1 := h 1 (by simp)
  change |Q.real {0}-a| < δ at h0
  change |Q.real {1}-b| < δ at h1
  have he := sum_measureReal_singleton (μ := Q) (s := ({0,1,2}:Finset ℕ))
  simp at he
  have hs : Q.real {0}+Q.real {1}+Q.real {2} ≤ 1 := by
    rw [add_assoc,he]
    exact measureReal_le_one
  have h2 : Q.real {2} < 2*δ := by
    linarith [neg_lt_of_abs_lt h0,neg_lt_of_abs_lt h1]
  have hq : a/2 < Q.real {0} := by
    linarith [neg_lt_of_abs_lt h0,min_le_left (a/2) (c*a/8)]
  have hh := third_cell_bound η ν hv N hN
  change c*Q.real {0} ≤ Q.real {2} at hh
  have hd : δ ≤ c*a/8 := min_le_right _ _
  have hj := mul_lt_mul_of_pos_left hq hc
  nlinarith

theorem size_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (η ν : ℝ) (sample : IIDSample P (lawNat 1 η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ N : ℕ, N ≠ 1 → ∀ v ≥ 0,
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat N η v,inferInstance⟩ : ProbabilityMeasure ℕ) <
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat 1 η ν,inferInstance⟩ : ProbabilityMeasure ℕ) := by
  have he : lawNat 1 η ν = lawNat 1 η 0 := by
    rw [CMBBinary.binary_law_eq,CMBBinary.binary_law_eq]
  let F := Finset.Iic (1:ℕ)
  let μ : ProbabilityMeasure ℕ := ⟨lawNat 1 η ν,inferInstance⟩
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ N : ℕ, N ≠ 1 ∧ ∃ v : ℝ,
    0 ≤ v ∧ q = ⟨lawNat N η v,inferInstance⟩}
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    let j : Fin 2 := ⟨k,by have := Finset.mem_Iic.mp hk; omega⟩
    change 0 < (lawNat 1 η ν).real {j.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hF : (μ : Measure ℕ).real F = 1 := by
    have hf : F = {0,1} := by ext k; simp [F]; omega
    rw [hf,← sum_measureReal_singleton,Finset.sum_pair (by decide : (0:ℕ) ≠ 1)]
    change (lawNat 1 η ν).real {(0:Fin 2).val} +
      (lawNat 1 η ν).real {(1:Fin 2).val}=1
    rw [lawNat_mass,lawNat_mass]
    simpa [Fin.sum_univ_two] using cellMass_sum 1 η ν
  obtain ⟨δ,hδ,hsep⟩ := larger_size_separation η
  let ε := min δ ((μ : Measure ℕ).real {1})
  have hε : 0 < ε := lt_min hδ (hpos 1 (by simp [F]))
  have hgap : ∀ q ∈ C, ∃ k ∈ F, ε ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    intro q hq
    obtain ⟨N,hN,v,hv,rfl⟩ := hq
    by_cases hz : N=0
    · subst N
      refine ⟨1,by simp [F],?_⟩
      change ε ≤ |(lawNat 0 η v).real {1}-(μ : Measure ℕ).real {1}|
      rw [SingularDiscreteDesign.cmb_size_zero]
      simp
      exact min_le_right _ _
    · obtain ⟨k,hk,hk'⟩ := hsep N (by omega) v hv
      refine ⟨k,hk,(min_le_left _ _).trans ?_⟩
      change δ ≤ |(lawNat N η v).real {k}-(lawNat 1 η ν).real {k}|
      rwa [he]
  filter_upwards [Lattice.uniform_finite_support_recovery μ sample F hpos hF C ε hε hgap]
    with ω hw
  filter_upwards [hw] with n hn
  intro N hN v hv
  exact hn _ ⟨N,hN,v,hv,rfl⟩

end Asymptotics.CMBHeldProbabilityBinary
end
