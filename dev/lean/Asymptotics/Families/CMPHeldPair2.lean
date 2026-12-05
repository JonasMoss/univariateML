module

public import Asymptotics.Families.CMPCells2
public import Asymptotics.Lattice.FixedPair2
import all Asymptotics.Families.CMPAtoms
import all UnivariateML.Family.CMP

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal
open UnivariateML.CMP

namespace Asymptotics.CMPAtoms

noncomputable def heldPairWeight (η : ℝ) : I :=
  ⟨Real.exp η/(1+Real.exp η),⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩

noncomputable def heldEtaLaws (η : ℝ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ ν, ∃ h : (η,ν)∈domain, q=law η ν h}

/-- With lambda held, the compatible adjacent limit is 0/1 and
its mixture ratio is fixed. The leakage chart never changes lambda. -/
theorem heldPair_chart_set (η : ℝ) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈heldEtaLaws η,
      (q : Measure ℕ).real {0}=(1-l)*(1-(heldPairWeight η:ℝ)) ∧
      (q : Measure ℕ).real {1}=(1-l)*(heldPairWeight η:ℝ) := by
  let p := heldPairWeight η
  have hp : (p:ℝ)∈Ioo 0 1 := by
    change Real.exp η/(1+Real.exp η)∈Ioo 0 1
    exact ⟨by positivity,(div_lt_one (by positivity)).2 (by linarith)⟩
  have hη : Real.log ((p:ℝ)/(1-(p:ℝ)))=η := by
    change Real.log ((Real.exp η/(1+Real.exp η))/(1-Real.exp η/(1+Real.exp η)))=η
    rw [show (Real.exp η/(1+Real.exp η))/(1-Real.exp η/(1+Real.exp η))=Real.exp η by
      field_simp (discharger := positivity); ring,Real.log_exp]
  obtain ⟨ε,hε,h⟩ := adjacent_pair_chart 0 p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨a,ν,ha,h0,h1,he⟩ := h l hl
  have he' : a=η := by simpa [hη] using he
  clear he
  subst a
  exact ⟨law η ν ha,⟨ν,ha,rfl⟩,h0,h1⟩

theorem heldPair_ratio (η : ℝ) :
    ∀ q∈heldEtaLaws η, (q:Measure ℕ).real {0}*(heldPairWeight η:ℝ) =
      (q:Measure ℕ).real {1}*(1-(heldPairWeight η:ℝ)) := by
  rintro q ⟨ν,h,rfl⟩
  rw [law_mass,law_mass]
  unfold cellMass heldPairWeight
  change weight η ν 0/(∑' j, weight η ν j)*(Real.exp η/(1+Real.exp η)) =
    weight η ν 1/(∑' j, weight η ν j)*(1-Real.exp η/(1+Real.exp η))
  rw [weight_zero]
  have h1 : weight η ν 1=Real.exp η := by simp [weight,logFactorial]
  rw [h1]
  field_simp (discharger := positivity [partition_pos _ h])
  ring

theorem heldPair_closure_fit (η : ℝ) :
    let p := heldPairWeight η
    let C := heldEtaLaws η
    Lattice.pairLaw 0 1 p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=0 ∨ x i=1),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw 0 1 p) := by
  intro p C
  have hp : (p:ℝ)∈Ioo 0 1 := by
    change Real.exp η/(1+Real.exp η)∈Ioo 0 1
    exact ⟨by positivity,(div_lt_one (by positivity)).2 (by linarith)⟩
  have hpair := Lattice.fixed_pair_mem_closure_of_chart C 0 1 (by norm_num) p (heldPair_chart_set η)
  refine ⟨hpair,?_⟩
  intro n hn x hx
  exact Lattice.fixed_pair_closure_argmax C 0 1 (by norm_num) p hp hpair (heldPair_ratio η) hn x hx

end Asymptotics.CMPAtoms
end
