module

public import Asymptotics.Families.CMBCells2
public import Asymptotics.Lattice.FixedPair2
import all Asymptotics.Families.CMBAtoms
import all UnivariateML.Family.Discrete3CMB

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

/-- Actual closure fit for an exposed, equal-height pair at fixed size
and probability. All finite dispersions share the fixed mixture ratio. -/
theorem heldPair_closure_fit {N : ℕ} (hN : 2≤N) (η : ℝ)
    (a b : Fin (N+1)) (hab : a≠b) (hh : height N a=height N b)
    (sign : ℝ) (hneg : ∀ j, j≠a → j≠b → sign*(height N j-height N a)<0) :
    let p : I := ⟨Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [Real.exp_pos (η*a.val)])⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw a.val b.val p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=a.val ∨ x i=b.val),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw a.val b.val p) := by
  intro p C
  have hp : (p:ℝ)∈Ioo 0 1 := by
    change Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))∈Ioo 0 1
    exact ⟨by positivity,(div_lt_one (by positivity)).2 (by linarith [Real.exp_pos (η*a.val)])⟩
  have hne : a.val≠b.val := fun he ↦ hab (Fin.ext he)
  have hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure ℕ).real {a.val}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure ℕ).real {b.val}=(1-l)*(p:ℝ) := by
    obtain ⟨ε,hε,h⟩ := heldPair_chart hN η a b hab hh sign hneg
    refine ⟨ε,hε,?_⟩
    intro l hl
    obtain ⟨ν,ha,hb⟩ := h l hl
    exact ⟨⟨lawNat N η ν,inferInstance⟩,⟨ν,rfl⟩,ha,hb⟩
  have hpair := Lattice.fixed_pair_mem_closure_of_chart C a.val b.val hne p hchart
  refine ⟨hpair,?_⟩
  have hratio : ∀ q∈C, (q:Measure ℕ).real {a.val}*(p:ℝ) =
      (q:Measure ℕ).real {b.val}*(1-(p:ℝ)) := by
    rintro q ⟨ν,rfl⟩
    change (lawNat N η ν).real {a.val}*(p:ℝ) =
      (lawNat N η ν).real {b.val}*(1-(p:ℝ))
    rw [lawNat_mass,lawNat_mass]
    dsimp [p]
    have h := show cellMass N η ν a*Real.exp (η*b.val) =
      cellMass N η ν b*Real.exp (η*a.val) by
        unfold cellMass
        rw [div_mul_eq_mul_div,div_mul_eq_mul_div,weight,weight,hh,← Real.exp_add,← Real.exp_add]
        congr 2 <;> ring
    field_simp (discharger := positivity)
    nlinarith
  intro n hn x hx
  exact Lattice.fixed_pair_closure_argmax C a.val b.val hne p hp hpair hratio hn x hx

theorem heldEndpoint_closure_fit {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p : I := ⟨Real.exp (η*N)/(1+Real.exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw 0 N p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=0 ∨ x i=N),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw 0 N p) := by
  have hab : (0:Fin (N+1))≠Fin.last N := by
    intro h
    have he := congrArg Fin.val h
    simp at he
    omega
  have hh : height N 0=height N (Fin.last N) := by simp [height]
  have hneg (j : Fin (N+1)) (hja : j≠0) (hjb : j≠Fin.last N) :
      (-1:ℝ)*(height N j-height N 0)<0 := by
    have hchoose : 1<N.choose j.val := by
      have hp := Nat.choose_pos (Nat.le_of_lt_succ j.isLt)
      by_contra! h
      rcases Nat.choose_eq_one_iff.mp (show N.choose j.val=1 by omega) with he|he
      · exact hja (Fin.ext he)
      · exact hjb (Fin.ext he.symm)
    have hlog := Real.log_pos (show 1<(N.choose j.val:ℝ) by exact_mod_cast hchoose)
    simp only [height,Fin.val_zero,Nat.choose_zero_right,Nat.cast_one,Real.log_one,sub_zero]
    linarith
  simpa using heldPair_closure_fit hN η 0 (Fin.last N) hab hh (-1) hneg

theorem heldCenter_closure_fit {N c : ℕ} (hN : N=2*c+1) (hc : 0<c) (η : ℝ) :
    let p : I := ⟨Real.exp (η*(c+1:ℕ))/(Real.exp (η*c)+Real.exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [Real.exp_pos (η*c)])⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw c (c+1) p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=c ∨ x i=c+1),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw c (c+1) p) := by
  let a : Fin (N+1) := ⟨c,by omega⟩
  let b : Fin (N+1) := ⟨c+1,by omega⟩
  have hab : a≠b := by
    intro he
    have h := congrArg Fin.val he
    change c=c+1 at h
    omega
  have h₀ : edgeSlope N c=0 := by
    have he : N-c=c+1 := by omega
    simp [edgeSlope,he,Nat.cast_add]
  have he (k : Fin (N+1)) : edgeExposure N c k=height N k-height N a := by
    simp [edgeExposure,h₀,a,height]
  have hh : height N a=height N b := by
    have h := (edgeExposure_sign (show c<N by omega) b).2.mpr (Or.inr rfl)
    rw [he,sub_eq_zero] at h
    exact h.symm
  have hneg (j : Fin (N+1)) (ha : j≠a) (hb : j≠b) :
      (1:ℝ)*(height N j-height N a)<0 := by
    have h := edgeExposure_neg (show c<N by omega) (k := j) (by
      rintro (h|h)
      · exact ha (Fin.ext h)
      · exact hb (Fin.ext h))
    rw [he] at h
    simpa using h
  exact heldPair_closure_fit (by omega) η a b hab hh 1 hneg

end Asymptotics.CMBAtoms
end
