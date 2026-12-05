module

public import Asymptotics.Families.CMBCells2
public import Asymptotics.Lattice.UniformCells
import all Asymptotics.Lattice.Cells
import all Asymptotics.Families.CMBAtoms
import all UnivariateML.Family.Discrete3CMB

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

theorem freePair_chart {N : ℕ} (hN : 2≤N) (η u v w : ℝ)
    (a b : Fin (N+1)) (hab : a≠b)
    (ha0 : u*a.val+v*height N a+w=0)
    (hb0 : u*b.val+v*height N b+w=0)
    (hneg : ∀ j : Fin (N+1), j≠a → j≠b → u*j.val+v*height N j+w<0) :
    let p := Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ t : ℝ,
      (lawNat N (η+t*u) (t*v)).real {a.val} = (1-l)*(1-p) ∧
      (lawNat N (η+t*u) (t*v)).real {b.val} = (1-l)*p := by
  classical
  intro p
  let F : Finset (Fin (N+1)) := {a,b}
  let base := fun j : Fin (N+1) ↦ η*j.val
  let slope := fun j : Fin (N+1) ↦ u*j.val+v*height N j+w
  have hzero : ∀ j ∈ F, slope j=0 := by
    intro j hj
    simp only [F,Finset.mem_insert,Finset.mem_singleton] at hj
    rcases hj with rfl | rfl <;> simp [slope,ha0,hb0]
  have hneg' : ∀ j ∉ F, slope j<0 := by
    intro j hj
    simp only [F,Finset.mem_insert,Finset.mem_singleton,not_or] at hj
    exact hneg j hj.1 hj.2
  have hrel (t : ℝ) (j : Fin (N+1)) :
      rayMass base slope t j = cellMass N (η+t*u) (t*v) j := by
    have hw (k : Fin (N+1)) :
      Real.exp (base k+t*slope k) = Real.exp (t*w)*weight N (η+t*u) (t*v) k := by
      rw [weight,← Real.exp_add]
      congr 1
      dsimp [base,slope]
      ring
    unfold rayMass cellMass
    simp_rw [hw,← Finset.mul_sum]
    exact mul_div_mul_left _ _ (Real.exp_pos _).ne'
  have hd : (∑ j ∈ F, Real.exp (base j)) = Real.exp (η*a.val)+Real.exp (η*b.val) := by
    simp [F,Finset.sum_insert,hab,base]
  have ha := exposed_mass base slope F a (by simp [F]) hzero hneg'
  have hb := exposed_mass base slope F b (by simp [F]) hzero hneg'
  rw [hd] at ha hb
  simp_rw [hrel] at ha hb
  let f : ℝ → ℝ := fun t ↦ cellMass N (η+t*u) (t*v) a+cellMass N (η+t*u) (t*v) b
  have ht : Tendsto f atTop (𝓝 1) := by
    have he : Real.exp (base a)/(Real.exp (η*a.val)+Real.exp (η*b.val))+
      Real.exp (base b)/(Real.exp (η*a.val)+Real.exp (η*b.val))=1 := by
      dsimp [base]
      rw [← add_div,div_self]
      positivity
    rw [← he]
    exact ha.add hb
  obtain ⟨j,hja,hjb⟩ := pair_proper hN a b
  have hf_lt (ν : ℝ) : f ν<1 := by
    have hsum : f ν+cellMass N (η+ν*u) (ν*v) j ≤ 1 := by
      unfold f
      rw [← cellMass_sum N (η+ν*u) (ν*v),← Finset.sum_pair hab,add_comm,← Finset.sum_insert
        (show j∉F by simp [F,hja,hjb])]
      exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun k _ _ ↦ (cellMass_pos _ _ _ _).le)
    linarith [cellMass_pos N (η+ν*u) (ν*v) j]
  have hf : Continuous f := by
    unfold f cellMass weight
    have hc (k : Fin (N+1)) : Continuous (fun ν : ℝ ↦ Real.exp ((η+ν*u)*k.val+ν*v*height N k) /
        ∑ j : Fin (N+1), Real.exp ((η+ν*u)*j.val+ν*v*height N j)) := by
      apply Continuous.div (by fun_prop) (by fun_prop)
      intro ν
      exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'
    exact (hc a).add (hc b)
  have hsup : IsLUB (range f) 1 := by
    refine ⟨?_,?_⟩
    · rintro _ ⟨ν,rfl⟩
      exact (hf_lt ν).le
    · intro M hM
      exact le_of_tendsto ht (Eventually.of_forall fun t ↦ hM ⟨t,rfl⟩)
  refine ⟨1-f 0,sub_pos.mpr (hf_lt 0),?_⟩
  intro l hl
  obtain ⟨ν,hν⟩ := Lattice.leakage_chart_of_sup f hf hsup 0 (hf_lt 0) l hl
  have hratio : cellMass N (η+ν*u) (ν*v) a*Real.exp (η*b.val) =
      cellMass N (η+ν*u) (ν*v) b*Real.exp (η*a.val) := by
    unfold cellMass
    rw [div_mul_eq_mul_div,div_mul_eq_mul_div,weight,weight,← Real.exp_add,← Real.exp_add]
    congr 2
    linear_combination ν*(ha0-hb0)
  have hpden : 0 < Real.exp (η*a.val)+Real.exp (η*b.val) := by positivity
  have hsum : cellMass N (η+ν*u) (ν*v) a+cellMass N (η+ν*u) (ν*v) b=1-l := hν
  refine ⟨ν,?_ ,?_⟩
  · rw [lawNat_mass]
    dsimp [p]
    apply (mul_right_cancel₀ hpden.ne')
    field_simp
    nlinarith only [hratio,hsum,congrArg (fun q : ℝ ↦ q*Real.exp (η*a.val)) hsum]
  · rw [lawNat_mass]
    dsimp [p]
    apply (mul_right_cancel₀ hpden.ne')
    field_simp
    nlinarith only [hratio,hsum,congrArg (fun q : ℝ ↦ q*Real.exp (η*b.val)) hsum]

open scoped unitInterval

/-- Exact leakage at any adjacent pair with either integer size held or
allowed to vary. -/
theorem adjacent_chart {N c : ℕ} (hN : 2≤N) (hc : c<N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ η ν : ℝ,
      (lawNat N η ν).real {c}=(1-l)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {c+1}=(1-l)*(p:ℝ) := by
  let a : Fin (N+1) := ⟨c,by omega⟩
  let b : Fin (N+1) := ⟨c+1,by omega⟩
  have hab : a≠b := by
    intro he
    have hh := congrArg Fin.val he
    dsimp [a,b] at hh
    omega
  let η := Real.log ((p:ℝ)/(1-(p:ℝ)))
  let u := -edgeSlope N c
  let w := edgeSlope N c*c-Real.log (N.choose c:ℝ)
  have he (j : Fin (N+1)) : u*j.val+1*height N j+w=edgeExposure N c j :=
    (edgeExposure_affine N c j).symm
  have ha : u*a.val+1*height N a+w=0 := by
    rw [he]
    exact (edgeExposure_sign hc a).2.mpr (Or.inl rfl)
  have hb : u*b.val+1*height N b+w=0 := by
    rw [he]
    exact (edgeExposure_sign hc b).2.mpr (Or.inr rfl)
  have hn (j : Fin (N+1)) (hja : j≠a) (hjb : j≠b) :
      u*j.val+1*height N j+w<0 := by
    rw [he]
    apply edgeExposure_neg hc
    rintro (hh|hh)
    · exact hja (Fin.ext hh)
    · exact hjb (Fin.ext hh)
  obtain ⟨ε,hε,hchart⟩ := freePair_chart hN η u 1 w a b hab ha hb hn
  have hratio : Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))=(p:ℝ) := by
    have hx : Real.exp η=(p:ℝ)/(1-(p:ℝ)) := Real.exp_log (div_pos hp.1 (sub_pos.mpr hp.2))
    have h : η*b.val=η*a.val+η := by
      dsimp [a,b]
      push_cast
      ring
    rw [h,Real.exp_add,hx]
    have hden : 0<Real.exp (η*a.val) := Real.exp_pos _
    field_simp [hden.ne',sub_ne_zero.mpr hp.2.ne']
    <;> ring
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨t,ha,hb⟩ := hchart l hl
  rw [hratio] at ha hb
  exact ⟨η+t*u,t*1,ha,hb⟩

/-- Arbitrary interior endpoint weight; the log odds is selected to
match the truth and held throughout the dispersion escape. -/
theorem endpoint_chart {N : ℕ} (hN : 2≤N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ η ν : ℝ,
      (lawNat N η ν).real {0}=(1-l)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {N}=(1-l)*(p:ℝ) := by
  let η := Real.log ((p:ℝ)/(1-(p:ℝ)))/(N:ℝ)
  have hN0 : (N:ℝ)≠0 := by positivity
  have h : η*N=Real.log ((p:ℝ)/(1-(p:ℝ))) := by
    dsimp [η]
    field_simp
  have he : Real.exp (η*N)/(1+Real.exp (η*N))=(p:ℝ) := by
    rw [h,Real.exp_log (div_pos hp.1 (sub_pos.mpr hp.2))]
    field_simp [sub_ne_zero.mpr hp.2.ne']
    <;> ring
  obtain ⟨ε,hε,hchart⟩ := heldEndpoint_chart hN η
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨ν,ha,hb⟩ := hchart l hl
  rw [he] at ha hb
  exact ⟨η,ν,ha,hb⟩

end Asymptotics.CMBAtoms
end
