module

public import Asymptotics.Families.CMPAtoms
import all Asymptotics.Families.CMPAtoms
public import Asymptotics.Lattice.TwoPoint
import all UnivariateML.Family.CMP
import all Asymptotics.Lattice.Cells

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.CMP

namespace Asymptotics.CMPAtoms

/-- An adjacent ray retains its conditional odds exactly at every
finite parameter, with both limiting cells positive. -/
theorem adjacent_pair_chart (c : ℕ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ η ν, ∃ h : (η,ν) ∈ domain,
      (law η ν h : Measure ℕ).real {c} = (1-l)*(1-(p:ℝ)) ∧
      (law η ν h : Measure ℕ).real {c+1} = (1-l)*(p:ℝ) ∧
      η = Real.log ((p:ℝ)/(1-(p:ℝ)))+ν*Real.log ((c:ℝ)+1) := by
  let s := Real.log ((c:ℝ)+1)
  let e := Real.log ((p:ℝ)/(1-(p:ℝ)))+s
  let f : ℝ → ℝ := fun t ↦ cellMass (e+t*s) (1+t) c+cellMass (e+t*s) (1+t) (c+1)
  have hratio (t : ℝ) : weight (e+t*s) (1+t) (c+1) =
      ((p:ℝ)/(1-(p:ℝ)))*weight (e+t*s) (1+t) c := by
    have hpos : 0 < (p:ℝ)/(1-(p:ℝ)) := div_pos hp.1 (sub_pos.mpr hp.2)
    rw [← Real.exp_log hpos,weight,weight,← Real.exp_add,logFactorial_succ,Nat.cast_succ]
    congr 1
    dsimp [e,s]
    ring
  have he : weight e 1 (c+1) = ((p:ℝ)/(1-(p:ℝ)))*weight e 1 c := by
    simpa using hratio 0
  have hden : 0 < weight e 1 c+weight e 1 (c+1) := by unfold weight; positivity
  have hbase : weight e 1 c/(weight e 1 c+weight e 1 (c+1))=1-(p:ℝ) := by
    rw [he]
    field_simp [show weight e 1 c ≠ 0 by unfold weight; positivity,sub_ne_zero.mpr hp.2.ne']
    ring
  have hbase' : weight e 1 (c+1)/(weight e 1 c+weight e 1 (c+1))=(p:ℝ) := by
    have hh := hbase
    have hs : weight e 1 c/(weight e 1 c+weight e 1 (c+1))+
        weight e 1 (c+1)/(weight e 1 c+weight e 1 (c+1))=1 := by
      rw [← add_div,div_self hden.ne']
    linarith
  have ha := UnivariateML.Discrete4CMP.adjacent_path c e c
  have hb := UnivariateML.Discrete4CMP.adjacent_path c e (c+1)
  have ha' : Tendsto (fun t : ℝ ↦ cellMass (e+t*s) (1+t) c) atTop (𝓝 (1-(p:ℝ))) := by
    simpa [cellMass,likelihood,Real.exp_ne_zero,Real.log_exp,s,hbase] using ha
  have hb' : Tendsto (fun t : ℝ ↦ cellMass (e+t*s) (1+t) (c+1)) atTop (𝓝 (p:ℝ)) := by
    simpa [cellMass,likelihood,Real.exp_ne_zero,Real.log_exp,s,hbase'] using hb
  have ht : Tendsto f atTop (𝓝 1) := by simpa [f] using ha'.add hb'
  have hlt (t : ℝ) (ht : 0≤t) : f t<1 := by
    let h : (e+t*s,1+t) ∈ domain := Or.inl (by linarith)
    let μ := law (e+t*s) (1+t) h
    have hs := measureReal_le_one (μ := (μ : Measure ℕ)) (s := ({c}:Set ℕ) ∪ {c+1} ∪ {c+2})
    rw [measureReal_union (by simp : Disjoint (({c}:Set ℕ)∪{c+1}) {c+2}) (measurableSet_singleton _),
      measureReal_union (by simp) (measurableSet_singleton _)] at hs
    change (law (e+t*s) (1+t) h : Measure ℕ).real {c}+
      (law (e+t*s) (1+t) h : Measure ℕ).real {c+1}+
        (law (e+t*s) (1+t) h : Measure ℕ).real {c+2}≤1 at hs
    simp_rw [law_mass] at hs
    have hpos := (probability_pos_lt_one _ h (c+2)).1
    change 0 < cellMass (e+t*s) (1+t) (c+2) at hpos
    dsimp [f]
    linarith
  refine ⟨1-f 0,sub_pos.mpr (hlt 0 le_rfl),?_⟩
  intro l hl
  obtain ⟨T,hT,hfT⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  have hc : ContinuousOn f (Icc 0 T) := by
    intro u hu
    have hν : 0<1+u := by linarith [hu.1]
    have hcont : ContinuousAt (fun t : ℝ ↦ (e+t*s,1+t)) u := by fun_prop
    have h1 := ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cellMass p.1 p.2 c)
      (f := fun t : ℝ ↦ (e+t*s,1+t)) (cellMass_continuousAt (η := e+u*s) hν c) hcont
    have h2 := ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cellMass p.1 p.2 (c+1))
      (f := fun t : ℝ ↦ (e+t*s,1+t)) (cellMass_continuousAt (η := e+u*s) hν (c+1)) hcont
    exact (h1.add h2).continuousWithinAt
  obtain ⟨t,ht,heq⟩ := intermediate_value_Icc hT.le hc
    (show 1-l ∈ Icc (f 0) (f T) from ⟨by linarith [hl.2],hfT.le⟩)
  let h : (e+t*s,1+t) ∈ domain := Or.inl (by linarith [ht.1])
  have hratio' : cellMass (e+t*s) (1+t) (c+1) =
      ((p:ℝ)/(1-(p:ℝ)))*cellMass (e+t*s) (1+t) c := by
    unfold cellMass
    rw [hratio,mul_div_assoc]
  have hs : cellMass (e+t*s) (1+t) c+cellMass (e+t*s) (1+t) (c+1)=1-l := heq
  have h' := (eq_div_iff (sub_pos.mpr hp.2).ne').mp (show
    cellMass (e+t*s) (1+t) (c+1) = ((p:ℝ)*cellMass (e+t*s) (1+t) c)/(1-(p:ℝ)) by
      rw [hratio',div_mul_eq_mul_div])
  refine ⟨e+t*s,1+t,h,?_ ,?_ ,?_⟩
  · rw [law_mass]
    nlinarith [congrArg (fun x : ℝ ↦ x*(1-(p:ℝ))) hs]
  · rw [law_mass]
    nlinarith [congrArg (fun x : ℝ ↦ x*(p:ℝ)) hs]
  · dsimp [e,s]
    ring

end Asymptotics.CMPAtoms
end
