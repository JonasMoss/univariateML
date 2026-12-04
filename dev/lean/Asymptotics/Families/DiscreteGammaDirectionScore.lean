module

public import Asymptotics.Families.DiscreteGammaDirectional
public import Asymptotics.Families.DiscreteGammaScore
import all Asymptotics.Families.DiscreteGammaRegular
import all UnivariateML.Family.Discrete3DGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem directional_score_linear {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0 =
      h.1*deriv (fun t : ℝ ↦ jointLog k (p+t • (1,0))) 0 +
      h.2*deriv (fun t : ℝ ↦ jointLog k (p+t • (0,1))) 0 := by
  let ν := gammaMeasure p.1 p.2
  let := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  let ρ := ν.restrict (physicalCell k)
  let T := Asymptotics.Gamma.directionStatistic h
  let T1 := Asymptotics.Gamma.directionStatistic (1,0)
  let T2 := Asymptotics.Gamma.directionStatistic (0,1)
  have hT : T = fun x ↦ h.1*T1 x+h.2*T2 x := by
    funext x
    unfold T T1 T2 Asymptotics.Gamma.directionStatistic
    ring
  have hi := (Asymptotics.Gamma.directional_partition_moments hp (1,0)).1.integrable (by norm_num)
  have hj := (Asymptotics.Gamma.directional_partition_moments hp (0,1)).1.integrable (by norm_num)
  have hI (μ : Measure ℝ) (hi' : Integrable T1 μ) (hj' : Integrable T2 μ) :
      (∫ x,T x ∂μ)=h.1*(∫ x,T1 x ∂μ)+h.2*(∫ x,T2 x ∂μ) := by
    rw [hT]
    have he : (∫ x,h.1*T1 x+h.2*T2 x ∂μ)=
        (∫ x,h.1*T1 x ∂μ)+∫ x,h.2*T2 x ∂μ :=
      integral_add (hi'.const_mul _) (hj'.const_mul _)
    rw [he,integral_const_mul,integral_const_mul]
  rw [(cell_directional_moments (p:=p) (h:=h) hp k).1,
    (cell_directional_moments (p:=p) (h:=(1,0)) hp k).1,
    (cell_directional_moments (p:=p) (h:=(0,1)) hp k).1]
  change (∫ x,T x ∂ρ)/ρ.real univ-(∫ x,T x ∂ν) =
    h.1*((∫ x,T1 x ∂ρ)/ρ.real univ-(∫ x,T1 x ∂ν))+
    h.2*((∫ x,T2 x ∂ρ)/ρ.real univ-(∫ x,T2 x ∂ν))
  rw [hI ρ hi.integrableOn hj.integrableOn,hI ν hi hj]
  ring

theorem shape_directional_score {p : Param} (_hp : p ∈ jointDomain) (k : ℕ) :
    deriv (fun t : ℝ ↦ jointLog k (p+t • (1,0))) 0=shapeScore p.1 p.2 k 0 := by
  have he : (fun t : ℝ ↦ jointLog k (p+t • (1,0))) =
      fun t ↦ Real.log (cellProb (p.1+t) p.2 k) := by
    funext t
    simp [jointLog,Prod.smul_mk,smul_eq_mul]
  rw [he,deriv_comp_const_add (f:=fun t ↦ Real.log (cellProb t p.2 k))]
  simp [shapeScore]

theorem rate_directional_score {p : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    deriv (fun t : ℝ ↦ jointLog k (p+t • (0,1))) 0=rateScore p.1 (Real.log p.2) k 0/p.2 := by
  have hr : 0<p.2 := hp.2
  have h := logRate_derivative hp.1 k (Real.log p.2)
  have hh := h.comp p.2 (Real.hasDerivAt_log hr.ne')
  have he : (fun v : ℝ ↦ Real.log (cellProb p.1 v k)) =ᶠ[𝓝 p.2]
      (logRate p.1 k ∘ Real.log) := by
    filter_upwards [Ioi_mem_nhds hr] with v hv
    simp [logRate,Function.comp_apply,Real.exp_log hv]
  have hd := hh.congr_of_eventuallyEq he
  have hder := hd.deriv
  have he' : (fun t : ℝ ↦ jointLog k (p+t • (0,1))) =
      fun t ↦ Real.log (cellProb p.1 (p.2+t) k) := by
    funext t
    simp [jointLog,Prod.smul_mk,smul_eq_mul]
  rw [he',deriv_comp_const_add (f:=fun t ↦ Real.log (cellProb p.1 t k))]
  rw [add_zero,hder]
  rw [rateScore]
  change _ = deriv (logRate p.1 k) (Real.log p.2)/p.2
  rw [h.deriv]
  rfl

theorem directional_score_eq {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0 =
      ⟪jointScore p.1 p.2 k,(!₂[h.1,h.2] : V)⟫_ℝ := by
  rw [directional_score_linear hp,shape_directional_score hp,rate_directional_score hp]
  simp [PiLp.inner_apply,Fin.sum_univ_two,jointScore]

theorem expected_directional_hessian {p h : Param} (hp : p ∈ jointDomain) :
    (∫ k, iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0 ∂law p.1 p.2) =
      -⟪op (information p.1 p.2) (!₂[h.1,h.2] : V),(!₂[h.1,h.2] : V)⟫_ℝ := by
  rw [(cell_directional_information (p:=p) (h:=h) hp).2]
  simp_rw [directional_score_eq hp]
  rw [jointScore_variance hp.1 hp.2]

end Asymptotics.DiscreteGamma

end
