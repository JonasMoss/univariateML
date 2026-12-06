module

public import Asymptotics.Families.SgedFixedShapeMoments
public import Asymptotics.Families.SgedKernelConfine

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width sideWidth law)

noncomputable def widthScore (p : Parameter) (left : Bool) (x : ℝ) :=
  (-p.1/sideWidth left p)*halfRateScore p left x

/-- Width rather than natural-rate coordinates. The diagonal
information is finite for every positive shape, including both cusp
strata, because it involves only the ordinary half-power moments. -/
theorem widthScore_moments {p : Parameter} (hp : p∈domain) (left : Bool) :
    MemLp (widthScore p left) 2 (law p) ∧
    (∫ x,widthScore p left x ∂law p)=0 ∧
    (∫ x,widthScore p left x^2 ∂law p)=
      (p.1+1)/(sideWidth left p*width p)-(width p)⁻¹^2 := by
  have hW := width_pos hp
  have hν := hp.1
  have hB : 0<sideWidth left p := by cases left <;> first | exact hp.2.2 | exact hp.2.1
  refine ⟨(halfRateScore_memLp hp left).const_mul _,?_,?_⟩
  · unfold widthScore
    rw [integral_const_mul,halfRateScore_mean hp left,mul_zero]
  · simp only [widthScore,mul_pow,integral_const_mul]
    rw [halfRateScore_second hp]
    have he : (if left then leftFraction p else rightFraction p)=sideWidth left p/width p := by
      cases left <;> rfl
    dsimp only
    rw [he]
    field_simp [hW.ne',hν.ne',hB.ne']
    <;> ring

theorem widthScore_cross {p : Parameter} (hp : p∈domain) :
    (∫ x,widthScore p true x*widthScore p false x ∂law p)= -(width p)⁻¹^2 := by
  have hW := width_pos hp
  have hν := hp.1
  have hl := hp.2.1
  have hr := hp.2.2
  have he (x : ℝ) : widthScore p true x*widthScore p false x=
      (-p.1/p.2.2.1)*(-p.1/p.2.2.2)*(halfRateScore p true x*halfRateScore p false x) := by
    unfold widthScore sideWidth
    simp only [ite_true,Bool.false_eq_true,ite_false]
    ring
  simp_rw [he]
  rw [integral_const_mul,halfRateScore_cross hp]
  unfold leftFraction rightFraction
  field_simp [hW.ne',hν.ne',hl.ne',hr.ne']
  <;> ring

end Asymptotics.SgedSubunit
end
