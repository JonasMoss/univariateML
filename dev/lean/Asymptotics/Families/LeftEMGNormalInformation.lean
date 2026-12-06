module
public import Asymptotics.Families.NIGBoundaryNormalInformation

set_option linter.style.header false
@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGNormalInformation

/-- Candidate standardized score in the centered mean, relative
variance and exponential mean cubed coordinates. This is a moment
identity, not a density expansion at the seam. -/
noncomputable def projection (m v t x : ℝ) :=
  m*x+v*(x^2-1)/2+t*(x^3-3*x)/3

theorem projection_mean (m v t : ℝ) :
    (∫ x,projection m v t x ∂gaussianReal 0 1)=0 := by
  have H := NIGBoundaryNormalInformation.projection_mean m v (2*t/3) 0
  convert H using 2
  funext x
  unfold projection NIGBoundaryNormalInformation.projection
  ring

theorem projection_memLp (m v t : ℝ) :
    MemLp (projection m v t) 2 (gaussianReal 0 1) := by
  convert NIGBoundaryNormalInformation.projection_memLp m v (2*t/3) 0 using 1
  funext x
  unfold projection NIGBoundaryNormalInformation.projection
  ring

theorem projection_second (m v t : ℝ) :
    (∫ x,(projection m v t x)^2 ∂gaussianReal 0 1)=m^2+v^2/2+2*t^2/3 := by
  have H := NIGBoundaryNormalInformation.projection_second m v (2*t/3) 0
  have he : projection m v t = NIGBoundaryNormalInformation.projection m v (2*t/3) 0 := by
    funext x
    unfold projection NIGBoundaryNormalInformation.projection
    ring
  rw [he,H]
  ring

#print axioms projection_second
end Asymptotics.LeftEMGNormalInformation
