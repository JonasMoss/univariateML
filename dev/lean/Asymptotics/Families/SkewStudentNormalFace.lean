module

public import Asymptotics.Families.SkewStudentClosure
public import Asymptotics.Families.SkewNormalInteriorLocal

@[expose] public section

open Real Set
namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (millsRatio)

/-- At symmetry the two nuisance scores are collinear even when the
inverse-df coordinate is added. A positive-definite ordinary four-dimensional
information theorem cannot hold there. -/
theorem symmetry_location_skew_dependency (p : V) (hp : p 2=0) (x : ℝ) :
    scoreCoord x p 2 = (p 1*millsRatio 0)*scoreCoord x p 0 := by
  simp [scoreCoord,u,hp]
  by_cases h : p 1=0
  · simp [z,h]
  · field_simp

end Asymptotics.SkewNormalInterior
