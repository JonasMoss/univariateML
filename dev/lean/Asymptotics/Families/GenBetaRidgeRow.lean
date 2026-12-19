module

public import Asymptotics.Families.GenBetaRidgeStationary

set_option linter.style.header false

/-! # A common index for the bulk and the ridge scan

Index zero denotes the exponential rate score. Positive indices
are powers, so the stationary covariance uses log differences.

## Deviations

These definitions describe single observations and the target
covariance. They do not assume Gaussianity of the sample.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

def scoreOne (a y : ℝ) := sqrt a * (kernel (a * y) + center (1 / a)) / sqrt info

def row (a y : ℝ) := if a = 0 then 1 - y else scoreOne a y

def targetCov (a b : ℝ) : ℝ :=
  if a = 0 then (if b = 0 then 1 else 0)
  else if b = 0 then 0 else corr (log b - log a)

end
end Asymptotics.GenBetaRidge
end
