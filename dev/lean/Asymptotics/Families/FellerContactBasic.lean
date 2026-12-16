module

public import Asymptotics.Families.GB2PowerConfine
public import Asymptotics.Threshold.ContactLimit

set_option linter.style.header false

/-!
# Feller–Pareto likelihood at unit lower power

The nuisance is the upper shape or the physical scale. The excess
log likelihood includes its right limit at zero.

## Deviations

Only fixed lower power one is considered. The general GB2 coordinate
order is power, lower shape, upper shape, scale.
-/

@[expose] public section

open Set Real

namespace Asymptotics.FellerContact

noncomputable def ell (p : GB2.Parameter) (i : Fin 4) (y t : ℝ) :=
  let b := Function.update (fun j ↦ p j) i t
  log (b 0) - UnivariateML.Beta.logBeta (b 1, b 2) - log (b 3) -
    (b 1 + b 2) * log (1 + (y / b 3) ^ (b 0))

end Asymptotics.FellerContact

end
