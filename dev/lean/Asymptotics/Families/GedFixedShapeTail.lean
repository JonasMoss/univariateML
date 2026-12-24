module
public import Asymptotics.Families.GedFixedShapeMean
public import Asymptotics.Families.GedCuspScalarTail

set_option linter.style.header false

/-! # Compatibility import for the fixed-shape GED likelihood

## Deviations

The former GED-specific shell estimates are retired. The MLE limit now
uses the two-piece likelihood restricted to equal rates.
-/
