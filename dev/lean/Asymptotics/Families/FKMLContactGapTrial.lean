module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore

set_option linter.style.header false

/-! # Scale trials with the FKML left contact

Issue #142. The fitted lower endpoint advances by R/n. The gap is
clipped at zero to include the contact observation.
-/

@[expose] public section
noncomputable section
open Real Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

def anchoredTrial (r t R : ℝ) (n : ℕ) (u : ℝ) :=
  anchoredScore r (cdfGap 1 r (max 0 ((gap 1 r u - R/(n:ℝ))/(1+t/√(n:ℝ)))))

end Asymptotics.FKMLContact
