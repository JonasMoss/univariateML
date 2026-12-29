module

public import Asymptotics.Families.FKMLContactShiftFit
public import Asymptotics.Families.FKMLContactScaleOpposite
public import Asymptotics.Families.FKMLContactGapTrialSupport

set_option linter.style.header false

/-! # Shifted sample for a scale pinned by the FKML contact, issue #142 -/

@[expose] public section
noncomputable section
open Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Regular

def ScaleShiftSample (p u : ℕ → ℝ) (t m : ℝ) (n : ℕ) :=
  ∀ j < n, p j ∈ Ioo (0:ℝ) 1 ∧ u j ∈ Ico (0:ℝ) 1 ∧
    gap 1 t (u j) = (gap 1 t (p j)-m)/(1-m) ∧ u j ≤ (1+p j)/2

end Asymptotics.FKMLContact.Regular
