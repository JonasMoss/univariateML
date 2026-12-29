module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Families.FKMLContactRegularScore
public import Asymptotics.Families.FKMLContactGapRows
public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-! # FKML scale and opposite-shape scores at fixed contact, issue #142 -/

@[expose] public section
noncomputable section
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

abbrev V := EuclideanSpace ℝ (Fin 2)

def pairScore (t u : ℝ) : V := !₂[anchoredScore t u,rightScore 1 t u]

def info (t : ℝ) := scoreCovariance unitLaw (pairScore t)

end Asymptotics.FKMLContact.Triple
