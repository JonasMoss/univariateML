module

public import Asymptotics.Families.FKMLContactGapTriple
public import Asymptotics.Families.FKMLRegularFlux
import Mathlib.Tactic

set_option linter.style.header false

/-! # A physical scale step at the anchored FKML endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

def shifted (t : ℝ) (z : V) : Chart := ((1+z 0,1+z 0),1,t+z 1)

def step (z : V) : ScoreSpace := !₂[z 0,log (1+z 0),0,z 1]

theorem move_step (t : ℝ) {z : V} (hz : 0 < 1+z 0) :
    move (trueParam 1 t) (step z) = shifted t z := by
  simp [move,trueParam,step,shifted,Real.exp_log hz]

end Asymptotics.FKMLContact.Triple
