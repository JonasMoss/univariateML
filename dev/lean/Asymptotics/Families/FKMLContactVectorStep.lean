module

public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLRegularFlux
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale and shape steps at the anchored FKML endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

def shifted (t : ℝ) (z : V) : Chart := (((1+z 0)/(1+z 1),1+z 0),1+z 1,t+z 2)

def axis (z : V) : ScoreSpace := !₂[z 0-z 1,z 0,z 1,z 2]

def step (z : V) : ScoreSpace := !₂[(1+z 0)/(1+z 1)-1,log (1+z 0),z 1,z 2]

theorem move_step (t : ℝ) {z : V} (hz : 0 < 1+z 0) :
    move (trueParam 1 t) (step z) = shifted t z := by
  simp [move,trueParam,step,shifted,Real.exp_log hz]

end Asymptotics.FKMLContact.Vector
