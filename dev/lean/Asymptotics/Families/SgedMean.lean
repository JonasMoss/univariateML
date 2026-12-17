module

public import Asymptotics.Families.SgedFreeArgmax
public import Asymptotics.Families.SgedFreeMomentsChart
public import Asymptotics.Families.SgedData

set_option linter.style.header false

/-! # SGED at uniform truth with mean held and skew free

The limiting point consists of the common mean-adjusted displacement
and the left and right temperatures. Finite fits retain the skew
fraction as well, including when both temperatures are small.

## Deviations

The race represents the unit interval. The observed-data constraint
can fix the mean at any specified real number.
-/

@[expose] public section
open Set Real
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment
open SgedFree (Trial)

abbrev Pt := ℝ × ℝ × ℝ

def space (w : Path) : Set Pt :=
  {a | 0 ≤ a.2.1 ∧ 0 ≤ a.2.2 ∧
    (a.2.1 = 0 → 0 ≤ base false w true + a.1) ∧
    (a.2.2 = 0 → 0 ≤ base false w false + a.1)}

noncomputable def criterion (w : Path) (a : Pt) :=
  -(2*a.1) - (SgedFree.penalty w true (a.1 + eulerMascheroniConstant*a.2.1) a.2.1 +
    SgedFree.penalty w false (a.1 + eulerMascheroniConstant*a.2.2) a.2.2)

noncomputable def point (x : Trial) : Pt :=
  (x.1.1 - eulerMascheroniConstant*(SgedFree.temps x).1, SgedFree.temps x)

noncomputable def mean (n : ℕ) (x : Trial) :=
  SgedFreeMoments.mean n x.1.1 x.1.2 x.2.1 x.2.2

def domain (w : Path) (n : ℕ) : Set Trial :=
  {x ∈ SgedFree.domain w n | mean n x = 1/2}

def fits (w : Path) (n : ℕ) (x : Trial) : Prop :=
  x ∈ domain w n ∧ IsMaxOn (SgedFree.score w n) (domain w n) x

def box (m : ℝ) (n : ℕ) : Set Trial := {x ∈ SgedData.box n | mean n x = m}

def win {n : ℕ} (m : ℝ) (y : Fin n → ℝ) (x : Trial) : Prop :=
  SgedData.feasible y x ∧ mean n x = m ∧ IsMaxOn (SgedData.value y) (box m n) x

noncomputable def fraction (w : Path) (a : Pt) : ℝ :=
  if a.2.1 + a.2.2 = 0 then
    if base false w true < base false w false then 0 else 1
  else a.2.1 / (a.2.1 + a.2.2)

end Asymptotics.SgedMean
