module

public import Asymptotics.Families.SgedFreeSelection
public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-! # Closed SGED likelihood on the raw unit-interval sample

The outward displacements are scaled by sample size. Each hard side
must cover every observation. Its penalty vanishes even at contact.

## Deviations

Coordinates are relative to the unit interval. Use positive sample
sizes for the correspondence with physical widths and join.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedData
open SgedFree Rate2EndpointCriterion

variable {n : ℕ}

def box (n : ℕ) : Set Trial :=
  {x | x.2.1 ∈ Icc (0 : ℝ) 1 ∧ x.2.2 ∈ Icc (0 : ℝ) n ∧ 0 < width n x}

noncomputable def depth (b : Bool) (n : ℕ) (y : ℝ) := if b then n*y else n*(1-y)

def covered (y : Fin n → ℝ) (b : Bool) (r d t : ℝ) : Prop :=
  r*t = 0 → ∀ i, 0 ≤ depth b n (y i) + d

def feasible (y : Fin n → ℝ) (x : Trial) : Prop :=
  x ∈ box n ∧ covered y true x.2.1 x.1.1 x.2.2 ∧ covered y false (1-x.2.1) x.1.2 x.2.2

noncomputable def charge (y : Fin n → ℝ) (b : Bool) (r W d t : ℝ) :=
  if r*t = 0 then 0 else ∑ i, edgePower n (r*W) d t (depth b n (y i))

noncomputable def ll (y : Fin n → ℝ) (x : Trial) :=
  height n x - (charge y true x.2.1 (width n x) x.1.1 x.2.2 +
    charge y false (1-x.2.1) (width n x) x.1.2 x.2.2)

open scoped Classical in
noncomputable def value (y : Fin n → ℝ) (x : Trial) : EReal :=
  if feasible y x then (ll y x : EReal) else ⊥

def win (y : Fin n → ℝ) (x : Trial) : Prop :=
  feasible y x ∧ IsMaxOn (value y) (box n) x

noncomputable def summary (y : Fin n → ℝ) (x : Trial) :=
  ((x.1, temps x), flags (temps x), ll y x,
    SgedFreeMoments.report n x.1.1 x.1.2 x.2.1 x.2.2)

end Asymptotics.SgedData
