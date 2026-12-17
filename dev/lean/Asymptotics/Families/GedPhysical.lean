module

public import Asymptotics.Families.Twopiece3SgedUniformChart

set_option linter.style.header false

/-! # The uniform closure for GED and fixed-skew SGED

The coordinates are reported mean, mean-chart span and reciprocal shape.
At zero reciprocal shape the physical likelihood includes both endpoints.

## Deviations

The law is normalized to the unit interval and a held mean equals one half.
The skew fraction is fixed strictly between zero and one.
-/

@[expose] public section

open Real Set
namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

abbrev Param := (ℝ × ℝ) × ℝ

noncomputable def breadth (p : Param) := p.1.2 * (2 * halfExt p.2)⁻¹

noncomputable def join (r : ℝ) (p : Param) :=
  p.1.1 - halfExt p.2 * (1 - 2*r) * breadth p

def domain (held : Bool) : Set Param :=
  {p | 0 < p.1.2 ∧ 0 ≤ p.2 ∧ p.2 ≤ 1 ∧ (held = true → p.1.1 = 1/2)}

variable {n : ℕ}

def feasible (held : Bool) (x : Fin n → ℝ) (p : Param) :=
  p ∈ domain held ∧ (p.2 = 0 → ∀ i, |x i - p.1.1| ≤ p.1.2 / 2)

noncomputable def score (r : ℝ) (x : Fin n → ℝ) (p : Param) :=
  if 0 < p.2 then freeShapeLogLik x r (1 / p.2) (join r p) (breadth p)
  else -(n : ℝ) * log p.1.2

def win (r : ℝ) (held : Bool) (x : Fin n → ℝ) (p : Param) :=
  feasible held x p ∧ ∀ q, feasible held x q → score r x q ≤ score r x p

end Asymptotics.GedPhysical
