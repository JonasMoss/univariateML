module

public import Asymptotics.Families.EdgeDensity
public import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Clipped translations of broad-side losses

A trial displaces the join by d and divides residuals by b. The loss
stays at its value at zero once the observation crosses the trial join.
The derivative fills in the removable singularity at d = 0.

## Deviations

Only positive observations enter the quotient. The zero extension
simplifies domination under laws supported on the positive half-line.
-/

@[expose] public section

open Set
namespace Asymptotics.ThinEdge

structure SmoothLoss (φ g : ℝ → ℝ → ℝ) : Prop where
  cont : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0)
  grad : ContinuousOn (Function.uncurry g) (Ioi 0 ×ˢ Ioi 0)
  deriv : ∀ u, 0 < u → ∀ x, 0 < x → HasDerivAt (φ u) (g u x) x

noncomputable def secant (φ g : ℝ → ℝ → ℝ) (x d u : ℝ) :=
  if d = 0 then g u x else (φ u x - φ u (max (x - d) 0)) / d

noncomputable def quotient (φ g : ℝ → ℝ → ℝ) (x : ℝ) (p : ℝ × ℝ × ℝ) :=
  if 0 < x then secant φ g (x / p.2.1) (p.1 / p.2.1) p.2.2 / p.2.1 else 0

noncomputable def box (v : ℝ) :=
  Icc (-1 : ℝ) 1 ×ˢ Icc (1/2 : ℝ) 2 ×ˢ Icc (v/2) (2*v)

noncomputable def powPhi (u x : ℝ) := x ^ u
noncomputable def powGrad (u x : ℝ) := u * x ^ (u - 1)
noncomputable def stuPhi (u x : ℝ) := (u+1)/2 * Real.log (1 + x^2/u)
noncomputable def stuGrad (u x : ℝ) := (u+1)*x/(u+x^2)

end Asymptotics.ThinEdge
