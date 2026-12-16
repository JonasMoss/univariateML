module

public import UnivariateML.Family.LomaxExpand
public import Mathlib.Analysis.SpecialFunctions.SmoothTransition

set_option linter.style.header false

/-!
# Smooth coordinates for a new Lomax peak

At integer N the new level has mass ε = 1/(N+1). Use u = 1/log(N+1)
and v = u log log(N+1). Treating (ε,u,v) as independent near zero removes
the singularities of the new height and score. The observation t is
exponentially small and w is the reciprocal of the new rate.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open Real Lomax LomaxTwoPoint

noncomputable section

variable {n : ℕ}

abbrev Params := ℝ × ℝ × ℝ

def path (N : ℕ) : Params :=
  let L := log ((N : ℝ) + 1)
  (((N : ℝ) + 1)⁻¹, L⁻¹, L⁻¹ * log L)

def c (p : Params) (h : ℝ) := 1 + p.2.2 + p.2.1 * h

def tiny (p : Params) (h : ℝ) := expNegInvGlue (p.1 * p.2.1 / c p h)

def w (p : Params) (h b : ℝ) := tiny p h * p.2.1 * b / c p h

def mean (p : Params) (x : Fin n → ℝ) (h : ℝ) :=
  (1 - p.1) * avg x + p.1 * tiny p h

def G (p : Params) (x : Fin n → ℝ) (h b : ℝ) :=
  (1 - p.1) * avg (fun i ↦ log (x i + w p h b)) +
    p.1 * log (1 + p.2.1 * b / c p h)

def D (p : Params) (x : Fin n → ℝ) (h b : ℝ) :=
  (1 - p.1) * c p h +
    p.1 * (p.2.2 + p.2.1 * (log (c p h) - log b + G p x h b))

def Y (p : Params) (x : Fin n → ℝ) (h b : ℝ) :=
  (1 - p.1) * expNegInvGlue (p.1 * p.2.1 / (c p h - p.1)) * b / c p h *
    avg (fun i ↦ (x i + w p h b)⁻¹) + b / (p.2.1 * b + c p h)

/-- Gap relative to the optimized exponential and a rescaled score. -/
def residual (x : Fin n → ℝ) (r : ℝ) : ℝ × ℝ :=
  (F x r, (Ar x r + 1) * U x r - 1)

def fresh (p : Params) (x : Fin n → ℝ) (h b : ℝ) : ℝ × ℝ :=
  (h + log (mean p x h) - G p x h b - log (D p x h b),
   (D p x h b + p.1 * p.2.1) * Y p x h b - 1)

def old (p : Params) (x : Fin n → ℝ) (h r : ℝ) : ℝ × ℝ :=
  let A := (1 - p.1) * Ar x r + p.1 * log (1 + r * tiny p h)
  let B := (1 - p.1) * U x r + p.1 * (1 + r * tiny p h)⁻¹
  (log (r * mean p x h) - log A - A, (A + 1) * B - 1)

end

end UnivariateML.LomaxScale
