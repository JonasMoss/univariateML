module

public import Asymptotics.Families.GenBetaSuperunitShape
public import Asymptotics.Families.Gamma

set_option linter.style.header false

/-! # Generalized beta with all shapes free at exponential truth

Use log distances scaled to have the standard exponential distribution.
The product rate is λ = pa. At q = 1 every power a gives the same
likelihood. The shape score follows a process indexed by log power.

## Deviations

These definitions use positive powers and rates and positive upper
shapes. No assertion about maximization or limiting laws is made.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

abbrev psi := UnivariateML.Gamma.digamma

def info : ℝ := -deriv (deriv psi) 1

def kernel (x : ℝ) := log (1 - exp (-x))

def partition (p q : ℝ) := log (Real.Gamma (q + p)) - log (Real.Gamma q) - log (Real.Gamma (1 + p))

def center (p : ℝ) := psi (1 + p) - psi 1

def point (a l q y : ℝ) := log l - l * y + partition (l / a) q + (q - 1) * kernel (a * y)

variable {n : ℕ}

def gain (x : Fin n → ℝ) (a l q : ℝ) := ∑ j, (point a l q (x j) + x j)

def rateSum (x : Fin n → ℝ) := ∑ j, (1 - x j)

def shapeSum (x : Fin n → ℝ) (a : ℝ) := ∑ j, (kernel (a * x j) + center (1 / a))

def bulk (x : Fin n → ℝ) := rateSum x / sqrt n

def scan (x : Fin n → ℝ) (a : ℝ) := shapeSum x a / sqrt (n * info / a)

def localGain (x : Fin n → ℝ) (a v w : ℝ) :=
  gain x a (1 + v / sqrt n) (1 + w / sqrt (n * info / a))

end
end Asymptotics.GenBetaRidge
end
