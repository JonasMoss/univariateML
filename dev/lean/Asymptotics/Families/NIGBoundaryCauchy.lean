module

public import UnivariateML.Family.NIGFaces
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real
namespace Asymptotics.NIGBoundaryCauchy
open UnivariateML.NIGFaces UnivariateML.NIGCollapse UnivariateML.NIGBessel
open UnivariateML.NIGExponent

/-- Exact Cauchy-apex contrast in the full tilt cone.
The tail contribution is log scaled(alpha*q)-alpha*q. -/
theorem log_ratio {a b d y : ℝ} (ha : 0≤a) (hd : 0<d) :
    log (density a b d y) - log (cauchyDensity d y) =
      log (scaled (a*q d y))-a*q d y+b*y+d*sqrt (a^2-b^2) := by
  have hq : 0<q d y := by unfold q; positivity
  have hS : 0<scaled (a*q d y) :=
    zero_lt_one.trans_le (scaled_small_bounds (mul_nonneg ha hq.le)).1
  have hP : 0<prefactor a d (q d y) := by unfold prefactor; positivity
  have hc : 0<cauchyDensity d y := by unfold cauchyDensity; positivity
  have hq2 : (q d y)^2=d^2+y^2 := sq_sqrt (by positivity)
  have he : prefactor a d (q d y)=cauchyDensity d y*scaled (a*q d y) := by
    unfold prefactor cauchyDensity
    rw [hq2]
    ring
  unfold density
  rw [log_mul hP.ne' (exp_pos _).ne',log_exp,he,log_mul hc.ne' hS.ne']
  unfold exponent
  ring

/-- Uniform deterministic tail penalty bracket. The upper bound is
strictly negative away from zero, while the linear normalization term
in the contrast is retained separately. -/
theorem tail_penalty_bounds {z : ℝ} (hz : 0≤z) :
    -z ≤ log (scaled z)-z ∧ log (scaled z)-z ≤ log (1+z)-z := by
  have h := scaled_small_bounds hz
  constructor
  · have hp := log_nonneg h.1
    linarith
  · have hp := log_le_log (zero_lt_one.trans_le h.1) h.2
    linarith

#print axioms log_ratio
#print axioms tail_penalty_bounds
end Asymptotics.NIGBoundaryCauchy
end
