module

public import Asymptotics.Families.GB2EdgeInterior
import all UnivariateML.Family.GBTGB2

set_option linter.style.header false

/-! # Physical GB2 parameters from a one-sided report

The data coordinate is log excess above the fixed minimum. The power
case uses the negative of the log distance from the endpoint. Recover
the original scale and both shapes, and check the resulting density
against the finite chart including both changes of variable.

## Deviations

These identities concern the finite branch with two positive widths.
The endpoint e is in original log units in both orientations.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

/-- Power a, shapes p and q, and scale b. -/
abbrev Physical := ℝ × ℝ × ℝ × ℝ

def signed (rev : Bool) (x : ℝ) := if rev then -x else x

def orient (rev : Bool) (v : Physical) : Physical :=
  if rev then (v.1,v.2.2.1,v.2.1,-v.2.2.2) else v

def shiftLog (m : ℝ) (w : Report) :=
  m + w.1 - w.2.1 * log (1 + w.2.1 / w.2.2.1)

/-- The actual parameters, before applying the asymptotic rates. -/
def physicalFit (rev : Bool) (e R : ℝ) (n : ℕ) (v : Statistic) : Physical :=
  let w := v.2.1
  let p := w.2.1 / w.2.2.1
  let q := v.2.2 * w.2.1 / n
  (n * R / w.2.1, if rev then q else p, if rev then p else q,
    exp (e + signed rev (shiftLog v.1 w) / (n * R)))

/-- The vanishing shape is q for Pareto and p for power. -/
def rescale (rev : Bool) (e R : ℝ) (n : ℕ) (p : Physical) : Physical :=
  (p.1 / n,if rev then n*p.2.1 else p.2.1,if rev then p.2.2.1 else n*p.2.2.1,
    n*R*(log p.2.2.2 - e))

def scaled (rev : Bool) (R m : ℝ) (w : Report) (r : ℝ) : Physical :=
  orient rev (R / w.2.1,w.2.1 / w.2.2.1,r*w.2.1,shiftLog m w)

theorem rescale_recover (rev : Bool) (e : ℝ) {R : ℝ} (hR : 0 < R)
    {n : ℕ} (hn : 0 < n) (v : Statistic) :
    rescale rev e R n (physicalFit rev e R n v) = scaled rev R v.1 v.2.1 v.2.2 := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  cases rev <;> simp [rescale,physicalFit,scaled,signed,orient] <;>
    field_simp <;> trivial

def logExcessDensity (p : Physical) (μ x : ℝ) :=
  GB2LogLaw.logDensity (log p.2.2.2) p.1 p.2.1 p.2.2.1 (log (x-μ)) - log (x-μ)

def distance (rev : Bool) (e R μ x : ℝ) := R * signed rev (log (x-μ) - e)

private theorem oriented_density (rev : Bool) (e R μ x : ℝ) (n : ℕ) (v : Statistic) :
    logExcessDensity (physicalFit rev e R n v) μ x =
      GB2LogLaw.logDensity (shiftLog v.1 v.2.1 / (n*R)) (n*R / v.2.1.2.1)
        (v.2.1.2.1 / v.2.1.2.2.1) (v.2.2 * v.2.1.2.1 / n)
        (signed rev (log (x-μ) - e)) - log (x-μ) := by
  cases rev
  · simp only [logExcessDensity,physicalFit,signed,Bool.false_eq_true,ite_false,log_exp]
    rw [GB2LogLaw.logDensity_eq,GB2LogLaw.logDensity_eq,
      show log (x-μ) - (e + shiftLog v.1 v.2.1 / (n*R)) =
        log (x-μ) - e - shiftLog v.1 v.2.1 / (n*R) by ring]
  · simp only [logExcessDensity,physicalFit,signed,ite_true,log_exp,neg_div]
    rw [show e + -(shiftLog v.1 v.2.1 / (n*R)) =
      -(shiftLog v.1 v.2.1 / (n*R) - e) by ring,
      show log (x-μ) = -(-log (x-μ)) from (neg_neg _).symm]
    rw [show GB2LogLaw.logDensity = UnivariateML.GBTGB2.logDensity from rfl,
      UnivariateML.GBTGB2.logDensity_reflect]
    simp only [neg_neg]
    rw [← show GB2LogLaw.logDensity = UnivariateML.GBTGB2.logDensity from rfl]
    rw [GB2LogLaw.logDensity_eq,GB2LogLaw.logDensity_eq,
      show -log (x-μ) - (shiftLog v.1 v.2.1 / (n*R) - e) =
        -(log (x-μ) - e) - shiftLog v.1 v.2.1 / (n*R) by ring]

theorem recover_density (rev : Bool) (e μ x : ℝ) {R : ℝ} (hR : 0 < R)
    {n : ℕ} (hn : 0 < n) {v : Statistic} (hr : 0 < v.2.2)
    (hu : 0 < v.2.1.2.1) (hk : 0 < v.2.1.2.2.1) :
    logExcessDensity (physicalFit rev e R n v) μ x =
      log R - log (x-μ) + trialLog v.2.2 (v.2.1.2.1/n) (v.2.1.2.2.1/n)
        (distance rev e R μ x - (v.1 + v.2.1.1)/n) := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [oriented_density,trialLog,finite_eq hr (div_pos hu hn') (div_pos hk hn'),
    div_div_div_cancel_right₀ hn'.ne',← mul_div_assoc,
    show (1:ℝ)/(v.2.1.2.1/n) = n/v.2.1.2.1 by field_simp,
    GB2LogLaw.logDensity_eq,GB2LogLaw.logDensity_eq,
    show (n:ℝ)*R/v.2.1.2.1 = R*(n/v.2.1.2.1) by ring,
    log_mul hR.ne' (by positivity)]
  have he : R * (n/v.2.1.2.1) *
      (signed rev (log (x-μ)-e) - shiftLog v.1 v.2.1 / (n*R)) =
      n/v.2.1.2.1 * (distance rev e R μ x - (v.1 + v.2.1.1)/n -
        (-(v.2.1.2.1/n)*log (1 + v.2.1.2.1/v.2.1.2.2.1))) := by
    unfold distance shiftLog
    field_simp
    ring
  rw [he]
  ring

end
end Asymptotics.GB2Edge
end
