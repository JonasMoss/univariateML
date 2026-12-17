module

public import Asymptotics.Families.NIGCauchyRace
import Mathlib.Tactic

set_option linter.style.header false

/-! # Signed Cauchy observations from the marked exponential race

The descending uniform radii are transformed by the half-Cauchy
quantile and labeled by independent fair signs.

## Deviations

Each row is ordered by absolute value. The row law for symmetric
statistics is established separately in NIGCauchySample.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory

namespace Asymptotics.NIGCauchy

noncomputable def sign (b : Bool) : ℝ := if b then -1 else 1

noncomputable def mag (n i : ℕ) (x : ℕ → ℝ) :=
  tan (π / 2 * BhattRace.radius n i x)

noncomputable def obs (n : ℕ) (p : BhattRace.Path) (i : Fin n) :=
  sign (p.1 i.val) * mag n i.val p.2

@[fun_prop] theorem sign_measurable : Measurable sign :=
  measurable_of_countable _

@[simp] theorem abs_sign (b : Bool) : |sign b| = 1 := by
  cases b <;> simp [sign]

@[simp] theorem sign_sq (b : Bool) : sign b ^ 2 = 1 := by
  cases b <;> simp [sign]

@[fun_prop] theorem mag_measurable (n i : ℕ) : Measurable (mag n i) := by
  unfold mag BhattRace.radius BhattRace.clock
  simp only [Real.tan_eq_sin_div_cos]
  fun_prop

@[fun_prop] theorem obs_measurable (n : ℕ) : Measurable (obs n) := by
  apply Measurable.of_eval
  intro i
  exact (sign_measurable.comp ((measurable_pi_apply i.val).comp measurable_fst)).mul
    ((mag_measurable n i.val).comp measurable_snd)

end Asymptotics.NIGCauchy
