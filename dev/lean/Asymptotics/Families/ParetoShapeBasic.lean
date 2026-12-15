module

public import Asymptotics.Families.ParetoThresholdTransfer

set_option linter.style.header false

/-!
# Physical threshold and upper shape in the Pareto family

The free parameters are a lower endpoint and a positive upper shape. In the local
experiment we use the amount the endpoint moved outwards and the new upper shape.

## Deviations

The power, lower shape and scale are held fixed. The likelihood assigns zero density at
contact, as appropriate for lower exponent strictly greater than one.
-/

public section

open Set
namespace Asymptotics.ParetoShapeGlobal

@[expose] noncomputable def params (p : GB2.Parameter) (b : ℝ) : GB2.Parameter :=
  !₂[p 0, p 1, b, p 3]

@[expose] def region : Set (ℝ × ℝ) := {z | 0 < z.2}

@[expose] noncomputable def criterion (p : GB2.Parameter) (x : ℝ) (z : ℝ × ℝ) : EReal :=
  ParetoThresholdGlobal.criterion (params p z.2) x z.1

@[expose] noncomputable def outward {n : ℕ} (p : GB2.Parameter) (d : Fin n → ℝ) (z : ℝ × ℝ) :=
  ParetoThresholdGlobal.outward (params p z.2) d z.1

theorem params_truth (p : GB2.Parameter) : params p (p 2) = p := by
  ext i
  fin_cases i <;> rfl

theorem params_mem {p : GB2.Parameter} (hp : p ∈ GB2.domain) {b : ℝ} (hb : 0 < b) :
    params p b ∈ GB2.domain :=
  ⟨hp.1, hp.2.1, hb, hp.2.2.2⟩

end Asymptotics.ParetoShapeGlobal
end
