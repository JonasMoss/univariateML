module

public import UnivariateML.Family.LocScaleInstances
public import UnivariateML.Generic.ScoreBracket

set_option linter.style.header false

/-!
# Logistic scores in location and precision

## Deviations
The scores use precision k = 1/σ. The location derivative is k times
the location score. The precision derivative is minus the spread score.
This result concerns the exact global maximizer on the open domain.
-/

@[expose] public section

namespace UnivariateML.Logistic

open Set Real LocationScale LocScaleInstances

noncomputable section

variable {n : ℕ}

def psi (t : ℝ) := 1 - 2 / (1 + exp t)

def loc (x : Fin n → ℝ) (c k : ℝ) := ∑ i, psi (k * (x i - c))

def spread (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, ((x i - c) * psi (k * (x i - c)) - k⁻¹)

theorem psi_strict : StrictMono psi := by
  intro x y h
  exact sub_lt_sub_left (div_lt_div_of_pos_left (by norm_num : (0 : ℝ) < 2)
    (by positivity : 0 < 1 + exp x) (add_lt_add_right (exp_lt_exp.mpr h) _)) _

theorem psi_continuous : Continuous psi := by
  unfold psi
  exact continuous_const.sub (continuous_const.div
    (continuous_const.add continuous_exp) (fun t ↦ by positivity))

def objective (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, (log k - logisticLoss (k * (x i - c)))

theorem objective_eq (x : Fin n → ℝ) (c k : ℝ) :
    objective x c k = logLik logisticLoss x (c, k⁻¹) :=
  Score.objective_eq logisticLoss x c k

theorem loc_deriv (x : Fin n → ℝ) (c k : ℝ) :
    HasDerivAt (fun t ↦ objective x t k) (k * loc x c k) c :=
  Score.loc_deriv logistic_deriv x c k

theorem precision_deriv (x : Fin n → ℝ) (c : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (objective x c) (-spread x c k) k :=
  Score.precision_deriv logistic_deriv x c hk

/-- At a global maximizer in public coordinates both precision scores vanish. -/
theorem scores {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (logLik logisticLoss x) domain p) :
    loc x p.1 p.2⁻¹ = 0 ∧ spread x p.1 p.2⁻¹ = 0 :=
  Score.scores logistic_deriv hp

end

end UnivariateML.Logistic
