module

public import UnivariateML.Family.LocScaleDoublePareto

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The held-rate double Pareto power and Pareto faces. -/

@[expose] public section

namespace UnivariateML.J4DoublePareto

open Set Filter Real
open scoped Topology

open DoublePareto LocScaleDoublePareto

/-- Atlas dblpareto / left_rate / criterion. An eligible kink
can tie the power face. Constant data have only the excluded face height. -/
theorem held_left {z : Fin n → ℝ} (hn : 0 < n) {a : ℝ} (ha : 0 < a)
    {u : Fin n} (hu : ∀ i, z i ≤ z u) :
    ((∃ c b, 0 < b ∧ ∀ d r, 0 < r → logLik z d a r ≤ logLik z c a b) ↔
      ∃ i b, 0 < right z (z i) ∧ 0 < b ∧
        IsMaxOn (objective (left z (z i)) (right z (z i)) a) (Ioi 0) b ∧
        log a - a*left z (z u) ≤ logLik z (z i) a b) ∧
    Tendsto (logLik z (z u) a) atTop (𝓝 (log a - a*left z (z u))) ∧
    ((∀ i, z i = z u) →
      (∀ c b, 0 < b → logLik z c a b < log a - a*left z (z u)) ∧
      IsLUB {v | ∃ c b, 0 < b ∧ v = logLik z c a b} (log a - a*left z (z u))) := by
  refine ⟨held_left_criterion hn ha hu, held_left_power_path ha hu, ?_⟩
  intro he
  apply (held_left_power_face hn ha hu).mpr
  intro i r hR
  have hz : right z (z i) = 0 := by simp [right, DoublePareto.mean, he]
  exact (hR.ne' hz).elim

/-- Atlas dblpareto / right_rate / criterion. An eligible kink
can tie the pareto face. Constant data have only the excluded face height. -/
theorem held_right {z : Fin n → ℝ} (hn : 0 < n) {b : ℝ} (hb : 0 < b)
    {l : Fin n} (hl : ∀ i, z l ≤ z i) :
    ((∃ c a, 0 < a ∧ ∀ d r, 0 < r → logLik z d r b ≤ logLik z c a b) ↔
      ∃ i a, 0 < left z (z i) ∧ 0 < a ∧
        IsMaxOn (fun t ↦ objective (left z (z i)) (right z (z i)) t b) (Ioi 0) a ∧
        log b - b*right z (z l) ≤ logLik z (z i) a b) ∧
    Tendsto (fun a ↦ logLik z (z l) a b) atTop (𝓝 (log b - b*right z (z l))) ∧
    ((∀ i, z i = z l) →
      (∀ c a, 0 < a → logLik z c a b < log b - b*right z (z l)) ∧
      IsLUB {v | ∃ c a, 0 < a ∧ v = logLik z c a b} (log b - b*right z (z l))) := by
  refine ⟨held_right_criterion hn hb hl, held_right_pareto_path hb hl, ?_⟩
  intro he
  apply (held_right_pareto_face hn hb hl).mpr
  intro i r hR
  have hz : left z (z i) = 0 := by simp [left, DoublePareto.mean, he]
  exact (hR.ne' hz).elim

/-- Atlas dblpareto / left_rate+scale / failure. At
zero right deviation the right rate tends to infinity at the excluded power height. -/
theorem held_left_scale {L a : ℝ} (ha : 0 < a) :
    Tendsto (objective L 0 a) atTop (𝓝 (log a - a * L)) ∧
      IsLUB (objective L 0 a '' Ioi 0) (log a - a * L) ∧
      ∀ b > 0, objective L 0 a b < log a - a * L :=
  HeldSweepDoublePareto.held_left_rate_zero_deviation ha

end UnivariateML.J4DoublePareto
end
