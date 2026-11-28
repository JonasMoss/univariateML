module

public import UnivariateML.Family.LocScaleInstances
public import UnivariateML.Family.HeldSweepLocScale

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.LocScaleInstances

open LocationScale

variable {n : ℕ}

/-- Atlas logis / all free / failure. At the common location
the logistic log likelihood diverges as the scale shrinks to zero. -/
theorem j6_logistic_collapse (hn : 0 < n) {x : Fin n → ℝ} {m : ℝ}
    (h : ∀ i, x i = m) :
    Tendsto (fun s ↦ logLik logisticLoss x (m, s)) (𝓝[>] 0) atTop := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have ht := (tendsto_neg_atBot_atTop.comp tendsto_log_nhdsGT_zero).const_mul_atTop hn'
  apply (tendsto_atTop_add_const_right _ (-(n : ℝ) * logisticLoss 0) ht).congr
  intro s
  simp [logLik, h, Function.comp_apply]
  ring

/-- Atlas logis / all free / criterion. A finite maximum exists exactly
for nonconstant samples. -/
theorem j6_logistic_criterion (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p ∈ domain, IsMaxOn (logLik logisticLoss x) domain p) ↔ Nonconstant x := by
  refine ⟨?_, fun h ↦ (logistic_existsUnique_mle h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  let j : Fin n := ⟨0, hn⟩
  have hx : x = fun _ ↦ x j :=
    funext fun i ↦ not_ne_iff.mp fun hij ↦ h ⟨i, j, hij⟩
  apply not_bddAbove_logLik_constant logisticLoss hn (x j)
  rw [← hx]
  exact ⟨_, by rintro _ ⟨q, hq, rfl⟩; exact hp hq⟩

end UnivariateML.LocScaleInstances

end
