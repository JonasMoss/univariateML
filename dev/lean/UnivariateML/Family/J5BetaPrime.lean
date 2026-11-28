module

public import UnivariateML.Family.Transfers3

import Mathlib.Tactic.Linarith

set_option linter.style.header false

@[expose] public section

open Set Filter

namespace UnivariateML.BetaPrime

/-- Atlas beta prime, scale, criterion and failure. Nonconstant positive data
attain and constant data diverge along the beta concentration ray of the
transformed observation. -/
theorem j5_heldScale_classification {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    {σ : ℝ} (hσ : 0 < σ) (hx : ∀ i, 0 < x i) :
    ((∃ p ∈ Beta.domain, IsMaxOn (logLik x σ) Beta.domain p) ↔ ∃ i j, x i ≠ x j) ∧
    (∀ i : Fin n, (∀ j, x j = x i) →
      let u := unitData x σ i
      (∀ᶠ t : ℝ in atTop, (t * u, t * (1 - u)) ∈ Beta.domain) ∧
      Tendsto (fun t ↦ logLik x σ (t * u, t * (1 - u))) atTop atTop) := by
  refine ⟨⟨?_, ?_⟩, ?_⟩
  · rintro ⟨p, _, hm⟩
    by_contra he
    refine joint_unbounded hn hσ hx he ⟨logLik x σ p, ?_⟩
    rintro _ ⟨q, hq, rfl⟩
    exact hm hq
  · intro hv
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := (jointMLE_iff hn hσ hx).mpr hv
    exact ⟨p, hp, hm⟩
  · intro i hc u
    have he : unitData x σ = fun _ ↦ u := by
      funext j
      simp [u, unitData, hc j]
    have hu : u ∈ Ioo (0 : ℝ) 1 := by
      have hd := add_pos hσ (hx i)
      exact ⟨div_pos (hx i) hd, (div_lt_one hd).mpr (by linarith)⟩
    refine ⟨(eventually_gt_atTop (0 : ℝ)).mono (fun t ht ↦
      ⟨mul_pos ht hu.1, mul_pos ht (sub_pos.mpr hu.2)⟩), ?_⟩
    simp_rw [logLik_transfer hσ hx, he]
    exact tendsto_atTop_add_const_right _ _ (Beta.constant_unbounded hn hu)

end UnivariateML.BetaPrime

end
