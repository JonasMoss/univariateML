module

public import UnivariateML.Family.Endpoint3FellerParetoFreeScale
public import UnivariateML.Family.Endpoint3FellerParetoHeldScale

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pareto nuisance fits at the sample minimum

At unit lower power the Feller–Pareto maximizers have zero threshold gap.
Restricting to that gap gives the two likelihoods in the Pareto II joint limits.
The scale fit also covers Pareto III at upper shape one.

## Deviations

The observations here are nonnegative gaps with a unique zero and sample size
at least two. For scale, the positive exponent condition is `1 < (n - 1) * α`.
These are deterministic existence and uniqueness results.
-/

public section

open Real Set UnivariateML

namespace Asymptotics.Threshold

/-- A unique joint maximum at contact remains unique on the contact slice,
including when the restricted log likelihood drops an additive constant. -/
private theorem contact_slice_fit {L : ℝ × ℝ → ℝ} {f : ℝ → ℝ} {C : ℝ}
    (hfit : ∃! v, v ∈ Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ) ∧
      IsMaxOn L (Ioi 0 ×ˢ Ici 0) v ∧ v.2 = 0)
    (he : ∀ q, 0 < q → L (q, 0) = f q + C) :
    ∃! q, q ∈ Ioi 0 ∧ IsMaxOn f (Ioi 0) q := by
  obtain ⟨⟨q, t⟩, ⟨⟨hq, _⟩, hm, ht⟩, hu⟩ := hfit
  change t = 0 at ht
  subst t
  refine ⟨q, ⟨hq, ?_⟩, ?_⟩
  · intro x hx
    have h : L (x, 0) ≤ L (q, 0) := hm (show (x, 0) ∈ Ioi 0 ×ˢ Ici 0 from ⟨hx, le_rfl⟩)
    rw [he x hx, he q hq] at h
    exact le_of_add_le_add_right h
  · rintro x ⟨hx, hmax⟩
    have h : L (q, 0) ≤ L (x, 0) := by
      rw [he q hq, he x hx]
      exact add_le_add_left (hmax hq) _
    exact congrArg Prod.fst (hu (x, 0) ⟨⟨hx, le_rfl⟩, fun _ hv ↦ (hm hv).trans h, rfl⟩)

variable {n : ℕ}

/-- With held upper shape and one contact, the finite scale maximizer exists
and is unique as soon as the scale exponent is positive. -/
theorem pareto_scale_contact_fit (hn : 2 ≤ n) (y : Fin n → ℝ)
    (hy : ∀ i, 0 ≤ y i) (hu : ∃! i, y i = 0) {α : ℝ} (hα : 0 < α)
    (hm : 1 < ((n : ℝ) - 1) * α) :
    ∃! a, a ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun q ↦ ∑ i, (-log q - (α + 1) * log (1 + y i / q))) (Ioi 0) a := by
  have hE : 0 < Endpoint2FellerParetoFreeScale.exponent y α := by
    obtain ⟨j, hj, huniq⟩ := hu
    unfold Endpoint2FellerParetoFreeScale.exponent
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ j), ite_eq_left hj]
    have he (i : Fin n) (hi : i ∈ Finset.univ.erase j) :
        (if y i = 0 then (-1 : ℝ) else α) = α :=
      ite_eq_right fun h ↦ (Finset.mem_erase.mp hi).1 (huniq i h)
    rw [Finset.sum_congr rfl he, Finset.sum_const, Finset.card_erase_of_mem (Finset.mem_univ j),
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Nat.cast_sub (by omega), Nat.cast_one]
    linarith
  have hfit := Endpoint3FellerParetoFreeScale.fixed_shapes_unique
    hy hu.exists hα one_pos (a := 1) (K := 0) le_rfl hE
  apply contact_slice_fit (L := Endpoint2FellerParetoFreeScale.logLik y 1 α 1 0) (C := 0)
  · simpa [Endpoint2FellerParetoFreeScale.domain] using hfit
  · intro q _
    simp [Endpoint2FellerParetoFreeScale.logLik, Endpoint2FellerPareto.logLik, add_comm (1 : ℝ) α]

/-- With held scale, the only shape-dependent term of the normalizer is
`log q`. The gap sample has a positive observation, so the shape fit is finite. -/
theorem pareto_shape_contact_fit (hn : 2 ≤ n) (y : Fin n → ℝ)
    (hy : ∀ i, 0 ≤ y i) (hu : ∃! i, y i = 0) {σ : ℝ} (hσ : 0 < σ) :
    ∃! a, a ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun q ↦ ∑ i, (log q - (q + 1) * log (1 + y i / σ))) (Ioi 0) a := by
  have hne : ∃ i, 0 < y i := by
    have : Nontrivial (Fin n) := Fin.nontrivial_iff_two_le.mpr hn
    obtain ⟨j, _, huniq⟩ := hu
    obtain ⟨i, hi⟩ := exists_ne j
    exact ⟨i, lt_of_le_of_ne (hy i) (fun h ↦ hi (huniq i h.symm))⟩
  apply contact_slice_fit
    (L := fun v ↦ Endpoint2FellerPareto.interiorLogLik y 1 v.1 1 σ v.2)
    (C := ∑ _i : Fin n, -log σ)
  · exact Endpoint3FellerParetoHeldScale.unit_lower_power_unique
      hy hu.exists hne one_pos one_pos hσ (one_mul 1)
  · intro q hq
    rw [← Finset.sum_add_distrib]
    unfold Endpoint2FellerPareto.interiorLogLik Endpoint2FellerPareto.logLik
    apply Finset.sum_congr rfl
    intro i _
    simp only [one_mul, sub_self, zero_mul, zero_add, add_zero, rpow_one, div_one,
      Gamma_one, log_one, add_comm (1 : ℝ) q, Gamma_add_one hq.ne',
      log_mul hq.ne' (Gamma_pos_of_pos hq).ne']
    ring

end Asymptotics.Threshold

end
