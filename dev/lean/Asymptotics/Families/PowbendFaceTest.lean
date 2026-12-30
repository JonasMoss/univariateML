module

public import Asymptotics.Families.PowbendContact

set_option linter.style.header false

/-!
# Exact contact criterion for joint power-bend fitting

For a nonempty sample, joint contact at exponent q occurs precisely when
the restricted zeta fit is at q, q exceeds two and the observed rank mean
is at least the zeta rank mean. The supporting inequality follows from
the elementary exponential bound applied to each log density ratio.

## Deviations

This criterion concerns exact maximization and is valid for every sample.
It does not derive a limiting sign probability for a heavy-tailed sum.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Boundary

theorem supporting {r : Param} (hq : 2 < q) (hr : r ∈ domain) :
    (q - r.1) * M q 0 - r.2 * mean q 0 + log (Z (q, 0)) - log (Z r) ≤ 0 := by
  have hq' : 1 < q := by linarith
  have hv := valid hq' le_rfl
  have hz := Z_pos hv
  let a := log (Z (q, 0)) - log (Z r) + 1
  have h1 : HasSum (fun k ↦ weight (q, 0) k * L k) (B q 0) := (sum_B hq' le_rfl).hasSum
  have h2 : HasSum (weight (q-1, 0)) (Z (q-1, 0)) :=
    (summable_weight (valid (show 1 < q-1 by linarith) le_rfl)).hasSum
  have h3 : HasSum (weight (q, 0)) (Z (q, 0)) := (summable_weight hv).hasSum
  have h4 : HasSum (fun k ↦ exp (logMass k r)) 1 := by
    rw [← normalized hr]
    exact (sum_mass hr).hasSum
  have hsum := ((h1.mul_left (q-r.1)).sub (h2.mul_left r.2)).add (h3.mul_left a)
  have hb : (q-r.1) * B q 0 - r.2 * Z (q-1, 0) + a * Z (q, 0) ≤ Z (q, 0) * 1 := by
    refine hasSum_le (fun k ↦ ?_) hsum (h4.mul_left (Z (q, 0)))
    rw [lower_power]
    have hi := mul_le_mul_of_nonneg_left
      (add_one_le_exp (logMass k r - logMass k (q, 0))) (weight_pos (q, 0) k).le
    refine le_trans (le_of_eq ?_) (hi.trans_eq ?_)
    · simp only [L, logMass, potential, a]
      ring
    · rw [weight, ← exp_add]
      have he : potential (q, 0) k + (logMass k r - logMass k (q, 0)) =
          log (Z (q, 0)) + logMass k r := by unfold logMass; ring
      rw [he, exp_add, exp_log hz]
  unfold M mean
  field_simp
  unfold a at hb
  linarith

theorem logLik_eq (x : Fin n → ℕ) (r : Param) :
    logLik x r = -r.1 * total x - r.2 * Boundary.total x - n * log (Z r) := by
  simp [logLik, logMass, potential, Finset.sum_sub_distrib, total, L, Boundary.total,
    Finset.mul_sum]

/-- Contact test in terms of two sufficient statistics. -/
theorem face_iff (x : Fin n → ℕ) (hn : 0 < n) :
    ((q, 0) ∈ domain ∧ IsMaxOn (logLik x) domain (q, 0)) ↔
      2 < q ∧ n * M q 0 = total x ∧ n * mean q 0 ≤ Boundary.total x := by
  constructor
  · rintro ⟨hd, hm⟩
    have hq : 1 < q := hd.elim (fun h ↦ False.elim ((lt_irrefl _) h)) (fun h ↦ h.2)
    have hw : IsMaxOn (objective q x) (Ici 0) 0 := fun _ h ↦ hm (valid hq h)
    have hh := contact_requires_finite_mean hq x hn hw
    exact ⟨hh, score_zero hq le_rfl x hm, contact hh x hw⟩
  · rintro ⟨hq, hs, hw⟩
    refine ⟨valid (by linarith) le_rfl, ?_⟩
    intro r hr
    change logLik x r ≤ logLik x (q, 0)
    rw [logLik_eq, logLik_eq, ← hs]
    dsimp
    linarith only [mul_le_mul_of_nonneg_left (supporting hq hr) (Nat.cast_nonneg (α := ℝ) n),
      mul_le_mul_of_nonneg_left hw (mem_domain.mp hr).1]

/-- The free fit hits the zeta face exactly when the restricted fit has
finite rank mean and passes its one-sided cutoff test. -/
theorem face_iff_zeta (x : Fin n → ℕ) (hn : 0 < n) :
    ((q, 0) ∈ domain ∧ IsMaxOn (logLik x) domain (q, 0)) ↔
      2 < q ∧ IsMaxOn (fun u ↦ logLik x (u, 0)) (Ioi 1) q ∧
        n * mean q 0 ≤ Boundary.total x := by
  rw [face_iff x hn]
  constructor
  · rintro ⟨hq, hs, hw⟩
    have h := ((face_iff x hn).mpr ⟨hq, hs, hw⟩).2
    exact ⟨hq, fun _ hu ↦ h (valid hu le_rfl), hw⟩
  · rintro ⟨hq, hm, hw⟩
    have h1 : 1 < q := by linarith
    have hloc := hm.isLocalMax (Ioi_mem_nhds h1)
    exact ⟨hq, sub_eq_zero.mp (hloc.hasDerivAt_eq_zero (deriv_ll h1 le_rfl x)), hw⟩

end
end Asymptotics.Powbend.Singular

end
