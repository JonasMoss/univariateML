module

public import UnivariateML.Family.AE17SGEDLaplace
public import UnivariateML.Family.AE17SGEDMixed

set_option linter.style.header false

/-!
# Skewed generalized error with skew free: almost-everywhere uniqueness

These theorems join the comparisons by shape for the eight regimes with free
skew. Mean and standard deviation may each be free or held.

* `skew_free_ae_unique`: shape fitted on \([1,\infty)\), at least four distinct
  levels. Winners above shape one are compared in `AE4SGED`, a winner above one
  with a winner at one in `AE17SGEDMixed`, and two winners at one in
  `AE17SGEDLaplace`.
* `held_shape_skew_free_ae_unique`: shape held at any positive value, at least
  five distinct levels. Shapes below, at and above one are covered by
  `AE17SGEDSubunit`, `AE17SGEDLaplace` and `AE4SGED`.

`V` restricts the variance, so a held standard deviation is `V = {sd ^ 2}`.
Existence is not decided here.
-/

@[expose] public section

open Set Filter MeasureTheory
open UnivariateML.AE4SGED (Parameter logLik)
open UnivariateML.AE17SGEDSubunit (domain)
open UnivariateML.AE17SGEDMixed (fittedDomain maximizers)

namespace UnivariateML.AE17SGED

private theorem closed_of_hold {A : Set ℝ} (h : A = univ ∨ ∃ a, A = {a}) : IsClosed A := by
  rcases h with rfl | ⟨a, rfl⟩
  · exact isClosed_univ
  · exact isClosed_singleton

/-- Shape at least one and skew free, with mean and variance each free or held. At almost
every sample with four or more distinct levels and any fixed positive counts, two global
maximizers over the whole fitted domain are equal. -/
theorem skew_free_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    {M V : Set ℝ} (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ maximizers w M V univ x, ∀ q ∈ maximizers w M V univ x, p = q := by
  filter_upwards [AE17SGEDMixed.superunit_sole_winner w hw hn M V univ (closed_of_hold hM)
      (closed_of_hold hV) isClosed_univ,
    AE17SGEDLaplace.shape_one_winners_ae_unique w hw (by omega) (S := Ici 1) self_mem_Ici hM hV]
    with x hsup hone hinj p hp q hq
  rcases hp.1.1.eq_or_lt with hp1 | hp1
  · rcases hq.1.1.eq_or_lt with hq1 | hq1
    · have hp' := hp
      have hq' := hq
      simp only [maximizers, AE17SGEDMixed.fittedDomain_eq] at hp' hq'
      exact hone hinj p hp'.1 q hq'.1 hp1.symm hq1.symm hp'.2 hq'.2
    · have h : p ∈ ({q} : Set Parameter) := hsup q hq hq1 ▸ hp
      exact h
  · have h : q ∈ ({p} : Set Parameter) := hsup p hp hp1 ▸ hq
    exact h.symm

/-- The same regimes in criterion form: a maximizer exists exactly when there is one and
only one. -/
theorem skew_free_ae_existsUnique_iff {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    {M V : Set ℝ} (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ((∃! p, p ∈ maximizers w M V univ x) ↔ (maximizers w M V univ x).Nonempty) := by
  filter_upwards [skew_free_ae_unique w hw hn hM hV] with x hx hinj
  exact ⟨fun h ↦ h.exists, fun ⟨p, hp⟩ ↦ ⟨p, hp, fun q hq ↦ hx hinj q hq p hp⟩⟩

/-- Shape held at any positive value and skew free, with mean and variance each free or
held. At almost every sample with five or more distinct levels and any fixed positive
counts, two global maximizers over the whole held domain are equal. -/
theorem held_shape_skew_free_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {shape : ℝ} (hs : 0 < shape) {M V : Set ℝ}
    (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ domain {shape} M V univ, ∀ q ∈ domain {shape} M V univ,
        IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V univ) p →
        IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V univ) q → p = q := by
  rcases lt_trichotomy shape 1 with h | rfl | h
  · exact AE17SGEDSubunit.held_nu_subunit_ae_unique_with_holds w hw hn hs h M V univ
      (closed_of_hold hM) (closed_of_hold hV) isClosed_univ
  · exact AE17SGEDLaplace.laplace_ae_unique_with_holds w hw (by omega) hM hV
  · have he : AE4SGED.momentDomain {shape} M V univ = domain {shape} M V univ := by
      rw [AE17SGEDSubunit.superunit_domain,
        inter_eq_left.mpr (singleton_subset_iff.mpr (mem_Ioi.mpr h))]
    simpa only [he] using AE4SGED.held_nu_superunit_ae_unique_with_holds w hw (by omega) h
      M V univ (closed_of_hold hM) (closed_of_hold hV) isClosed_univ

end UnivariateML.AE17SGED

end
