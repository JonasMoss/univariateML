module

public import UnivariateML.Generic.FlatExpansion
public import Mathlib.Analysis.Analytic.IsolatedZeros
public import Mathlib.Analysis.Complex.Basic
public import Mathlib.LinearAlgebra.Matrix.Rank
public import Mathlib.LinearAlgebra.Vandermonde
public import Mathlib.Order.Filter.Finite

import Mathlib.Analysis.Analytic.Constructions
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Counting distinct roots from Hankel determinants

The determinant of order equal to the distinct root count is the product
of the multiplicities times the squared Vandermonde determinant. Higher
orders vanish by a rank bound. The empty determinant handles zero roots.

## Deviations

The power sum representation is an input. Analytic extension of the moments
across zero suffices for the determinant alternatives. On singular edges
we instead assume the determinant expansions in a half-plane chart.
No regularity of the root enumeration is required.
-/

@[expose] public section

namespace UnivariateML.HankelRootCount

open Filter Matrix
open scoped Matrix Topology

noncomputable section

/-- Moments of a finite family of complex roots with natural multiplicities. -/
def powerSum {d : ℕ} (z : Fin d → ℂ) (m : Fin d → ℕ) (k : ℕ) : ℂ :=
  ∑ j, (m j : ℂ) * z j ^ k

/-- The leading Hankel matrix of order `l`, indexed from zero. -/
def hankel (s : ℕ → ℂ) (l : ℕ) : Matrix (Fin l) (Fin l) ℂ :=
  .of fun i j ↦ s (i.val + j.val)

variable {d l : ℕ} {z : Fin d → ℂ} {m : Fin d → ℕ}

private theorem factorization (z : Fin d → ℂ) (m : Fin d → ℕ) (l : ℕ) :
    let V : Matrix (Fin d) (Fin l) ℂ := .of fun i j ↦ z i ^ j.val
    hankel (powerSum z m) l = Vᵀ * diagonal (fun i ↦ (m i : ℂ)) * V := by
  intro V
  apply Matrix.ext
  intro i j
  unfold hankel powerSum
  rw [Matrix.of_apply]
  rw [Matrix.mul_apply]
  apply Finset.sum_congr rfl
  intro k _
  rw [mul_diagonal, transpose_apply, pow_add]
  dsimp [V]
  ring

/-- Exact determinant at the distinct root count. -/
theorem det_eq (z : Fin d → ℂ) (m : Fin d → ℕ) :
    (hankel (powerSum z m) d).det =
      (∏ i, (m i : ℂ)) * (∏ i, ∏ j ∈ Finset.Ioi i, (z j - z i)) ^ 2 := by
  rw [factorization]
  change ((vandermonde z)ᵀ * diagonal (fun i ↦ (m i : ℂ)) * vandermonde z).det = _
  rw [det_mul, det_mul, det_transpose, det_diagonal, det_vandermonde]
  ring

/-- Nonzero multiplicities and distinct roots force a nonzero determinant. -/
theorem det_ne_zero (hz : Function.Injective z) (hm : ∀ i, m i ≠ 0) :
    (hankel (powerSum z m) d).det ≠ 0 := by
  rw [det_eq, ← det_vandermonde]
  exact mul_ne_zero (Finset.prod_ne_zero_iff.mpr fun i _ ↦ Nat.cast_ne_zero.mpr (hm i))
    (pow_ne_zero _ (det_vandermonde_ne_zero_iff.mpr hz))

/-- Every order above the number of roots has rank strictly below its size. -/
theorem det_eq_zero_of_lt (z : Fin d → ℂ) (m : Fin d → ℕ) (hl : d < l) :
    (hankel (powerSum z m) l).det = 0 := by
  by_contra h
  have hr := Matrix.rank_of_det_ne_zero h
  rw [Fintype.card_fin, factorization] at hr
  exact hl.not_ge (hr.symm.trans_le ((rank_mul_le_left _ _).trans (rank_le_width _)))

/-- The largest nonvanishing order is the number of distinct roots. -/
theorem isGreatest (hz : Function.Injective z) (hm : ∀ i, m i ≠ 0) :
    IsGreatest {k | (hankel (powerSum z m) k).det ≠ 0} d :=
  ⟨det_ne_zero hz hm, fun _ h ↦ le_of_not_gt fun hlt ↦ h (det_eq_zero_of_lt z m hlt)⟩

/-- The sequence comes from exactly `d` distinct roots, counted with multiplicities. -/
def Represents (s : ℕ → ℂ) (d : ℕ) : Prop :=
  ∃ (z : Fin d → ℂ) (m : Fin d → ℕ), Function.Injective z ∧
    (∀ i, m i ≠ 0) ∧ s = powerSum z m

/-- The zeroth moment counts all roots with multiplicity. -/
theorem Represents.count_le {s : ℕ → ℂ} {D : ℕ} (h : Represents s d) (h₀ : s 0 = D) :
    d ≤ D := by
  obtain ⟨z, m, _, hm, rfl⟩ := h
  have he : (∑ i, m i) = D := by
    simp only [powerSum, pow_zero, mul_one] at h₀
    exact_mod_cast h₀
  rw [← he]
  simpa using Finset.sum_le_sum (s := Finset.univ)
    (fun i _ ↦ Nat.one_le_iff_ne_zero.mpr (hm i))

variable {ι : Type*} {f : Filter ι} [f.NeBot] {s : ι → ℕ → ℂ} {count : ι → ℕ} {D : ℕ}

/-- If each positive order up to the bound eventually has a fixed vanishing
status, the distinct count eventually has a single value. -/
theorem eventually_count_constant
    (hr : ∀ᶠ t in f, Represents (s t) (count t))
    (hb : ∀ᶠ t in f, count t ≤ D)
    (hdet : ∀ k, 1 ≤ k → k ≤ D →
      (∀ᶠ t in f, (hankel (s t) k).det = 0) ∨ (∀ᶠ t in f, (hankel (s t) k).det ≠ 0)) :
    ∃ c ≤ D, ∀ᶠ t in f, count t = c := by
  let P (k : ℕ) := ∀ᶠ t in f, (hankel (s t) k).det ≠ 0
  have hstable : ∀ᶠ t in f, ∀ k ∈ Finset.Iic D, (hankel (s t) k).det ≠ 0 ↔ P k := by
    apply (eventually_all_finset _).mpr
    intro k hk
    by_cases hk₀ : k = 0
    · subst k
      simp [P, Matrix.det_isEmpty]
    rcases hdet k (Nat.one_le_iff_ne_zero.mpr hk₀) (Finset.mem_Iic.mp hk) with h | h
    · have hp : ¬ P k := by
        intro hne
        obtain ⟨t, ht, ht'⟩ := (h.and hne).exists
        exact ht' ht
      exact h.mono fun _ ht ↦ iff_of_false (not_not.mpr ht) hp
    · exact h.mono fun _ ht ↦ iff_of_true ht h
  have hgreat : ∀ᶠ t in f, IsGreatest {k | k ≤ D ∧ P k} (count t) := by
    filter_upwards [hr, hb, hstable] with t ht hle hs
    obtain ⟨z, m, hz, hm, he⟩ := ht
    have hmax : IsGreatest {k | (hankel (s t) k).det ≠ 0} (count t) := by
      rw [he]
      exact isGreatest hz hm
    exact ⟨⟨hle, (hs _ (Finset.mem_Iic.mpr hle)).mp hmax.1⟩,
      fun k hk ↦ hmax.2 ((hs k (Finset.mem_Iic.mpr hk.1)).mpr hk.2)⟩
  obtain ⟨t, ht⟩ := hgreat.exists
  exact ⟨count t, ht.1.1, hgreat.mono fun _ hu ↦ hu.unique ht⟩

/-- A fixed total multiplicity supplies the bound on the orders to test. -/
theorem eventually_count_constant_of_total
    (hr : ∀ᶠ t in f, Represents (s t) (count t))
    (h₀ : ∀ᶠ t in f, s t 0 = (D : ℂ))
    (hdet : ∀ k, 1 ≤ k → k ≤ D →
      (∀ᶠ t in f, (hankel (s t) k).det = 0) ∨ (∀ᶠ t in f, (hankel (s t) k).det ≠ 0)) :
    ∃ c ≤ D, ∀ᶠ t in f, count t = c :=
  eventually_count_constant hr ((hr.and h₀).mono fun _ ht ↦ ht.1.count_le ht.2) hdet

/-- Determinants of all finite orders inherit analyticity from the moments. -/
theorem analyticAt_det {s : ℝ → ℕ → ℂ} {x : ℝ}
    (hs : ∀ j, AnalyticAt ℝ (fun t ↦ s t j) x) (k : ℕ) :
    AnalyticAt ℝ (fun t ↦ (hankel (s t) k).det) x := by
  simp only [Matrix.det_apply', hankel, Matrix.of_apply]
  apply Finset.analyticAt_fun_sum
  intro σ _
  exact analyticAt_const.mul (Finset.univ.analyticAt_fun_prod
    (f := fun (i : Fin k) t ↦ s t ((σ i).val + i.val)) fun i _ ↦ hs _)

/-- If all moments extend analytically across zero, each finite Hankel
determinant vanishes identically or is nonzero on a right neighborhood. -/
theorem eventually_det_dichotomy {s : ℝ → ℕ → ℂ}
    (hs : ∀ j, AnalyticAt ℝ (fun t ↦ s t j) 0) (k : ℕ) :
    (∀ᶠ t in 𝓝[>] (0 : ℝ), (hankel (s t) k).det = 0) ∨
      (∀ᶠ t in 𝓝[>] (0 : ℝ), (hankel (s t) k).det ≠ 0) := by
  rcases (analyticAt_det hs k).eventually_eq_zero_or_eventually_ne_zero with h | h
  · exact Or.inl (h.filter_mono nhdsWithin_le_nhds)
  · exact Or.inr (h.filter_mono (nhdsWithin_mono _ fun _ ht ↦ ne_of_gt ht))

/-- On the analytic interior, fixed total multiplicity implies a constant
distinct root count for all sufficiently small positive parameters. -/
theorem eventually_count_constant_of_analytic {s : ℝ → ℕ → ℂ} {count : ℝ → ℕ}
    (hr : ∀ᶠ t in 𝓝[>] (0 : ℝ), Represents (s t) (count t))
    (h₀ : ∀ᶠ t in 𝓝[>] (0 : ℝ), s t 0 = (D : ℂ))
    (hs : ∀ j, AnalyticAt ℝ (fun t ↦ s t j) 0) :
    ∃ c ≤ D, ∀ᶠ t in 𝓝[>] (0 : ℝ), count t = c :=
  eventually_count_constant_of_total hr h₀ (fun k _ _ ↦ eventually_det_dichotomy hs k)

/-- At an asymptotic edge, all-orders bounds in a power chart for each
determinant up to the total multiplicity also suffice. -/
theorem eventually_count_constant_of_expansions {s : ℂ → ℕ → ℂ} {count : ℝ → ℕ}
    (hr : ∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), Represents (s t) (count t))
    (h₀ : ∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), s t 0 = (D : ℂ))
    (hs : ∀ k, 1 ≤ k → k ≤ D → FlatExpansion.Expansion (fun t ↦ (hankel (s t) k).det)) :
    ∃ c ≤ D, ∀ᶠ t in 𝓝[>] (0 : ℝ), count t = c :=
  eventually_count_constant_of_total (s := fun t : ℝ ↦ s t) hr h₀
    (fun k hk hD ↦ (hs k hk hD).dichotomy)

end

end UnivariateML.HankelRootCount

end
