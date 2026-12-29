module

public import Asymptotics.Families.FKMLUniqueCore
public import Asymptotics.Families.FKMLUniqueMask
public import Asymptotics.Families.FKMLUniqueIdentify
public import Asymptotics.Families.FKMLUniqueMeasurable
public import Asymptotics.Families.FKMLUniqueUniform
public import Asymptotics.Families.TukeyUniqueUniform
import Mathlib.Tactic

/-!
# Generic uniqueness of FKML and classical Tukey lambda fits

Fix the counts and the held coordinates. A pair of distinct positive winners
requires a free location, a held scale and two uniform members, almost
everywhere in the distinct levels when their number exceeds twice the free
dimension. The fixed-scale statements describe the entire maximizing set.

## Deviations
Theorems use injective level vectors, allowing every ordering. They are
conditional on attainment and make no assertion about exceptional samples.
-/

set_option linter.style.header false

@[expose] public section
noncomputable section
open Set Filter MeasureTheory Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal UnivariateML.AEContact

namespace Asymptotics.FKMLUnique

variable {d n : ℕ} {D : Set Chart} {f : ℝ → Chart → ℝ} {w : Fin n → ℕ}


theorem ae_low (hd : d + d < n) (hw : ∀ i, 0 < w i)
    (hchart : ∃ φ : Sample d → Chart, AnalyticOnNhd ℝ φ univ ∧ D ⊆ range φ)
    (hD : IsLocallyClosed D)
    (hs : ∀ q ∈ D, 0 < q.1.2 ∧ q.2.1 ≤ 1 ∧ q.2.2 ≤ 1) :
    ∀ᵐ x ∂volume, ∀ q r, Wins density D w x q → Wins density D w x r →
      q = r ∨ (q.2 = (1,1) ∧ r.2 = (1,1)) := by
  have hend (q) (hq : q ∈ D) (y) (hy : 0 < density y q) :
      (q,y) ∈ inside ∨ y = q.1.1 + -(1 : ℝ) * q.1.2 ∨ y = q.1.1 + 1 * q.1.2 := by
    unfold density at hy
    split at hy
    next h => exact .inl ⟨(hs _ hq).1,h⟩
    split at hy
    next h =>
      right
      rcases h with h | h
      · left; simpa [sub_eq_add_neg] using h.2
      · right; simpa using h.2
    exact (lt_irrefl _ hy).elim
  filter_upwards [ae_pair hd hw hchart (density_measurable hD (fun q h ↦ (hs q h).1) w)
    (fun _ _ _ _ ↦ rfl) 1 hend] with x hx q r hq hr
  obtain ⟨y,hi,hj,he⟩ := hx q r hq hr
  exact identify_low (hs q hq.1.1).2 (hs r hr.1.1).2 hi hj he

theorem ae_high {a : ℝ} (ha : 1 < a) (hd : d + d < n) (hw : ∀ i, 0 < w i)
    (hchart : ∃ φ : Sample d → Chart, AnalyticOnNhd ℝ φ univ ∧ D ⊆ range φ)
    (hD : IsLocallyClosed D) (hs : ∀ q ∈ D, 0 < q.1.2 ∧ q.2 = (a,a)) :
    ∀ᵐ x ∂volume, ∀ q r, Wins high D w x q → Wins high D w x r →
      q = r ∨ a = 2 := by
  have h (q) (hq : q ∈ D) : 0 < q.1.2 ∧ q.2.1 = q.2.2 ∧ 1 < q.2.1 := by
    rw [(hs _ hq).2]
    exact ⟨(hs _ hq).1,rfl,ha⟩
  have hend (q) (hq : q ∈ D) (y) (hy : 0 < high y q) :
      (q,y) ∈ inside ∨ y = q.1.1 + -a⁻¹ * q.1.2 ∨ y = q.1.1 + a⁻¹ * q.1.2 := by
    obtain ⟨hp,he,ha'⟩ := h q hq
    have ht := (high_pos_iff he ha' hp).mp hy
    simpa [sub_eq_add_neg, div_eq_mul_inv, (hs q hq).2, mul_comm] using ht
  filter_upwards [ae_pair hd hw hchart (high_measurable hD h w)
    (fun q hq _ hi ↦ high_inside (h q hq).2.1 (h q hq).2.2 hi) a⁻¹ hend]
    with x hx q r hq hr
  obtain ⟨y,hi,hj,he⟩ := hx q r hq hr
  exact identify_high ha (hs q hq.1.1).2 (hs r hr.1.1).2 hi hj he
