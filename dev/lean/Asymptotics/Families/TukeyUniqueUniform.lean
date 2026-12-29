module

public import Asymptotics.Families.TukeyUniqueHigh
public import UnivariateML.Generic.AEContactBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform optimizers for classical Tukey at shape two

At a fixed scale, every feasible location maximizes the likelihood.
When the scale can be reduced at a midpoint, two different optimal
locations would admit a narrower interval covering the data.
-/

public section
open Real Set Asymptotics.FKMLFractional UnivariateML.AEContact

namespace Asymptotics.FKMLUnique

variable {n : ℕ} {w : Fin n → ℕ} {x : Sample n} {D : Set Chart} {q r : Chart}

theorem high_valid (hs : 0 < q.1.2) (hu : q.2 = (2,2)) :
    Valid high D x q ↔ q ∈ D ∧ ∀ i, |x i - q.1.1| ≤ q.1.2 / 2 := by
  unfold Valid
  apply and_congr_right
  intro _
  apply forall_congr'
  intro i
  rw [high_eq_uniform (by rw [hu]) (by rw [hu]) hs]
  split <;> simp_all

private theorem high_height (hs : 0 < q.1.2) (hu : q.2 = (2,2))
    (hq : Valid high D x q) (i : Fin n) : high (x i) q = q.1.2⁻¹ := by
  rw [high_eq_uniform (by rw [hu]) (by rw [hu]) hs, ite_eq_left (((high_valid hs hu).mp hq).2 i)]

theorem high_fixed (hD : ∀ z ∈ D, 0 < z.1.2 ∧ z.2 = (2,2))
    {s : ℝ} (hs : ∀ z ∈ D, z.1.2 = s) :
    Wins high D w x r ↔ Valid high D x r := by
  refine ⟨fun hr ↦ hr.1, fun hr ↦ ⟨hr, fun z hz ↦ le_of_eq ?_⟩⟩
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [high_height (hD z hz.1).1 (hD z hz.1).2 hz, high_height (hD r hr.1).1 (hD r hr.1).2 hr,
    hs z hz.1, hs r hr.1]

theorem high_scale_min (hn : 0 < n) (hw : ∀ i, 0 < w i)
    (hD : ∀ z ∈ D, 0 < z.1.2 ∧ z.2 = (2,2))
    (hq : Wins high D w x q) (hr : Valid high D x r) : q.1.2 ≤ r.1.2 := by
  by_contra! h
  obtain ⟨hq₀,hqu⟩ := hD q hq.1.1
  obtain ⟨hr₀,hru⟩ := hD r hr.1
  apply (hq.2 r hr).not_gt
  have lt (i : Fin n) : w i * log (high (x i) q) < w i * log (high (x i) r) := by
    refine mul_lt_mul_of_pos_left (log_lt_log (hq.1.2 i) ?_) (Nat.cast_pos.mpr (hw i))
    rw [high_height hq₀ hqu hq.1, high_height hr₀ hru hr]
    exact inv_strictAnti₀ hr₀ h
  let i : Fin n := ⟨0,hn⟩
  exact Finset.sum_lt_sum (fun j _ ↦ (lt j).le) ⟨i, Finset.mem_univ i, lt i⟩

theorem high_unique (hn : 0 < n) (hw : ∀ i, 0 < w i)
    (hD : ∀ z ∈ D, 0 < z.1.2 ∧ z.2 = (2,2))
    (hmid : ∀ p ∈ D, ∀ z ∈ D, p.1.2 = z.1.2 → ∀ s : ℝ, 0 < s → s < p.1.2 →
      (((p.1.1 + z.1.1)/2, s), 2, 2) ∈ D)
    (hq : Wins high D w x q) (hr : Wins high D w x r) : q = r := by
  obtain ⟨hq₀,hqu⟩ := hD q hq.1.1
  obtain ⟨hr₀,hru⟩ := hD r hr.1.1
  have he := le_antisymm (high_scale_min hn hw hD hq hr.1) (high_scale_min hn hw hD hr hq.1)
  refine Prod.ext (Prod.ext ?_ he) (hqu.trans hru.symm)
  by_contra hne
  let s := q.1.2 - |q.1.1 - r.1.1|/2
  have hlt : s < q.1.2 := sub_lt_self _ (half_pos (abs_pos.mpr (sub_ne_zero.mpr hne)))
  have cover (i : Fin n) :
      0 < s ∧ |x i - (q.1.1 + r.1.1)/2| ≤ s/2 := by
    obtain ⟨h₁,h₂⟩ := abs_le.mp (((high_valid hq₀ hqu).mp hq.1).2 i)
    obtain ⟨h₃,h₄⟩ := abs_le.mp (((high_valid hr₀ hru).mp hr.1).2 i)
    unfold s
    rw [abs_le]
    rcases le_total q.1.1 r.1.1 with h | h
    · rw [abs_of_nonpos (sub_nonpos.mpr h)]
      constructor <;> [linarith; constructor <;> linarith]
    · rw [abs_of_nonneg (sub_nonneg.mpr h)]
      constructor <;> [linarith; constructor <;> linarith]
  have hs := (cover ⟨0,hn⟩).1
  let z : Chart := (((q.1.1 + r.1.1)/2, s), 2, 2)
  have hv : Valid high D x z := (high_valid (q := z) hs rfl).mpr
    ⟨hmid q hq.1.1 r hr.1.1 he s hs hlt, fun i ↦ (cover i).2⟩
  exact hlt.not_ge (high_scale_min hn hw hD hq hv)

end Asymptotics.FKMLUnique
