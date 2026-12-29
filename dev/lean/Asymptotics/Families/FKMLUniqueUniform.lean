module

public import Asymptotics.Families.FKMLGlobalBase
public import UnivariateML.Generic.AEContactBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform exceptions in the FKML and diagonal Tukey families

A feasible uniform at fixed scale wins, with ties exactly among feasible
uniforms. At free scale two uniform winners coincide whenever the family
allows narrowing a uniform at the average of their locations.
-/

@[expose] public section
noncomputable section
open Real Set UnivariateML.AEContact
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLUnique

variable {n : ℕ} {w : Fin n → ℕ} {x : Sample n} {D : Set Chart} {q r : Chart}

theorem uniform_density {y : ℝ} (hs : 0 < q.1.2) (hu : q.2 = (1, 1)) :
    density y q = if |y-q.1.1| ≤ q.1.2 then (2*q.1.2)⁻¹ else 0 := by
  obtain ⟨⟨m, s⟩, v⟩ := q
  change v = _ at hu
  subst v
  change 0 < s at hs
  change density y ((m, s), 1, 1) = if |y-m| ≤ s then (2*s)⁻¹ else 0
  have form (u : ℝ) : physical ((m, s), 1, 1) u = m + s * (2*u - 1) := by
    norm_num [physical, tail]
    left; ring
  simp only [abs_le, density]
  split
  · rename_i h
    obtain ⟨u, hu, he⟩ := h
    rw [form] at he
    rw [ite_eq_left (by constructor <;> nlinarith [hu.1, hu.2])]
    norm_num [weight, mul_comm]
  rename_i h
  split
  · rename_i hc
    rcases hc with ⟨_, hy⟩ | ⟨_, hy⟩ <;> simp only at hy <;> rw [ite_eq_left (by constructor <;> linarith)]
  rename_i hc
  symm
  apply ite_eq_right
  rintro ⟨hl, hr⟩
  have h₁ : y ≠ m-s := fun he ↦ hc (.inl ⟨rfl, he⟩)
  have h₂ : y ≠ m+s := fun he ↦ hc (.inr ⟨rfl, he⟩)
  apply h
  have h₃ := lt_of_le_of_ne (show m-s ≤ y by linarith) h₁.symm
  have h₄ := lt_of_le_of_ne (show y ≤ m+s by linarith) h₂
  refine ⟨(y-m+s)/(2*s), ⟨div_pos (by linarith) (by positivity),
    (div_lt_one (by positivity)).mpr (by linarith)⟩, ?_⟩
  rw [form]
  field_simp
  ring

theorem uniform_valid (hs : 0 < q.1.2) (hu : q.2 = (1, 1)) :
    Valid density D x q ↔ q ∈ D ∧ ∀ i, |x i - q.1.1| ≤ q.1.2 := by
  unfold Valid
  apply and_congr_right
  intro _
  apply forall_congr'
  intro i
  rw [uniform_density hs hu]
  split <;> simp_all

private theorem uniform_height (hs : 0 < q.1.2) (hu : q.2 = (1, 1))
    (hq : Valid density D x q) (i : Fin n) : density (x i) q = (2*q.1.2)⁻¹ := by
  rw [uniform_density hs hu, ite_eq_left (((uniform_valid hs hu).mp hq).2 i)]

private theorem density_bound {y : ℝ} (hs : 0 < q.1.2)
    (ha : q.2.1 ≤ 1) (hb : q.2.2 ≤ 1) :
    density y q ≤ (2*q.1.2)⁻¹ ∧
    (density y q = (2*q.1.2)⁻¹ → q.2 = (1, 1) ∨ contact q y) := by
  unfold density
  split
  · rename_i h
    let u := h.choose
    obtain ⟨⟨hl, hr⟩, _⟩ := h.choose_spec
    have hl' : 0 < 1-u := sub_pos.mpr hr
    have hr' : 1-u < 1 := sub_lt_self _ hl
    have h₁ : 1 ≤ u ^ (q.2.1-1) :=
      one_le_rpow_of_pos_of_le_one_of_nonpos hl hr.le (sub_nonpos.mpr ha)
    have h₂ : 1 ≤ (1-u) ^ (q.2.2-1) :=
      one_le_rpow_of_pos_of_le_one_of_nonpos hl' hr'.le (sub_nonpos.mpr hb)
    unfold weight
    rw [mul_comm (2 : ℝ)]
    refine ⟨inv_anti₀ ?_ ?_, ?_⟩
    · positivity
    · exact mul_le_mul_of_nonneg_left (by linarith) hs.le
    intro he
    have hh := mul_left_cancel₀ hs.ne' (inv_injective he)
    left
    apply Prod.ext
    · exact ha.eq_or_lt.resolve_right fun ht ↦ by
        have hg := one_lt_rpow_of_pos_of_lt_one_of_neg hl hr (sub_neg.mpr ht)
        linarith
    · exact hb.eq_or_lt.resolve_right fun ht ↦ by
        have hg := one_lt_rpow_of_pos_of_lt_one_of_neg hl' hr' (sub_neg.mpr ht)
        linarith
  split
  · rename_i hc
    exact ⟨le_rfl, fun _ ↦ Or.inr hc⟩
  · have hp : 0 < (2*q.1.2)⁻¹ := by positivity
    exact ⟨hp.le, fun he ↦ (hp.ne he).elim⟩

private theorem uniform_dominates (hs : 0 < q.1.2)
    (hu : q.2 = (1, 1)) (hq : Valid density D x q)
    (hr : Valid density D x r) (ha : r.2.1 ≤ 1) (hb : r.2.2 ≤ 1)
    (he : r.1.2 = q.1.2) :
    total density w x r ≤ total density w x q := by
  refine Finset.sum_le_sum fun i _ ↦ mul_le_mul_of_nonneg_left
    (Real.log_le_log (hr.2 i) ?_) (Nat.cast_nonneg _)
  rw [uniform_height hs hu hq, ← he]
  exact (density_bound (he.symm ▸ hs) ha hb).1

theorem uniform_fixed (hn : 2 ≤ n) (hw : ∀ i, 0 < w i) (hx : Function.Injective x)
    (hD : ∀ z ∈ D, 0 < z.1.2 ∧ z.2.1 ≤ 1 ∧ z.2.2 ≤ 1)
    (hs : ∀ z ∈ D, z.1.2 = q.1.2) (hq : Valid density D x q) (hu : q.2 = (1, 1)) :
    Wins density D w x r ↔ Valid density D x r ∧ r.2 = (1, 1) := by
  constructor
  · intro hr
    refine ⟨hr.1, ?_⟩
    by_contra hnu
    obtain ⟨hsr, ha, hb⟩ := hD r hr.1.1
    have hsq := (hD q hq.1).1
    have hle (i : Fin n) : density (x i) r ≤ density (x i) q := by
      rw [uniform_height hsq hu hq, ← hs r hr.1.1]
      exact (density_bound hsr ha hb).1
    have hex : ∃ i, density (x i) r < density (x i) q := by
      by_contra! h
      have hc (i : Fin n) : contact r (x i) := by
        have he := le_antisymm (hle i) (h i)
        rw [uniform_height hsq hu hq, ← hs r hr.1.1] at he
        exact ((density_bound hsr ha hb).2 he).resolve_left hnu
      let i : Fin n := ⟨0, by omega⟩
      let j : Fin n := ⟨1, by omega⟩
      have hne : x i ≠ x j := hx.ne (by simp [i, j])
      rcases hc i with ⟨a, b⟩ | ⟨a, b⟩ <;> rcases hc j with ⟨c, d⟩ | ⟨c, d⟩
      · exact hne (b.trans d.symm)
      · exact hnu (Prod.ext a c)
      · exact hnu (Prod.ext c a)
      · exact hne (b.trans d.symm)
    obtain ⟨i, hi⟩ := hex
    apply (hr.2 q hq).not_gt
    exact Finset.sum_lt_sum
      (fun j _ ↦ mul_le_mul_of_nonneg_left (log_le_log (hr.1.2 j) (hle j)) (Nat.cast_nonneg _))
      ⟨i, Finset.mem_univ i, mul_lt_mul_of_pos_left (log_lt_log (hr.1.2 i) hi)
        (Nat.cast_pos.mpr (hw i))⟩
  rintro ⟨hr, hv⟩
  refine ⟨hr, fun z hz ↦ ?_⟩
  exact uniform_dominates (hD r hr.1).1 hv hr hz (hD z hz.1).2.1 (hD z hz.1).2.2
    ((hs z hz.1).trans (hs r hr.1).symm)

private theorem uniform_minimal (hn : 0 < n) (hw : ∀ i, 0 < w i)
    (hD : ∀ z ∈ D, 0 < z.1.2) (hq : Wins density D w x q) (hr : Valid density D x r)
    (hu : q.2 = (1, 1)) (hv : r.2 = (1, 1)) : q.1.2 ≤ r.1.2 := by
  by_contra! h
  apply (hq.2 r hr).not_gt
  refine Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩ fun i _ ↦ ?_
  refine mul_lt_mul_of_pos_left (log_lt_log (hq.1.2 i) ?_) (Nat.cast_pos.mpr (hw i))
  rw [uniform_height (hD q hq.1.1) hu hq.1, uniform_height (hD r hr.1) hv hr]
  exact inv_strictAnti₀ (mul_pos two_pos (hD r hr.1)) (mul_lt_mul_of_pos_left h two_pos)

theorem uniform_unique (hn : 2 ≤ n) (hw : ∀ i, 0 < w i) (_hx : Function.Injective x)
    (hD : ∀ z ∈ D, 0 < z.1.2)
    (hmid : ∀ p ∈ D, ∀ z ∈ D, p.2 = (1, 1) → z.2 = (1, 1) → p.1.2 = z.1.2 →
      ∀ s : ℝ, 0 < s → s < p.1.2 → (((p.1.1 + z.1.1)/2, s), 1, 1) ∈ D)
    (hq : Wins density D w x q) (hr : Wins density D w x r)
    (hu : q.2 = (1, 1)) (hv : r.2 = (1, 1)) : q = r := by
  have hn' : 0 < n := by omega
  have hs := le_antisymm (uniform_minimal hn' hw hD hq hr.1 hu hv)
    (uniform_minimal hn' hw hD hr hq.1 hv hu)
  refine Prod.ext (Prod.ext ?_ hs) (hu.trans hv.symm)
  by_contra h
  have ha := hD q hq.1.1
  have hq' i := abs_le.mp (((uniform_valid ha hu).mp hq.1).2 i)
  have hr' i := abs_le.mp (((uniform_valid (hD r hr.1.1) hv).mp hr.1).2 i)
  let s := q.1.2 - |q.1.1-r.1.1|/4
  have hs' : s < q.1.2 := sub_lt_self _ (div_pos (abs_pos.mpr (sub_ne_zero.mpr h)) (by norm_num))
  have hp : 0 < s := by
    let i : Fin n := ⟨0, hn'⟩
    unfold s
    rcases le_total q.1.1 r.1.1 with hle|hle
    · rw [abs_of_nonpos (sub_nonpos.mpr hle)]
      linarith [(hq' i).2, (hr' i).1]
    · rw [abs_of_nonneg (sub_nonneg.mpr hle)]
      linarith [(hq' i).1, (hr' i).2]
  let z : Chart := (((q.1.1 + r.1.1)/2, s), 1, 1)
  have hz : Valid density D x z := by
    refine (uniform_valid (q := z) hp rfl).mpr ⟨hmid q hq.1.1 r hr.1.1 hu hv hs s hp hs', ?_⟩
    intro i
    change |x i - (q.1.1 + r.1.1)/2| ≤ q.1.2 - |q.1.1-r.1.1|/4
    rcases le_total q.1.1 r.1.1 with hle|hle
    · rw [abs_of_nonpos (sub_nonpos.mpr hle), abs_le]
      constructor <;> linarith [(hq' i).2, (hr' i).1]
    · rw [abs_of_nonneg (sub_nonneg.mpr hle), abs_le]
      constructor <;> linarith [(hq' i).1, (hr' i).2]
  exact hs'.not_ge (uniform_minimal hn' hw hD hq hz hu rfl)

end Asymptotics.FKMLUnique
