module

public import Asymptotics.Families.SgedData
public import Asymptotics.Families.GedAffine

set_option linter.style.header false

/-! # Transport of all-free SGED maximizers to the unit interval

The raw chart uses the two signed displacements from zero and one
regardless of the true endpoints. Standardization preserves each hard
contact and every power penalty, and adds the same constant to every
finite log likelihood. This transports the whole set of maximizing
trials without any rule for choosing among ties.

## Deviations

The correspondence is stated for positive sample sizes and positive
interval length. Both translated half faces and uniforms are included.
-/

@[expose] public section
open Set Real MeasureTheory
namespace Asymptotics.SgedAffine
open SgedData SgedFree
open GedAffine (standard)
open Rate2EndpointCriterion (totalWidth)

variable {L B : ℝ} {n : ℕ} {x : Trial} {y : Fin n → ℝ}

noncomputable def unit (L B : ℝ) (n : ℕ) (x : Trial) : Trial :=
  (((x.1.1 + n * L) / B, (x.1.2 + n * (1 - L - B)) / B), x.2)

noncomputable def restore (L B : ℝ) (n : ℕ) (x : Trial) : Trial :=
  ((B * x.1.1 - n * L, B * x.1.2 - n * (1 - L - B)), x.2)

theorem unit_restore (L : ℝ) (hB : 0 < B) (n : ℕ) (x : Trial) :
    unit L B n (restore L B n x) = x := by
  simp [unit, restore, mul_div_cancel_left₀ _ hB.ne']

theorem width_eq (L : ℝ) (hB : 0 < B) (hn : 0 < n) (x : Trial) :
    width n (unit L B n x) = width n x / B := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  simp only [width, totalWidth, unit]
  field_simp
  ring

theorem box_iff (hB : 0 < B) (hn : 0 < n) :
    unit L B n x ∈ box n ↔ x ∈ box n := by
  simp only [box,mem_ofPred_eq,width_eq L hB hn,div_pos_iff_of_pos_right hB]
  rfl

private theorem left (n : ℕ) (L B y d : ℝ) :
    depth true n (standard L B y) + (d + n * L) / B = (depth true n y + d) / B := by
  simp only [depth, standard, ite_true]
  ring

private theorem right (n : ℕ) (L : ℝ) (hB : 0 < B) (y d : ℝ) :
    depth false n (standard L B y) + (d + n * (1 - L - B)) / B =
      (depth false n y + d) / B := by
  simp only [depth, standard, Bool.false_eq_true, ↓reduceIte]
  field_simp
  ring

theorem feasible_iff (hB : 0 < B) (hn : 0 < n) :
    feasible (standard L B ∘ y) (unit L B n x) ↔ feasible y x := by
  rw [feasible, box_iff hB hn, feasible]
  simp only [unit, covered, Function.comp_apply, left, right n L hB, le_div_iff₀ hB, zero_mul]

theorem ll_eq (hB : 0 < B) (hn : 0 < n) (hx : x ∈ box n) :
    ll (standard L B ∘ y) (unit L B n x) = ll y x + n * log B := by
  have he : height n (unit L B n x) = height n x + n * log B := by
    have hf (z : Trial) : height n z =
        -(n : ℝ) * log (width n z) + Twopiece4GedProfilePath.gammaTerm n z.2.2 := by
      simp only [height, BhattExperiment.drift, sub_zero, neg_div, sub_neg_eq_add,
        width, totalWidth]
    rw [hf, hf, width_eq L hB hn, log_div hx.2.2.ne' hB.ne']
    simp only [unit]
    ring
  rw [ll, he, ll, width_eq L hB hn]
  simp only [charge, unit, Rate2EndpointCriterion.edgePower, Function.comp_apply, left,
    right n L hB, ← mul_div_assoc, div_div_div_cancel_right₀ hB.ne']
  ring

theorem win_raw :
    win y x ↔ feasible y x ∧ ∀ z, feasible y z → ll y z ≤ ll y x := by
  classical
  unfold win
  refine and_congr_right fun hx ↦ ?_
  constructor
  · intro h z hz
    have he : value y z ≤ value y x := h hz.1
    simpa only [value, ite_eq_left hx, ite_eq_left hz, EReal.coe_le_coe_iff] using he
  · intro h z _
    change value y z ≤ value y x
    rw [value, value, ite_eq_left hx]
    split
    · next hz => exact EReal.coe_le_coe_iff.mpr (h z hz)
    · exact bot_le

theorem win_iff (hB : 0 < B) (hn : 0 < n) :
    win (standard L B ∘ y) (unit L B n x) ↔ win y x := by
  rw [win_raw, win_raw, feasible_iff hB hn]
  refine and_congr_right fun hx ↦ ?_
  constructor
  · intro h z hz
    have he := h _ ((feasible_iff (L := L) hB hn).mpr hz)
    rwa [ll_eq hB hn hz.1, ll_eq hB hn hx.1, add_le_add_iff_right] at he
  · intro h z hz
    obtain ⟨z,rfl⟩ := (show Function.Surjective (unit L B n) from
      fun z ↦ ⟨restore L B n z, unit_restore L hB n z⟩) z
    have hf := (feasible_iff hB hn).mp hz
    rw [ll_eq hB hn hf.1, ll_eq hB hn hx.1, add_le_add_iff_right]
    exact h z hf

end Asymptotics.SgedAffine
