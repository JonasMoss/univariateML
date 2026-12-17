module

public import Asymptotics.Families.BhattInverse
import all Asymptotics.Families.BhattInverse

set_option linter.style.header false

/-! # Length of the shortest covering interval

When the centre is fixed the farthest observation fixes the radius.
When it is free the extremes fix the endpoints. In either case the
length computed directly from the observations is the normalization
used at the hard origin of the Bhattacharjee chart.

## Deviations

The empty sample has covering length zero. The chart identity is
eventual along each good path.
-/

@[expose] public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.BhattCover
open BhattRace BhattChart BhattExperiment

noncomputable def length (held : Bool) (m : ℝ) {n : ℕ} (x : Fin n → ℝ) : ℝ :=
  if held then 2 * ⨆ i, |x i - m| else (⨆ i, x i) - ⨅ i, x i

theorem length_empty (held : Bool) (m : ℝ) (x : Fin 0 → ℝ) : length held m x = 0 := by
  simp [length, iSup, iInf]

theorem length_measurable (held : Bool) (m : ℝ) (n : ℕ) :
    Measurable (length held m (n := n)) := by
  unfold length
  split
  · apply Measurable.const_mul
    exact Measurable.iSup fun i ↦ by fun_prop
  · exact (Measurable.iSup fun i ↦ measurable_pi_apply i).sub
      (Measurable.iInf fun i ↦ measurable_pi_apply i)

theorem length_perm (held : Bool) (m : ℝ) {n : ℕ} (σ : Equiv.Perm (Fin n)) (x : Fin n → ℝ) :
    length held m (x ∘ σ) = length held m x := by
  simp only [length, Function.comp_apply, σ.iSup_comp (g := fun i ↦ |x i - m|),
    σ.iSup_comp (g := x), σ.iInf_comp (g := x)]

variable {a c r : ℝ} {n : ℕ} {w : Path}

/-- Every covering interval compatible with the centre restriction is at least
as long as the length statistic. -/
theorem length_le (held : Bool) (m : ℝ) (hn : 0 < n) (x : Fin n → ℝ)
    (hc : held = true → c = m) (h : ∀ i, |x i - c| ≤ r) : length held m x ≤ 2 * r := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  cases held
  · have hl : c - r ≤ ⨅ i, x i := le_ciInf fun i ↦ by linarith [(abs_le.mp (h i)).1]
    have hr : (⨆ i, x i) ≤ c + r := ciSup_le fun i ↦ by linarith [(abs_le.mp (h i)).2]
    simp only [length, Bool.false_eq_true, ite_false]
    linarith
  · rw [← hc rfl, length, ite_eq_left rfl]
    exact mul_le_mul_of_nonneg_left (ciSup_le h) zero_le_two

/-- The lower bound is achieved, even for a constant or empty sample. -/
theorem length_attained (held : Bool) (m : ℝ) (x : Fin n → ℝ) :
    ∃ c : ℝ, (held = true → c = m) ∧ ∀ i, |x i - c| ≤ length held m x / 2 := by
  cases held
  · refine ⟨((⨆ i, x i) + ⨅ i, x i) / 2, by simp, fun i ↦ ?_⟩
    simp only [length, Bool.false_eq_true, ite_false]
    exact abs_le.mpr ⟨by linarith [ciInf_le (Finite.bddBelow_range x) i],
      by linarith [le_ciSup (Finite.bddAbove_range x) i]⟩
  · refine ⟨m, fun _ ↦ rfl, fun i ↦ ?_⟩
    rw [length, ite_eq_left rfl, mul_div_cancel_left₀ _ two_ne_zero]
    exact le_ciSup (Finite.bddAbove_range (fun j ↦ |x j - m|)) i

theorem length_row (m : ℝ) (ha : 0 < a) (held : Bool) (hw : Good w)
    (h : ∀ b, anchor held w.1 b < n) :
    length held m (obs m a n w) = 2 * (physical m a held w n 0).1 := by
  have hn := Nat.zero_lt_of_lt (h true)
  obtain ⟨hr, hp, _⟩ := row m ha hw h 0 (mem_insert _ _)
  refine le_antisymm (length_le held m hn _ hr.2 ?_) ?_
  · intro i
    have he := hp i
    rw [BhattClosed.density_hard (by simp [physical_scale])] at he
    split at he
    · assumption
    · exact (lt_irrefl _ he).elim
  cases held
  · let i (b : Bool) : Fin n := ⟨anchor false w.1 b, h b⟩
    have hit (b : Bool) : obs m a n w (i b) =
        if b then (physical m a false w n 0).2.1 - (physical m a false w n 0).1
        else (physical m a false w n 0).2.1 + (physical m a false w n 0).1 := by
      have hb : w.1 (i b).val = b := BhattSigns.first_sign hw.1 b
      rw [BhattInverse.contact (held := false) m a (i b) (by rw [hb]), hb]
    have hl := ciInf_le (Finite.bddBelow_range (obs m a n w)) (i true)
    have hu := le_ciSup (Finite.bddAbove_range (obs m a n w)) (i false)
    rw [hit true, ite_eq_left rfl] at hl
    rw [hit false, ite_eq_right (by decide : false ≠ true)] at hu
    simp only [length, Bool.false_eq_true, ite_false]
    linarith
  · let i : Fin n := ⟨0, hn⟩
    have he := le_ciSup (Finite.bddAbove_range (fun j ↦ |obs m a n w j - m|)) i
    rw [BhattInverse.contact (held := true) m a i rfl, hr.2 rfl] at he
    rw [length, ite_eq_left rfl]
    refine mul_le_mul_of_nonneg_left (le_trans ?_ he) zero_le_two
    split <;> simp [le_abs_self]

theorem length_eq (m : ℝ) (ha : 0 < a) (held : Bool) (hw : Good w) :
    ∀ᶠ n in atTop, length held m (obs m a n w) = 2 * (physical m a held w n 0).1 := by
  filter_upwards [eventually_gt_atTop (anchor held w.1 true),
    eventually_gt_atTop (anchor held w.1 false)] with n hl hr
  exact length_row m ha held hw (by rintro (_ | _) <;> assumption)

end Asymptotics.BhattCover
