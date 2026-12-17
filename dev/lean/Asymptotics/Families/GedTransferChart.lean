module

public import Asymptotics.Families.GedPhysical
public import Asymptotics.Families.GedMovingSelection
import all Asymptotics.Families.BhattInverse

set_option linter.style.header false

/-! # Physical optimizers in the fixed-skew GED chart

The mean-chart span and the reported mean give two inward endpoint
displacements after the hard anchors are removed. Every physical
optimizer on a marked row is recovered in these coordinates, including
the hard interval on a tie.

## Deviations

The sample is the normalized uniform race. Recovery requires the row
to include both anchor indices. The result is simultaneous over all
maximizers of the physical closure criterion.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.GedTransfer
open BhattRace BhattExperiment GedMovingGain Twopiece3SgedUniformChart
open GedPhysical (Param feasible win breadth)
open GedMovingSelection (finite)

noncomputable def row (w : Path) (n : ℕ) := obs (1/2) (1/2) n w

noncomputable def physical (held : Bool) (w : Path) (n : ℕ) (p : Point) : Param :=
  ((1/2 + (offset held w n p true - offset held w n p false) / (2 * n),
    span held w n p), p.2 / n)

noncomputable def chart (held : Bool) (w : Path) (n : ℕ) (q : Param) : Point :=
  if 0 < q.2 then
    ((n * (q.1.1 - q.1.2/2) - start held w n true,
      n * (1 - q.1.1 - q.1.2/2) - start held w n false), n * q.2)
  else 0

variable {r : ℝ} {held : Bool} {n : ℕ} {w : Path} {p : Point} {q : Param}

theorem span_eq (held : Bool) (w : Path) (n : ℕ) (p : Point) :
    span held w n p = 1 - (offset held w n p true + offset held w n p false) / n := by
  simp [span, offset, hard, total, side]
  ring

theorem breadth_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point) :
    breadth (physical held w n p) = width r held w n p := (width_eq r held w hn p).symm

theorem mean_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (ht : 0 ≤ p.2) :
    GedMovingSelection.mean r held w n p = (physical held w n p).1.1 := by
  have h := congrArg Prod.fst (GedMovingSelection.report_eq r held w hn ht)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  dsimp only [GedMovingSelection.report] at h
  dsimp only [physical]
  field_simp
  linarith only [h]

theorem join_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (ht : 0 ≤ p.2) :
    GedPhysical.join r (physical held w n p) = center r held w n p := by
  rw [GedPhysical.join, ← mean_eq r held w hn ht, breadth_eq r held w hn]
  exact add_sub_cancel_right _ _

theorem soft (r : ℝ) (hn : 0 < n) (hp : p ∈ finite r held w n) :
    feasible held (row w n) (physical held w n p) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h := hp.1.1
  have hs : 0 < span held w n p := by
    have he := hp.2.2
    rw [width_eq r held w hn] at he
    have hh : 0 < halfExt (p.2/n) := by
      unfold halfExt
      exact div_pos (Gamma_pos_of_pos (by positivity))
        (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
    exact pos_of_mul_pos_left he (by positivity)
  refine ⟨⟨hs, (div_pos h hn').le, (div_le_one hn').mpr hp.2.1, ?_⟩, ?_⟩
  · intro he
    subst held
    exact (mean_eq r true w hn h.le).symm.trans (held_mean r w hn hp.1)
  · exact fun he ↦ absurd he (div_pos h hn').ne'

theorem invert (r : ℝ) (w : Path) (hn : 0 < n) (hq : q ∈ GedPhysical.domain held)
    (ht : 0 < q.2) :
    chart held w n q ∈ finite r held w n ∧ physical held w n (chart held w n q) = q := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hL : offset held w n (chart held w n q) true = n * (q.1.1 - q.1.2/2) := by
    simp [offset, chart, side, ht]
  have hR : offset held w n (chart held w n q) false = n * (1 - q.1.1 - q.1.2/2) := by
    simp [offset, chart, side, ht]
  have ht' : (chart held w n q).2 = n * q.2 := by simp [chart, ht]
  have he : physical held w n (chart held w n q) = q := by
    rw [physical, span_eq, hL, hR, ht']
    ext <;> dsimp only <;> field_simp <;> ring
  refine ⟨⟨⟨by rw [ht']; positivity, ?_⟩, ?_, ?_⟩, he⟩
  · intro hh
    simp [chart, ht, hq.2.2.2 hh, start, anchor, hh, hn.ne']
    ring
  · rw [ht']
    exact mul_le_of_le_one_right hn'.le hq.2.2.1
  · rw [← breadth_eq r held w hn, he]
    have hh : 0 < halfExt q.2 := by
      unfold halfExt
      exact div_pos (Gamma_pos_of_pos (by positivity))
        (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
    exact mul_pos hq.1 (by positivity)

theorem hard_chart (held : Bool) (w : Path) (n : ℕ) :
    let d := BhattChart.physical (1/2) (1/2) held w n 0
    physical held w n 0 = ((d.2.1, 2 * d.1), 0) := by
  rw [physical, span_eq]
  dsimp only [BhattChart.physical]
  ext <;> simp only [Prod.snd_zero, zero_div] <;> ring

theorem hard_feasible (hw : Good w) (hh : ∀ b, anchor held w.1 b < n) :
    feasible held (row w n) (physical held w n 0) := by
  obtain ⟨hd,hf,_⟩ := BhattChart.row (1/2) (by norm_num : (0 : ℝ) < 1/2)
    hw hh 0 (mem_insert _ _)
  rw [hard_chart]
  have hz := hd.1.2.2
  rw [BhattChart.physical_scale] at hz
  simp only [Prod.snd_zero, mul_zero, add_zero] at hz
  refine ⟨⟨mul_pos two_pos hz, le_rfl, zero_le_one, hd.2⟩, fun _ i ↦ ?_⟩
  have he := hf i
  rw [BhattClosed.density_hard (by simp [BhattChart.physical_scale])] at he
  dsimp only
  rw [mul_div_cancel_left₀ _ two_ne_zero]
  split at he
  · assumption
  · exact (lt_irrefl _ he).elim

theorem hard_recover (hw : Good w) (hh : ∀ b, anchor held w.1 b < n)
    (hq : win r held (row w n) q) (ht : q.2 = 0) :
    physical held w n 0 = q := by
  have hn := Nat.zero_lt_of_lt (hh true)
  have h0 := hard_feasible hw hh
  have hp : 0 < (physical held w n 0).1.2 := h0.1.1
  have hwidth : q.1.2 ≤ (physical held w n 0).1.2 := by
    by_contra! h
    have hc := hq.2 _ h0
    have hz : (physical held w n 0).2 = 0 := by simp [physical]
    rw [GedPhysical.score, ite_eq_right (not_lt_of_ge hz.le), GedPhysical.score,
      ite_eq_right (not_lt_of_ge ht.le)] at hc
    linarith only [hc,mul_lt_mul_of_pos_left (log_lt_log hp h) (Nat.cast_pos.mpr hn)]
  rw [hard_chart] at hwidth ⊢
  let z : Bhatt.Param := (q.1.2 / 2, q.1.1, 0)
  have hz : z ∈ BhattClosed.chart held (1/2) :=
    ⟨⟨(half_pos hq.1.1.1).le, le_rfl, by simpa [z] using half_pos hq.1.1.1⟩,hq.1.1.2.2.2⟩
  have he := BhattInverse.determines (a := 1/2) hw hh hz rfl
    (by dsimp [z]; linarith only [hwidth]) (hq.1.2 ht)
  rw [he]
  simp only [z, show 2 * (q.1.2 / 2) = q.1.2 by ring, ← ht]

theorem physical_score (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point)
    (hp : p ∈ insert 0 (finite r held w n)) :
    GedPhysical.score r (row w n) (physical held w n p) =
      GedMovingSelection.score r held w n p + hardValue held w n := by
  rcases hp with rfl | h
  · simp [GedPhysical.score, physical, GedMovingSelection.score, hardValue,
      drift, span, total]
  · have ht := h.1.1
    have ht' : 0 < (physical held w n p).2 := div_pos ht (Nat.cast_pos.mpr hn)
    rw [GedPhysical.score, ite_eq_left ht', GedMovingSelection.score, ite_eq_left ht,
      gain, sub_add_cancel, join_eq r held w hn ht.le, breadth_eq r held w hn]
    rw [show 1 / (physical held w n p).2 = n / p.2 by simp [physical], row]

theorem recover (hw : Good w) (hh : ∀ b, anchor held w.1 b < n)
    (hq : win r held (row w n) q) :
    chart held w n q ∈ insert 0 (finite r held w n) ∧
      IsMaxOn (GedMovingSelection.score r held w n) (insert 0 (finite r held w n))
        (chart held w n q) ∧ physical held w n (chart held w n q) = q := by
  have hn := Nat.zero_lt_of_lt (hh true)
  have he : chart held w n q ∈ insert 0 (finite r held w n) ∧
      physical held w n (chart held w n q) = q := by
    rcases hq.1.1.2.1.eq_or_lt with ht | ht
    · rw [chart, ite_eq_right (not_lt_of_ge ht.ge)]
      exact ⟨Or.inl rfl, hard_recover hw hh hq ht.symm⟩
    obtain ⟨hp,he⟩ := invert r w hn hq.1.1 ht
    exact ⟨Or.inr hp,he⟩
  refine ⟨he.1,?_,he.2⟩
  intro p hp
  have hf : feasible held (row w n) (physical held w n p) := by
    rcases hp with rfl | hp
    · exact hard_feasible hw hh
    exact soft r hn hp
  have hh' := hq.2 _ hf
  rw [physical_score r held w hn p hp, ← he.2, physical_score r held w hn _ he.1] at hh'
  exact le_of_add_le_add_right hh'

end Asymptotics.GedTransfer
