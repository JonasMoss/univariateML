module

public import Asymptotics.Families.BhattChart
public import Asymptotics.Families.BhattWin

set_option linter.style.header false

/-! # Returning a global Bhattacharjee optimizer to the uniform chart

At positive noise the change of coordinates is invertible. At zero noise
the density must be positive on every observation and the width cannot
exceed the width of the hard trial. Contacts on both sides then determine
the interval, or a single contact determines it when the centre is held.

## Deviations

Entry requires a lower bound on the fitted half-width. The theorem is
pathwise and covers all exact optimizers satisfying this bound.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.BhattInverse
open BhattRace BhattExperiment BhattChart
open BhattMoving (sample)
open BhattClosed (density win)

variable {m a : ℝ} {held : Bool} {w : Path} {n : ℕ} {q : Bhatt.Param}

private theorem invert (ha : 0 < a) (w : Path) (hn : 0 < n)
    (hq : q ∈ BhattClosed.chart held m) (hs : 0 < q.2.2)
    (hb : a * (1 - 1 / 4096) < q.1) :
    ∃ p ∈ chart held w n, physical m a held w n p = q := by
  let L := (n : ℝ) * (a - q.1 + (q.2.1 - m)) / (2 * a)
  let R := (n : ℝ) * (a - q.1 - (q.2.1 - m)) / (2 * a)
  let p : Point := ((L - start held w n true, R - start held w n false),
    n * q.2.2 / (2 * a))
  have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  refine ⟨p, ⟨⟨by dsimp [p]; positivity, ?_⟩, ?_⟩, ?_⟩
  · intro h
    simp [p, L, R, hq.2 h, start, anchor, h]
  · have he : hard held w n + total p.1 = n * (a - q.1) / a := by
      dsimp [hard, total, p, L, R]
      field_simp
      ring
    rw [he, div_le_iff₀ ha]
    nlinarith only [mul_lt_mul_of_pos_left hb hN]
  · have hl : offset held w n p true = L := by simp [offset, p, side]
    have hr : offset held w n p false = R := by simp [offset, p, side]
    dsimp only [physical]
    rw [hl, hr]
    ext <;> dsimp [L, R, p] <;> field_simp <;> ring

private theorem contact (m a : ℝ) (i : Fin n)
    (hi : anchor held w.1 (w.1 i.val) = i.val) :
    let r := physical m a held w n 0
    obs m a n w i = if w.1 i.val then r.2.1 - r.1 else r.2.1 + r.1 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  dsimp only [physical, obs]
  have h : start held w n (w.1 i.val) = BhattDepth.depth n i.val w.2 := by
    rw [start, hi]
  cases he : w.1 i.val <;> rw [he] at h <;>
    simp [offset, side, h, BhattDepth.depth] <;> field_simp <;> ring

private theorem determines (hw : Good w) (h : ∀ b, anchor held w.1 b < n)
    (hq : q ∈ BhattClosed.chart held m) (hs : q.2.2 = 0)
    (hwidth : q.1 ≤ (physical m a held w n 0).1)
    (hc : ∀ i, |obs m a n w i - q.2.1| ≤ q.1) :
    physical m a held w n 0 = q := by
  have hσ : (physical m a held w n 0).2.2 = q.2.2 := by simp [physical_scale, hs]
  cases held
  · have hit (b : Bool) :
        |(if b then (physical m a false w n 0).2.1 - (physical m a false w n 0).1
            else (physical m a false w n 0).2.1 + (physical m a false w n 0).1) - q.2.1| ≤
          q.1 := by
      let i : Fin n := ⟨anchor false w.1 b, h b⟩
      have hb : w.1 i.val = b := BhattSigns.first_sign hw.1 b
      have he := contact (held := false) (w := w) m a i (by rw [hb])
      have hi := hc i
      rw [he, hb] at hi
      exact hi
    have hl := (abs_le.mp (hit true)).1
    have hr := (abs_le.mp (hit false)).2
    simp only [Bool.false_eq_true, ite_true, ite_false] at hl hr
    exact Prod.ext (by linarith) (Prod.ext (by linarith) hσ)
  · let i : Fin n := ⟨0, h true⟩
    have hm : (physical m a true w n 0).2.1 = q.2.1 := by
      simp [physical, start, offset, anchor, side, hq.2 rfl]
    have hi := hc i
    have he := contact (held := true) (w := w) m a i rfl
    rw [he, hm] at hi
    refine Prod.ext (le_antisymm ?_ hwidth) (Prod.ext hm hσ)
    split at hi <;> linarith [abs_le.mp hi]

private theorem hard_eq (ha : 0 < a) (hw : Good w) (h : ∀ b, anchor held w.1 b < n)
    (hq : win held m (obs m a n w) q) (hs : q.2.2 = 0) :
    physical m a held w n 0 = q := by
  have hn := Nat.zero_lt_of_lt (h true)
  obtain ⟨hr, hp, he⟩ := row m ha hw h 0 (mem_insert _ _)
  have hpos := BhattClosed.width_pos hr.1 (by simp [physical_scale])
  have hqpos := BhattClosed.width_pos hq.1.1 hs
  have hc (i : Fin n) : |obs m a n w i - q.2.1| ≤ q.1 := by
    by_contra hbad
    have hi := hq.pos i
    rw [BhattClosed.density_hard hs, ite_eq_right hbad] at hi
    exact lt_irrefl _ hi
  refine determines hw h hq.1 hs ?_ hc
  have hi := hq.log_le hr hp
  rw [he] at hi
  simp_rw [BhattClosed.density_hard hs, ite_eq_left (hc _), one_div, log_inv] at hi
  simp [BhattChart.constant, sample] at hi
  by_contra! hbad
  have hl := log_lt_log (by positivity) (mul_lt_mul_of_pos_left hbad two_pos)
  linarith only [hi, mul_lt_mul_of_pos_left hl (Nat.cast_pos.mpr hn)]

theorem recover_row (ha : 0 < a) (hw : Good w) (h : ∀ b, anchor held w.1 b < n)
    (hq : win held m (obs m a n w) q) (hb : a * (1 - 1 / 4096) < q.1) :
    ∃ p ∈ insert 0 (chart held w n),
      IsMaxOn (sample held w n) (insert 0 (chart held w n)) p ∧
      physical m a held w n p = q := by
  have hex : ∃ p ∈ insert 0 (chart held w n), physical m a held w n p = q := by
    rcases hq.1.1.2.1.eq_or_lt with hs | hs
    · exact ⟨0, mem_insert _ _, hard_eq ha hw h hq hs.symm⟩
    obtain ⟨p, hp, he⟩ := invert ha w (Nat.zero_lt_of_lt (h true)) hq.1 hs hb
    exact ⟨p, mem_insert_of_mem _ hp, he⟩
  obtain ⟨p, hp, he⟩ := hex
  refine ⟨p, hp, ?_, he⟩
  intro v hv
  obtain ⟨hc, ht, hl⟩ := row m ha hw h v hv
  have hi := hq.log_le hc ht
  rw [hl, ← he, (row m ha hw h p hp).2.2] at hi
  exact le_of_add_le_add_left hi

/-- Every global fit above the half-width cutoff is a physical realization
of a maximizer of the chart criterion, including exact uniform fits. -/
theorem recover (m : ℝ) (ha : 0 < a) (held : Bool) (hw : Good w) :
    ∀ᶠ n in atTop, ∀ q : Bhatt.Param, win held m (obs m a n w) q →
      a * (1 - 1 / 4096) < q.1 →
        ∃ p ∈ insert 0 (chart held w n),
          IsMaxOn (sample held w n) (insert 0 (chart held w n)) p ∧
          physical m a held w n p = q := by
  filter_upwards [eventually_gt_atTop (anchor held w.1 true),
    eventually_gt_atTop (anchor held w.1 false)] with n hl hr
  intro q hq hb
  exact recover_row ha hw (by rintro (_ | _) <;> assumption) hq hb

end Asymptotics.BhattInverse
