module

public import Asymptotics.Families.BhattMoving
public import Asymptotics.Families.BhattClosed

set_option linter.style.header false

/-! # The physical likelihood in the uniform Bhattacharjee chart

The two inward displacements change the half-width by their sum and the
centre by their difference in half-width units. The physical log likelihood
is the log likelihood at the covering interval plus the chart criterion,
including the exact opposite-edge Gaussian tail.

## Deviations

The identity holds throughout the finite chart and at the hard origin,
once both anchors have appeared. It does not assert that an optimizer
in the full parameter space lies in the chart.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.BhattChart
open BhattRace BhattDepth BhattExperiment
open BhattClosed (density)
open BhattMass (mass)
open BhattMoving (sample)

noncomputable def physical (m a : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :
    Bhatt.Param :=
  let L := offset held w n p true
  let R := offset held w n p false
  (a - a / n * (L + R), m + a / n * (L - R), 2 * a / n * p.2)

noncomputable def constant (m a : ℝ) (held : Bool) (w : Path) (n : ℕ) :=
  -(n : ℝ) * log (2 * (physical m a held w n 0).1)

variable {m a : ℝ} {held : Bool} {w : Path} {n : ℕ} {p : Point}

theorem offset_sum (held : Bool) (w : Path) (n : ℕ) (p : Point) :
    offset held w n p true + offset held w n p false = hard held w n + total p.1 := by
  simp [offset, hard, total, side]
  ring

theorem physical_width (m a : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :
    (physical m a held w n p).1 = a - a / n * (hard held w n + total p.1) := by
  simp only [physical, offset_sum]

theorem physical_scale (m a : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :
    (physical m a held w n p).2.2 = 2 * a / n * p.2 := rfl

private theorem width_factor (m a : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point) :
    (physical m a held w n p).1 = a / n * ((n : ℝ) - hard held w n - total p.1) := by
  rw [physical_width]
  have hn' : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
  field_simp
  ring

private theorem width_pos (m : ℝ) (ha : 0 < a) (hn : 0 < n)
    (h : hard held w n + total p.1 < (n : ℝ)) :
    0 < (physical m a held w n p).1 := by
  rw [width_factor m a held w hn]
  exact mul_pos (by positivity) (by linarith)

private theorem center (m a : ℝ) (w : Path) (n : ℕ) (hp : p.1.1 = p.1.2) :
    (physical m a true w n p).2.1 = m := by
  simp [physical, offset, side, start, anchor, hp]

private noncomputable def position (w : Path) (n : ℕ) (i : Fin n) :=
  if w.1 i.val then depth n i.val w.2 else (n : ℝ) - depth n i.val w.2

private theorem distances (m a : ℝ) (held : Bool) (w : Path) (p : Point) (i : Fin n) :
    let q := physical m a held w n p
    obs m a n w i - q.2.1 + q.1 = 2 * a / n * (position w n i - offset held w n p true) ∧
    obs m a n w i - q.2.1 - q.1 =
      -(2 * a / n * ((n : ℝ) - position w n i - offset held w n p false)) := by
  have hn : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)).ne'
  dsimp only [physical, obs, position, depth]
  split <;> constructor <;> field_simp <;> ring

theorem start_le (held : Bool) (hw : Good w) {i : ℕ} (hi : i < n) :
    start held w n (w.1 i) ≤ depth n i w.2 := by
  apply depth_mono hw.2 _ hi
  unfold anchor
  split
  · exact Nat.zero_le _
  unfold BhattSigns.first BhattSigns.idx
  rw [Nat.nth_zero]
  exact Nat.sInf_le (s := Set.ofPred fun j ↦ w.1 j = w.1 i) (show w.1 i = w.1 i from rfl)

private theorem covers (ha : 0 < a) (hw : Good w)
    (h : ∀ b, anchor held w.1 b < n) (i : Fin n) :
    |obs m a n w i - (physical m a held w n 0).2.1| ≤ (physical m a held w n 0).1 := by
  have hn := Nat.zero_lt_of_lt i.isLt
  have ht := start_le held hw i.isLt
  have hd := depth_lt (x := w.2) i.isLt
  have hb (b : Bool) : start held w n b < (n : ℝ) / 2 := depth_lt (h b)
  have hp : start held w n true ≤ position w n i ∧
      start held w n false ≤ (n : ℝ) - position w n i := by
    unfold position
    cases he : w.1 i.val <;> rw [he] at ht <;> simp <;> constructor <;>
      linarith [hb true, hb false]
  obtain ⟨hl, hr⟩ := distances m a held w 0 i
  simp only [offset, side, Prod.fst_zero, Prod.snd_zero, ite_self, add_zero] at hl hr
  have hL := mul_nonneg (by positivity : 0 ≤ 2 * a / n) (sub_nonneg.mpr hp.1)
  have hR := mul_nonneg (by positivity : 0 ≤ 2 * a / n) (sub_nonneg.mpr hp.2)
  exact abs_le.mpr ⟨by linarith only [hl, hL], by linarith only [hr, hR]⟩

private theorem soft_density (m : ℝ) (ha : 0 < a) (hp : 0 < p.2)
    (hq : 0 < (physical m a held w n p).1) (i : Fin n) :
    density (obs m a n w i) (physical m a held w n p) =
      mass n (depth n i.val w.2) (offset held w n p (w.1 i.val))
        (offset held w n p (!w.1 i.val)) p.2 / (2 * (physical m a held w n p).1) := by
  have hn := Nat.zero_lt_of_lt i.isLt
  have ha' : 0 < 2 * a / n := by positivity
  have hs : 0 < (physical m a held w n p).2.2 := mul_pos ha' hp
  obtain ⟨hl, hr⟩ := distances m a held w p i
  rw [BhattClosed.density_soft hs, Bhatt.fitDensity_eq ⟨hq, hs⟩, Bhatt.density,
    hl, hr, physical_scale, neg_div, mul_div_mul_left _ _ ha'.ne',
    mul_div_mul_left _ _ ha'.ne', ← BhattMass.split]
  cases he : w.1 i.val
  · simp only [position, he, Bool.false_eq_true, ite_false, Bool.not_false]
    rw [BhattMass.reflect]
  · simp [position, he]

private theorem width_log (hn : 0 < n) (hb : hard held w n < (n : ℝ))
    (h0 : 0 < (physical m a held w n 0).1) (hq : 0 < (physical m a held w n p).1) :
    -(n : ℝ) * log (2 * (physical m a held w n p).1) =
      constant m a held w n + drift n (hard held w n) (total p.1) := by
  have hr : 1 - total p.1 / (n - hard held w n) =
      (2 * (physical m a held w n p).1) / (2 * (physical m a held w n 0).1) := by
    rw [eq_div_iff (by positivity), width_factor m a held w hn, width_factor m a held w hn]
    simp only [total, Prod.fst_zero, Prod.snd_zero, add_zero, sub_zero]
    have hb' := (sub_pos.mpr hb).ne'
    field_simp
  rw [constant, drift, hr, log_div (by positivity) (by positivity)]
  ring

private theorem soft_log (hn : 0 < n) (ha : 0 < a) (ht : 0 < p.2)
    (hb : hard held w n < (n : ℝ)) (h0 : 0 < (physical m a held w n 0).1)
    (hq : 0 < (physical m a held w n p).1) (hs : hard held w n + total p.1 < (n : ℝ)) :
    (∑ i : Fin n, log (density (obs m a n w i) (physical m a held w n p))) =
      constant m a held w n + sample held w n p := by
  let M (i : ℕ) := mass n (depth n i w.2) (offset held w n p (w.1 i))
    (offset held w n p (!w.1 i)) p.2
  have hM (i : ℕ) : 0 < M i := by
    apply BhattMass.pos ht
    rw [← offset_sum] at hs
    cases w.1 i
    · exact (add_comm _ _).trans_lt hs
    · exact hs
  have he (i : Fin n) :
      log (density (obs m a n w i) (physical m a held w n p)) =
        log (M i.val) - log (2 * (physical m a held w n p).1) := by
    rw [soft_density m ha ht hq, log_div (hM i.val).ne' (by positivity)]
  simp_rw [he]
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, sub_eq_add_neg, ← neg_mul, width_log hn hb h0 hq, sample, ite_eq_left ht,
    Fin.sum_univ_eq_sum_range (fun i ↦ log (M i)) n]
  change _ = _ + (_ + ∑ i ∈ Finset.range n, log (M i))
  ring

/-- Once both anchors have appeared the identity holds on the entire row. -/
theorem row (m : ℝ) (ha : 0 < a) (hw : Good w) (h : ∀ b, anchor held w.1 b < n)
    (p : Point) (hp : p ∈ insert 0 (chart held w n)) :
    physical m a held w n p ∈ BhattClosed.chart held m ∧
      (∀ i, 0 < density (obs m a n w i) (physical m a held w n p)) ∧
      (∑ i : Fin n, log (density (obs m a n w i) (physical m a held w n p))) =
        constant m a held w n + sample held w n p := by
  have hn := Nat.zero_lt_of_lt (h true)
  have hb : hard held w n < (n : ℝ) := by
    have ht (b : Bool) : start held w n b < (n : ℝ) / 2 := depth_lt (h b)
    unfold hard
    linarith [ht true, ht false]
  have h0 : 0 < (physical m a held w n 0).1 := width_pos m ha hn (by simpa [total] using hb)
  rcases hp with rfl | hp
  · have hs : (physical m a held w n 0).2.2 = 0 := by simp [physical_scale]
    have he (i : Fin n) :
        density (obs m a n w i) (physical m a held w n 0) =
          1 / (2 * (physical m a held w n 0).1) := by
      rw [BhattClosed.density_hard hs, ite_eq_left (covers ha hw h i)]
    refine ⟨⟨⟨h0.le, hs.ge, by rwa [hs, add_zero]⟩, ?_⟩, ?_, ?_⟩
    · rintro rfl
      exact center m a w n rfl
    · intro i
      rw [he]
      positivity
    · simp_rw [he, one_div, log_inv]
      simp [constant, sample]
  · have ht := hp.1.1
    have hs : hard held w n + total p.1 < (n : ℝ) :=
      hp.2.trans_lt (by linarith [show 0 < (n : ℝ) from Nat.cast_pos.mpr hn])
    have hq := width_pos m ha hn hs
    have hσ : 0 < (physical m a held w n p).2.2 := mul_pos (by positivity) ht
    refine ⟨⟨⟨hq.le, hσ.le, add_pos hq hσ⟩, ?_⟩, ?_, soft_log hn ha ht hb h0 hq hs⟩
    · rintro rfl
      exact center m a w n (hp.1.2 rfl)
    · intro i
      rw [BhattClosed.density_soft hσ, Bhatt.fitDensity_eq ⟨hq, hσ⟩]
      exact Bhatt.density_pos ⟨hq, hσ⟩ _

theorem realize (m : ℝ) (ha : 0 < a) (held : Bool) (hw : Good w) :
    ∀ᶠ n in atTop, ∀ p ∈ insert 0 (chart held w n),
      physical m a held w n p ∈ BhattClosed.chart held m ∧
        (∀ i, 0 < density (obs m a n w i) (physical m a held w n p)) ∧
        (∑ i : Fin n, log (density (obs m a n w i) (physical m a held w n p))) =
          constant m a held w n + sample held w n p := by
  filter_upwards [eventually_gt_atTop (anchor held w.1 true),
    eventually_gt_atTop (anchor held w.1 false)] with n hl hr
  exact row m ha hw (by rintro (_ | _) <;> assumption)

end Asymptotics.BhattChart
