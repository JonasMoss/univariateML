module

public import Asymptotics.Families.EdgeRatio
public import Asymptotics.Families.EdgeContinuous

set_option linter.style.header false

/-!
# Exact reduction of an edge criterion to an arrival window

Normalize a trial by the last arrival in the window. The cap on its join
makes every loss from that arrival onwards zero. The first arrival gives
the hard trial and the intermediate arrivals supply the remaining costs.

## Deviations

The equality applies to trials with positive width and join at most the
last arrival, plus the hard trial. The full infinite sum is used only
where it reduces to a finite sum.
-/

@[expose] public section

noncomputable section

namespace Asymptotics.ThinEdge

def window (E : ℕ → ℝ) (k : ℕ) : Window k :=
  ((fun i ↦ E (i.val + 1), E (k + 1)), E 0)

def criterion (loss : ℝ → ℝ) (E : ℕ → ℝ) : Option (ℝ × ℝ) → ℝ
  | none => E 0
  | some (D, A) => D - A - ∑' i : ℕ, loss (max ((D - E i) / A) 0)

def expand (s : ℝ) : Option Trial → Option (ℝ × ℝ) :=
  Option.map fun x ↦ (s * x.join, s * x.width)

def objective {k : ℕ} (loss : ℝ → ℝ) (z : Window k) :=
  payoff loss (costs loss (ratios z).1.1) z.1.2 (ratios z).2

theorem expand_eq {loss : ℝ → ℝ} (h0 : loss 0 = 0) {E : ℕ → ℝ} (hm : Monotone E)
    (k : ℕ) (hs : 0 < E (k + 1)) (i : Option Trial) :
    criterion loss E (expand (E (k + 1)) i) = objective loss (window E k) i := by
  cases i with
  | none =>
    simp only [expand, Option.map_none, criterion, objective, window, payoff, ratios,
      max_eq_left hs.le, mul_div_cancel₀ _ hs.ne']
  | some x =>
    let s := E (k + 1)
    let L (j : ℕ) := loss (max ((x.join - E j / s) / x.width) 0)
    have he (j : ℕ) : (s * x.join - E j) / (s * x.width) =
        (x.join - E j / s) / x.width := by
      rw [← div_div, sub_div, mul_div_cancel_left₀ _ (show s ≠ 0 from hs.ne')]
    have hL : (∑' j, L j) = (∑ j : Fin k, L (j.val + 1)) + L 0 := by
      rw [tsum_eq_sum (s := Finset.range (k + 1)), Finset.sum_range_succ',
        Fin.sum_univ_eq_sum_range (fun j ↦ L (j + 1))]
      intro j hj
      have hsj : s ≤ E j := hm (le_of_not_gt (mt Finset.mem_range.mpr hj))
      have hx := x.cap.trans ((one_le_div hs).mpr hsj)
      unfold L
      rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx) x.pos.le), h0]
    change s * x.join - s * x.width -
      (∑' j, loss (max ((s * x.join - E j) / (s * x.width)) 0)) =
        max s 0 * (x.join - x.width) - L 0 - ∑ j : Fin k, L (j.val + 1)
    simp_rw [he]
    rw [show (∑' j, loss (max ((x.join - E j / s) / x.width) 0)) = _ from hL,
      max_eq_left (show 0 ≤ s from hs.le)]
    ring

end Asymptotics.ThinEdge

end
