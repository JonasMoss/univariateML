module

public import Asymptotics.Families.GB2EdgeBaseline
public import Asymptotics.Families.LeftGammaJointRace

set_option linter.style.header false

/-! # The hard rate and the exponential bulk statistic

On the spacing coupling the estimated rate is inversely proportional
to the sum of all spacings after the first. Its root sample size error
therefore uses the negative bulk statistic and a first-spacing correction.

## Deviations

This is a deterministic identity for strictly increasing arrival times
and samples of at least two observations.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge
open OrderedArrivals

theorem hardRate_bulk (x : ℕ → ℝ) {n : ℕ} (hn : 1 < n) (h : StrictMono (times x)) :
    √(n : ℝ) * (hardRate (times x) n - 1) =
      hardRate (times x) n * (-LeftGammaJointRace.bulk n x + x 0 / √(n : ℝ)) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have he : 0 < times x (n-1) - times x 0 := sub_pos.mpr (h (by omega))
  rw [hardRate,ite_eq_left hn,LeftGammaJointRace.bulk]
  simp only [times,Nat.sub_add_cancel hn.le,Nat.zero_add,Finset.sum_range_one] at he ⊢
  field_simp
  rw [sq_sqrt hn'.le]
  ring

theorem hardRate_measurable (n : ℕ) : Measurable (fun x ↦ hardRate (times x) n) := by
  unfold hardRate times
  by_cases hn : 1 < n
  · simp only [ite_eq_left hn]
    fun_prop
  · simp only [ite_eq_right hn]
    exact measurable_const

end Asymptotics.GB2Edge
end
