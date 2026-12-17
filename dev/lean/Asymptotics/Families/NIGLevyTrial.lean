module

public import Asymptotics.Families.NIGLevyNearly
public import Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Near likelihood maximization implies near tempering at a Lévy corner

At any ordinary positive-orientation trial the optimal interior tempering
rate gives a feasible competitor with exactly the same threshold. A total
likelihood tolerance of 1/n therefore transfers to the profile, with
either free or fixed threshold.

## Deviations

The comparison assumes nonnegative oriented tilt. The profile bound
is invoked only when the shifted sample average is positive.
-/

@[expose] public section
open Real Set
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyProfile
open NIGDistinctEscape NIGSecondIGTrace NIGIGCompetitor

theorem near_trial {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {p : Param}
    (hp : p ∈ feasible) (hβ : 0 ≤ p.2.1)
    (hb : ∀ q ∈ feasible, q.2.2.2 = p.2.2.2 →
      finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p + (n : ℝ)⁻¹) :
    nearly y ((chart p).1, (chart p).2.2.1, (chart p).2.2.2) (chart p).2.1 := by
  let h := (chart p).1
  let r := (chart p).2.2.2
  let t := (chart p).2.1
  let x := fun i ↦ y i - (chart p).2.2.1
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hh : 0 < h := mul_pos ha (sq_pos_of_pos hp.1)
  have hr : 0 < r := inv_pos.mpr ha
  have ht : t ∈ domain r := by
    refine ⟨(sub_pos.mpr hp.2).le, ?_⟩
    change p.1⁻¹ * (p.1 - |p.2.1|) ≤ 1
    rw [← div_eq_inv_mul, div_le_iff₀ ha, one_mul]
    exact sub_le_self _ (abs_nonneg _)
  refine ⟨hh, hr.le, ht, ?_⟩
  intro hw
  have hy : r = 0 → ∀ i, 0 < x i := fun he ↦ (hr.ne' he).elim
  let a := rate h r (average x)
  obtain ⟨ha', hra, hg, _⟩ := profile hn x hh hr.le hy hw
  let q : Param := (1 / r, 1 / r - a, sqrt (h * r), (chart p).2.2.1)
  have hq : q ∈ feasible := by
    refine ⟨sqrt_pos.mpr (mul_pos hh hr), ?_⟩
    have hqa : 0 < 1 / r - a := sub_pos.mpr ((lt_div_iff₀ hr).mpr (by
      rw [mul_comm]
      exact hra))
    change |1 / r - a| < 1 / r
    rw [abs_of_pos hqa]
    exact sub_lt_self _ ha'
  have hq' : logLik x h r a = finLogLikelihood nigLog y q := by
    simp only [logLik, logOne, ite_eq_right hr.ne']
    rfl
  have hp' : logLik x h r t = finLogLikelihood nigLog y p :=
    Finset.sum_congr rfl fun i _ ↦ logModel_chart hp hβ (y i)
  change n * gain h r (average x) ≤ n * contrast h r (average x) t + (n : ℝ)⁻¹
  rw [← hg, ← logLik_diff hn x hh hr.le ht hy, hq', hp']
  linarith only [hb q hq rfl]

end Asymptotics.NIGLevyProfile
