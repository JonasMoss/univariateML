module

public import Asymptotics.Families.NIGLevyAttain
public import Asymptotics.Families.NIGLevyBonus
import Mathlib.Tactic

set_option linter.style.header false

/-! # Value of the Lévy rate profile

## Deviations

The identity for the profile includes zero noise on supported samples.
The bound for ordinary trials only requires nonnegative tilt and a
positive shifted sample mean. Individual distances may be negative.
-/

@[expose] public section
open Real MeasureTheory
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion NIGLevyProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h : ℝ}

private theorem zero_rate (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) (v : V) :
    logLik (fun i ↦ data s n ω i - v 1) (h + v 0) (v 2) 0 = ll s n ω v :=
  Fin.sum_univ_eq_sum_range (fun i ↦ logOne (h + v 0) (v 2) 0 (s.obs i ω - v 1)) n

theorem best_eq (s : IIDSample P (law h 0)) {n : ℕ} (hn : 0 < n) (ω : Ω) {v : V}
    (hH : 0 < h + v 0) (hr : 0 ≤ v 2) (hy : ∀ i : Fin n, v 1 < data s n ω i) :
    bestLog h (data s n ω) v = ll s n ω v + bonus s n ω v := by
  let y := fun i ↦ data s n ω i - v 1
  have hx (i) : 0 < y i := sub_pos.mpr (hy i)
  have hw : 0 < average y :=
    div_pos (Finset.sum_pos (fun i _ ↦ hx i)
      (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hn))) (by positivity)
  have hg := (profile hn y hH hr (fun _ ↦ hx) hw).2.2.1
  rw [← zero_rate, add_comm]
  exact sub_eq_iff_eq_add.mp hg

open UnivariateML.NIG2Escape NIGSecondIGTrace NIGIGCompetitor
open NIGDistinctEscape (nigLog)

theorem trial_le (s : IIDSample P (law h 0)) {n : ℕ} (hn : 0 < n) {ω : Ω} {p : Param}
    (hp : p ∈ feasible) (hb : 0 ≤ p.2.1)
    (hw : 0 < average (fun j ↦ data s n ω j - p.2.2.2)) :
    sampleLogLikelihood s nigLog n ω p ≤
      ll s n ω (shift h (chart p)) + bonus s n ω (shift h (chart p)) := by
  let H := (chart p).1
  let r := (chart p).2.2.2
  let t := (chart p).2.1
  let x := fun i ↦ data s n ω i - p.2.2.2
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hh : 0 < H := mul_pos ha (sq_pos_of_pos hp.1)
  have hr : 0 < r := inv_pos.mpr ha
  have ht : t ∈ domain r := by
    refine ⟨(sub_pos.mpr hp.2).le, ?_⟩
    change p.1⁻¹ * (p.1 - |p.2.1|) ≤ 1
    rw [← div_eq_inv_mul, div_le_iff₀ ha, one_mul]
    exact sub_le_self _ (abs_nonneg _)
  have he : logLik x H r t = finLogLikelihood nigLog (data s n ω) p :=
    Finset.sum_congr rfl fun i _ ↦ logModel_chart hp hb (data s n ω i)
  rw [sampleLogLikelihood_eq_fin, ← zero_rate]
  change finLogLikelihood nigLog (data s n ω) p ≤ _
  rw [← he]
  change _ ≤ logLik x (h + (H - h)) r 0 + n * gain (h + (H - h)) r (average x)
  rw [add_sub_cancel, add_comm, ← sub_le_iff_le_add,
    logLik_diff hn x hh hr.le ht (fun e ↦ (hr.ne' e).elim)]
  exact mul_le_mul_of_nonneg_left (optimal hh hr.le hw ht).1 (Nat.cast_nonneg _)

end Asymptotics.NIGLevySelect
