module

public import Asymptotics.Families.GB2EdgeUnique
import TauCeti.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Independence of the first arrival and the centered GB2 report

Changing the initial spacing translates every arrival by the same amount.
This cancels from each trial value. Almost sure uniqueness therefore lets
us compute the report from the remaining spacings alone.

## Deviations

This statement requires a measurable version that reports a winner on
every arrival path. It concerns the centered contact, both widths, the
gain and the hard decision. The uncentered contact includes the minimum.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

theorem limit_update_zero (x : Path) (t : ℝ) :
    limit (marks (Function.update x 0 t)) = limit (marks x) := by
  funext q
  cases q with
  | none => rfl
  | some p =>
    simp only [limit, score, marks_update, Nat.zero_le, ite_true, add_sub_add_right_eq_sub]

theorem arrival_update_zero {x : Path} (hx : Arrival (marks x)) {t : ℝ} (ht : 0 < t) :
    Arrival (marks (Function.update x 0 t)) := by
  refine ⟨?_,?_,?_⟩
  · intro i j hij
    simpa only [marks_update, Nat.zero_le, ite_true, add_lt_add_iff_right] using hx.strict hij
  · simpa [marks, OrderedArrivals.times] using ht
  · have hz : Tendsto (fun i : ℕ ↦ (t - x 0) / (i : ℝ)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
    simpa only [marks_update, Nat.zero_le, ite_true, add_div, add_zero] using hx.growth.add hz

/-- The centered winning report is independent of the first arrival. -/
theorem first_independent {W : Path → Report} (hm : Measurable W)
    (hw : ∀ x, Arrival (marks x) → ∃ q, Wins (limit (marks x)) q ∧
      W x = report 1 (limit (marks x)) q) :
    IndepFun (fun x : Path ↦ x 0) W stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let A := {k : ℕ | k ≠ 0}
  let B : Set ℕ := {0}
  have hd : Disjoint B A := by simp [A,B]
  have hi : IndepFun (fun x : Path ↦ x 0) (fun x ↦ A.domRestrict x) stdExpSpace := by
    rw [stdExpSpace_def]
    have h := TauCeti.Probability.indepFun_domRestrict_infinitePi
      (fun _ : ℕ ↦ expMeasure 1) hd
    exact h.comp (measurable_pi_apply (⟨0,by simp [B]⟩ : B)) measurable_id
  let F (y : A → ℝ) (i : ℕ) := if h : i = 0 then (1 : ℝ) else y ⟨i,h⟩
  have hf : Measurable F := by
    apply Measurable.of_eval
    intro i
    by_cases h : i = 0
    · simp only [F, dite_eq_left h]
      exact measurable_const
    simp only [F, dite_eq_right h]
    exact measurable_pi_apply _
  have he (x : Path) : F (A.domRestrict x) = Function.update x 0 1 := by
    funext i
    by_cases h : i = 0 <;> simp [F,h,Set.domRestrict]
  refine (hi.comp measurable_id (hm.comp hf)).congr (ae_of_all _ fun _ ↦ rfl) ?_
  filter_upwards [arrival_ae,ae_unique] with x hx hu
  obtain ⟨q,hq,hqx⟩ := hw x hx
  obtain ⟨p,hp,hpx⟩ := hw _ (arrival_update_zero hx one_pos)
  rw [limit_update_zero] at hp hpx
  simp only [Function.comp_apply, he, hpx, hqx, hu.unique hp hq]

end Asymptotics.GB2Edge
end
