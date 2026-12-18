module

public import Asymptotics.Families.GB2EdgeSoft
public import Asymptotics.Families.GB2EdgeUnique
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # A measurable winner of the one-sided GB2 experiment

The extended soft score is an infimum of continuous finite scores.
Select a maximizer whenever the soft maximum exists, then compare it
with the hard trial. When the soft supremum is unattained, the hard
trial wins by attainment on the full space.

## Deviations

The construction is measurable on all paths. Its optimality is asserted
on arrival paths only, with ties going to the hard law when available.
No finite-sample fit or consistency assumption is used here.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

private def extended (x : Path) (p : Point) : EReal :=
  ⨅ n : ℕ, (partialScore n x p : EReal)

private theorem extended_usc : UpperSemicontinuous (Function.uncurry extended) := by
  apply upperSemicontinuous_iInf (f := fun n (z : Path × Point) ↦ (partialScore n z.1 z.2 : EReal))
  intro n
  exact (continuous_coe_real_ereal.comp (partialScore_continuous n)).upperSemicontinuous

private theorem extended_eq {x : Path} (h : Arrival (marks x)) (p : Point) :
    extended x p = limit (marks x) (some (soft p)) := by
  apply iInf_eq_of_tendsto
  · intro a b hab
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hab)
      (fun _ _ _ ↦ penalty_nonneg (soft p).left (soft p).right _)
  · have ht := cost_summable h.strict h.growth (soft p).pos (soft p).left
      (soft p).right (soft p).unit (soft p).b
    exact (continuous_coe_real_ereal.tendsto _).comp
      (ht.hasSum.tendsto_sum_nat.const_sub _)

private theorem soft_choice :
    ∃ a : Path → Point, Measurable a ∧ ∀ x, Arrival (marks x) →
      (∀ r, limit (marks x) (some r) ≤ 0) ∨
      Wins (limit (marks x)) (some (soft (a x))) := by
  obtain ⟨a,ha,hm⟩ := exists_measurable_argmax_when_attained
    (isSigmaCompact_univ : IsSigmaCompact (univ : Set Point)) univ_nonempty
    (F := extended) (fun _ _ _ _ ↦ extended_usc.upperSemicontinuousOn _)
  refine ⟨a,ha,fun x h ↦ ?_⟩
  obtain ⟨q,hq⟩ := attained h
  cases q with
  | none => exact Or.inl fun r ↦ hq (some r)
  | some q =>
    obtain ⟨p,rfl⟩ := soft_surjective q
    have he : IsMaxOn (extended x) univ p := by
      intro b _
      change extended x b ≤ extended x p
      rw [extended_eq h,extended_eq h]
      rw [EReal.coe_le_coe_iff]
      exact hq (some (soft b))
    have hh := (hm x).2 ⟨p,mem_univ _,he⟩ (mem_univ p)
    change extended x p ≤ extended x (a x) at hh
    rw [extended_eq h,extended_eq h] at hh
    rw [EReal.coe_le_coe_iff] at hh
    exact Or.inr fun r ↦ (hq r).trans hh

private def makeReport (p : Point) (v : ℝ) : Report :=
  if 0 < v then ((soft p).w*(soft p).b, (soft p).w*(soft p).u, (soft p).w*(soft p).k, v, 0)
  else (0,0,0,0,1)

theorem exists_report :
    ∃ W : Path → Report, Measurable W ∧ ∀ x, Arrival (marks x) →
      ∃ q, Wins (limit (marks x)) q ∧ W x = report 1 (limit (marks x)) q := by
  obtain ⟨a,ha,hm⟩ := soft_choice
  let v (x : Path) := (extended x (a x)).toReal
  have hv : Measurable v :=
    measurable_ereal_toReal.comp (extended_usc.measurable.comp (measurable_id.prodMk ha))
  refine ⟨fun x ↦ makeReport (a x) (v x),?_,fun x h ↦ ?_⟩
  · unfold makeReport soft
    exact Measurable.ite (measurableSet_lt measurable_const hv) (by fun_prop) measurable_const
  have he : v x = limit (marks x) (some (soft (a x))) := by simp [v,extended_eq h]
  by_cases hp : 0 < v x
  · refine ⟨some (soft (a x)), (hm x h).resolve_left ?_, ?_⟩
    · exact fun hn ↦ hp.not_ge (he.trans_le (hn _))
    · simp only [makeReport, ite_eq_left hp]
      simp [report,he]
  · refine ⟨none,?_,by simp [makeReport,hp,report,limit]⟩
    rintro (_|r)
    · exact le_rfl
    rcases hm x h with hh|hh
    · exact hh r
    · exact (hh _).trans (he.symm.trans_le (not_lt.mp hp))

def winner : Path → Report := exists_report.choose

theorem winner_measurable : Measurable winner := exists_report.choose_spec.1

theorem winner_spec (x : Path) (h : Arrival (marks x)) :
    ∃ q, Wins (limit (marks x)) q ∧ winner x = report 1 (limit (marks x)) q :=
  exists_report.choose_spec.2 x h

theorem winner_ae : ∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q →
    winner x = report 1 (limit (marks x)) q := by
  filter_upwards [arrival_ae,ae_unique] with x hx hu q hq
  obtain ⟨p,hp,he⟩ := winner_spec x hx
  rwa [← hu.unique hp hq]

end
end Asymptotics.GB2Edge
end
