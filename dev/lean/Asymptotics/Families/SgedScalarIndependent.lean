module

public import Asymptotics.Families.SgedScalarLimit
public import Asymptotics.Families.SgedScalarLaw
public import Asymptotics.Families.SgedThinSplit

set_option linter.style.header false

/-! # Independent thinnings of the radial exponential race

The same uniform order statistics have a marked and an unmarked
representation. The unmarked clocks give independence of a fixed
left prefix and the renormalized right residuals in each row. On
the marked coupling both factors converge pathwise to the respective
arrival sequences. First take the sample-size limit, then increase
the prefix length to recover independence of the entire sequences.

## Deviations

This argument concerns the equiprobable two-sign thinning.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedThin
open BhattRace BhattExperiment

theorem marked_indep {n k : ℕ} (hk : k < n) :
    IndepFun (front k ∘ marked true n) (back k n ∘ marked true n) law := by
  have hf := front_measurable k
  have hb := back_measurable k n
  have hm := marked_measurable true n
  have hu := unmarked_measurable n
  have hi := (split_indep hk).map_prod_eq_prod_map_map
    (hf.comp hu).aemeasurable (hb.comp hu).aemeasurable
  rw [indepFun_iff_map_prod_eq_prod_map_map (hf.comp hm).aemeasurable (hb.comp hm).aemeasurable]
  change law.map ((fun x ↦ (front k x, back k n x)) ∘ marked true n) = _
  rw [← Measure.map_map (hf.prodMk hb) hm, ← Measure.map_map hf hm, ← Measure.map_map hb hm,
    finite_law true ((Nat.zero_le _).trans_lt hk), Measure.map_map (hf.prodMk hb) hu,
    Measure.map_map hf hu, Measure.map_map hb hu]
  exact hi

theorem prefix_indep (k : ℕ) :
    IndepFun (front k ∘ thinned true) (thinned false) law :=
  indep_of_ae_limit
    (fun n ↦ (front_measurable k).comp (marked_measurable true n))
    (fun n ↦ (back_measurable k n).comp (marked_measurable true n))
    ((front_measurable k).comp (measurable_thinned true)) (measurable_thinned false)
    (good_ae.mono fun _ hw ↦ front_limit hw k) (good_ae.mono fun _ hw ↦ back_limit hw k)
    ((eventually_gt_atTop k).mono fun _ h ↦ marked_indep h)

theorem independent : IndepFun (thinned true) (thinned false) law := by
  refine indep_of_ae_limit (fun k ↦ (front_measurable k).comp (measurable_thinned true))
    (fun _ ↦ measurable_thinned false) (measurable_thinned true) (measurable_thinned false)
    ?_ (ae_of_all _ fun _ ↦ tendsto_const_nhds) (Eventually.of_forall prefix_indep)
  refine ae_of_all _ fun w ↦ tendsto_pi_nhds.mpr fun i ↦ tendsto_const_nhds.congr' ?_
  filter_upwards [eventually_ge_atTop i] with k hk
  simp only [Function.comp_apply,front,ite_eq_left hk]

end Asymptotics.SgedThin

namespace Asymptotics.SgedScalar
open BhattRace (law)
open SgedThin (thinned)

theorem joint_law :
    MeasurePreserving (fun w ↦ (diff (thinned true w),diff (thinned false w))) law
      (stdExpSpace.prod stdExpSpace) := by
  have hl := diff_preserving true (SgedThin.preserving true)
  have hr := diff_preserving false (SgedThin.preserving false)
  refine ⟨hl.measurable.prodMk hr.measurable, ?_⟩
  have h := (SgedThin.independent.comp diff_measurable diff_measurable).map_prod_eq_prod_map_map
    hl.measurable.aemeasurable hr.measurable.aemeasurable
  rw [hl.map_eq, hr.map_eq] at h
  exact h

theorem independent : IndepFun (fun w ↦ winner w true) (fun w ↦ winner w false) law :=
  SgedThin.independent.comp (choose_measurable.comp diff_measurable)
    (choose_measurable.comp diff_measurable)

end Asymptotics.SgedScalar
