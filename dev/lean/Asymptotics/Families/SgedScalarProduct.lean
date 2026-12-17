module

public import Asymptotics.Families.SgedScalarIndependent

set_option linter.style.header false

/-! # All-free SGED limit in terms of two independent scalar tuples

Each tuple gives the maximizing temperature p and the optimal
displacement D. The profile value is (γ−1)p−D, including at p = 0.
Both the moments and the decisions follow from these four coordinates.

## Deviations

The identification concerns the limit law only.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open BhattRace (law)
open SgedThin (thinned)
open Twopiece4GedPathLaw (headTail)
open Twopiece4GedGlobalPoisson

theorem displacement_eq {w : BhattRace.Path} (hw : BhattExperiment.Good w)
    (b : Bool) {p : ℝ} (hp : 0 ≤ p) :
    SgedFree.displacement w b p =
      (eulerMascheroniConstant - 1)*p - SgedFree.profile w b p := by
  rcases hp.eq_or_lt with hp | hp
  · rw [← hp]
    simp [SgedFree.displacement,SgedFree.profile]
  rw [SgedFree.displacement,ite_eq_right hp.ne',Rate2EdgeBalance.optimalDisplacement,
    log_div (SgedFree.mass_pos hw b hp).ne' hp.ne',SgedFree.profile,ite_eq_right hp.ne']
  ring

noncomputable def edge (w : BhattRace.Path) (b : Bool) :=
  (winner w b, SgedFree.displacement w b (winner w b))

private noncomputable def edgeFn :=
  globalTuple_aemeasurable.mk globalTuple ∘ headTail ∘ diff

private theorem edgeFn_measurable : Measurable edgeFn :=
  globalTuple_aemeasurable.measurable_mk.comp
    (Twopiece4GedPathLaw.headTail_measurable.comp diff_measurable)

private theorem edge_eq (b : Bool) :
    (fun w ↦ edge w b) =ᵐ[law] edgeFn ∘ thinned b := by
  have hd := diff_preserving b (SgedThin.preserving b)
  have hh : MeasurePreserving headTail stdExpSpace Twopiece4GedPathLaw.law :=
    ⟨Twopiece4GedPathLaw.headTail_measurable,Twopiece4GedPathLaw.headTail_law⟩
  filter_upwards [BhattExperiment.good_ae,identified,
    hd.quasiMeasurePreserving.ae Twopiece4GedPathLaw.raw_positive,
    (hh.comp hd).quasiMeasurePreserving.ae globalTuple_aemeasurable.ae_eq_mk]
    with w hw hi hx he
  let x := diff (thinned b w)
  have hp := (hi b).1
  have hprof := profile_eq hw b hx (times_diff _) hp
  change globalTuple (headTail x) = globalTuple_aemeasurable.mk globalTuple (headTail x) at he
  have hwin : winner w b = globalShape (headTail x) := (congrArg Prod.fst he).symm
  change edge w b = globalTuple_aemeasurable.mk globalTuple (headTail x)
  rw [← he, edge, displacement_eq hw b hp, hprof, hwin]
  rfl

noncomputable def scalarLaw := Twopiece4GedPathLaw.law.map globalTuple

instance : IsProbabilityMeasure scalarLaw :=
  (Measure.isProbabilityMeasure_map_iff globalTuple_aemeasurable).mpr inferInstance

theorem edge_law (b : Bool) : law.map (fun w ↦ edge w b) = scalarLaw := by
  have hd := diff_preserving b (SgedThin.preserving b)
  have hh : MeasurePreserving headTail stdExpSpace Twopiece4GedPathLaw.law :=
    ⟨Twopiece4GedPathLaw.headTail_measurable,Twopiece4GedPathLaw.headTail_law⟩
  rw [Measure.map_congr (edge_eq b)]
  change law.map (globalTuple_aemeasurable.mk globalTuple ∘
    (headTail ∘ (diff ∘ thinned b))) = _
  rw [← Measure.map_map globalTuple_aemeasurable.measurable_mk (hh.comp hd).measurable,
    (hh.comp hd).map_eq]
  exact Measure.map_congr globalTuple_aemeasurable.ae_eq_mk.symm

theorem edges_law :
    law.map (fun w ↦ (edge w true, edge w false)) = scalarLaw.prod scalarLaw := by
  have hi := (SgedThin.independent.comp edgeFn_measurable edgeFn_measurable).congr
    (edge_eq true).symm (edge_eq false).symm
  have hm (b : Bool) : Measurable (fun w ↦ edge w b) :=
    (winner_measurable b).prodMk (displacement_measurable b)
  rw [hi.map_prod_eq_prod_map_map (hm true).aemeasurable (hm false).aemeasurable,
    edge_law,edge_law]

noncomputable def assemble (z : (ℝ × ℝ) × ℝ × ℝ) :=
  let v (e : ℝ × ℝ) := (eulerMascheroniConstant - 1)*e.1 - e.2
  (((z.1.2,z.2.2),(z.1.1,z.2.1)), SgedFree.flags (z.1.1,z.2.1), v z.1 + v z.2,
    SgedFreeMoments.result z.1.2 z.2.2 z.1.1 z.2.1)

theorem assemble_measurable : Measurable assemble := by
  have hm : Measurable (fun p : ℝ ↦ if p = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_singleton 0) measurable_const measurable_const
  exact ((measurable_fst.snd.prodMk measurable_snd.snd).prodMk
    (measurable_fst.fst.prodMk measurable_snd.fst)).prodMk
    (((hm.comp measurable_fst.fst).prodMk (hm.comp measurable_snd.fst)).prodMk
      (Measurable.prodMk (by fun_prop) (by unfold SgedFreeMoments.result; fun_prop)))

theorem target_law : law.map (fun w ↦ SgedFree.target w (winner w)) =
    (scalarLaw.prod scalarLaw).map assemble := by
  have hm (b : Bool) : Measurable (fun w ↦ edge w b) :=
    (winner_measurable b).prodMk (displacement_measurable b)
  rw [← edges_law, Measure.map_map assemble_measurable ((hm true).prodMk (hm false))]
  apply Measure.map_congr
  filter_upwards [BhattExperiment.good_ae,identified] with w hw hi
  simp only [Function.comp_apply,assemble,edge,SgedFree.target,
    displacement_eq hw true (hi true).1,displacement_eq hw false (hi false).1,sub_sub_cancel]

end Asymptotics.SgedScalar
