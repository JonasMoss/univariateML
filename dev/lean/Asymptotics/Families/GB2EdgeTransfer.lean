module

public import Asymptotics.Families.GB2EdgeSelected
public import Asymptotics.Basic.SelectionPriority
import all Asymptotics.Families.GB2EdgeTruth

set_option linter.style.header false

/-! # One-sided GB2 fits with a vanishing failure probability

Complete a partially successful fit with the measurable global selector
on a measurable cover of its failures. Exact comparisons then hold on
the entire attainment event. The original and completed reports agree
with probability tending to one.

## Deviations

Failure is measured under the distribution of the sorted standardized
observations. The result permits an arbitrary value on failure, but
requires exact finite comparisons on success.
-/

@[expose] public section
open Filter Topology Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem transfer_law {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E] {X Y : ℕ → Ω → E}
    {Z : Path × ℝ → E} {G : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n, ∀ w ∈ G n, Y n w = X n w)
    (hl : TendstoInDistribution X atTop Z (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)))
    (hy : ∀ n, AEMeasurable (Y n) P) :
    TendstoInDistribution Y atTop Z (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  refine tendstoInDistribution_of_tendstoInMeasure_sub Y Z hl ?_ hy
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hG
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro w hw h
  change ε ≤ ‖Y n w - X n w - 0‖ at hw
  rw [he n w h,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

variable (s : IIDSample P (expMeasure 1)) (f : Reports)

/-- Transfer every component of the law, including the discrete choices. -/
theorem EdgeLaw.agree {g : Reports} (hg : EdgeLaw s g) (hm : ∀ n, Measurable (f n))
    {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n, ∀ w ∈ G n, f n (OrderedArrivals.ordered s n w) =
      g n (OrderedArrivals.ordered s n w)) : EdgeLaw s f := by
  refine ⟨transfer_law hG ?_ hg.joint ?_, fun a ↦ SelectionPriority.transfer hG ?_
    (hg.probability a),transfer_law hG ?_ hg.truth ?_⟩
  · intro n w hw
    rw [he n w hw]
  · intro n
    refine Measurable.comp_aemeasurable (f := OrderedArrivals.ordered s n)
      (g := fun y ↦ (standardize n (f n y),axisFlags (f n y).2.1)) ?_
      (ordered_law s n).aemeasurable_fst
    have := axisFlags_measurable
    unfold standardize
    fun_prop
  · intro n w hw
    simp only [mem_ofPred_eq,he n w hw]
  · intro n w hw
    rw [he n w hw]
  · intro n
    refine Measurable.comp_aemeasurable (f := OrderedArrivals.ordered s n)
      (g := fun y ↦ truthLR y (f n y)) ?_ (ordered_law s n).aemeasurable_fst
    have := start_meas n
    unfold truthLR centeredMean
    fun_prop

/-- No coupling or almost sure convergence hypothesis. The exceptional
sets need not be measurable. -/
theorem law_in_probability (hm : ∀ n, Measurable (f n))
    (hf : Tendsto (fun n ↦ (P.map (OrderedArrivals.ordered s n))
      {y | ¬ ∀ hn : 0 < n, GlobalReport hn y (f n y)}) atTop (𝓝 0)) :
    EdgeLaw s f := by
  classical
  let B n := {y | ¬ ∀ hn : 0 < n, GlobalReport hn y (f n y)}
  let D n := toMeasurable (P.map (OrderedArrivals.ordered s n)) (B n)
  obtain ⟨g,hg,hs⟩ := exists_selected
  let h : Reports := fun n y ↦ if y ∈ D n then g n y else f n y
  have hh : EdgeLaw s h := by
    apply law_when_attained s h (fun n ↦ Measurable.ite (measurableSet_toMeasurable _ _)
      (hg n) (hm n))
    refine Eventually.of_forall fun n hn ↦ ae_of_all _ fun y hy ↦ ?_
    by_cases hd : y ∈ D n
    · obtain ⟨a,ha,he⟩ := hs n hn y hy
      refine Or.inl ⟨a.rate,Real.exp_pos _,a.trial,ha.chart,?_⟩
      simp only [h,ite_eq_left hd,he]
      rfl
    · have hw : y ∉ B n := fun hb ↦ hd (subset_toMeasurable _ _ hb)
      simpa only [h,ite_eq_right hd] using (not_not.mp hw) hn
  let G n := (OrderedArrivals.ordered s n ⁻¹' D n)ᶜ
  have ht : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply hf.congr
    intro n
    unfold G D
    rw [compl_compl,← Measure.map_apply_of_aemeasurable (ordered_law s n).aemeasurable_fst
      (measurableSet_toMeasurable _ _),measure_toMeasurable]
  apply EdgeLaw.agree s f hh hm ht
  intro n w hw
  exact (ite_eq_right (show OrderedArrivals.ordered s n w ∉ D n from hw)).symm

end Asymptotics.GB2Edge
end
