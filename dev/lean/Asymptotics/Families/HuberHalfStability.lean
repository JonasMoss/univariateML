module

public import Asymptotics.Families.HuberHalfLine
public import Asymptotics.Basic.WindowWinner

set_option linter.style.header false

/-! # Stable Huber winners with an independent score

The section law is determined by convergence of the marginal paths.
Once a compact report agrees with the global report, every optimizer
on that window attains the global value. Global uniqueness then
identifies its width even if no uniqueness on smaller windows is known.

## Deviations

The stability statement assumes coherence and an almost surely solved
half-line problem. The score law is an arbitrary probability measure
on two-dimensional Euclidean space.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HuberHalfLine
open RateupGlobalWindows (Coherent globalValue)
open GB2Cubic (Window Paths Field sectionPath section_continuous section_eq cap cap_pos
  width width_bounds best best_max localReport localReport_meas report report_meas Solved outcome)

local notation "V" => EuclideanSpace ℝ (Fin 2)

theorem section_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (j : ℕ) {H : Measure Field} [IsProbabilityMeasure H] {N : Measure V} [IsProbabilityMeasure N]
    {G : ℕ → Ω → Paths} {Z : ℕ → Ω → V} {Q : ProbabilityMeasure Paths} {d : Paths}
    (hg : TendstoInDistribution G atTop (sectionPath j) (fun _ ↦ P) H)
    (h : TendstoInDistribution (fun n ω ↦ (G n ω, Z n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + d) id) (fun _ ↦ P) ((Q : Measure Paths).prod N)) :
    TendstoInDistribution (fun n ω ↦ (G n ω,Z n ω)) atTop
      (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod N) := by
  let F (g : Paths) := g + d
  have hf : Measurable F := measurable_id.add measurable_const
  have he : (Q : Measure Paths).map F = H.map (sectionPath j) := by
    have h₁ := h.continuous_comp (g := Prod.fst) continuous_fst
    have hh := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
      (tendsto_nhds_unique h₁.tendsto hg.tendsto)
    change ((Q : Measure Paths).prod N).map (F ∘ Prod.fst) = H.map (sectionPath j) at hh
    rwa [← Measure.map_map hf measurable_fst, Measure.map_fst_prod, measure_univ, one_smul] at hh
  have hm := (section_continuous j).measurable
  refine ⟨h.forall_aemeasurable,(hm.prodMap measurable_id).aemeasurable,?_⟩
  convert h.tendsto using 2
  apply congrArg nhds
  apply Subtype.ext
  change (H.prod N).map (Prod.map (sectionPath j) id) =
    ((Q : Measure Paths).prod N).map (Prod.map F id)
  rw [← Measure.map_prod_map _ _ hm measurable_id, ← Measure.map_prod_map _ _ hf measurable_id, he]

private theorem outcome_eq {f : Field} (hf : Coherent f) (hs : Solved f)
    {j : ℕ} (he : localReport j f = report f) {p : Window}
    (hp : IsMaxOn (sectionPath j f) univ p) :
    outcome (cap j) (sectionPath j f) p = report f := by
  have hv : sectionPath j f p = (report f).2 := by
    have h : sectionPath j f p = sectionPath j f (best (sectionPath j f)) :=
      le_antisymm (best_max _ (mem_univ _)) (hp (mem_univ _))
    exact h.trans (congrArg Prod.snd he)
  refine Prod.ext (hs.unique (width (cap j) p) (width_bounds (cap_pos j) p).1 ?_) hv
  intro u hu
  change globalValue f u ≤ globalValue f (width (cap j) p)
  rw [← section_eq hf,hv,hs.gain_eq]
  exact hs.maximum hu

theorem window_stability (H : ProbabilityMeasure Field) (N : Measure V) [IsProbabilityMeasure N]
    (hcoh : ∀ᵐ f ∂(H : Measure Field), Coherent f)
    (hs : ∀ᵐ f ∂(H : Measure Field), Solved f) {η : ℝ≥0∞} (hη : 0 < η) :
    ∀ᶠ j in atTop, ((H : Measure Field).prod N) {z | ¬ ∀ p : Window,
        IsMaxOn (sectionPath j z.1) univ p →
        (outcome (cap j) (sectionPath j z.1) p,z.2) = (report z.1,z.2)} ≤ η := by
  let G j := {f : Field | localReport j f = report f}
  have hm (j) : MeasurableSet (G j) := measurableSet_eq_fun (localReport_meas j) report_meas
  have ht := tendsto_measure_compl_of_ae_eventually hm (hs.mono fun _ h ↦ h.stable)
  filter_upwards [ht.eventually (gt_mem_nhds hη)] with j hj
  refine (measure_mono_ae (t := Prod.fst ⁻¹' (G j)ᶜ) ?_).trans ?_
  · filter_upwards [Measure.quasiMeasurePreserving_fst.ae (hcoh.and hs)] with z hz he
    intro hg
    exact he fun _ hp ↦ Prod.ext (outcome_eq hz.1 hz.2 hg hp) rfl
  · rw [measurePreserving_fst.measure_preimage (hm j).compl.nullMeasurableSet]
    exact hj.le

end Asymptotics.HuberHalfLine
end
