module

public import Asymptotics.Families.GB2CubicHalfLine
public import Asymptotics.Basic.WindowWinner

set_option linter.style.header false

/-! # Joint convergence on the coupled GB2 windows

The marginal law of each restriction is determined by the limit
of the actual likelihoods. This identifies the first factor of the
product with the Gaussian score. The same coupling therefore works
for every compact profiled search satisfying the local radius bound.

## Deviations

The mark is the normalized score at truth. Profile gains are relative
to the best sharp fit over the same nuisance search.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit
noncomputable section

def normal (A B : ℝ) : Measure Triple :=
  multivariateGaussian 0 (fixedInformation (sharpModel A B))

instance (A B : ℝ) : IsProbabilityMeasure (normal A B) := by unfold normal; infer_instance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

theorem section_joint {hA : 0 < A} {hB : 0 < B} {s : IIDSample P (law A B)}
    (hw : Windows hA hB s H) (j : ℕ) {K : ℕ → Search} (hK : LocalSearch K A B (cap j)) :
    TendstoInDistribution
      (fun n ω ↦ (refit s (cap_pos j) K n ω, normalizedScore s (score A B) n ω))
      atTop (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod (normal A B)) := by
  obtain ⟨Q,_,h⟩ := joint_limit hA hB (cap_pos j) s
  let F (g : Paths) := g + driftPath A B (cap j)
  let N := normal A B
  let V := (Q : Measure Paths).map F
  have hl : TendstoInDistribution
      (fun n ω ↦ (likelihood hA hB (cap_pos j) s n ω, normalizedScore s (score A B) n ω))
      atTop (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod N) := by
    have he : V = H.map (sectionPath j) := by
      have h₁ := h.continuous_comp (g := Prod.fst) continuous_fst
      have hh := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
        (tendsto_nhds_unique h₁.tendsto (hw j).tendsto)
      change (V.prod N).map Prod.fst = H.map (sectionPath j) at hh
      simpa only [Measure.map_fst_prod,measure_univ,one_smul] using hh
    have hm := (section_continuous j).measurable.prodMap (measurable_id (α := Triple))
    refine ⟨h.forall_aemeasurable,hm.aemeasurable,?_⟩
    have heq : (⟨(H.prod N).map (Prod.map (sectionPath j) id), by
        let _ := hm.aemeasurable (μ := H.prod N)
        infer_instance⟩ : ProbabilityMeasure (Paths × Triple)) =
        ⟨(V.prod N).map id, by
          let _ := (continuous_id.add (continuous_const
            (y := driftPath A B (cap j)))).measurable.aemeasurable (μ := (Q : Measure Paths))
          unfold V F
          infer_instance⟩ := by
      apply Subtype.ext
      simp only [← Measure.map_prod_map _ _ (section_continuous j).measurable measurable_id,
        Measure.map_id,he]
    rw [heq]
    exact h.tendsto
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (profiled_meas s (cap_pos j) (K n) n).prodMk
      (measurable_snd.comp_aemeasurable (h.forall_aemeasurable n))) ?_
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simpa only [dist_zero_right, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
    sub_self, norm_zero, max_eq_left (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (refit_error hA hB (cap_pos j) s hK) ε hε

theorem window_stability (hh : HalfLaw A B H) (hA : 0 < A) (hB : 0 < B)
    (hs : ∀ᵐ f ∂H, Solved f) {η : ℝ≥0∞} (hη : 0 < η) :
    ∀ᶠ j in atTop, (H.prod (normal A B)) {z | ¬ ∀ p : Window,
        IsMaxOn (sectionPath j z.1) univ p →
        (outcome (cap j) (sectionPath j z.1) p,z.2) = (report z.1,z.2)} ≤ η := by
  let G j := {f : Field | localReport j f = report f}
  have hm (j) : MeasurableSet (G j) := measurableSet_eq_fun (localReport_meas j) report_meas
  have ht := tendsto_measure_compl_of_ae_eventually hm (hs.mono fun _ h ↦ h.stable)
  filter_upwards [ht.eventually (gt_mem_nhds hη)] with j hj
  refine (measure_mono_ae (t := Prod.fst ⁻¹' (G j)ᶜ) ?_).trans ?_
  · filter_upwards [Measure.quasiMeasurePreserving_fst.ae (hh.winners hA hB)] with z hz he
    intro hg
    apply he
    intro p hp
    rw [(hz j).1 _ _ hp (best_max _)]
    exact Prod.ext hg rfl
  · rw [measurePreserving_fst.measure_preimage (hm j).compl.nullMeasurableSet]
    exact hj.le

end
end Asymptotics.GB2Cubic
end
