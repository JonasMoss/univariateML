module

public import Asymptotics.Basic.Limit
import Mathlib.MeasureTheory.Measure.Prokhorov
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd

set_option linter.style.header false

/-! # Joint convergence from scalar projections of a vector

Keep a Polish-space observation intact and project only its Euclidean
mark. Marginal tightness gives joint tightness. For each measurable
event of the observation, the projections identify the restricted
finite measure on the mark by its characteristic function.

## Deviations

The mark has fixed finite dimension. No Gaussian assumption is needed.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.Chaining

variable {E : Type*} [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    [CompleteSpace E] [SecondCountableTopology E]
    {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

omit [MetricSpace E] [BorelSpace E] [CompleteSpace E] [SecondCountableTopology E] in
private theorem mark_ext (μ ν : Measure (E × V))
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ t : V, μ.map (fun z ↦ (z.1, ⟪z.2,t⟫)) = ν.map (fun z ↦ (z.1, ⟪z.2,t⟫))) :
    μ = ν := by
  apply Measure.ext_prod
  intro A B hA hB
  let μA := (μ.restrict (Prod.fst ⁻¹' A)).map Prod.snd
  let νA := (ν.restrict (Prod.fst ⁻¹' A)).map Prod.snd
  have he (t : V) : μA.map (fun v ↦ ⟪v,t⟫) = νA.map (fun v ↦ ⟪v,t⟫) := by
    ext C hC
    have hf : Measurable (fun v : V ↦ ⟪v,t⟫) := continuous_id.inner continuous_const |>.measurable
    have hg : Measurable (fun z : E × V ↦ (z.1, ⟪z.2,t⟫)) :=
      measurable_fst.prodMk (hf.comp measurable_snd)
    have hh := congrArg (fun m : Measure (E × ℝ) ↦ m (A ×ˢ C)) (h t)
    rw [Measure.map_apply hg (hA.prod hC), Measure.map_apply hg (hA.prod hC)] at hh
    simp only [μA, νA, Measure.map_apply hf hC, Measure.map_apply measurable_snd (hf hC),
      Measure.restrict_apply (measurable_snd (hf hC)), inter_comm _ (Prod.fst ⁻¹' A)]
    exact hh
  have hu : μA = νA := by
    apply Measure.ext_of_charFun
    funext t
    let f (x : ℝ) := Complex.exp (x * Complex.I)
    have hf : Measurable (fun v : V ↦ ⟪v,t⟫) := continuous_id.inner continuous_const |>.measurable
    have hfm : Measurable f := by unfold f; fun_prop
    rw [charFun_apply, charFun_apply]
    have hh := congrArg (fun m : Measure ℝ ↦ ∫ x, f x ∂m) (he t)
    rw [integral_map hf.aemeasurable hfm.aestronglyMeasurable,
      integral_map hf.aemeasurable hfm.aestronglyMeasurable] at hh
    exact hh
  have hb := congrArg (fun m : Measure V ↦ m B) hu
  simp only [μA, νA, Measure.map_apply measurable_snd hB,
    Measure.restrict_apply (measurable_snd hB), inter_comm _ (Prod.fst ⁻¹' A)] at hb
  exact hb

theorem product_of_projections
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {G : ℕ → Ω → E} {S : ℕ → Ω → V} {Q : Measure E} {N : Measure V}
    [IsProbabilityMeasure Q] [IsProbabilityMeasure N]
    (hG : TendstoInDistribution G atTop id (fun _ ↦ P) Q)
    (hS : TendstoInDistribution S atTop id (fun _ ↦ P) N)
    (hp : ∀ t : V, ∃ M : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun n w ↦ (G n w, ⟪S n w,t⟫)) atTop id
        (fun _ ↦ P) (Q.prod (M : Measure ℝ))) :
    TendstoInDistribution (fun n w ↦ (G n w, S n w)) atTop id (fun _ ↦ P) (Q.prod N) := by
  let μ (n : ℕ) : ProbabilityMeasure (E × V) :=
    ⟨P.map (fun w ↦ (G n w, S n w)), by
      let := (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n)
      infer_instance⟩
  let W : ProbabilityMeasure (E × V) := ⟨Q.prod N, inferInstance⟩
  have htG : IsTightMeasureSet (range fun n ↦ P.map (G n)) := by
    apply IsTightMeasureSet.subset
      (isTightMeasureSet_of_isCompact_closure hG.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n, rfl⟩
    exact ⟨_, Or.inr ⟨n, rfl⟩, rfl⟩
  have htS : IsTightMeasureSet (range fun n ↦ P.map (S n)) := by
    apply IsTightMeasureSet.subset
      (isTightMeasureSet_of_isCompact_closure hS.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n, rfl⟩
    exact ⟨_, Or.inr ⟨n, rfl⟩, rfl⟩
  have ht : IsTightMeasureSet (range fun n ↦ (μ n : Measure (E × V))) := by
    apply IsTightMeasureSet.prodMk
    · apply htG.subset
      rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
      refine ⟨n, ?_⟩
      symm
      change (P.map _).map Prod.fst = _
      rw [AEMeasurable.map_map_of_aemeasurable measurable_fst.aemeasurable
        ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
      rfl
    · apply htS.subset
      rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
      refine ⟨n, ?_⟩
      symm
      change (P.map _).map Prod.snd = _
      rw [AEMeasurable.map_map_of_aemeasurable measurable_snd.aemeasurable
        ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
      rfl
  let K := closure (range μ)
  have hK : IsCompact K := by
    apply isCompact_closure_of_isTightMeasureSet
    convert ht using 1
    ext m; constructor
    · rintro ⟨_, ⟨n, rfl⟩, rfl⟩; exact ⟨n, rfl⟩
    · rintro ⟨n, rfl⟩; exact ⟨μ n, ⟨n, rfl⟩, rfl⟩
  have hmem : ∀ᶠ n in atTop, μ n ∈ K :=
    Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  have identify (R : ProbabilityMeasure (E × V)) (hR : MapClusterPt R atTop μ) : R = W := by
    apply Subtype.ext
    let _ : IsProbabilityMeasure (W : Measure (E × V)) := W.property
    let _ : IsProbabilityMeasure (R : Measure (E × V)) := R.property
    apply mark_ext (R : Measure (E × V)) (W : Measure (E × V))
    intro t
    let f (v : V) := ⟪v,t⟫
    have hf : Continuous f := continuous_id.inner continuous_const
    let g : E × V → E × ℝ := Prod.map id f
    have hg : Continuous g := continuous_fst.prodMk (hf.comp continuous_snd)
    obtain ⟨M, hm⟩ := hp t
    have he : N.map f = (M : Measure ℝ) := by
      have h := tendsto_nhds_unique (hS.continuous_comp hf).tendsto
        (hm.continuous_comp continuous_snd).tendsto
      have h' := congrArg (fun m : ProbabilityMeasure ℝ ↦ (m : Measure ℝ)) h
      simpa only [ProbabilityMeasure.coe_mk, Function.comp_id, Measure.map_snd_prod,
        measure_univ, one_smul] using h'
    let F (p : ProbabilityMeasure (E × V)) := p.map g
    have hc := hR.continuousAt_comp (ProbabilityMeasure.continuous_map hg).continuousAt
    have hh : Tendsto (F ∘ μ) atTop (𝓝 (F W)) := by
      have heq (n : ℕ) : F (μ n) =
          ⟨P.map (fun w ↦ (G n w, ⟪S n w,t⟫)), by
            let := hm.forall_aemeasurable n
            infer_instance⟩ := by
        apply Subtype.ext
        change (P.map _).map g = _
        rw [AEMeasurable.map_map_of_aemeasurable hg.measurable.aemeasurable
          ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
        rfl
      have heq' : F W = ⟨(Q.prod (M : Measure ℝ)).map id, inferInstance⟩ := by
        apply Subtype.ext
        change (Q.prod N).map (Prod.map id f) = _
        rw [← Measure.map_prod_map _ _ measurable_id hf.measurable, Measure.map_id, he]
        simp
      change Tendsto (fun n ↦ F (μ n)) atTop (𝓝 (F W))
      simp_rw [heq, heq']
      exact hm.tendsto
    let l := 𝓝 (F R) ⊓ Filter.map (F ∘ μ) atTop
    let : NeBot l := hc
    exact congrArg (fun p : ProbabilityMeasure (E × ℝ) ↦ (p : Measure (E × ℝ)))
      (tendsto_nhds_unique (f := id) (show Tendsto id l (𝓝 (F R)) from tendsto_id'.2 inf_le_left)
        (show Tendsto id l (𝓝 (F W)) from tendsto_id'.2 (inf_le_right.trans hh)))
  have hμ := hK.tendsto_nhds_of_unique_mapClusterPt hmem (fun R _ hR ↦ identify R hR)
  refine ⟨fun n ↦ (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n), aemeasurable_id, ?_⟩
  have hW : (⟨(Q.prod N).map id, inferInstance⟩ : ProbabilityMeasure (E × V)) = W := by
    apply Subtype.ext
    simp [W]
  rw [hW]
  exact hμ

end Asymptotics.Chaining
end
