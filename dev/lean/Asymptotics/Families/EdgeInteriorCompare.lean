module

public import Asymptotics.Families.EdgeInteriorFamilies

set_option linter.style.header false

/-! # Estimating an interior shape preserves the limiting edge law

The joint marginal of join, width, exact hard decision and first
depth is the same with shape held or estimated. The probability of
exact contact converges to the probability of the hard Poisson winner.

## Deviations

This compares limiting distributions. It makes no assertion of
samplewise agreement or uniformity in the true shape.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Set Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {s : IIDSample P ν} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m I : ℝ}
  {J : Matrix (Fin 2) (Fin 2) ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

noncomputable def edgeOnly (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (w : ℕ → ℝ) :
    ℝ × ℝ × ℝ × ℝ :=
  (edgeJoin (clock w) (a w), edgeWidth (a w), if edgeWidth (a w) = 0 then 1 else 0, clock w 0)

noncomputable def edgeData (s : IIDSample P ν) (c : ℝ) (D A : ℕ → Ω → ℝ)
    (n : ℕ) (ω : Ω) : ℝ × ℝ × ℝ × ℝ :=
  (D n ω, A n ω, if A n ω = 0 then 1 else 0, ⨅ i, depths s c n ω i)

def EdgeMarginal (s : IIDSample P ν) (c : ℝ) (D A : ℕ → Ω → ℝ)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) : Prop :=
  TendstoInDistribution (edgeData s c D A) atTop (edgeOnly a) (fun _ ↦ P) spacingLaw ∧
  Tendsto (fun n ↦ P {ω | A n ω = 0}) atTop (𝓝 (spacingLaw {w | edgeWidth (a w) = 0}))

private theorem edge_marginal {D A : ℕ → Ω → ℝ}
    (ht : TendstoInDistribution (edgeData s c D A) atTop (edgeOnly a) (fun _ ↦ P) spacingLaw) :
    EdgeMarginal s c D A a := by
  refine ⟨ht, ?_⟩
  have hh := ht.continuous_comp (continuous_snd.snd.fst)
  simp only [Function.comp_def] at hh
  have hnull : spacingLaw.map (fun w ↦ (edgeOnly a w).2.2.1) (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable hh.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := spacingLaw)]
    apply congrArg spacingLaw
    ext w
    simp only [mem_preimage, edgeOnly, mem_singleton_iff, notMem_empty, iff_false]
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hh.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  rw [Measure.map_apply_of_aemeasurable hh.aemeasurable_limit measurableSet_Ioi] at hp
  have he (x : ℝ) : (1 : ℝ)/2 < (if x = 0 then (1 : ℝ) else 0) ↔ x = 0 := by
    by_cases hx : x = 0 <;> norm_num [hx]
  have eq : (fun w ↦ (edgeOnly a w).2.2.1) ⁻¹' Ioi (1/2 : ℝ) = {w | edgeWidth (a w) = 0} :=
    Set.ext fun _ ↦ he _
  rw [eq] at hp
  apply hp.congr'
  filter_upwards with n
  rw [Measure.map_apply_of_aemeasurable (hh.forall_aemeasurable n) measurableSet_Ioi]
  exact congrArg P (Set.ext fun _ ↦ he _)

private theorem drop_noise {Z : Type*} [MeasurableSpace Z] {Q : Measure Z}
    [IsProbabilityMeasure Q] {D A : ℕ → Ω → ℝ} (ha : Measurable a)
    (ht : TendstoInDistribution (edgeData s c D A) atTop
      (fun p : (ℕ → ℝ) × Z ↦ edgeOnly a p.1) (fun _ ↦ P) (spacingLaw.prod Q)) :
    TendstoInDistribution (edgeData s c D A) atTop (edgeOnly a) (fun _ ↦ P) spacingLaw := by
  have hm := (edgeResult_meas ha 1).comp
    (show Measurable (fun w : ℕ → ℝ ↦ (w, (0 : EuclideanSpace ℝ (Fin 1)))) from
      measurable_id.prodMk measurable_const)
  have hm' : Measurable (edgeOnly a) :=
    hm.fst.prodMk (hm.snd.fst.prodMk (hm.snd.snd.snd.prodMk (by unfold clock; fun_prop)))
  refine ⟨ht.forall_aemeasurable, hm'.aemeasurable, ?_⟩
  convert ht.tendsto using 1
  apply congrArg
  apply Subtype.ext
  change spacingLaw.map (edgeOnly a) = (spacingLaw.prod Q).map (edgeOnly a ∘ Prod.fst)
  rw [← Measure.map_map hm' measurable_fst, Measure.map_fst_prod, measure_univ, one_smul]

/-- A held-shape fit can use any almost surely unique choice of
the edge winner in the description of its limiting law. -/
theorem FitLaw.edge_of_choice {l ψ : ℝ → ℝ} (hh : FitLaw s l ψ c I)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners l (clock w) ∧
      ∀ j ∈ winners l (clock w), j = a w) :
    ∀ D A r, HeldFit s l ψ c D A r → EdgeMarginal s c D A a := by
  obtain ⟨_, _, b, hb, hw', hu'⟩ := hh
  intro D A r fit
  have ht := (hu' D A r fit).continuous_comp
    (continuous_fst.fst.prodMk (continuous_fst.snd.fst.prodMk
      (continuous_fst.snd.snd.snd.prodMk continuous_snd.fst)))
  have hx := drop_noise (s := s) (c := c) (D := D) (A := A)
    (Q := multivariateGaussian 0 (scalarInfo I)) hb ht
  apply edge_marginal
  apply hx.congr (fun _ ↦ EventuallyEq.rfl)
  filter_upwards [hw, hw'] with w h h'
  simp only [edgeOnly, h.2 _ h'.1]

theorem FreeFitLaw.same_edge (hf : FreeFitLaw s L N φ v c m J)
    (hh : FitLaw s (L v) (φ v) c I) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) ∧
      (∀ D A r, FreeFit s L N φ v c m D A r → EdgeMarginal s c D A a) ∧
      ∀ D A r, HeldFit s (L v) (φ v) c D A r → EdgeMarginal s c D A a := by
  obtain ⟨_, a, ha, hw, hu⟩ := hf
  refine ⟨a, ha, hw.mono (fun _ h ↦ h.1), ?_, hh.edge_of_choice hw⟩
  intro D A r fit
  have ht := (hu D A r fit).1.continuous_comp
      (continuous_fst.fst.prodMk (continuous_fst.snd.fst.prodMk
        (continuous_fst.snd.snd.snd.prodMk continuous_snd.fst)))
  exact edge_marginal (drop_noise (Q := multivariateGaussian 0 J) ha ht)

end Asymptotics.ThinEdge
