module

public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
public import TauCeti.MeasureTheory.Constructions.BorelSpace.ContinuousMap

import Mathlib.MeasureTheory.Constructions.Projective
import Mathlib.Topology.ContinuousMap.Compact
import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Map

/-!
# Finite-Dimensional Marginals and Prokhorov–Billingsley Path Convergence

This module develops finite-dimensional evaluation maps, dense finite-dimensional uniqueness of
path-space laws, and the Prokhorov–Billingsley weak convergence criterion on `C(T, E)` equipped
with the compact-open topology and Borel σ-algebra:

1. **Finite-dimensional path evaluation (`ContinuousMap.evalFinset`)**: for `I : Finset T`,
   `ContinuousMap.evalFinset I : C(T, E) → (I → E)` evaluates a continuous path on `I`, is
   continuous and Borel-measurable, and commutes with `Finset.restrict₂`.
2. **Dense evaluation generation and measurability**: building on
   `ContinuousMap.borel_eq_iSup_comap_eval_of_dense` from
   `TauCeti.MeasureTheory.Constructions.BorelSpace.ContinuousMap`, we identify the Borel
   `MeasurableSpace C(T, E)` with the pullback of the product σ-algebra along `Set.domRestrict D`
   for any dense `D ⊆ T`, and characterize `Measurable` and `AEMeasurable` path-valued maps by
   evaluations on `D`.
3. **Dense finite-dimensional uniqueness**: two finite (or probability) Borel measures on `C(T, E)`
   coincide iff their pushforwards under `ContinuousMap.evalFinset I` agree for all `I ⊆ D`.
4. **Prokhorov–Billingsley path convergence theorem**: for compact pseudometrizable `T` and Polish
   Borel `E`, weak convergence and `TendstoInDistribution` on `C(T, E)` are equivalent to tightness
   plus finite-dimensional convergence over any dense `D ⊆ T`, illustrated on `C(unitInterval, ℝ)`.

## Main declarations

* `ContinuousMap.evalFinset`, `ContinuousMap.evalFinset_def`, `ContinuousMap.evalFinset_apply`,
  `ContinuousMap.continuous_evalFinset`, `ContinuousMap.measurable_evalFinset`,
  `ContinuousMap.restrict₂_comp_evalFinset`, `ContinuousMap.restrict₂_evalFinset`.
* `ContinuousMap.borel_eq_iSup_subtype_comap_eval_of_dense`,
  `ContinuousMap.measurableSpace_eq_iSup_comap_eval_of_dense`,
  `ContinuousMap.measurableSpace_eq_comap_domRestrict_of_dense`,
  `ContinuousMap.measurable_iff_eval_of_dense`, `ContinuousMap.aemeasurable_iff_eval_of_dense`.
* `MeasureTheory.Measure.eq_of_forall_finset_subset_dense_map_evalFinset_eq`,
  `MeasureTheory.Measure.eq_iff_forall_finset_subset_dense_map_evalFinset_eq`,
  `MeasureTheory.Measure.eq_iff_forall_finset_map_evalFinset_eq`,
  `MeasureTheory.ProbabilityMeasure.eq_iff_forall_finset_subset_dense_map_evalFinset_eq`,
  `MeasureTheory.ProbabilityMeasure.eq_iff_forall_finset_map_evalFinset_eq`.
* `ContinuousMap.instPolishSpace`,
  `MeasureTheory.ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_fdd`,
  `MeasureTheory.ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_forall_finset`,
  `MeasureTheory.tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_fdd`,
  `MeasureTheory.tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_forall_finset`,
  `MeasureTheory.exists_tendstoInDistribution_continuousMap_unitInterval`.
-/

public section

open Filter MeasureTheory MeasurableSpace Set TopologicalSpace
open scoped ENNReal NNReal Topology

/-! ### Finite-dimensional evaluation map on continuous paths -/

namespace ContinuousMap

section EvalFinset

variable {T E : Type*} [TopologicalSpace T] [TopologicalSpace E]

/-- Evaluate a continuous map `γ : C(T, E)` simultaneously at all points of `I : Finset T`. -/
def evalFinset (I : Finset T) (γ : C(T, E)) : I → E := fun i ↦ γ i

/-- Definitional expansion of `ContinuousMap.evalFinset`. -/
theorem evalFinset_def (I : Finset T) (γ : C(T, E)) : evalFinset I γ = fun i : I ↦ γ i := by rfl

/-- Pointwise evaluation of `ContinuousMap.evalFinset I γ` at `i : I`. -/
@[simp, grind =]
theorem evalFinset_apply (I : Finset T) (γ : C(T, E)) (i : I) : evalFinset I γ i = γ i := by rfl

/-- `ContinuousMap.evalFinset I` is continuous from the compact-open topology on `C(T, E)` to the
product topology on `I → E`. -/
@[fun_prop]
theorem continuous_evalFinset (I : Finset T) :
    Continuous (evalFinset I : C(T, E) → (I → E)) :=
  continuous_pi fun i ↦ continuous_eval_const (i : T)

/-- `ContinuousMap.evalFinset I` is Borel-measurable into the product space `I → E`. -/
@[fun_prop]
theorem measurable_evalFinset [MeasurableSpace E] [BorelSpace E] (I : Finset T) :
    Measurable (evalFinset I : C(T, E) → (I → E)) :=
  Measurable.of_eval fun i ↦ ContinuousMap.measurable_eval (i : T)

/-- Restricting `ContinuousMap.evalFinset J` along `hIJ : I ⊆ J` via `Finset.restrict₂` recovers
`ContinuousMap.evalFinset I`. -/
theorem restrict₂_comp_evalFinset {I J : Finset T} (hIJ : I ⊆ J) :
    Finset.restrict₂ (π := fun _ ↦ E) hIJ ∘ evalFinset J = evalFinset I := by rfl

/-- Pointwise form of `restrict₂_comp_evalFinset`: restricting `evalFinset J γ` along
`hIJ : I ⊆ J` yields `evalFinset I γ`. -/
@[simp, grind =]
theorem restrict₂_evalFinset {I J : Finset T} (hIJ : I ⊆ J) (γ : C(T, E)) :
    Finset.restrict₂ (π := fun _ ↦ E) hIJ (evalFinset J γ) = evalFinset I γ := by rfl

end EvalFinset

/-! ### Borel generation and measurability from dense evaluations -/

section DenseBorel

variable {T E : Type*} [TopologicalSpace T] [SecondCountableTopology T] [LocallyCompactSpace T]
  [TopologicalSpace E] [SecondCountableTopology E] [RegularSpace E]

/-- Subtype-indexed form of `ContinuousMap.borel_eq_iSup_comap_eval_of_dense`: evaluations along a
dense subset `D ⊆ T` generate `borel C(T, E)`. -/
theorem borel_eq_iSup_subtype_comap_eval_of_dense {D : Set T} (hD : Dense D) :
    borel C(T, E) = ⨆ t : D, (borel E).comap (fun γ : C(T, E) ↦ γ t) := by
  rw [borel_eq_iSup_comap_eval_of_dense hD, iSup_subtype']

variable [mE : MeasurableSpace E] [BorelSpace E]

/-- The canonical Borel `MeasurableSpace` on `C(T, E)` equals the supremum of the evaluation
pullbacks over any dense subset `D ⊆ T`. -/
theorem measurableSpace_eq_iSup_comap_eval_of_dense {D : Set T} (hD : Dense D) :
    (ContinuousMap.measurableSpace : MeasurableSpace C(T, E)) =
      ⨆ t : D, mE.comap (fun γ : C(T, E) ↦ γ t) := by
  simp_rw [BorelSpace.measurable_eq, borel_eq_iSup_subtype_comap_eval_of_dense hD]

/-- The Borel `MeasurableSpace` on `C(T, E)` is the pullback of the product σ-algebra on `D → E`
along `Set.domRestrict D` for any dense subset `D ⊆ T`. -/
theorem measurableSpace_eq_comap_domRestrict_of_dense {D : Set T} (hD : Dense D) :
    (ContinuousMap.measurableSpace : MeasurableSpace C(T, E)) =
      MeasurableSpace.pi.comap (fun γ : C(T, E) ↦ D.domRestrict γ) := by
  rw [measurableSpace_eq_iSup_comap_eval_of_dense hD, MeasurableSpace.pi,
    MeasurableSpace.comap_iSup]
  simp_rw [MeasurableSpace.comap_comp, Function.comp_def, Set.domRestrict_apply]

/-- A map `g : Z → C(T, E)` is measurable iff all of its point evaluations along a dense subset
`D ⊆ T` are measurable. -/
theorem measurable_iff_eval_of_dense {Z : Type*} [MeasurableSpace Z] {D : Set T}
    {g : Z → C(T, E)} (hD : Dense D) :
    Measurable g ↔ ∀ t ∈ D, Measurable fun z ↦ g z t := by
  refine ⟨fun hg t _ ↦ (ContinuousMap.measurable_eval t).comp hg, fun hg ↦ ?_⟩
  rw [measurable_iff_comap_le, measurableSpace_eq_iSup_comap_eval_of_dense hD,
    MeasurableSpace.comap_iSup, iSup_le_iff]
  intro t
  rw [MeasurableSpace.comap_comp, ← measurable_iff_comap_le]
  exact hg t.1 t.2

/-- A path-valued map `f : Ω → C(T, E)` is `μ`-a.e. measurable iff its point evaluations
`ω ↦ f ω t` are `μ`-a.e. measurable for every `t` in a dense subset `D ⊆ T`. -/
theorem aemeasurable_iff_eval_of_dense {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {D : Set T} {f : Ω → C(T, E)} (hD : Dense D) :
    AEMeasurable f μ ↔ ∀ t ∈ D, AEMeasurable (fun ω ↦ f ω t) μ := by
  refine ⟨fun hf t _ ↦ (ContinuousMap.measurable_eval t).comp_aemeasurable hf, fun hf ↦ ?_⟩
  rcases isEmpty_or_nonempty Ω with hΩ | ⟨⟨ω₀⟩⟩
  · exact (Measurable.of_discrete (f := f)).aemeasurable
  obtain ⟨Q, hQD, hQcount, hQdense⟩ := hD.exists_countable_dense_subset
  have : Countable Q := hQcount.to_subtype
  let g (q : Q) : Ω → E := (hf q.1 (hQD q.2)).mk (fun ω ↦ f ω q.1)
  have hg_meas (q : Q) : Measurable (g q) := (hf q.1 (hQD q.2)).measurable_mk
  let M (q : Q) : Set Ω := toMeasurable μ {ω | f ω q.1 ≠ g q ω}
  have hM_null (q : Q) : μ (M q) = 0 :=
    (measure_toMeasurable _).trans (ae_iff.mp (hf q.1 (hQD q.2)).ae_eq_mk)
  let N : Set Ω := ⋃ q : Q, M q
  have hN_meas : MeasurableSet N := MeasurableSet.iUnion fun q ↦ measurableSet_toMeasurable _ _
  have hN_null : μ N = 0 := measure_iUnion_null hM_null
  classical
  let f' : Ω → C(T, E) := fun ω ↦ if ω ∈ N then f ω₀ else f ω
  have hf'_meas : Measurable f' := by
    rw [measurable_iff_eval_of_dense hQdense]
    intro t ht
    let q : Q := ⟨t, ht⟩
    have heq : (fun ω ↦ f' ω t) = fun ω ↦ if ω ∈ N then f ω₀ t else g q ω := by
      ext ω
      by_cases hω : ω ∈ N
      · simp [f', hω]
      · have hωq : ω ∉ M q := fun hmem ↦ hω (mem_iUnion.mpr ⟨q, hmem⟩)
        have hfg : f ω t = g q ω := by
          by_contra hne
          exact hωq (subset_toMeasurable _ _ hne)
        simp [f', hω, hfg]
    rw [heq]
    exact Measurable.ite hN_meas measurable_const (hg_meas q)
  refine ⟨f', hf'_meas, ?_⟩
  filter_upwards [compl_mem_ae_iff.mpr hN_null] with ω (hω : ω ∉ N)
  simp [f', hω]

end DenseBorel

end ContinuousMap

/-! ### Dense finite-dimensional uniqueness of path-space measures -/

namespace MeasureTheory.Measure

section DenseFDDUniqueness

variable {T E : Type*} [TopologicalSpace T] [SecondCountableTopology T] [LocallyCompactSpace T]
  [TopologicalSpace E] [SecondCountableTopology E] [RegularSpace E]
  [MeasurableSpace E] [BorelSpace E]

/-- **Dense finite-dimensional uniqueness** for finite Borel measures on `C(T, E)`: if `P` is a
finite measure and `P`, `Q` have equal pushforwards under `ContinuousMap.evalFinset I` for every
finite subset `I ⊆ D` of a dense set `D ⊆ T`, then `P = Q`. -/
theorem eq_of_forall_finset_subset_dense_map_evalFinset_eq {D : Set T}
    {P Q : Measure C(T, E)} [IsFiniteMeasure P] (hD : Dense D)
    (h : ∀ I : Finset T, (↑I : Set T) ⊆ D →
      P.map (ContinuousMap.evalFinset I) = Q.map (ContinuousMap.evalFinset I)) :
    P = Q := by
  let Φ : C(T, E) → (D → E) := fun γ ↦ D.domRestrict γ
  have hΦ_meas : Measurable Φ := Measurable.of_eval fun t ↦ ContinuousMap.measurable_eval t.1
  have hmap_eq : P.map Φ = Q.map Φ := by
    have hstep (J : Finset D) : (Q.map Φ).map J.restrict = (P.map Φ).map J.restrict := by
      let I : Finset T := J.map ⟨Subtype.val, Subtype.val_injective⟩
      have hID : (↑I : Set T) ⊆ D := fun t ht ↦ by
        rcases Finset.mem_map.mp (Finset.mem_coe.mp ht) with ⟨j, -, rfl⟩; exact j.2
      let ψ : (I → E) → (J → E) := fun y j ↦ y ⟨j.1, Finset.mem_map.mpr ⟨j, j.2, rfl⟩⟩
      have hψ_meas : Measurable ψ := Measurable.of_eval fun _ ↦ measurable_pi_apply _
      have hcomp : J.restrict ∘ Φ = ψ ∘ ContinuousMap.evalFinset I := by ext γ j; simp [Φ, ψ]
      calc
        (Q.map Φ).map J.restrict
            = Q.map (J.restrict ∘ Φ) := Measure.map_map (Finset.measurable_restrict J) hΦ_meas
        _ = (Q.map (ContinuousMap.evalFinset I)).map ψ := by
          rw [hcomp, ← Measure.map_map hψ_meas (ContinuousMap.measurable_evalFinset I)]
        _ = (P.map (ContinuousMap.evalFinset I)).map ψ := by rw [h I hID]
        _ = P.map (J.restrict ∘ Φ) := by
          rw [Measure.map_map hψ_meas (ContinuousMap.measurable_evalFinset I), ← hcomp]
        _ = (P.map Φ).map J.restrict :=
          (Measure.map_map (Finset.measurable_restrict J) hΦ_meas).symm
    exact (IsProjectiveLimit.unique (P := fun J ↦ (P.map Φ).map J.restrict)
      hstep (fun _ ↦ rfl)).symm
  refine Measure.ext fun A hA ↦ ?_
  have hA_comap : MeasurableSet[MeasurableSpace.pi.comap Φ] A := by
    rwa [← ContinuousMap.measurableSpace_eq_comap_domRestrict_of_dense hD]
  obtain ⟨B, hB, rfl⟩ := MeasurableSpace.measurableSet_comap.mp hA_comap
  rw [← Measure.map_apply hΦ_meas hB, ← Measure.map_apply hΦ_meas hB, hmap_eq]

/-- Equivalence form of dense finite-dimensional uniqueness for finite Borel measures on
`C(T, E)`. -/
theorem eq_iff_forall_finset_subset_dense_map_evalFinset_eq {D : Set T}
    {P Q : Measure C(T, E)} [IsFiniteMeasure P] (hD : Dense D) :
    P = Q ↔ ∀ I : Finset T, (↑I : Set T) ⊆ D →
      P.map (ContinuousMap.evalFinset I) = Q.map (ContinuousMap.evalFinset I) :=
  ⟨by rintro rfl _ _; rfl, eq_of_forall_finset_subset_dense_map_evalFinset_eq hD⟩

/-- Two finite Borel measures on `C(T, E)` agree iff all finite-dimensional marginals agree. -/
theorem eq_iff_forall_finset_map_evalFinset_eq {P Q : Measure C(T, E)} [IsFiniteMeasure P] :
    P = Q ↔ ∀ I : Finset T,
      P.map (ContinuousMap.evalFinset I) = Q.map (ContinuousMap.evalFinset I) := by
  simpa using eq_iff_forall_finset_subset_dense_map_evalFinset_eq (P := P) (Q := Q) dense_univ

end DenseFDDUniqueness

end MeasureTheory.Measure

namespace MeasureTheory.ProbabilityMeasure

section DenseFDDUniqueness

variable {T E : Type*} [TopologicalSpace T] [SecondCountableTopology T] [LocallyCompactSpace T]
  [TopologicalSpace E] [SecondCountableTopology E] [RegularSpace E]
  [MeasurableSpace E] [BorelSpace E]

/-- Two Borel probability measures on `C(T, E)` coincide iff their finite-dimensional marginals
over every finite subset of a dense set `D ⊆ T` agree. -/
theorem eq_iff_forall_finset_subset_dense_map_evalFinset_eq {D : Set T}
    {P Q : ProbabilityMeasure C(T, E)} (hD : Dense D) :
    P = Q ↔ ∀ I : Finset T, (↑I : Set T) ⊆ D →
      P.map (ContinuousMap.evalFinset I) = Q.map (ContinuousMap.evalFinset I) := by
  refine ⟨by rintro rfl _ _; rfl, fun h ↦ toMeasure_injective ?_⟩
  exact Measure.eq_of_forall_finset_subset_dense_map_evalFinset_eq hD fun I hID ↦
    congrArg toMeasure (h I hID)

/-- Two Borel probability laws on `C(T, E)` agree iff all finite-dimensional marginals agree. -/
theorem eq_iff_forall_finset_map_evalFinset_eq {P Q : ProbabilityMeasure C(T, E)} :
    P = Q ↔ ∀ I : Finset T,
      P.map (ContinuousMap.evalFinset I) = Q.map (ContinuousMap.evalFinset I) := by
  simpa using eq_iff_forall_finset_subset_dense_map_evalFinset_eq (P := P) (Q := Q) dense_univ

end DenseFDDUniqueness

end MeasureTheory.ProbabilityMeasure

/-! ### Prokhorov–Billingsley path convergence theorem -/

namespace ContinuousMap

/-- When `T` is compact and pseudometrizable and `E` is Polish, `C(T, E)` with the compact-open
topology is Polish. -/
instance instPolishSpace {T E : Type*}
    [TopologicalSpace T] [CompactSpace T] [PseudoMetrizableSpace T]
    [TopologicalSpace E] [PolishSpace E] : PolishSpace C(T, E) := by
  let : PseudoMetricSpace T := pseudoMetrizableSpacePseudoMetric T
  let : MetricSpace E := completelyMetrizableMetric E
  have : CompleteSpace E := complete_completelyMetrizableMetric E
  infer_instance

end ContinuousMap

namespace MeasureTheory.ProbabilityMeasure

section ProkhorovBillingsley

variable {T E : Type*} [TopologicalSpace T] [CompactSpace T] [PseudoMetrizableSpace T]
  [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]

/-- **Prokhorov–Billingsley path convergence theorem** over a dense time set `D ⊆ T`: for compact
pseudometrizable `T` and Polish Borel `E`, `Ps` converges weakly to `P` on `C(T, E)` iff `{Ps n}`
is tight and all finite-dimensional marginals over finite subsets `I ⊆ D` converge weakly. -/
theorem tendsto_continuousMap_iff_isTightMeasureSet_and_fdd {D : Set T}
    {Ps : ℕ → ProbabilityMeasure C(T, E)} {P : ProbabilityMeasure C(T, E)} (hD : Dense D) :
    Tendsto Ps atTop (𝓝 P) ↔
      IsTightMeasureSet (Set.range fun n ↦ (Ps n : Measure C(T, E))) ∧
        ∀ I : Finset T, (↑I : Set T) ⊆ D →
          Tendsto (fun n ↦ (Ps n).map (ContinuousMap.evalFinset I)) atTop
            (𝓝 (P.map (ContinuousMap.evalFinset I))) := by
  let : PseudoMetricSpace T := pseudoMetrizableSpacePseudoMetric T
  let : MetricSpace E := completelyMetrizableMetric E
  refine ⟨fun h ↦ ⟨(tendsto_iff_isTightMeasureSet_and_subseq_tendsto.mp h).1, fun I _ ↦ ?_⟩,
    fun ⟨hTight, hfdd⟩ ↦ ?_⟩
  · exact ((continuous_map_of_measurable (ContinuousMap.continuous_evalFinset I)
      (ContinuousMap.measurable_evalFinset I)).tendsto P).comp h
  · refine tendsto_iff_isTightMeasureSet_and_subseq_tendsto.mpr ⟨hTight, fun φ Q hφ hQ ↦ ?_⟩
    rw [eq_iff_forall_finset_subset_dense_map_evalFinset_eq hD]
    intro I hID
    have hQ_fdd := ((continuous_map_of_measurable (ContinuousMap.continuous_evalFinset I)
      (ContinuousMap.measurable_evalFinset I)).tendsto Q).comp hQ
    exact tendsto_nhds_unique hQ_fdd ((hfdd I hID).comp hφ.tendsto_atTop)

/-- **Prokhorov–Billingsley path convergence theorem** over all finite time sets `I : Finset T`. -/
theorem tendsto_continuousMap_iff_isTightMeasureSet_and_forall_finset
    {Ps : ℕ → ProbabilityMeasure C(T, E)} {P : ProbabilityMeasure C(T, E)} :
    Tendsto Ps atTop (𝓝 P) ↔
      IsTightMeasureSet (Set.range fun n ↦ (Ps n : Measure C(T, E))) ∧
        ∀ I : Finset T,
          Tendsto (fun n ↦ (Ps n).map (ContinuousMap.evalFinset I)) atTop
            (𝓝 (P.map (ContinuousMap.evalFinset I))) := by
  simpa using tendsto_continuousMap_iff_isTightMeasureSet_and_fdd (Ps := Ps) (P := P) dense_univ

end ProkhorovBillingsley

end MeasureTheory.ProbabilityMeasure

namespace MeasureTheory

section ProkhorovBillingsleyDist

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
  {μ : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (μ n)]
  {Ω' : Type*} [MeasurableSpace Ω'] {μ' : Measure Ω'} [IsProbabilityMeasure μ']
  {T E : Type*} [TopologicalSpace T] [CompactSpace T] [PseudoMetrizableSpace T]
  [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]

/-- **Prokhorov–Billingsley convergence-in-distribution theorem** over a dense time set `D ⊆ T`:
random paths `X n : Ω n → C(T, E)` converge in distribution to `Z : Ω' → C(T, E)` iff their laws
`(μ n).map (X n)` form a tight family and their finite-dimensional evaluations over every `I ⊆ D`
converge in distribution to those of `Z`. -/
theorem tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_fdd
    {D : Set T} {X : (n : ℕ) → Ω n → C(T, E)} {Z : Ω' → C(T, E)} (hD : Dense D) :
    TendstoInDistribution X atTop Z μ μ' ↔
      IsTightMeasureSet (Set.range fun n ↦ (μ n).map (X n)) ∧
        ∀ I : Finset T, (↑I : Set T) ⊆ D →
          TendstoInDistribution (fun n ↦ ContinuousMap.evalFinset I ∘ X n) atTop
            (ContinuousMap.evalFinset I ∘ Z) μ μ' := by
  let : PseudoMetricSpace T := pseudoMetrizableSpacePseudoMetric T
  refine ⟨fun h ↦ ?_, fun ⟨hTight, hfdd⟩ ↦ ?_⟩
  · have htend : Tendsto (fun n ↦ ((μ n).map (X n)).toProbabilityMeasure) atTop
        (𝓝 (μ'.map Z).toProbabilityMeasure) := h.tendsto
    exact ⟨((ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_fdd hD).mp htend).1,
      fun I _ ↦ h.continuous_comp (ContinuousMap.continuous_evalFinset I)⟩
  · have hX (n : ℕ) : AEMeasurable (X n) (μ n) := by
      rw [ContinuousMap.aemeasurable_iff_eval_of_dense hD]
      intro t ht
      have hsing : (↑({t} : Finset T) : Set T) ⊆ D := by simp [ht]
      exact (measurable_pi_apply ⟨t, Finset.mem_singleton_self t⟩).comp_aemeasurable
        ((hfdd {t} hsing).forall_aemeasurable n)
    have hZ : AEMeasurable Z μ' := by
      rw [ContinuousMap.aemeasurable_iff_eval_of_dense hD]
      intro t ht
      have hsing : (↑({t} : Finset T) : Set T) ⊆ D := by simp [ht]
      exact (measurable_pi_apply ⟨t, Finset.mem_singleton_self t⟩).comp_aemeasurable
        (hfdd {t} hsing).aemeasurable_limit
    refine ⟨hX, hZ, ?_⟩
    change Tendsto (fun n ↦ ((μ n).map (X n)).toProbabilityMeasure) atTop
      (𝓝 (μ'.map Z).toProbabilityMeasure)
    rw [ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_fdd hD]
    refine ⟨hTight, fun I hID ↦ ?_⟩
    have ht : Tendsto
        (fun n ↦ ((μ n).map (ContinuousMap.evalFinset I ∘ X n)).toProbabilityMeasure) atTop
        (𝓝 (μ'.map (ContinuousMap.evalFinset I ∘ Z)).toProbabilityMeasure) := (hfdd I hID).tendsto
    have hlim_eq : ((μ'.map Z).toProbabilityMeasure.map (ContinuousMap.evalFinset I)) =
        (μ'.map (ContinuousMap.evalFinset I ∘ Z)).toProbabilityMeasure :=
      ProbabilityMeasure.toMeasure_injective <| by
        simpa using AEMeasurable.map_map_of_aemeasurable
          (ContinuousMap.measurable_evalFinset I).aemeasurable hZ
    rw [hlim_eq]
    refine ht.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
    simpa using (AEMeasurable.map_map_of_aemeasurable
      (ContinuousMap.measurable_evalFinset I).aemeasurable (hX n)).symm

/-- **Prokhorov–Billingsley convergence-in-distribution theorem** over all `I : Finset T`. -/
theorem tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_forall_finset
    {X : (n : ℕ) → Ω n → C(T, E)} {Z : Ω' → C(T, E)} :
    TendstoInDistribution X atTop Z μ μ' ↔
      IsTightMeasureSet (Set.range fun n ↦ (μ n).map (X n)) ∧
        ∀ I : Finset T,
          TendstoInDistribution (fun n ↦ ContinuousMap.evalFinset I ∘ X n) atTop
            (ContinuousMap.evalFinset I ∘ Z) μ μ' := by
  simpa using tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_fdd
    (X := X) (Z := Z) (μ := μ) (μ' := μ') dense_univ

/-! ### Non-vacuity witness on `C(unitInterval, ℝ)` -/

/-- Non-vacuity witness on `C(unitInterval, ℝ)`: shifted Gaussian linear paths
`t ↦ ω * t + 1 / (n + 1)` under `ProbabilityTheory.gaussianReal 0 1` have distinct path laws for
all `n`, form a tight family on `C(unitInterval, ℝ)`, converge in all finite-dimensional
distributions, and converge in distribution on `C(unitInterval, ℝ)` to `t ↦ ω * t`. -/
theorem exists_tendstoInDistribution_continuousMap_unitInterval :
    ∃ (X : ℕ → ℝ → C(unitInterval, ℝ)) (Z : ℝ → C(unitInterval, ℝ)),
      (∀ n, (ProbabilityTheory.gaussianReal 0 1).map (X n) ≠
        (ProbabilityTheory.gaussianReal 0 1).map Z) ∧
      IsTightMeasureSet (Set.range fun n ↦ (ProbabilityTheory.gaussianReal 0 1).map (X n)) ∧
      (∀ I : Finset unitInterval,
        TendstoInDistribution (fun n ↦ ContinuousMap.evalFinset I ∘ X n) atTop
          (ContinuousMap.evalFinset I ∘ Z)
          (fun _ ↦ ProbabilityTheory.gaussianReal 0 1) (ProbabilityTheory.gaussianReal 0 1)) ∧
      TendstoInDistribution X atTop Z
        (fun _ ↦ ProbabilityTheory.gaussianReal 0 1) (ProbabilityTheory.gaussianReal 0 1) := by
  let γ : Measure ℝ := ProbabilityTheory.gaussianReal 0 1
  let X (n : ℕ) (ω : ℝ) : C(unitInterval, ℝ) :=
    ⟨fun t ↦ ω * (t : ℝ) + 1 / (n + 1 : ℝ), by fun_prop⟩
  let Z (ω : ℝ) : C(unitInterval, ℝ) := ⟨fun t ↦ ω * (t : ℝ), by fun_prop⟩
  have hX_meas (n : ℕ) : Measurable (X n) :=
    ContinuousMap.measurable_iff_eval.mpr fun t ↦ (measurable_id.mul_const (t : ℝ)).add_const _
  have hZ_meas : Measurable Z :=
    ContinuousMap.measurable_iff_eval.mpr fun t ↦ measurable_id.mul_const (t : ℝ)
  have hconv : TendstoInDistribution X atTop Z (fun _ ↦ γ) γ := by
    refine tendstoInDistribution_of_ae_tendsto (fun n ↦ (hX_meas n).aemeasurable)
      hZ_meas.aemeasurable <| .of_forall fun ω ↦ ?_
    rw [Metric.tendsto_atTop]
    intro ε hε
    obtain ⟨N, hN⟩ := exists_nat_one_div_lt hε
    refine ⟨N, fun n hn ↦ ?_⟩
    have hle : dist (X n ω) (Z ω) ≤ 1 / (n + 1 : ℝ) := by
      rw [ContinuousMap.dist_le (by positivity)]
      intro t
      simp only [X, Z, ContinuousMap.coe_mk, Real.dist_eq, add_sub_cancel_left]
      rw [abs_of_pos (by positivity)]
    have hlt : 1 / (n + 1 : ℝ) ≤ 1 / (N + 1 : ℝ) :=
      one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.add_le_add_right hn 1)
    exact (hle.trans hlt).trans_lt hN
  obtain ⟨hTight, hfdd⟩ :=
    tendstoInDistribution_continuousMap_iff_isTightMeasureSet_and_forall_finset.mp hconv
  have hne (n : ℕ) : γ.map (X n) ≠ γ.map Z := by
    intro heq
    have heval := congrArg (fun ν : Measure C(unitInterval, ℝ) ↦
      (ν.map (fun f : C(unitInterval, ℝ) ↦ f 0)) {(0 : ℝ)}) heq
    rw [Measure.map_map (ContinuousMap.measurable_eval 0) (hX_meas n),
      Measure.map_map (ContinuousMap.measurable_eval 0) hZ_meas] at heval
    have hX0 : ((fun f : C(unitInterval, ℝ) ↦ f 0) ∘ X n) = fun _ : ℝ ↦ 1 / (n + 1 : ℝ) := by
      ext ω; simp [X]
    have hZ0 : ((fun f : C(unitInterval, ℝ) ↦ f 0) ∘ Z) = fun _ : ℝ ↦ (0 : ℝ) := by ext ω; simp [Z]
    rw [hX0, hZ0, Measure.map_const, Measure.map_const, measure_univ, one_smul, one_smul,
      Measure.dirac_apply_of_mem (Set.mem_singleton 0),
      Measure.dirac_apply' _ (measurableSet_singleton 0),
      Set.indicator_of_notMem (Set.mem_singleton_iff.not.mpr (by positivity))] at heval
    exact zero_ne_one heval
  exact ⟨X, Z, hne, hTight, hfdd, hconv⟩

end ProkhorovBillingsleyDist

end MeasureTheory
