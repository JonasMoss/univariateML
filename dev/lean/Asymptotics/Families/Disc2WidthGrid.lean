module

public import Asymptotics.Families.Twopiece2PoissonWindows
public import Asymptotics.Families.PowerLayerExperiment
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.Tactic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2WidthGrid

/-- Pointwise convergence of normalized cell probabilities on a countable
discrete space implies weak convergence. Useful for converting the
existing exact finite-grid count limit into a path approximation. -/
theorem discrete_limit {T : Type*} [TopologicalSpace T] [DiscreteTopology T]
    [MeasurableSpace T] [BorelSpace T] [Countable T]
    (μ : ℕ→ProbabilityMeasure T) (ν : ProbabilityMeasure T)
    (h : ∀ x : T,Tendsto (fun n ↦ (μ n : Measure T) {x}) atTop (𝓝 ((ν : Measure T) {x}))) :
    Tendsto μ atTop (𝓝 ν) := by
  classical
  apply tendsto_of_forall_isOpen_le_liminf'
  intro G _
  have he : (ν : Measure T) G=∑' x : G,(ν : Measure T) {x.1} := by
    symm
    simpa using (tsum_measure_preimage_singleton (μ:=(ν : Measure T)) (f:=id)
      (to_countable G) (fun _ _ ↦ MeasurableSet.of_discrete))
  rw [he,ENNReal.tsum_eq_iSup_sum]
  apply iSup_le
  intro I
  let S : Finset T := I.image Subtype.val
  have hS : (S:Set T)⊆G := by
    intro x hx
    obtain ⟨y,_,rfl⟩ := Finset.mem_image.mp hx
    exact y.property
  have hm (ρ : Measure T) : ρ S=∑ i∈I,ρ {i.1} := by
    have H := sum_measure_preimage_singleton (μ:=ρ) (f:=id) S (fun _ _ ↦ MeasurableSet.of_discrete)
    simp only [preimage_id_eq] at H
    change (∑ x∈S,ρ {x})=ρ S at H
    rw [← H,Finset.sum_image (fun x _ y _ h ↦ Subtype.ext h)]
  have H : Tendsto (fun n ↦ (μ n : Measure T) S) atTop (𝓝 ((ν : Measure T) S)) := by
    simp_rw [hm]
    exact tendsto_finsetSum _ (fun i _ ↦ h i.1)
  rw [← hm]
  rw [← H.liminf_eq]
  exact liminf_le_liminf (Eventually.of_forall fun n ↦ measure_mono hS)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Classical in
noncomputable def sampleCounts {a : ℝ} (s : IIDSample P (expMeasure a)) {r : ℕ}
    (t : Fin (r+1)→ℝ≥0) (n : ℕ) (ω : Ω) (j : Fin r) : ℕ :=
  ((Finset.range n).filter (fun i ↦ s.obs i ω∈Ioc ((t j.castSucc:ℝ)/(a*n))
    ((t j.succ:ℝ)/(a*n)))).card

noncomputable def poissonCounts {r : ℕ} (t : Fin (r+1)→ℝ≥0) (ω : ℕ→ℝ) (j : Fin r) : ℕ :=
  stdPoissonProcess (t j.succ) ω-stdPoissonProcess (t j.castSucc) ω

theorem sampleCounts_aemeasurable {a : ℝ} (s : IIDSample P (expMeasure a)) {r : ℕ}
    (t : Fin (r+1)→ℝ≥0) (n : ℕ) : AEMeasurable (sampleCounts s t n) P := by
  classical
  apply aemeasurable_pi_iff.mpr
  intro j
  change AEMeasurable (fun ω ↦ ((Finset.range n).filter (fun i ↦ s.obs i ω∈Ioc
    ((t j.castSucc:ℝ)/(a*n)) ((t j.succ:ℝ)/(a*n)))).card) P
  simp_rw [Finset.card_filter]
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact (show Measurable (fun x : ℝ ↦ if x∈Ioc ((t j.castSucc:ℝ)/(a*n)) ((t j.succ:ℝ)/(a*n)) then (1:ℕ) else 0) from
    Measurable.ite measurableSet_Ioc measurable_const measurable_const).comp_aemeasurable (s.law i).aemeasurable

theorem poissonCounts_measurable {r : ℕ} (t : Fin (r+1)→ℝ≥0) :
    Measurable (poissonCounts t) := by
  apply measurable_pi_iff.mpr
  intro j
  exact (measurable_stdPoissonProcess (t j.succ)).sub (measurable_stdPoissonProcess (t j.castSucc))

/-- Entire vector of edge-bin counts, not merely separate marginal
count limits, converges to the canonical vector of independent Poisson
increments. -/
theorem grid_distribution {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {r : ℕ} (t : Fin (r+1)→ℝ≥0) (ht : Monotone t) :
    TendstoInDistribution (sampleCounts s t) atTop (poissonCounts t)
      (fun _ ↦ P) stdExpSpace := by
  let := isProbabilityMeasure_expMeasure ha
  refine ⟨sampleCounts_aemeasurable s t,(poissonCounts_measurable t).aemeasurable,?_⟩
  apply discrete_limit
  intro k
  have H := Twopiece2PoissonWindows.grid_counts (PowerLayerExperiment.exponential_edge ha) s t ht k
  have hsample (n : ℕ) : P.real {ω | ∀ j, sampleCounts s t n ω j=k j} =
      (P.map (sampleCounts s t n)).real {k} := by
    rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (sampleCounts_aemeasurable s t n)
      (measurableSet_singleton _)]
    congr 2
    ext ω
    simp [funext_iff]
  have hpoisson : stdExpSpace.real {ω | ∀ j,poissonCounts t ω j=k j} =
      (stdExpSpace.map (poissonCounts t)).real {k} := by
    rw [measureReal_def,measureReal_def,Measure.map_apply (poissonCounts_measurable t)
      (measurableSet_singleton _)]
    congr 2
    ext ω
    simp [funext_iff]
  change Tendsto (fun n ↦ P.real {ω | ∀ j,sampleCounts s t n ω j=k j}) atTop
    (𝓝 (stdExpSpace.real {ω | ∀ j,poissonCounts t ω j=k j})) at H
  simp_rw [hsample,hpoisson] at H
  have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp H
  simpa [Function.comp_def,measureReal_def,ENNReal.ofReal_toReal (measure_ne_top _ _)] using H'

#print axioms discrete_limit
#print axioms grid_distribution
end Asymptotics.Disc2WidthGrid
end
