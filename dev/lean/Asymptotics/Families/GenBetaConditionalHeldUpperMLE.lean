module

public import Asymptotics.Families.GenBetaConditionalHeldUpperConfine
public import Asymptotics.Families.GenBetaConditionalHeldLowerMLE

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalHeldUpperMLE
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalHeldUpperConfine
open GenBetaConditionalHeldLower (meanLL meanH meanLL_eq meanH_eq meanLL_continuous meanH_continuous compact_excludes_positive shift_dominated)
open GenBetaConditionalPowerMLE (domain held_eq)
open GenBetaConditionalHeldLowerMLE (physical_fit_of)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Strict violations of the two deterministic regular fit conditions
are measurable even when the parameter set is uncountable. -/
def bad (p : V) (r δ c : ℝ) (n : ℕ) : Set (Fin n→ℝ) :=
  {d | (∃ q∈positiveDomain, q 2=p 2 ∧ r≤dist q p ∧ meanLL d p-meanLL d q<δ) ∨
    (∃ q∈Metric.closedBall p r, c<‖meanH d q+op (information p)‖)}

theorem bad_open (p : V) (r δ c : ℝ) (n : ℕ) : IsOpen (bad p r δ c n) := by
  have heq : bad p r δ c n =
    (⋃ q ∈ {q : V | q∈positiveDomain ∧ q 2=p 2 ∧ r≤dist q p}, {d : Fin n→ℝ | meanLL d p-meanLL d q<δ}) ∪
      (⋃ q ∈ Metric.closedBall p r, {d : Fin n→ℝ | c<‖meanH d q+op (information p)‖}) := by
    ext d
    simp only [bad,mem_setOf_eq,mem_union,mem_iUnion,exists_prop]
    constructor
    · rintro (⟨q,hq,h2,hr,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,⟨hq,h2,hr⟩,h⟩
      · exact Or.inr ⟨q,hq,h⟩
    · rintro (⟨q,⟨hq,h2,hr⟩,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,hq,h2,hr,h⟩
      · exact Or.inr ⟨q,hq,h⟩
  rw [heq]
  apply IsOpen.union
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt ((meanLL_continuous p).sub (meanLL_continuous q)) continuous_const
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt continuous_const ((meanH_continuous q).add continuous_const).norm

/-- Ordinary GenBetaPowerLocal confinement and uniform Hessian control jointly,
on a fixed ball within the positive parameter domain. -/
theorem iid_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1) (s : IIDSample P (law p))
    {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
      Tendsto (fun n ↦ P {w | (fun i : Fin n ↦ s.obs i w)∈bad p r δ c n}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hrh,hH⟩ := (GenBetaPowerLocal.localLikelihood hp).uniform_hessian_near_truth s
    (op (information p)) (GenBetaPowerLocal.mean_hessian hp) hc
  obtain ⟨K,hK,hKD,hpK,d,hd,hE⟩ := confines_held_upper hp ha s
  let A := K∩{q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh := h.2
    change r≤dist p p at hh
    rw [dist_self] at hh
    exact hr.not_ge hh
  obtain ⟨d',hd',hE'⟩ := compact_excludes_positive hp s hK hKD hpK hA inter_subset_left hpA
  obtain ⟨G,hG,hGap⟩ := hE.union hE'
  let δ := min d d'
  refine ⟨r,hr,(fun q hq ↦ ((GenBetaPowerLocal.localLikelihood hp).ball_subset (Metric.closedBall_subset_closedBall hrh hq)).1),
    δ,lt_min hd hd',?_⟩
  have HT := hG.add hH
  rw [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds HT (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  rcases hw with ⟨q,hq,hq2,hrq,hlt⟩|⟨q,hq,hlt⟩
  · left
    intro hgood
    have hmem : q∈{q | q∈positiveDomain ∧ q 2=p 2 ∧ q∉K}∪A := by
      by_cases hqK : q∈K
      · exact Or.inr ⟨hqK,hrq⟩
      · exact Or.inl ⟨hq,hq2,hqK⟩
    have H := hGap n w hgood q hmem
    rw [meanLL_eq,meanLL_eq] at hlt
    exact hlt.not_ge H.le
  · right
    refine ⟨q,hq,?_⟩
    rw [meanH_eq] at hlt
    exact hlt.le


/-- Whole-domain confinement and curvature hold after deleting the
minimum and shifting. The ordinary iid proof is transferred through
the subunit density domination, not by pretending the residuals iid. -/
theorem residual_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (s : IIDSample P (physicalLaw 0 p)) {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      (fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w))∈bad p r δ c n}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (physicalLaw 0 p) := physicalLaw_probability hp.1 0
  let ss := logSample p s
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := iid_good hp ha ss hc
  refine ⟨r,hr,hrD,δ,hδ,?_⟩
  let A (n : ℕ) := (fun d : Fin n→ℝ ↦ fun i ↦ log (d i)) ⁻¹' bad p r δ c n
  have hA (n : ℕ) : MeasurableSet (A n) :=
    (bad_open p r δ c n).measurableSet.preimage (Measurable.of_eval fun i ↦ measurable_log.comp (measurable_pi_apply i))
  have hT : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ physicalLaw 0 p)) (A n)) atTop (𝓝 0) := by
    apply hgood.congr'
    filter_upwards with n
    rw [← SupportDeletedDomination.data_law s n,Measure.map_apply_of_aemeasurable (SupportDeletedDomination.data_aemeasurable s n) (hA n)]
    congr 1
    ext w
    change (fun i : Fin n ↦ ss.obs i w)∈bad p r δ c n ↔ (fun i : Fin n ↦ s.obs i w)∈A n
    simp only [A,mem_preimage]
    simp_rw [show ∀ i : ℕ,ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
  exact SupportDeletedDomination.transfer_events ((GenBetaEdge.edge hp.1).1) (shift_dominated hp.1 ha) s A hT


/-- Upper-shape-held GenBeta: the genuine global
conditional nuisance MLE on the full positive held/free slice,
after deletion of the unique minimum. No compact cap is imposed
on the candidate and no iid assumption is made on the residual sample. -/
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he2 : (2:Fin 3)∉range e) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨r,hr,hrS,δ,hδ,hgood⟩ := residual_good hp ha s
    (half_pos (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).positive)
  exact physical_fit_of hp ha e s positiveDomain hr hrS hrS hδ
    (fun n ↦ bad p r δ ((Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2) n)
    (fun n d hd ↦ ⟨fun u hu hr' ↦ le_of_not_gt fun h ↦ hd (Or.inl ⟨_,hu,held_eq p e (n+1) u he2,hr',h⟩),
      fun q hq ↦ le_of_not_gt fun h ↦ hd (Or.inr ⟨q,hq,h⟩)⟩) hgood

end Asymptotics.GenBetaConditionalHeldUpperMLE
