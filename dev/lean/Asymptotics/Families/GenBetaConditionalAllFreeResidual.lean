module

public import Asymptotics.Families.GenBetaConditionalAllFreeConfine
public import Asymptotics.Families.GenBetaConditionalHeldLowerMLE
public import Asymptotics.Families.SupportDeletedDomination
public import Asymptotics.Families.BurrSeamConfine
public import Asymptotics.Families.ParetoClanConditionalConfine

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalAllFreeResidual
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance
open GenBetaConditionalHeldLowerBounds
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

open GenBetaConditionalHeldLower
def bad (p : V) (r δ c : ℝ) (n : ℕ) : Set (Fin n→ℝ) :=
  {d | (∃ q∈positiveDomain, q 2≤1 ∧ r≤dist q p ∧ meanLL d p-meanLL d q<δ) ∨
    (∃ q∈Metric.closedBall p r, c<‖meanH d q+op (information p)‖)}

theorem bad_open (p : V) (r δ c : ℝ) (n : ℕ) : IsOpen (bad p r δ c n) := by
  have heq : bad p r δ c n =
    (⋃ q ∈ {q : V | q∈positiveDomain ∧ q 2≤1 ∧ r≤dist q p}, {d : Fin n→ℝ | meanLL d p-meanLL d q<δ}) ∪
      (⋃ q ∈ Metric.closedBall p r, {d : Fin n→ℝ | c<‖meanH d q+op (information p)‖}) := by
    ext d
    simp only [bad,mem_setOf_eq,mem_union,mem_iUnion,exists_prop]
    constructor
    · rintro (⟨q,hq,h1,hr,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,⟨hq,h1,hr⟩,h⟩
      · exact Or.inr ⟨q,hq,h⟩
    · rintro (⟨q,⟨hq,h1,hr⟩,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,hq,h1,hr,h⟩
      · exact Or.inr ⟨q,hq,h⟩
  rw [heq]
  apply IsOpen.union
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt ((meanLL_continuous p).sub (meanLL_continuous q)) continuous_const
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt continuous_const ((meanH_continuous q).add continuous_const).norm

theorem iid_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1) (s : IIDSample P (law p))
    {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆{q | q∈positiveDomain ∧ q 2≤1} ∧ ∃ δ>0,
      Tendsto (fun n ↦ P {w | (fun i : Fin n ↦ s.obs i w)∈bad p r δ c n}) atTop (𝓝 0) := by
  obtain ⟨r0,hr0,hrh0,hH⟩ := (GenBetaPowerLocal.localLikelihood hp).uniform_hessian_near_truth s
    (op (information p)) (GenBetaPowerLocal.mean_hessian hp) hc
  let r := min r0 ((1-p 2)/2)
  have hr : 0<r := lt_min hr0 (half_pos (sub_pos.mpr ha))
  have hrr : r≤r0 := min_le_left _ _
  have hrh := hrr.trans hrh0
  have hrD (q : V) (hq : q∈Metric.closedBall p r) : q∈positiveDomain ∧ q 2≤1 := by
    refine ⟨((GenBetaPowerLocal.localLikelihood hp).ball_subset (Metric.closedBall_subset_closedBall hrh hq)).1,?_⟩
    have h := PiLp.norm_apply_le (q-p) (2:Fin 3)
    have h' := h.trans (show ‖q-p‖≤r by simpa only [Metric.mem_closedBall,dist_eq_norm] using hq)
    have hh : |q 2-p 2|≤r := by simpa [Real.norm_eq_abs] using h'
    have H : r≤(1-p 2)/2 := min_le_right _ _
    linarith [le_abs_self (q 2-p 2)]
  obtain ⟨K,hK,hKD,hpK,d0,hd0,hE⟩ := GenBetaConditionalAllFreeConfine.confines_non_superunit hp ha s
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
  let δ := min d0 d'
  refine ⟨r,hr,hrD,
    δ,lt_min hd0 hd',?_⟩
  have HT := hG.add hH
  rw [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds HT (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  rcases hw with ⟨q,hq,hq1,hrq,hlt⟩|⟨q,hq,hlt⟩
  · left
    intro hgood
    have hmem : q∈{q | q∈positiveDomain ∧ q 2≤1 ∧ q∉K}∪A := by
      by_cases hqK : q∈K
      · exact Or.inr ⟨hqK,hrq⟩
      · exact Or.inl ⟨hq,hq1,hqK⟩
    have H := hGap n w hgood q hmem
    rw [meanLL_eq,meanLL_eq] at hlt
    exact hlt.not_ge H.le
  · right
    refine ⟨q,Metric.closedBall_subset_closedBall hrr hq,?_⟩
    rw [meanH_eq] at hlt
    exact hlt.le


theorem residual_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (s : IIDSample P (physicalLaw 0 p)) {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆{q | q∈positiveDomain ∧ q 2≤1} ∧ ∃ δ>0,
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



end Asymptotics.GenBetaConditionalAllFreeResidual
