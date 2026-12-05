module

public import Asymptotics.Families.SupportConditionalLog
import Mathlib.MeasureTheory.Constructions.Pi
import all UnivariateML.Family.Endpoint
import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SupportDeletedDomination

/-- The unnormalised shifted tail of a decreasing positive-gap density
is dominated by the original law. -/
theorem shift_le {f : ℝ→ℝ} (hf : Measurable f) (hmono : AntitoneOn f (Ioi 0))
    {ν : Measure ℝ} (hν : ν=volume.withDensity (fun x ↦ ENNReal.ofReal (f x)))
    {m : ℝ} (hm : 0≤m) :
    ((ν.restrict (Ioi m)).map (fun x ↦ x-m))≤ν := by
  apply Measure.le_iff.mpr
  intro A hA
  have hme : Measurable (fun x : ℝ ↦ x-m) := measurable_id.sub_const _
  rw [Measure.map_apply hme hA,
    Measure.restrict_apply (hme hA),hν,
    withDensity_apply _ (hA.preimage hme |>.inter measurableSet_Ioi),
    withDensity_apply _ hA]
  let B := (fun x : ℝ ↦ x-m) ⁻¹' A ∩ Ioi m
  have hB : MeasurableSet B := (hA.preimage hme).inter measurableSet_Ioi
  rw [← lintegral_indicator hB,← lintegral_indicator hA]
  have htrans := (measurePreserving_add_right (volume : Measure ℝ) m).lintegral_comp_emb
    ((MeasurableEquiv.addRight m).measurableEmbedding)
    (B.indicator (fun x ↦ ENNReal.ofReal (f x)))
  change (∫⁻ x : ℝ, B.indicator (fun y ↦ ENNReal.ofReal (f y)) (x+m))=
    ∫⁻ x : ℝ, B.indicator (fun y ↦ ENNReal.ofReal (f y)) x at htrans
  rw [← htrans]
  apply lintegral_mono
  intro x
  dsimp only
  by_cases hx : x+m∈B
  · have ha : x∈A := by
      have hh := hx.1
      change x+m-m∈A at hh
      simpa using hh
    have hp : 0<x := by have hh := hx.2; change m<x+m at hh; linarith
    rw [indicator_of_mem hx,indicator_of_mem ha]
    exact ENNReal.ofReal_le_ofReal (hmono hp (by change 0<x+m; linarith) (by linarith))
  · rw [indicator_of_notMem hx]
    exact bot_le

theorem pi_mono_fin {μ ν : Measure ℝ} [IsFiniteMeasure μ] [IsFiniteMeasure ν]
    (h : μ≤ν) (n : ℕ) :
    (Measure.pi (fun _ : Fin n ↦ μ))≤Measure.pi (fun _ : Fin n ↦ ν) := by
  induction n with
  | zero =>
    have H : (Measure.pi (fun _ : Fin 0 ↦ μ))=(Measure.pi (fun _ : Fin 0 ↦ ν)) := by
      apply Measure.pi_eq
      intro s hs
      simp
    rw [H]
  | succ n ih =>
    let e := MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) 0
    have hμ := measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ μ) 0
    have hν := measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ν) 0
    have H := Measure.prod_mono h ih
    rw [← hμ.map_eq,← hν.map_eq] at H
    apply Measure.le_iff.mpr
    intro A ha
    have Hb := Measure.le_iff.mp H (e.symm ⁻¹' A) (e.symm.measurable ha)
    rw [Measure.map_apply e.measurable (e.symm.measurable ha),
      Measure.map_apply e.measurable (e.symm.measurable ha)] at Hb
    simpa [e,← preimage_comp] using Hb

/-- Conditional residual vector, for a specified deleted index. -/
def residual {n : ℕ} (j : Fin (n+1)) (d : Fin (n+1)→ℝ) : Fin n→ℝ :=
  fun i ↦ d (j.succAbove i)-d j

theorem residual_measurable {n : ℕ} (j : Fin (n+1)) : Measurable (residual j) := by
  apply Measurable.of_eval
  intro i
  exact (measurable_pi_apply _).sub (measurable_pi_apply _)

/-- Truncated comparison of the deleted-minimum experiment with an
ordinary independent sample of size one less. No conditioning on
a probability-zero event is needed. -/
theorem comparison {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hshift : ∀ m≥0,((ν.restrict (Ioi m)).map (fun x ↦ x-m))≤ν)
    (n : ℕ) (b : ℝ) (A : Set (Fin n→ℝ)) :
    (Measure.pi (fun _ : Fin (n+1) ↦ ν))
      {d | ∃ j : Fin (n+1),d j∈Ioc 0 b ∧
        (∀ i : Fin n,d j<d (j.succAbove i)) ∧ residual j d∈A}
    ≤ (n+1:ℕ) * ν (Ioc 0 b) * (Measure.pi (fun _ : Fin n ↦ ν)) A := by
  let Q := Measure.pi (fun _ : Fin n ↦ ν)
  let A' := toMeasurable Q A
  have hA' : MeasurableSet A' := measurableSet_toMeasurable _ _
  let B (j : Fin (n+1)) : Set (Fin (n+1)→ℝ) :=
    {d | d j∈Ioc 0 b ∧ (∀ i : Fin n,d j<d (j.succAbove i)) ∧ residual j d∈A'}
  have hB (j : Fin (n+1)) : (Measure.pi (fun _ : Fin (n+1) ↦ ν)) (B j)≤ν (Ioc 0 b)*Q A := by
    let e := MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j
    have hE := measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ν) j
    let C : Set (ℝ×(Fin n→ℝ)) := {z | z.1∈Ioc 0 b ∧
      (∀ i : Fin n,z.1<z.2 i) ∧ (fun i ↦ z.2 i-z.1)∈A'}
    have hC : MeasurableSet C := by
      change MeasurableSet (Prod.fst ⁻¹' Ioc 0 b ∩ ({z : ℝ×(Fin n→ℝ) | ∀ i : Fin n,z.1<z.2 i} ∩ (fun z : ℝ×(Fin n→ℝ) ↦ fun i ↦ z.2 i-z.1) ⁻¹' A'))
      apply MeasurableSet.inter (measurable_fst measurableSet_Ioc)
      apply MeasurableSet.inter
      · rw [show {z : ℝ×(Fin n→ℝ) | ∀ i : Fin n,z.1<z.2 i}=(⋂ i : Fin n,{z : ℝ×(Fin n→ℝ) | z.1<z.2 i}) by ext z; simp]
        exact MeasurableSet.iInter (fun i ↦ measurableSet_lt measurable_fst ((measurable_pi_apply i).comp measurable_snd))
      · exact hA'.preimage (Measurable.of_eval fun i ↦ ((measurable_pi_apply i).comp measurable_snd).sub measurable_fst)
    have heq : B j=e ⁻¹' C := rfl
    rw [heq,← Measure.map_apply e.measurable hC,hE.map_eq,Measure.prod_apply hC]
    have hsection (m : ℝ) : Q (Prod.mk m ⁻¹' C)≤ (Ioc 0 b).indicator (fun _ ↦ Q A) m := by
      by_cases hm : m∈Ioc 0 b
      · rw [indicator_of_mem hm]
        let R := Measure.pi (fun _ : Fin n ↦ ν.restrict (Ioi m))
        let S := Measure.pi (fun _ : Fin n ↦ (ν.restrict (Ioi m)).map (fun x ↦ x-m))
        let T (d : Fin n→ℝ) : Fin n→ℝ := fun i ↦ d i-m
        have hT : Measurable T := Measurable.of_eval fun i ↦ (measurable_pi_apply i).sub_const _
        have hR : Q.restrict (univ.pi (fun _ : Fin n ↦ Ioi m))=R := Measure.restrict_pi_pi _ _
        have hS : R.map T=S := Measure.pi_map_pi (fun _ ↦ (measurable_id.sub_const _).aemeasurable)
        have hsec : Prod.mk m ⁻¹' C=T ⁻¹' A' ∩ univ.pi (fun _ : Fin n ↦ Ioi m) := by
          ext d
          change (m∈Ioc 0 b ∧ (∀ i,m<d i) ∧ T d∈A') ↔ d∈T ⁻¹' A' ∩ univ.pi (fun _ : Fin n ↦ Ioi m)
          simp [hm,Set.mem_pi,and_comm]
        rw [hsec,← Measure.restrict_apply (hT hA'),hR,← Measure.map_apply hT hA',hS]
        have hle : S≤Q := pi_mono_fin (hshift m hm.1.le) n
        exact (Measure.le_iff.mp hle A' hA').trans_eq (measure_toMeasurable _)
      · rw [indicator_of_notMem hm]
        have he : Prod.mk m ⁻¹' C=∅ := by
          ext d
          constructor
          · intro h
            exact False.elim (hm h.1)
          · simp
        rw [he,measure_empty]
    apply (lintegral_mono hsection).trans
    rw [lintegral_indicator measurableSet_Ioc,lintegral_const,Measure.restrict_apply_univ,mul_comm]
  have hsub : {d | ∃ j : Fin (n+1),d j∈Ioc 0 b ∧
        (∀ i : Fin n,d j<d (j.succAbove i)) ∧ residual j d∈A}⊆⋃ j,B j := by
    rintro d ⟨j,hj,hstrict,hA⟩
    exact mem_iUnion.mpr ⟨j,hj,hstrict,subset_toMeasurable Q A hA⟩
  apply (measure_mono hsub).trans ((measure_iUnion_le B).trans ?_)
  calc
    _ ≤ ∑' _ : Fin (n+1),ν (Ioc 0 b)*Q A := ENNReal.tsum_le_tsum hB
    _ = _ := by rw [tsum_fintype]; simp [mul_assoc,Q]



variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem data_law (s : IIDSample P ν) (n : ℕ) :
    P.map (fun w (i : Fin n) ↦ s.obs i w) = Measure.pi (fun _ : Fin n ↦ ν) := by
  have hi := s.independent.precomp (show Function.Injective (Fin.val : Fin n → ℕ) from Fin.val_injective)
  rw [hi.map_fun_eq_pi_map (fun i : Fin n ↦ (s.law i.val).aemeasurable)]
  exact congrArg Measure.pi (funext fun i ↦ (s.law i).map_eq)

theorem data_aemeasurable (s : IIDSample P ν) (n : ℕ) :
    AEMeasurable (fun w (i : Fin n) ↦ s.obs i w) P :=
  AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable

/-- Events of vanishing iid probability still have vanishing probability
in the deleted and shifted experiment. The comparison is one-sided:
it does not claim asymptotic equivalence of the full experiments. -/
theorem transfer_events {c α : ℝ} (he : Edge.EdgeLaw ν c α)
    (hshift : ∀ m≥0,((ν.restrict (Ioi m)).map (fun x ↦ x-m))≤ν)
    (s : IIDSample P ν) (A : (n : ℕ)→Set (Fin n→ℝ))
    (hA : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ ν)) (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      residual j (fun i : Fin (n+1) ↦ s.obs i w)∈A n}) atTop (𝓝 0) := by
  let r := Edge.scale c α
  let := Threshold.weibullExtremeLaw_probability (α:=α) he.coefficient_pos
  have H := (SupportEdge.minimum_limit he s).continuous_comp
    (continuous_const.mul continuous_id : Continuous (fun x : ℝ ↦ c^α⁻¹*x))
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨M,hM,hTail⟩ := boundedInProbability_of_limit H (η/2) hhalf
  let L := M+1
  have hL : 0<L := by dsimp [L]; linarith
  have hTail' : ∀ᶠ n : ℕ in atTop,
      P {w | L<r (n+1)*Threshold.sampleMin s (n+1) w}<η/2 := by
    apply (((tendsto_add_atTop_nat 1).eventually hTail)).mono
    intro n hn
    apply (measure_mono ?_).trans_lt hn
    intro w hw
    change L<r (n+1)*Threshold.sampleMin s (n+1) w at hw
    dsimp [r,Edge.scale] at hw
    rw [Real.mul_rpow he.coefficient_pos.le (Nat.cast_nonneg _),mul_assoc] at hw
    change M<‖c^α⁻¹*(((n+1:ℕ):ℝ)^α⁻¹*Threshold.sampleMin s (n+1) w)‖
    rw [Real.norm_eq_abs]
    exact (show M<c^α⁻¹*(((n+1:ℕ):ℝ)^α⁻¹*Threshold.sampleMin s (n+1) w) by dsimp [L] at hw; linarith).trans_le (le_abs_self _)
  have hMass := (tendsto_add_atTop_nat 1).eventually ((Edge.scaled_tail he L hL).eventually (Iio_mem_nhds (show L^α<L^α+1 by linarith)))
  let C := ENNReal.ofReal (L^α+1)
  have hprod : Tendsto (fun n ↦ C*(Measure.pi (fun _ : Fin n ↦ ν)) (A n)) atTop (𝓝 0) := by
    simpa using ENNReal.Tendsto.const_mul hA (Or.inr ENNReal.ofReal_ne_top)
  filter_upwards [hTail',hMass,hprod.eventually (Iio_mem_nhds hhalf)] with n ht hm hpr
  let b := L/r (n+1)
  let B := {d : Fin (n+1)→ℝ | ∃ j : Fin (n+1),d j∈Ioc 0 b ∧
    (∀ i : Fin n,d j<d (j.succAbove i)) ∧ residual j d∈A n}
  let D := fun w (i : Fin (n+1)) ↦ s.obs i w
  have hr : 0<r (n+1) := Edge.scale_pos he (Nat.succ_pos _)
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  have hsub : {w | ∃ j : Fin (n+1),(∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      residual j (fun i : Fin (n+1) ↦ s.obs i w)∈A n} ≤ᵐ[P]
      {w | L<r (n+1)*Threshold.sampleMin s (n+1) w}∪D⁻¹' B := by
    filter_upwards [hpos] with w hw
    rintro ⟨j,hj,hR⟩
    by_cases h : L<r (n+1)*Threshold.sampleMin s (n+1) w
    · exact Or.inl h
    right
    have hmin : s.obs j w=Threshold.sampleMin s (n+1) w := by
      rw [Threshold.sampleMin_eq_fin s (Nat.succ_pos _) w]
      have H := UnivariateML.Endpoint.min_spec (Nat.succ_pos n) (D w)
      obtain ⟨i,hi⟩ := H.2
      apply le_antisymm _ (H.1 j)
      rw [← hi]
      by_cases hij : i=j
      · simp [hij]
      · obtain ⟨k,rfl⟩ := Fin.exists_succAbove_eq hij
        exact (hj k).le
    exact ⟨j,⟨hw j, (le_div_iff₀ hr).mpr (by change s.obs j w*r (n+1)≤L; rw [hmin]; linarith)⟩,hj,hR⟩
  have hB := (Measure.le_map_apply (data_aemeasurable s (n+1)) B)
  rw [data_law] at hB
  have hBound := hB.trans (comparison hshift n b (A n))
  have hC : (n+1:ℕ)*ν (Ioc 0 b)≤C := by
    apply (ENNReal.toReal_le_toReal (by finiteness) ENNReal.ofReal_ne_top).mp
    rw [ENNReal.toReal_mul,ENNReal.toReal_natCast,ENNReal.toReal_ofReal (by positivity)]
    have hh := ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono (Ioc_subset_Iic_self : Ioc 0 b⊆Iic b) (μ:=ν))
    exact (mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg _)).trans (by simpa [b,Measure.real] using hm.le)
  have hcomp := hBound.trans (mul_le_mul_left hC _)
  have hsum : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact ((measure_mono_ae hsub).trans ((measure_union_le _ _).trans (add_le_add le_rfl hcomp))).trans_lt
    (hsum ▸ ENNReal.add_lt_add ht hpr)

end Asymptotics.SupportDeletedDomination
