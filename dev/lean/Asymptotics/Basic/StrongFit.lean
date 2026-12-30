module

public import Asymptotics.Basic.SigmaCompactSelection
public import Asymptotics.Basic.Empirical
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-!
# From strong likelihood exclusion to measurable global fits

For real observations and a locally closed parameter set the graph of
likelihood comparisons is sigma compact. Strict separation at each
fixed distance gives eventual attainment and measurable selection.

## Deviations

The log likelihood is finite and jointly continuous on the fitting
set. Moving support needs a separate argument.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open Asymptotics.SigmaCompactSelection

namespace Asymptotics.StrongFit

noncomputable section

variable {V : Type*} [NormedAddCommGroup V] [ProperSpace V] [MeasurableSpace V]
  [BorelSpace V] [SecondCountableTopology V]
  {p : V} {U S : Set V} {L : ℝ → V → ℝ} {n : ℕ}

structure Model (U S : Set V) (L : ℝ → V → ℝ) : Prop where
  opened : IsOpen U
  closed : IsClosed S
  joint : ContinuousOn (Function.uncurry L) (univ ×ˢ (U ∩ S))

variable (h : Model U S L)

def beats (n : ℕ) (L : ℝ → V → ℝ) (D T : Set V) : Set ((Fin n → ℝ) × V) :=
  {z | z.2 ∈ D ∧ ∀ a ∈ T, finLogLikelihood L z.1 a ≤ finLogLikelihood L z.1 z.2}

include h in
theorem joint (n : ℕ) :
    ContinuousOn (fun z : (Fin n → ℝ) × V ↦ finLogLikelihood L z.1 z.2)
      (univ ×ˢ (U ∩ S)) := by
  apply continuousOn_finsetSum
  intro i _
  exact h.joint.comp (f := fun z : (Fin n → ℝ) × V ↦ (z.1 i,z.2))
    (by fun_prop) fun _ hz ↦ ⟨trivial,hz.2⟩

include h in
theorem closed_comparison (n : ℕ) {T : Set V} (ht : T ⊆ U ∩ S) :
    IsSigmaCompact (beats n L (U ∩ S) T) := by
  let D := (univ : Set (Fin n → ℝ)) ×ˢ (U ∩ S)
  have hd : IsLocallyClosed D := by
    refine ⟨univ ×ˢ U,univ ×ˢ S,isOpen_univ.prod h.opened,isClosed_univ.prod h.closed,?_⟩
    ext x
    simp [D]
  let _ := hd.locallyCompactSpace
  let W := {z : D | ∀ a : T, finLogLikelihood L z.val.1 a.val ≤ finLogLikelihood L z.val.1 z.val.2}
  have hw : IsClosed W := by
    unfold W
    rw [ofPred_forall]
    apply isClosed_iInter
    intro a
    have hm : Continuous (fun z : D ↦ finLogLikelihood L z.val.1 a.val) :=
      (joint h n).comp_continuous (f := fun z : D ↦ (z.val.1,a.val)) (by fun_prop)
        (fun _ ↦ ⟨trivial,ht a.prop⟩)
    exact isClosed_le hm (joint h n).domRestrict
  have he := (isSigmaCompact_univ.of_isClosed_subset hw (subset_univ _)).image
    continuous_subtype_val
  convert he using 1
  ext z
  constructor
  · rintro ⟨hz,hc⟩
    exact ⟨⟨z,trivial,hz⟩,fun a ↦ hc _ a.prop,rfl⟩
  · rintro ⟨z,hz,rfl⟩
    exact ⟨z.prop.2,fun a ha ↦ hz ⟨a,ha⟩⟩

def Good (L : ℝ → V → ℝ) (D : Set V) (p : V) (ε : ℝ) (n : ℕ) := {x : Fin n → ℝ |
  ∀ q ∈ D, ε ≤ dist q p → finLogLikelihood L x q < finLogLikelihood L x p}

include h in
theorem good_measurable (hp : p ∈ U ∩ S) (ε : ℝ) (n : ℕ) :
    MeasurableSet (Good L (U ∩ S) p ε n) := by
  have hc : IsClosed {q : V | ε ≤ dist q p} :=
    isClosed_le continuous_const (continuous_id.dist continuous_const)
  obtain ⟨K,hk,he⟩ := closed_comparison h n (singleton_subset_iff.mpr hp)
  have hh : IsSigmaCompact (beats n L (U ∩ S) {p} ∩ (univ ×ˢ {q | ε ≤ dist q p})) := by
    refine ⟨_,fun i ↦ (hk i).inter_right (isClosed_univ.prod hc),?_⟩
    rw [← iUnion_inter,he]
  have hm := measurable_projection hh
  convert hm.compl using 1
  ext x
  simp only [Good,beats,mem_ofPred_eq,mem_compl_iff,mem_inter_iff,mem_prod,mem_univ,
    mem_singleton_iff,forall_eq,not_exists,not_and,not_le]
  grind

include h in
theorem pick (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧
      ∀ x, (∃ q ∈ U ∩ S, IsMaxOn (finLogLikelihood L x) (U ∩ S) q) →
      f x ∈ U ∩ S ∧ IsMaxOn (finLogLikelihood L x) (U ∩ S) (f x) := by
  obtain ⟨f,hf,hm⟩ := selector (closed_comparison h n (subset_refl _))
  refine ⟨f,hf,fun x hx ↦ ?_⟩
  obtain ⟨q,hq,hmax⟩ := hx
  have h := hm x ⟨q,hq,fun _ ha ↦ hmax ha⟩
  exact ⟨h.1,fun a ha ↦ h.2 a ha⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}

def Exclusion (s : IIDSample P ν) (L : ℝ → V → ℝ) (D : Set V) (p : V) : Prop :=
  ∀ ε > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ D, ε ≤ dist q p →
    sampleLogLikelihood s L n ω q < sampleLogLikelihood s L n ω p

def data (s : IIDSample P ν) (n : ℕ) (ω : Ω) : Fin n → ℝ := fun i ↦ s.obs i ω

omit [IsProbabilityMeasure P] in
theorem sample_eq (s : IIDSample P ν) (n : ℕ) (ω : Ω) :
    sampleLogLikelihood s L n ω = finLogLikelihood L (data s n ω) :=
  funext (sampleLogLikelihood_eq_fin s L n ω)

theorem eventual_good (s : IIDSample P ν) (ha : Exclusion s L (U ∩ S) p)
    {ε : ℝ} (he : 0 < ε) : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, data s n ω ∈ Good L (U ∩ S) p ε n := by
  filter_upwards [ha _ he] with ω hω
  filter_upwards [hω] with n hn
  rw [sample_eq] at hn
  exact hn

include h in
theorem exists_of_good (ht : p ∈ S)
    {x : Fin n → ℝ} {ε : ℝ} (he : 0 < ε) (hb : Metric.closedBall p ε ⊆ U)
    (hg : x ∈ Good L (U ∩ S) p ε n) :
    ∃ q ∈ U ∩ S, IsMaxOn (finLogLikelihood L x) (U ∩ S) q := by
  have hc : ContinuousOn (finLogLikelihood L x) (Metric.closedBall p ε ∩ S) :=
    (joint h n).comp (f := fun q ↦ (x,q)) (by fun_prop)
      (fun _ hq ↦ ⟨trivial,hb hq.1,hq.2⟩)
  have hpt : p ∈ Metric.closedBall p ε ∩ S := ⟨Metric.mem_closedBall_self he.le,ht⟩
  obtain ⟨q,hq,hm⟩ := ((isCompact_closedBall p ε).inter_right h.closed).exists_isMaxOn ⟨p,hpt⟩ hc
  refine ⟨q,⟨hb hq.1,hq.2⟩,fun v hv ↦ ?_⟩
  rcases le_total ε (dist v p) with h | h
  · exact (hg v hv h).le.trans (hm hpt)
  · exact hm ⟨Metric.mem_closedBall.mpr h,hv.2⟩

include h in
theorem good_failure (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) {ε : ℝ} (he : 0 < ε) :
    Tendsto (fun n ↦ P {ω | data s n ω ∉ Good L (U ∩ S) p ε n}) atTop (𝓝 0) := by
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hy : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
  let G (n : ℕ) := {ω | (fun i : Fin n ↦ Y i ω) ∈ Good L (U ∩ S) p ε n}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (show Measurable (fun ω (i : Fin n) ↦ Y i ω) from
      Measurable.of_eval (fun i ↦ (s.law i).aemeasurable.measurable_mk))
      (good_measurable h hp ε n)
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hy,eventual_good s ha he] with ω h h'
    filter_upwards [h'] with n hn
    change (fun i : Fin n ↦ Y i ω) ∈ Good L (U ∩ S) p ε n
    rwa [show (fun i : Fin n ↦ Y i ω) = data s n ω from funext fun i ↦ (h i).symm]
  refine (tendsto_measure_compl_of_ae_eventually hm hg).congr (fun n ↦ measure_congr ?_)
  filter_upwards [hy] with ω h
  change (fun i : Fin n ↦ Y i ω) ∉ Good L (U ∩ S) p ε n ↔ data s n ω ∉ Good L (U ∩ S) p ε n
  rw [show (fun i : Fin n ↦ Y i ω) = data s n ω from funext fun i ↦ (h i).symm]

include h in
theorem consistent (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L (U ∩ S) m) :
    Consistent P m.estimate p := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  unfold MaximizesInProbability at hm
  have hub := hm.add (good_failure h hp s ha hε)
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra h
  obtain ⟨⟨hmem,hmax⟩,hgood⟩ := (not_or.mp h).imp not_not.mp not_not.mp
  rw [sample_eq] at hmax
  exact (hgood _ hmem hbad).not_ge (hmax (show p ∈ U ∩ S from hp))

include h in
theorem eventual_fit (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ U ∩ S,
      IsMaxOn (sampleLogLikelihood s L n ω) (U ∩ S) q := by
  obtain ⟨ε,hε,hb⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (h.opened.mem_nhds hp.1)
  filter_upwards [eventual_good s ha hε] with ω hw
  filter_upwards [hw] with n hn
  rw [sample_eq]
  exact exists_of_good h hp.2 hε hb hn

theorem strong (s : IIDSample P ν) (ha : Exclusion s L (U ∩ S) p) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → V, (∀ᶠ n in atTop, q n ∈ U ∩ S ∧
      sampleLogLikelihood s L n ω p ≤ sampleLogLikelihood s L n ω (q n)) →
      Tendsto q atTop (𝓝 p) := by
  have hf (k : ℕ) :=
    ha _ (show (0 : ℝ) < 1 / ((k : ℝ)+1) by positivity)
  filter_upwards [ae_all_iff.mpr hf] with ω hω q hq
  refine Metric.tendsto_nhds.mpr fun ε hε ↦ ?_
  obtain ⟨k,hk⟩ := exists_nat_one_div_lt hε
  filter_upwards [hω k,hq] with n hn h
  exact (lt_of_not_ge fun hge ↦ (hn (q n) h.1 hge).not_ge h.2).trans hk

include h in
theorem selection (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) :
    ∃ m : EstimatorSequence Ω V,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ U ∩ S ∧
        IsMaxOn (sampleLogLikelihood s L n ω) (U ∩ S) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      MaximizesInProbability s L (U ∩ S) m ∧ Consistent P m.estimate p := by
  choose f hf hm using pick h
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hy : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
  let m : EstimatorSequence Ω V := ⟨fun n ω ↦ f n (fun i ↦ Y i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable.measurable_mk)⟩
  obtain ⟨ε,hε,hb⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (h.opened.mem_nhds hp.1)
  have he : ∀ᵐ ω ∂P, ∀ n, data s n ω ∈ Good L (U ∩ S) p ε n → m.estimate n ω ∈ U ∩ S ∧
      IsMaxOn (sampleLogLikelihood s L n ω) (U ∩ S) (m.estimate n ω) := by
    filter_upwards [hy] with ω hw n hn
    have hfit := hm n _ (exists_of_good h hp.2 hε hb hn)
    rw [sample_eq]
    have hm' : m.estimate n ω = f n (data s n ω) :=
      congrArg (f n) (funext fun i : Fin n ↦ (hw i).symm)
    rw [hm']
    exact hfit
  have hmax : MaximizesInProbability s L (U ∩ S) m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_failure h hp s ha hε) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono_ae ?_)
    filter_upwards [he] with ω h
    exact fun hbad hg ↦ hbad (h n hg)
  refine ⟨m,?_,?_,hmax,consistent h hp s ha _ hmax⟩
  · filter_upwards [he,eventual_good s ha hε] with ω h hg
    exact hg.mono fun n hn ↦ h n hn
  · filter_upwards [he,eventual_good s ha hε,strong s ha] with ω h hg hs
    apply hs
    filter_upwards [hg] with n hn
    exact ⟨(h n hn).1,(h n hn).2 (show p ∈ U ∩ S from hp)⟩

end
end Asymptotics.StrongFit
end
