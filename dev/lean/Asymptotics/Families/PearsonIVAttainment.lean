module

public import Asymptotics.Families.PearsonIVSmall
public import Asymptotics.Basic.SigmaCompactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV attainment and consistency for every fitted coordinate set

The full-measure exclusion theorem localizes all candidates beating the
truth inside a compact ball in the proper domain. Measurable projection
transfers this to a probability statement for arbitrary global fits.
Selection uses the graph of exact finite-sample maximizers and therefore
does not require the true parameter as an argument.

## Deviations

The restrictions are closed relative to the proper domain, include the
truth and obey the fitted power rule. Eventual attainment does not settle
a deterministic sample's comparison against each possible escape.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open Asymptotics.SigmaCompactSelection

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p : V} {S : Set V} {n : ℕ}

theorem joint_cont (n : ℕ) :
    ContinuousOn (fun z : (Fin n → ℝ) × V ↦ finLogLikelihood L z.1 z.2)
      (univ ×ˢ proper) := by
  let A := (univ : Set (Fin n → ℝ)) ×ˢ proper
  have hc (i : Fin 4) : ContinuousOn (fun z : (Fin n → ℝ) × V ↦ z.2 i) A :=
    ((EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous.comp continuous_snd).continuousOn
  have hZ := (log_cont (g := fun _ ↦ 0) continuousOn_const).comp
    (f := Prod.snd) (s := A) continuous_snd.continuousOn (fun _ h ↦ h.2)
  have ht (g : (Fin n → ℝ) × V → ℝ) (hg : ContinuousOn g A) :
      ContinuousOn (fun z ↦ UnivariateML.PearsonIV.tilt (z.2 2) (z.2 3)
        ((g z - z.2 0) / z.2 1)) A := by
    have hz := (hg.sub (hc 0)).div (hc 1) (fun _ h ↦ h.2.1.ne')
    have h := (continuousOn_const (c := (1 : ℝ))).add (hz.pow 2)
    exact ((h.log (fun z _ ↦ (show 0 < 1 + ((g z - z.2 0) / z.2 1)^2 by positivity).ne')).neg.mul
      (hc 2)).sub ((Real.continuous_arctan.comp_continuousOn hz).mul (hc 3))
  refine continuousOn_finsetSum _ fun i _ ↦ ?_
  have hu := ht (fun z ↦ z.1 i) ((continuous_apply i).comp continuous_fst).continuousOn
  refine ((hu.sub (ht (fun _ ↦ 0) continuousOn_const)).add hZ).congr ?_
  intro z _
  simp only [Pi.add_apply,Pi.sub_apply,Function.comp_apply,L,UnivariateML.PearsonIV.logDensity]
  ring

theorem fixed_cont (n : ℕ) (q : V) :
    Continuous (fun x : Fin n → ℝ ↦ finLogLikelihood L x q) :=
  continuous_finsetSum _ fun i _ ↦ (cont_L q).comp (continuous_apply i)

def beats (n : ℕ) (S T : Set V) : Set ((Fin n → ℝ) × V) :=
  {z | z.2 ∈ proper ∩ S ∧ ∀ a ∈ T, finLogLikelihood L z.1 a ≤ finLogLikelihood L z.1 z.2}

theorem closed_comparison (n : ℕ) (hS : IsClosed S) (T : Set V) :
    IsSigmaCompact (beats n S T) := by
  have hd := dominance (isOpen_univ.prod open_proper) (joint_cont n)
    (fun a : T ↦ fun z ↦ finLogLikelihood L z.1 a.val)
    (fun a ↦ ((fixed_cont n _).comp continuous_fst).continuousOn)
  obtain ⟨K,hk,hcov⟩ := hd
  refine ⟨fun i ↦ K i ∩ (univ ×ˢ S),fun i ↦ (hk i).inter_right (isClosed_univ.prod hS),?_⟩
  rw [← iUnion_inter,hcov]
  ext z
  simp [beats,and_assoc,and_comm]

def Good (S : Set V) (p : V) (ε : ℝ) (n : ℕ) := {x : Fin n → ℝ |
  ∀ q ∈ proper ∩ S, ε ≤ dist q p → finLogLikelihood L x q < finLogLikelihood L x p}

theorem good_measurable (hS : IsClosed S) (p : V) (ε : ℝ) (n : ℕ) :
    MeasurableSet (Good S p ε n) := by
  have hc : IsClosed {q : V | ε ≤ dist q p} :=
    isClosed_le continuous_const (continuous_id.dist continuous_const)
  have hm := measurable_projection (closed_comparison n (hS.inter hc) {p})
  convert hm.compl using 1
  ext x
  simp only [Good,beats,mem_ofPred_eq,mem_compl_iff,mem_inter_iff,
    mem_singleton_iff,forall_eq,not_exists,not_and,not_le]
  grind

theorem pick (hS : IsClosed S) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧
      ∀ x, (∃ q ∈ proper ∩ S, IsMaxOn (finLogLikelihood L x) (proper ∩ S) q) →
      f x ∈ proper ∩ S ∧ IsMaxOn (finLogLikelihood L x) (proper ∩ S) (f x) := by
  obtain ⟨f,hf,hm⟩ := selector (closed_comparison n hS (proper ∩ S))
  refine ⟨f,hf,fun x hx ↦ ?_⟩
  obtain ⟨q,hq,hmax⟩ := hx
  have h := hm x ⟨q,hq,fun _ ha ↦ hmax ha⟩
  exact ⟨h.1,fun a ha ↦ h.2 a ha⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def data (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) : Fin n → ℝ := fun i ↦ s.obs i ω

omit [IsProbabilityMeasure P] in
theorem sample_eq (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :
    sampleLogLikelihood s L n ω = finLogLikelihood L (data s n ω) :=
  funext (sampleLogLikelihood_eq_fin s L n ω)

theorem eventual_good (hp : p ∈ proper) (s : IIDSample P (law p)) (ha : allowed p (proper ∩ S))
    {ε : ℝ} (he : 0 < ε) : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, data s n ω ∈ Good S p ε n := by
  filter_upwards [exclude hp s inter_subset_left ha he] with ω hω
  filter_upwards [hω] with n hn
  rw [sample_eq] at hn
  exact hn

theorem exists_of_good (ht : p ∈ S) (hS : IsClosed S)
    {x : Fin n → ℝ} {ε : ℝ} (he : 0 < ε) (hb : Metric.closedBall p ε ⊆ proper)
    (hg : x ∈ Good S p ε n) :
    ∃ q ∈ proper ∩ S, IsMaxOn (finLogLikelihood L x) (proper ∩ S) q := by
  have hc : ContinuousOn (finLogLikelihood L x) (Metric.closedBall p ε ∩ S) :=
    continuousOn_finsetSum _ fun i _ ↦
      (log_cont (g := fun _ ↦ x i) continuousOn_const).mono (inter_subset_left.trans hb)
  have hpt : p ∈ Metric.closedBall p ε ∩ S := ⟨Metric.mem_closedBall_self he.le,ht⟩
  obtain ⟨q,hq,hm⟩ := ((isCompact_closedBall p ε).inter_right hS).exists_isMaxOn ⟨p,hpt⟩ hc
  refine ⟨q,⟨hb hq.1,hq.2⟩,fun v hv ↦ ?_⟩
  rcases le_total ε (dist v p) with h | h
  · exact (hg v hv h).le.trans (hm hpt)
  · exact hm ⟨Metric.mem_closedBall.mpr h,hv.2⟩

theorem good_failure (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ha : allowed p (proper ∩ S)) {ε : ℝ} (he : 0 < ε) :
    Tendsto (fun n ↦ P {ω | data s n ω ∉ Good S p ε n}) atTop (𝓝 0) := by
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hy : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
  let G (n : ℕ) := {ω | (fun i : Fin n ↦ Y i ω) ∈ Good S p ε n}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (show Measurable (fun ω (i : Fin n) ↦ Y i ω) from
      Measurable.of_eval (fun i ↦ (s.law i).aemeasurable.measurable_mk))
      (good_measurable hS p ε n)
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hy,eventual_good hp s ha he] with ω h h'
    filter_upwards [h'] with n hn
    change (fun i : Fin n ↦ Y i ω) ∈ Good S p ε n
    rwa [show (fun i : Fin n ↦ Y i ω) = data s n ω from funext fun i ↦ (h i).symm]
  refine (tendsto_measure_compl_of_ae_eventually hm hg).congr (fun n ↦ measure_congr ?_)
  filter_upwards [hy] with ω h
  change (fun i : Fin n ↦ Y i ω) ∉ Good S p ε n ↔ data s n ω ∉ Good S p ε n
  rw [show (fun i : Fin n ↦ Y i ω) = data s n ω from funext fun i ↦ (h i).symm]

theorem consistent (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L (proper ∩ S) m) :
    Consistent P m.estimate p := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  unfold MaximizesInProbability at hm
  have hub := hm.add (good_failure hp s hS ha hε)
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra h
  obtain ⟨⟨hmem,hmax⟩,hgood⟩ := (not_or.mp h).imp not_not.mp not_not.mp
  rw [sample_eq] at hmax
  exact (hgood _ hmem hbad).not_ge (hmax (show p ∈ proper ∩ S from ⟨hp,ht⟩))

theorem eventual_fit (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ proper ∩ S,
      IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ S) q := by
  obtain ⟨ε,hε,hb⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_proper.mem_nhds hp)
  filter_upwards [eventual_good hp s ha hε] with ω h
  filter_upwards [h] with n hn
  rw [sample_eq]
  exact exists_of_good ht hS hε hb hn

theorem strong (hp : p ∈ proper) (s : IIDSample P (law p)) (ha : allowed p (proper ∩ S)) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → V, (∀ᶠ n in atTop, q n ∈ proper ∩ S ∧
      sampleLogLikelihood s L n ω p ≤ sampleLogLikelihood s L n ω (q n)) →
      Tendsto q atTop (𝓝 p) := by
  have hf (k : ℕ) :=
    exclude hp s inter_subset_left ha (show (0 : ℝ) < 1 / ((k : ℝ)+1) by positivity)
  filter_upwards [ae_all_iff.mpr hf] with ω hω q hq
  refine Metric.tendsto_nhds.mpr fun ε hε ↦ ?_
  obtain ⟨k,hk⟩ := exists_nat_one_div_lt hε
  filter_upwards [hω k,hq] with n hn h
  exact (lt_of_not_ge fun hge ↦ (hn (q n) h.1 hge).not_ge h.2).trans hk

theorem selection (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) :
    ∃ m : EstimatorSequence Ω V,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ proper ∩ S ∧
        IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ S) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      MaximizesInProbability s L (proper ∩ S) m ∧ Consistent P m.estimate p := by
  choose f hf hm using pick hS
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hy : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
  let m : EstimatorSequence Ω V := ⟨fun n ω ↦ f n (fun i ↦ Y i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable.measurable_mk)⟩
  obtain ⟨ε,hε,hb⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_proper.mem_nhds hp)
  have he : ∀ᵐ ω ∂P, ∀ n, data s n ω ∈ Good S p ε n → m.estimate n ω ∈ proper ∩ S ∧
      IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ S) (m.estimate n ω) := by
    filter_upwards [hy] with ω h n hn
    have hfit := hm n _ (exists_of_good ht hS hε hb hn)
    rw [sample_eq]
    have hm' : m.estimate n ω = f n (data s n ω) :=
      congrArg (f n) (funext fun i : Fin n ↦ (h i).symm)
    rw [hm']
    exact hfit
  have hmax : MaximizesInProbability s L (proper ∩ S) m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_failure hp s hS ha hε) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono_ae ?_)
    filter_upwards [he] with ω h
    exact fun hbad hg ↦ hbad (h n hg)
  refine ⟨m,?_,?_,hmax,consistent hp s hS ht ha _ hmax⟩
  · filter_upwards [he,eventual_good hp s ha hε] with ω h hg
    exact hg.mono fun n hn ↦ h n hn
  · filter_upwards [he,eventual_good hp s ha hε,strong hp s ha] with ω h hg hs
    apply hs
    filter_upwards [hg] with n hn
    exact ⟨(h n hn).1,(h n hn).2 (show p ∈ proper ∩ S from ⟨hp,ht⟩)⟩

end
end Asymptotics.PearsonIV.Mixed
end
