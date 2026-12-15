module

public import Asymptotics.Local.StrictConcavity
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-!
# Global fits on a convex restriction through a boundary truth

Select a maximizer on a fixed compact neighborhood in the restriction.
A simultaneous likelihood gap localizes all competitors that match
truth. Local strict concavity then gives uniqueness. Measurability only
requires measurable sections in the data and continuity in the parameter.

## Deviations

The ambient likelihood extends smoothly across the boundary. Attainment
and uniqueness hold with probability tending to one at a fixed truth.
The parameter set must be convex and closed near truth. The exterior
gap is an input on the restricted set only.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.LocalLikelihood

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X] {P : Measure Ω} {ν : Measure X}
  {d : ℕ}
variable {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {L : X → EuclideanSpace ℝ (Fin d) → ℝ}
  {g : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d)}
  {H : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
  {J : Matrix (Fin d) (Fin d) ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- View each sample log likelihood as a random continuous function on
the compact comparison set. This accommodates a purely measurable data space. -/
theorem compact_rule (s : IIDSample P ν) {K : Set V} (hk : IsCompact K) (hne : K.Nonempty)
    (hc : ∀ x, ContinuousOn (L x) K) (hl : ∀ q ∈ K, Measurable (fun x ↦ L x q)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P, m.estimate n ω ∈ K ∧
      IsMaxOn (sampleLogLikelihood s L n ω) K (m.estimate n ω) := by
  let : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let : Nonempty K := hne.to_subtype
  let v (x : X) : C(K, ℝ) := ⟨fun t : K ↦ L x t, (hc x).domRestrict⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr fun q ↦ hl _ q.prop
  obtain ⟨a,ha,hmax⟩ := exists_measurable_extended_argmax
    (F := fun f : C(K, ℝ) ↦ fun q : K ↦ (f q : EReal)) isCompact_univ univ_nonempty
    ((continuous_coe_real_ereal.comp (show Continuous (fun p : C(K, ℝ) × K ↦ p.1 p.2)
      from continuous_eval)).upperSemicontinuous.upperSemicontinuousOn _)
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let F (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n, v (obs i ω)
  have hm (n : ℕ) : Measurable (F n) :=
    Finset.measurable_fun_sum _ (fun i _ ↦ hv.comp (ho i))
  refine ⟨⟨fun n ω ↦ (a (F n ω)).val,
    fun n ↦ measurable_subtype_coe.comp (ha.comp (hm n))⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hw
  have heval (q : K) : F n ω q = sampleLogLikelihood s L n ω q.val := by
    simp only [F, ContinuousMap.sum_apply, sampleLogLikelihood, hw]
    rfl
  refine ⟨(a (F n ω)).prop, fun q hq ↦ ?_⟩
  have h : F n ω ⟨q,hq⟩ ≤ F n ω (a (F n ω)) :=
    EReal.coe_le_coe_iff.mp ((hmax (F n ω)).2 (mem_univ (⟨q,hq⟩ : K)))
  rw [heval,heval] at h
  exact h

private theorem beats_truth (s : IIDSample P ν) {n : ℕ} {ω : Ω} {q t : V}
    (h : sampleLogLikelihood s L n ω t ≤ sampleLogLikelihood s L n ω q) :
    meanGap s L t n ω q ≤ 0 := by
  unfold meanGap empiricalMean
  rw [smul_eq_mul, smul_eq_mul]
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left h (by positivity))

/-- A simultaneous exterior likelihood gap forces consistency of every exact fit. -/
theorem bound_consistent (s : IIDSample P ν) {D : Set V} {t : V} (ht : t ∈ D)
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s L t) (D \ Metric.ball t ε) δ)
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s L D m) :
    Consistent P m.estimate t := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,h⟩ := hgap ε hε
  unfold MaximizesInProbability at hm
  have hev := hG.add hm
  rw [zero_add] at hev
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hev
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦
      le_trans (measure_mono ?_) (measure_union_le _ _))
  intro ω hw
  by_cases hg : ω ∈ G n
  · right
    intro hmax
    have hx := h n ω hg _ ⟨hmax.1, fun hin ↦ (Metric.mem_ball.mp hin).not_ge hw⟩
    exact (hδ.trans hx).not_ge (beats_truth s (hmax.2 ht))
  · exact Or.inl hg

/-- A compact local selector attains the restricted global maximum with high
probability. All exact fits are consistent and the global maximizer is unique
with high probability, even if truth lies on the boundary of the restriction. -/
theorem bound_attainment [IsProbabilityMeasure ν] [IsProbabilityMeasure P]
    (h : LocalLikelihood (ν := ν) p L g H) (hJ : J.PosDef)
    (hm : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (s : IIDSample P ν) {D : Set V} (hd : Convex ℝ D) (ht : p.truth ∈ D)
    (hc : ∃ r > (0 : ℝ), IsClosed (D ∩ Metric.closedBall p.truth r))
    (hl : ∀ q ∈ p.domain, Measurable (fun x ↦ L x q))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s L p.truth)
      (D \ Metric.ball p.truth ε) δ) :
    (∃ m, MaximizesInProbability s L D m) ∧
    (∀ m, MaximizesInProbability s L D m → Consistent P m.estimate p.truth) ∧
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D q})
      atTop (𝓝 0) := by
  obtain ⟨r,hr,_,A,hA,_,hstrict⟩ := h.strictConcave_event hJ hm s
  obtain ⟨R,hR,hclosed⟩ := hc
  let ρ := min R (min h.radius (r / 2))
  have hρ : 0 < ρ := lt_min hR (lt_min h.radius_pos (by positivity))
  let K := D ∩ Metric.closedBall p.truth ρ
  have hK : IsCompact K := by
    have he : K = (D ∩ Metric.closedBall p.truth R) ∩ Metric.closedBall p.truth ρ := by
      rw [inter_assoc, inter_eq_self_of_subset_right
        (Metric.closedBall_subset_closedBall (min_le_left _ _ : ρ ≤ R))]
    rw [he]
    exact (isCompact_closedBall _ _).inter_left hclosed
  have hKD : K ⊆ D := inter_subset_left
  have hsub : K ⊆ Metric.closedBall p.truth h.radius := inter_subset_right.trans
    (Metric.closedBall_subset_closedBall ((min_le_right _ _).trans (min_le_left _ _)))
  have hsub' : K ⊆ Metric.ball p.truth r := inter_subset_right.trans
    (Metric.closedBall_subset_ball (show ρ < r from
      ((min_le_right _ _).trans (min_le_right _ _)).trans_lt (half_lt_self hr)))
  have htK : p.truth ∈ K := ⟨ht,Metric.mem_closedBall_self hρ.le⟩
  obtain ⟨m,hfit⟩ := compact_rule (L := L) s hK ⟨_,htK⟩
    (fun x q hq ↦ (h.deriv_log x q (hsub hq)).continuousAt.continuousWithinAt)
    (fun q hq ↦ hl q (h.ball_subset (hsub hq)))
  obtain ⟨δ,hδ,G,hG,hcomp⟩ := hgap ρ hρ
  have hloc (n : ℕ) (ω : Ω) (hw : ω ∈ G n) (q : V) (hq : q ∈ D)
      (he : sampleLogLikelihood s L n ω p.truth ≤ sampleLogLikelihood s L n ω q) : q ∈ K := by
    refine ⟨hq,Metric.ball_subset_closedBall ?_⟩
    by_contra hh
    exact (hδ.trans (hcomp n ω hw q ⟨hq,hh⟩)).not_ge (beats_truth s he)
  have hpromote (n : ℕ) (ω : Ω) (hg : ω ∈ G n)
      (hw : m.estimate n ω ∈ K ∧ IsMaxOn (sampleLogLikelihood s L n ω) K (m.estimate n ω)) :
      m.estimate n ω ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D (m.estimate n ω) := by
    refine ⟨hKD hw.1,fun q hq ↦ ?_⟩
    rcases le_total (sampleLogLikelihood s L n ω p.truth)
      (sampleLogLikelihood s L n ω q) with hh | hh
    · exact hw.2 (hloc n ω hg q hq hh)
    · exact le_trans hh (hw.2 htK)
  have hmax : MaximizesInProbability s L D m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono_ae ?_)
    filter_upwards [hfit n] with ω hw
    exact fun hb hg ↦ hb (hpromote n ω hg hw)
  refine ⟨⟨m,hmax⟩,bound_consistent s ht hgap,?_⟩
  have hev := hA.add hG
  rw [zero_add] at hev
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hev
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦
      le_trans (measure_mono_ae ?_) (measure_union_le _ _))
  filter_upwards [hfit n] with ω hw
  intro hb
  by_contra hout
  obtain ⟨h1,h2⟩ := not_or.mp hout
  have ha : ω ∈ A n := not_not.mp h1
  have hg : ω ∈ G n := not_not.mp h2
  have hsc := (hstrict n ω ha).subset hsub' (hd.inter (convex_closedBall _ _))
  apply hb
  refine ⟨m.estimate n ω, hpromote n ω hg hw, fun q hq ↦ ?_⟩
  exact hsc.eq_of_isMaxOn (hq.2.of_subset hKD) hw.2 (hloc n ω hg q hq.1 (hq.2 ht)) hw.1

end Asymptotics.LocalLikelihood
end
