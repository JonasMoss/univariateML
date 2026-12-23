module

public import Asymptotics.Families.FKMLFractionalSelection
public import Asymptotics.Families.FKMLFractionalAffinity
public import Asymptotics.Families.FKMLFractionalPath
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The regular chart and the FKML endpoint law

For two fractional shapes every sufficiently small open neighborhood
satisfies the analytic conditions of the endpoint theorem. A local
compact maximizer exists measurably and lies in the interior with
probability tending to one.

## Deviations
The compact neighborhood depends on the truth. Applying this to a
global maximizing sequence requires consistency. Only endpoint
coordinates are included in the limiting law.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.AffinityWindow Asymptotics.Endpoint

namespace Asymptotics.FKMLFractional

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem regular_neighborhood (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R > 0, ∀ S : Set Chart, IsOpen S → truth t r ∈ S → S ⊆ Metric.ball (truth t r) R →
      RegularChart t r S := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨c, hc, hdef⟩ := quadratic_deficit ⟨ht0, ht.2⟩ ⟨hr0, hr.2⟩
  obtain ⟨a, ha, hgood⟩ := Metric.mem_nhds_iff.mp ((good_near ht0 hr0).and hdef)
  obtain ⟨b, hb, γ, hγ, g, hg, hm, hi, hh⟩ := ratio_holder ht hr
  obtain ⟨d, hd, hp⟩ := path_pair ht hr
  refine ⟨min a (min b d), by positivity, ?_⟩
  intro S ho hmem hS
  have h₁ : S ⊆ Metric.ball (truth t r) a := hS.trans (Metric.ball_subset_ball (min_le_left _ _))
  have h₂ := hS.trans (Metric.ball_subset_ball (min_le_right _ _))
  have h₃ := h₂.trans (Metric.ball_subset_ball (min_le_left _ _))
  obtain ⟨hl, hu⟩ := hp S (h₂.trans (Metric.ball_subset_ball (min_le_right _ _)))
  refine ⟨ho, hmem, ?_, ⟨a, ha, h₁⟩, fun z _ ↦ rootRatio_measurable t r z, ?_,
    ⟨c, hc, ?_⟩, ⟨γ, hγ, g, hg, hm, hi, fun x q hq z hz ↦ hh x q (h₃ hq) z (h₃ hz)⟩, hl, hu⟩
  · intro z hz
    exact ⟨(hgood (h₁ hz)).1.1, (hgood (h₁ hz)).1.2.1⟩
  · intro z hz
    obtain ⟨hz1, hz2, hL⟩ := (hgood (h₁ hz)).1
    exact rootRatio_integrable ht0 hr0 hz1 hz2 hL
  · intro z hz
    exact le_sub_comm.mp (hgood (h₁ hz)).2

def EndpointLimit (t r : ℝ) (P : Measure Ω) [IsProbabilityMeasure P]
    (Q : ℕ → Ω → Chart) : Prop :=
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution (scaledReport t r Q) atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r))))

/-- No analytic conditions are imposed on the parameter set beyond
containing a neighborhood of truth. The maximum may be selected with ties. -/
theorem mle_of_consistency (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {K : Set Chart} (hK : K ∈ 𝓝 (truth t r))
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : Consistent P Q (truth t r))
    (hmax : ∀ᶠ i in highProbability P, IsMaxOn (likelihood s t r i.1 i.2) K (Q i.1 i.2)) :
    EndpointLimit t r P Q := by
  obtain ⟨R, hR, hreg⟩ := regular_neighborhood ht hr
  obtain ⟨a, ha, hsub⟩ := Metric.mem_nhds_iff.mp (inter_mem hK (Metric.ball_mem_nhds _ hR))
  have hs := hreg _ Metric.isOpen_ball (Metric.mem_ball_self ha) (hsub.trans inter_subset_right)
  apply mle_endpoints s ht hr hs Q hm
  filter_upwards [hmax, (highProbability_tendsto hc).eventually (Metric.ball_mem_nhds _ ha)]
    with i hi hq
  exact ⟨hq, hi.of_subset (hsub.trans inter_subset_left)⟩

private theorem localization (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    {S : Set Chart} (hS : RegularChart t r S) :
    ∃ K > 0, ∀ᶠ i in highProbability P, ∀ q ∈ S,
      likelihood s t r i.1 i.2 (truth t r) ≤ likelihood s t r i.1 i.2 q →
        ‖q - truth t r‖ < K * logWindow i.1 := by
  obtain ⟨R, hR, hb⟩ := hS.bounded
  obtain ⟨c, hc, ha⟩ := hS.affinity
  obtain ⟨γ, hγ, g, hg, hgm, hgi, hh⟩ := hS.holder
  obtain ⟨K, hK, hloc⟩ := cover_localize s hR hb hc hγ
    (ae_of_all _ (truth_pos ht hr)) (fun z _ x ↦ density_nonneg t r x z)
    hS.measurable hS.integrable ha hg hgm hgi (fun x _ ↦ hh x)
  have hout : ∀ᶠ i in highProbability P,
      i.2 ∉ Outside s (densityAt t r) (truth t r) S (K * logWindow i.1) i.1 := by
    simpa only [highProbability_iff, not_not, ofPred_mem_eq] using hloc
  refine ⟨K, hK, ?_⟩
  filter_upwards [hout] with i hi
  intro q hq h
  exact lt_of_not_ge fun h' ↦ hi ⟨q, hq, h', h.trans (le_add_of_nonneg_right zero_le_one)⟩

/-- Every sufficiently small compact neighborhood admits a measurable
maximizer for every sample size, and every such selection has the limit. -/
theorem local_mle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R > 0, ∀ K : Set Chart, IsCompact K → K ∈ 𝓝 (truth t r) →
      K ⊆ Metric.ball (truth t r) R →
      (∃ m : EstimatorSequence Ω Chart, ∀ n, ∀ᵐ w ∂P,
        m.estimate n w ∈ K ∧ IsMaxOn (likelihood s t r n w) K (m.estimate n w)) ∧
      ∀ m : EstimatorSequence Ω Chart, (∀ᶠ i in highProbability P,
        m.estimate i.1 i.2 ∈ K ∧ IsMaxOn (likelihood s t r i.1 i.2) K (m.estimate i.1 i.2)) →
        Consistent P m.estimate (truth t r) ∧ EndpointLimit t r P m.estimate := by
  obtain ⟨a, ha, hsel⟩ := compact_selection s ht hr
  obtain ⟨b, hb, hreg⟩ := regular_neighborhood ht hr
  refine ⟨min a b, lt_min ha hb, ?_⟩
  intro K hc hn hsub
  refine ⟨hsel K hc (nonempty_of_mem hn) (hsub.trans
    (Metric.ball_subset_ball (min_le_left a b))), ?_⟩
  intro m hm
  have hs := hreg (Metric.ball (truth t r) b) Metric.isOpen_ball (Metric.mem_ball_self hb)
    (Subset.refl _)
  obtain ⟨C, _, hloc⟩ := localization s (by linarith [ht.1] : 0 < t)
    (by linarith [hr.1] : 0 < r) hs
  have hlim : Tendsto (fun n ↦ C * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul C
  have hcon : Consistent P m.estimate (truth t r) := by
    unfold Consistent
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have hgood : ∀ᶠ i in highProbability P, ‖m.estimate i.1 i.2 - truth t r‖ < ε := by
      filter_upwards [hm, hloc, highProbability_atTop P (hlim.eventually (gt_mem_nhds hε))]
        with i hi hl he
      exact (hl _ (Metric.ball_subset_ball (min_le_right a b) (hsub hi.1))
        (hi.2 (mem_of_mem_nhds hn))).trans he
    simpa only [not_lt] using highProbability_iff.mp hgood
  exact ⟨hcon, mle_of_consistency s ht hr hn _ (fun n ↦
    (m.measurable_estimate n).aemeasurable) hcon (hm.mono fun _ h ↦ h.2)⟩

/-- A measurable local four-parameter MLE with the joint endpoint law,
assuming only iid sampling from the true fractional model. -/
theorem exists_local_mle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R > 0, ∃ m : EstimatorSequence Ω Chart,
      (∀ n, ∀ᵐ w ∂P, m.estimate n w ∈ Metric.closedBall (truth t r) R ∧
        IsMaxOn (likelihood s t r n w) (Metric.closedBall (truth t r) R) (m.estimate n w)) ∧
      Consistent P m.estimate (truth t r) ∧ EndpointLimit t r P m.estimate := by
  obtain ⟨R, hR, h⟩ := local_mle s ht hr
  obtain ⟨⟨m, hm⟩, hlim⟩ := h _ (isCompact_closedBall _ _) (Metric.closedBall_mem_nhds _
    (half_pos hR)) (Metric.closedBall_subset_ball (half_lt_self hR))
  exact ⟨_, half_pos hR, m, hm, hlim m (highProbability_of_ae (.of_forall hm))⟩

end Asymptotics.FKMLFractional
