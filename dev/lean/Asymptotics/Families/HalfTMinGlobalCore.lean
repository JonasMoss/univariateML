module

public import Asymptotics.Families.HalfTMinSelectLocal
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Measurable half-t global choices and compact convergence

Use the closed chart (location, log scale, reciprocal degrees of freedom).
An infeasible trial has log likelihood minus infinity. Joint upper
semicontinuity at the moving support suffices for a data-only selector.
The likelihood with support restrictions suppressed is used only for
uniform comparison of feasible points on compact sets.

## Deviations

The selector is unconstrained on samples without an optimizer. Existence
and localization require additional arguments beyond the compact law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HalfTMin
open HalfTNormalInformation Face.StudentT Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem joint_log :
    ContinuousOn (fun z : ℝ × V ↦ logDensity z.1 z.2) (univ ×ˢ domain) := by
  let f := fun z : ℝ × V ↦ (WithLp.toLp 2 ![z.2 0 - z.1, z.2 1, z.2 2] : V)
  have hc : Continuous f := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact (show Continuous (fun z : ℝ × V ↦ z.2 0 - z.1) by fun_prop)
    · exact (show Continuous (fun z : ℝ × V ↦ z.2 1) by fun_prop)
    · exact (show Continuous (fun z : ℝ × V ↦ z.2 2) by fun_prop)
  have hh := (logDensity_continuousOn 0).comp hc.continuousOn
    (show MapsTo f (univ ×ˢ domain) domain from fun _ hz ↦ hz.2)
  apply hh.congr
  intro z _
  simp [f, logDensity]

private theorem closed_graph (n : ℕ) :
    IsClosed {z : (ℕ → ℝ) × V | z.2 ∈ feasible n z.1} := by
  have he : {z : (ℕ → ℝ) × V | z.2 ∈ feasible n z.1} =
      Prod.snd ⁻¹' domain ∩ ⋂ i : ℕ, ⋂ _ : i < n, {z : (ℕ → ℝ) × V | z.2 0 ≤ z.1 i} := by
    ext z
    simp [feasible]
  rw [he]
  exact (domain_closed.preimage continuous_snd).inter (isClosed_iInter fun i ↦
    isClosed_iInter fun _ ↦ isClosed_le (by fun_prop) (by fun_prop))

open Classical in
private noncomputable def extended (n : ℕ) (x : ℕ → ℝ) (p : V) : EReal :=
  if p ∈ feasible n x then (objective n x p : EReal) else ⊥

private theorem extended_usc (n : ℕ) {K : Set V} (hK : K ⊆ domain) :
    UpperSemicontinuousOn (Function.uncurry (extended n)) (univ ×ˢ K) := by
  have hc : ContinuousOn (fun z : (ℕ → ℝ) × V ↦ (objective n z.1 z.2 : EReal)) (univ ×ˢ K) := by
    apply continuous_coe_real_ereal.comp_continuousOn
    unfold objective
    apply continuousOn_finsetSum
    intro i _
    let g := fun z : (ℕ → ℝ) × V ↦ (z.1 i, z.2)
    exact joint_log.comp (show Continuous g by unfold g; fun_prop).continuousOn
      (fun _ hz ↦ ⟨mem_univ _, hK hz.2⟩)
  intro z hz b hb
  change extended n z.1 z.2 < b at hb
  by_cases h : z.2 ∈ feasible n z.1
  · rw [extended, ite_eq_left h] at hb
    filter_upwards [(hc z hz).tendsto.eventually (gt_mem_nhds hb)] with y hy
    change extended n y.1 y.2 < b
    unfold extended
    split
    · exact hy
    · exact bot_le.trans_lt hy
  · have he := (closed_graph n).isOpen_compl.mem_nhds
      (show z ∈ {v : (ℕ → ℝ) × V | v.2 ∈ feasible n v.1}ᶜ from h)
    filter_upwards [mem_nhdsWithin_of_mem_nhds he] with y hy
    change extended n y.1 y.2 < b
    rw [extended, ite_eq_right (show y.2 ∉ feasible n y.1 from hy)]
    exact bot_le.trans_lt hb

private theorem extended_win {n : ℕ} {x : ℕ → ℝ} {p : V} (hw : wins n x p) :
    IsMaxOn (extended n x) domain p := by
  refine isMaxOn_iff.mpr (fun q _ ↦ ?_)
  simp only [extended, hw.1, ite_true]
  split
  · rename_i h
    exact EReal.coe_le_coe_iff.mpr (hw.2 h)
  · exact bot_le

private theorem win_of_extended {n : ℕ} {x : ℕ → ℝ} {p q : V}
    (hq : q ∈ feasible n x) (h : IsMaxOn (extended n x) domain p) : wins n x p := by
  have hp : p ∈ feasible n x := by
    by_contra hn
    have hh := h hq.1
    simp [extended, hq, hn] at hh
  refine ⟨hp, isMaxOn_iff.mpr (fun u hu ↦ ?_)⟩
  have hh : extended n x u ≤ extended n x p := h hu.1
  simpa only [extended, hu, hp, ite_true, EReal.coe_le_coe_iff] using hh

/-- The rule at size n uses only the n supplied data. It selects a global
optimizer whenever one exists, even if there are several. -/
theorem data_rule (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x : ℕ → ℝ,
      (∃ p, wins n x p) → wins n x (a (fun i ↦ x i)) := by
  let := domain_closed.isLocallyClosed.locallyCompactSpace
  have hσ : IsSigmaCompact domain := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨f, hf, hsel⟩ := exists_measurable_argmax_when_attained (F := extended n)
    hσ ⟨0, truth_mem⟩ (fun _ h _ _ ↦ extended_usc n h)
  let pad (z : Fin n → ℝ) (i : ℕ) := if h : i < n then z ⟨i, h⟩ else 0
  have hm : Measurable pad := by
    apply Measurable.of_eval
    intro i
    by_cases hi : i < n
    · simp only [pad, dite_eq_left hi]
      exact measurable_pi_apply _
    · simp only [pad, dite_eq_right hi]
      exact measurable_const
  refine ⟨f ∘ pad, hf.comp hm, ?_⟩
  rintro x ⟨p, hp⟩
  let y := pad (fun i ↦ x i)
  have hy (i : ℕ) (hi : i < n) : y i = x i := by simp [y, pad, hi]
  have hs : feasible n y = feasible n x := by
    ext q
    exact and_congr_right fun _ ↦ forall_congr' fun i ↦ forall_congr' fun hi ↦ by
      rw [hy i hi]
  have ho : objective n y = objective n x := by
    funext q
    exact Finset.sum_congr rfl fun i hi ↦ by rw [hy i (Finset.mem_range.mp hi)]
  have hw (q : V) : wins n y q ↔ wins n x q := by rw [wins, hs, ho, wins]
  have hp' := (hw p).mpr hp
  exact (hw _).mp (win_of_extended hp'.1
    ((hsel y).2 ⟨p, hp'.1.1, extended_win hp'⟩))

omit [IsProbabilityMeasure P] in
/-- Global selection on the original sample space, allowing observations
to be measurable only almost everywhere. -/
theorem selection {D : Measure ℝ} (s : IIDSample P D) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P,
      (∃ p, wins n (fun i ↦ s.obs i ω) p) → wins n (fun i ↦ s.obs i ω) (m.estimate n ω) := by
  choose a ha hsel using data_rule
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  simpa only [hω] using hsel n (fun i ↦ s.obs i ω)

/-- Existence follows by maximizing over the compact part of the
feasible set containing every trial competitive with truth. -/
theorem attain_in_ball {n : ℕ} {x : ℕ → ℝ} (h0 : (0 : V) ∈ feasible n x)
    {R : ℝ} (hR : 0 ≤ R)
    (h : ∀ p ∈ feasible n x, objective n x 0 ≤ objective n x p → ‖p‖ ≤ R) :
    ∃ p, wins n x p := by
  have hc : IsClosed (feasible n x) :=
    (closed_graph n).preimage (show Continuous (fun p : V ↦ (x, p)) by fun_prop)
  let K := feasible n x ∩ Metric.closedBall (0 : V) R
  have hk : IsCompact K := (isCompact_closedBall (0 : V) R).of_isClosed_subset
    (hc.inter Metric.isClosed_closedBall) inter_subset_right
  have h0' : (0 : V) ∈ K := ⟨h0, Metric.mem_closedBall_self hR⟩
  have hf : ContinuousOn (objective n x) K := by
    apply continuousOn_finsetSum
    exact fun i _ ↦ (logDensity_continuousOn (x i)).mono (fun _ hz ↦ hz.1.1)
  obtain ⟨p, hp, hw⟩ := hk.exists_isMaxOn ⟨0, h0'⟩ hf
  refine ⟨p, hp.1, isMaxOn_iff.mpr (fun q hq ↦ ?_)⟩
  rcases le_total (objective n x 0) (objective n x q) with hq'|hq'
  · exact hw ⟨hq, by simpa only [Metric.mem_closedBall, dist_zero_right] using h q hq hq'⟩
  · exact hq'.trans (hw h0')

/-- The unrestricted continuous criterion obeys a uniform LLN for any
sampling law with finite second moment. Support is checked independently. -/
theorem compact_convergence {D : Measure ℝ} (s : IIDSample P D)
    (h2 : Integrable (fun x : ℝ ↦ x^2) D) {R ε : ℝ} (hR : 0 ≤ R) (hε : 0 < ε) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, p ∈ domain → ‖p‖ ≤ R →
        |(n : ℝ)⁻¹ * objective n (fun j ↦ s.obs j ω) p -
          (∫ x, logDensity x p ∂D)| < ε := by
  let : IsProbabilityMeasure D := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let K := domain ∩ Metric.closedBall (0 : V) R
  have hk : IsCompact K := (isCompact_closedBall (0 : V) R).of_isClosed_subset
    (domain_closed.inter Metric.isClosed_closedBall) inter_subset_right
  let : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let : Nonempty K := ⟨⟨0, truth_mem, Metric.mem_closedBall_self hR⟩⟩
  let v (x : ℝ) : C(K, ℝ) := ⟨fun p ↦ logDensity x p,
    (logDensity_continuousOn x).comp_continuous continuous_subtype_val (fun p ↦ p.2.1)⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr
    (fun _ ↦ logDensity_measurable.comp (measurable_id.prodMk measurable_const))
  obtain ⟨C, hC, hbound⟩ := compact_logDensity_envelope R hR
  have hi : Integrable v D := by
    apply (((integrable_const (1 : ℝ)).add h2).const_mul C).mono' hv.aestronglyMeasurable
    apply ae_of_all
    intro x
    change ‖v x‖ ≤ C * (1 + x^2)
    apply (ContinuousMap.norm_le _ (by positivity)).mpr
    exact fun p ↦ hbound x p p.2.1
      (by simpa only [Metric.mem_closedBall, dist_zero_right] using p.2.2)
  let W := ∫ x, v x ∂D
  have hm (n : ℕ) : AEMeasurable (empiricalMean s v n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have ht := tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
    (s.empiricalMean_tendsto_ae hv hi)
  refine ⟨fun n ↦ {ω | ‖empiricalMean s v n ω - W‖ < ε}, ?_, ?_⟩
  · simpa only [compl_ofPred, not_lt] using (tendstoInMeasure_iff_norm.mp ht) ε hε
  intro n ω hω p hp hpR
  let q : K := ⟨p, hp, by simpa only [Metric.mem_closedBall, dist_zero_right] using hpR⟩
  let L : C(K, ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ q
  have he : L (empiricalMean s v n ω - W) =
      (n : ℝ)⁻¹ * objective n (fun j ↦ s.obs j ω) p - (∫ x, logDensity x p ∂D) := by
    unfold W empiricalMean
    rw [map_sub, ← L.integral_comp_comm hi, map_smul, map_sum]
    rfl
  rw [← he, ← norm_eq_abs]
  exact (ContinuousMap.norm_coe_le_norm _ q).trans_lt hω

omit [IsProbabilityMeasure P] in
/-- The benchmark at truth is feasible for the entire sequence. -/
theorem support (s : IIDSample P Q) :
    ∀ᵐ ω ∂P, ∀ n, (0 : V) ∈ feasible n (fun j ↦ s.obs j ω) := by
  have hQ : ∀ᵐ x ∂Q, 0 < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  have hs : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p := fun x ↦ 0 < x) (by fun_prop)).mpr hQ
  filter_upwards [hs] with ω hω
  exact fun n ↦ ⟨truth_mem, fun i _ ↦ (hω i).le⟩

theorem minimum_near (s : IIDSample P Q) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun n ↦ P {ω | δ < |sampleMin s n ω|}) atTop (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  have ht := boundedInProbability_of_limit ((standard_joint s).continuous_comp continuous_fst)
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := ht η hη
  filter_upwards [hR, tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (R / δ))]
    with n hn h
  apply lt_of_le_of_lt _ hn
  apply measure_mono
  intro ω hω
  change R < ‖(n : ℝ) * sampleMin s n ω‖
  rw [norm_mul, Real.norm_of_nonneg (Nat.cast_nonneg _), norm_eq_abs]
  exact ((div_lt_iff₀ hδ).mp h).trans_le
    (mul_le_mul_of_nonneg_left (le_of_lt hω) (Nat.cast_nonneg _))

#print axioms data_rule
#print axioms attain_in_ball
#print axioms compact_convergence

end Asymptotics.HalfTMin
