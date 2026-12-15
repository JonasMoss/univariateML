module

public import Asymptotics.Families.GEVPositiveLimit
public import Asymptotics.Endpoint.GEVSelection

set_option linter.style.header false

/-!
# Exact fits for the Fréchet and GEV extended likelihoods

Select a product maximum on a compact piece through the true parameter.
Its extended log likelihood dominates truth even when other trials have
zero density. A simultaneous exterior gap makes this a global fit with
probability tending to one.

## Deviations

The chosen compact piece may depend on the fixed truth. This establishes
existence of a measurable fitting sequence in the pointwise sense, with
vanishing failure probability. It does not establish uniqueness.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Frechet

open Endpoint

private theorem log_sum_mono {n : ℕ} {d : Fin n → ℝ} {p q : GEV.Param}
    (hq : q ∈ GEV.fitDomain)
    (h : GEV.fitLikelihood d p ≤ GEV.fitLikelihood d q) :
    ∑ i, GEV.logDensity (d i) p ≤ ∑ i, GEV.logDensity (d i) q := by
  by_cases hpos : ∀ i, 0 < GEV.density (d i) p
  · have hp' : 0 < GEV.fitLikelihood d p := Finset.prod_pos fun i _ ↦ hpos i
    have hq' := hp'.trans_le h
    have hpos' (i : Fin n) : 0 < GEV.density (d i) q := by
      refine lt_of_le_of_ne (GEV.density_nonnegative_on_domain hq) ?_
      intro he
      exact hq'.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)
    have hl := Real.strictMonoOn_log.monotoneOn hp' hq' h
    unfold GEV.fitLikelihood at hl
    rw [Real.log_prod (fun i _ ↦ (hpos i).ne'), Real.log_prod (fun i _ ↦ (hpos' i).ne')] at hl
    simpa only [coe_sum_ereal, GEV.logDensity, ite_eq_left (hpos _), ite_eq_left (hpos' _)] using
      EReal.coe_le_coe_iff.mpr hl
  · obtain ⟨i, hi⟩ := not_forall.mp hpos
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ i)]
    rw [GEV.logDensity, ite_eq_right hi, EReal.bot_add]
    exact bot_le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ} {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "V" => EuclideanSpace ℝ (Fin 3)

/-- A compact product selector pulled back through a continuous parameter map. -/
private theorem compact_log_rule {K : Set F} (hK : IsCompact K) (hne : K.Nonempty)
    {g : F → GEV.Param} (hc : ContinuousOn g K) (hg : MapsTo g K GEV.fitDomain) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → F, Measurable a ∧ ∀ d, a d ∈ K ∧
      IsMaxOn (fun z ↦ ∑ i, GEV.logDensity (d i) (g z)) K (a d) := by
  let u : (Fin n → ℝ) × F → (Fin n → ℝ) × GEV.Param := fun w ↦ (w.1, g w.2)
  have hu : ContinuousOn u (univ ×ˢ K) :=
    continuous_fst.continuousOn.prodMk (hc.comp continuous_snd.continuousOn (fun _ h ↦ h.2))
  obtain ⟨a, ha, hm⟩ := exists_measurable_extended_argmax hK hne
    («F» := fun d : Fin n → ℝ ↦ fun z ↦ (GEV.fitLikelihood d (g z) : EReal))
    ((GEV.product_usc (K := GEV.fitDomain) Subset.rfl).comp hu
      (fun _ h ↦ ⟨mem_univ _, hg h.2⟩))
  exact ⟨a, ha, fun d ↦ ⟨(hm d).1, fun _ hz ↦
    log_sum_mono (hg (hm d).1) (EReal.coe_le_coe_iff.mp ((hm d).2 hz))⟩⟩

variable [IsProbabilityMeasure P]

/-- A locally closed GEV chart and a simultaneous exterior gap suffice for
exact fits, including on an affine slice through a boundary truth. -/
theorem gev_chart_fit_exists {D : Set V} (hD : IsLocallyClosed D) {p : V} (hp : p ∈ D)
    (s : IIDSample P ν) {L : ℝ → V → EReal} {g : V → GEV.Param}
    (hc : ContinuousOn g D) (hg : MapsTo g D GEV.fitDomain) {d : ℝ → ℝ} (hd : Measurable d)
    (hl : ∀ x, ∀ q ∈ D, L x q = GEV.logDensity (d x) (g q))
    {T : ℝ → ℝ} (ht : ∀ᵐ w ∂P, ∀ i, L (s.obs i w) p = (T (s.obs i w) : EReal))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (extendedMeanGap s T L)
      (D ∩ {q | ε ≤ dist q p}) δ)
    (A : F →L[ℝ] V) (ha : Isometry A) (t : F) :
    ∃ m, ExtendedMaximizes s (fun x z ↦ L x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' D) m := by
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A ha p t
  have hft : f t = p := by simp [f, Held.chart]
  have htd : t ∈ f ⁻¹' D := by change f t ∈ D; rwa [hft]
  obtain ⟨U, Z, hU, hZ, he⟩ := hD.preimage hf.continuous
  obtain ⟨r, hr, hrU⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds
    (show t ∈ U from (show t ∈ U ∩ Z by rwa [← he]).1))
  let K := Z ∩ Metric.closedBall t (r/2)
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left hZ
  have htk : t ∈ K := ⟨(show t ∈ U ∩ Z by rwa [← he]).2, Metric.mem_closedBall_self (by positivity)⟩
  have hs : K ⊆ f ⁻¹' D := fun z hz ↦ he.symm ▸
    (show z ∈ U ∩ Z from ⟨hrU (Metric.closedBall_subset_ball (half_lt_self hr) hz.2), hz.1⟩)
  choose a ha' hm using compact_log_rule hK ⟨t, htk⟩
    (hc.comp hf.continuous.continuousOn (show MapsTo f K D from hs)) (hg.comp hs)
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let data := fun n w (i : Fin n) ↦ d (obs i w)
  let m : EstimatorSequence Ω F := ⟨fun n w ↦ a n (data n w), fun n ↦
    (ha' n).comp (Measurable.of_eval fun i : Fin n ↦
      hd.comp (s.law i).aemeasurable.measurable_mk)⟩
  obtain ⟨δ, hδ, G, hG, h⟩ := hgap (r/2) (half_pos hr)
  refine ⟨m, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono_ae
  have ho : ∀ᵐ w ∂P, ∀ i, s.obs i w = obs i w :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [ho, ht] with w hw hwT
  intro hbad hwG
  have hmk : m.estimate n w ∈ K := (hm n (data n w)).1
  have heq (z : F) (hz : z ∈ K) :
      (∑ i ∈ Finset.range n, L (s.obs i w) (f z)) =
        ∑ i, GEV.logDensity (data n w i) ((g ∘ f) z) := by
    rw [← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [hl _ _ (hs hz), hw]; rfl
  have hmax : IsMaxOn (fun z ↦ ∑ i ∈ Finset.range n, L (s.obs i w) (f z)) K (m.estimate n w) := by
    intro z hz
    simp only [mem_ofPred_eq]
    rw [heq z hz, heq _ hmk]
    exact (hm n (data n w)).2 hz
  apply hbad
  refine ⟨hs hmk, ?_⟩
  intro z hz
  by_cases hk : z ∈ K
  · exact hmax hk
  have hrz : r/2 ≤ dist (f z) p := by
    rw [← hft, hf.dist_eq]
    exact le_of_not_ge fun hle ↦
      hk ⟨(show z ∈ U ∩ Z by rwa [← he]).2, Metric.mem_closedBall.mpr hle⟩
  simp only [mem_ofPred_eq]
  apply le_trans _ (hmax htk)
  change (∑ i ∈ Finset.range n, L (s.obs i w) (f z)) ≤ ∑ i ∈ Finset.range n, L (s.obs i w) (f t)
  rw [hft]
  simp only [hwT, ← coe_sum_ereal]
  by_contra! hgt
  exact (hδ.trans (h n w hwG (f z) ⟨hz, hrz⟩)).not_ge
    (extendedMeanGap_le_of_competitive s hn le_rfl (by simpa using hgt.le))

theorem vectorDomain_locallyClosed : IsLocallyClosed vectorDomain :=
  (isClosed_le continuous_const
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0)).isLocallyClosed.inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).isLocallyClosed

/-- Includes the shape-one bound and every affine isometric restriction. -/
theorem slice_fit_exists {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A) (t : F) :
    ∃ m, ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m := by
  have hc : ContinuousOn (fun q ↦ toGEV (physicalV q)) vectorDomain := by
    intro q hq
    have h0 : q 0 ≠ 0 := (zero_lt_one.trans_le hq.1).ne'
    unfold toGEV physicalV
    dsimp only
    apply ContinuousAt.continuousWithinAt
    fun_prop
  refine gev_chart_fit_exists vectorDomain_locallyClosed hp s hc
    (fun q hq ↦ toGEV_mem_full (physicalV_mem.mpr hq)) measurable_neg
    (fun x q hq ↦ extended_logDensity_eq_gev (physicalV_mem.mpr hq) x) ?_
    (fun _ hr ↦ vector_full_domain_excludes hp s hr) A ha t
  filter_upwards [all_above_truth_ae p s] with w hw
  exact fun i ↦ truthLog_eq (physicalV_mem.mpr hp) (hw i)

/-- Competitors can have any fitted GEV shape, including zero and negative values. -/
theorem gev_slice_fit_exists {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A) (t : F) :
    ∃ m, ExtendedMaximizes s (fun x z ↦ gevVectorLog x (Held.chart A (gevReport p) t z))
      (Held.chart A (gevReport p) t ⁻¹' gevVectorDomain) m := by
  refine gev_chart_fit_exists (GEV.domain_locallyClosed.preimage continuous_physicalV)
    (gevReport_mem hp) s continuous_physicalV.continuousOn (fun _ h ↦ h) measurable_neg
    (fun _ _ _ ↦ rfl) ?_ (fun _ hr ↦ gev_vector_full_excludes hp s hr) A ha t
  filter_upwards [all_above_truth_ae p s] with w hw
  intro i
  change gevVectorLog (s.obs i w) (gevReport p) = _
  rw [gevVectorLog_report hp]
  exact truthLog_eq (physicalV_mem.mpr hp) (hw i)

private theorem identity_chart (p : V) :
    Held.chart (ContinuousLinearMap.id ℝ V) p p = id := by
  funext z
  simp [Held.chart]

theorem fit_exists {p : V} (hp : p ∈ vectorDomain) (s : IIDSample P (law (physicalV p))) :
    ∃ m, ExtendedMaximizes s VLogE vectorDomain m := by
  simpa only [identity_chart, id_eq, preimage_id] using
    slice_fit_exists hp s (ContinuousLinearMap.id ℝ V) isometry_id p

theorem gev_fit_exists {p : V} (hp : p ∈ vectorDomain) (s : IIDSample P (law (physicalV p))) :
    ∃ m, ExtendedMaximizes s gevVectorLog gevVectorDomain m := by
  simpa only [identity_chart, id_eq, preimage_id] using
    gev_slice_fit_exists hp s (ContinuousLinearMap.id ℝ V) isometry_id (gevReport p)

end Asymptotics.Frechet

end
