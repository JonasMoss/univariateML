module

public import Asymptotics.Confine.Restriction

set_option linter.style.header false

/-!
# Attainment and consistency from separation outside balls

Joint upper semicontinuity of the total log likelihood near the truth
suffices for a compact measurable selector. The comparison with the truth promotes this selector to
a global maximizer with probability tending to one. The same comparison
localizes any estimator losing sublinear total log likelihood to the truth.

## Deviations

The selector may use the neighbourhood of the truth. This proves existence
at a fixed law, without a common selector for every law. The separation
assumption is simultaneous over the exterior of each fixed ball.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics.Excludes

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Θ]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} {s : IIDSample P ν}
  [MetricSpace Θ] {L : X → Θ → EReal} {p : Θ} {t : X → ℝ} {S : Set Θ}

/-- The slack can be any total error of order smaller than the sample size
in probability. The competitor only needs to compare to the truth. -/
theorem consistent_competitive
    (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal))
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t L) (S \ Metric.ball p r) δ)
    {m : EstimatorSequence Ω Θ} {slack : ℕ → Ω → ℝ}
    (hs : ∀ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | (n : ℝ) * δ < slack n ω}) atTop (𝓝 0))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ S ∧
      extendedTotal s L n ω p ≤ extendedTotal s L n ω (m.estimate n ω) + (slack n ω : EReal))})
      atTop (𝓝 0)) :
    TendstoInMeasure P m.estimate atTop (fun _ ↦ p) := by
  rw [tendstoInMeasure_iff_dist]
  intro r hr
  obtain ⟨δ, hd, he⟩ := hgap r hr
  obtain ⟨G, hG, h⟩ := he.benchmark hd.le ht
  have hlim := (hm.add hG).add (hs δ hd)
  simp only [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hbad
  have hw : m.estimate n ω ∈ S ∧ extendedTotal s L n ω p ≤
      extendedTotal s L n ω (m.estimate n ω) + (slack n ω : EReal) :=
    Classical.byContradiction fun hn ↦ hbad (Or.inl (Or.inl hn))
  have hwG : ω ∈ G n := Classical.byContradiction fun hn ↦ hbad (Or.inl (Or.inr hn))
  have hwδ : slack n ω ≤ (n : ℝ) * δ := le_of_not_gt fun hn ↦ hbad (Or.inr hn)
  exact (h n ω hwG _ ⟨hw.1, by rw [Metric.mem_ball]; exact not_lt_of_ge hω⟩).not_ge
    (hw.2.trans (add_le_add le_rfl (EReal.coe_le_coe_iff.mpr hwδ)))

/-- Specialization to the usual vanishing total error condition. -/
theorem consistent_near (hp : p ∈ S)
    (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal))
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t L) (S \ Metric.ball p r) δ)
    {m : EstimatorSequence Ω Θ} {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s L) S m slack) :
    TendstoInMeasure P m.estimate atTop (fun _ ↦ p) := by
  refine consistent_competitive ht hgap (slack := slack) ?_ ?_
  · rw [tendstoInMeasure_iff_dist] at hs
    intro δ hd
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hs δ hd)
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_ge_atTop (1 : ℕ)] with n hn
    apply measure_mono
    intro ω hω
    rw [mem_ofPred_eq, Real.dist_eq, sub_zero]
    exact (le_mul_of_one_le_left hd.le (by exact_mod_cast hn : (1:ℝ) ≤ n)).trans
      (le_trans (le_of_lt hω) (le_abs_self _))
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun _ ↦ measure_mono fun _ h hfit ↦ h ⟨hfit.1, hfit.2 p hp⟩

/-- A local upper semicontinuity condition suffices even for discontinuous
densities with a closed support. Only compact patches are tested. -/
theorem exists_exact_of_local_usc [TopologicalSpace X] [SecondCountableTopology X]
    [OpensMeasurableSpace X] [ProperSpace Θ] [BorelSpace Θ]
    (hp : p ∈ S) (hc : IsLocallyClosed S) (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal))
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t L) (S \ Metric.ball p r) δ)
    {R : Set Θ} (hR : R ∈ 𝓝 p)
    (husc : ∀ K ⊆ S ∩ R, IsCompact K → ∀ n, UpperSemicontinuousOn
      (fun z : (Fin n → X) × Θ ↦ ∑ i, L (z.1 i) z.2) (univ ×ˢ K)) :
    ∃ m, ExactMaximum P (extendedTotal s L) S m := by
  obtain ⟨U, Z, hU, hZ, hS⟩ := hc
  have hp' : p ∈ U ∩ Z := hS ▸ hp
  obtain ⟨r, hr, hrU⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (inter_mem (hU.mem_nhds hp'.1) hR)
  let K := Z ∩ Metric.closedBall p r
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left hZ
  have hpk : p ∈ K := ⟨hp'.2, Metric.mem_closedBall_self hr.le⟩
  have hk : K ⊆ S ∩ R := by
    rw [hS]
    exact fun _ hz ↦ ⟨⟨(hrU hz.2).1, hz.1⟩, (hrU hz.2).2⟩
  obtain ⟨δ, hd, h⟩ := hgap r hr
  have hu : S \ K ⊆ S \ Metric.ball p r := by
    rw [hS]
    exact fun _ hz ↦ ⟨hz.1, fun hb ↦ hz.2 ⟨hz.1.2, Metric.ball_subset_closedBall hb⟩⟩
  apply ((h.mono hu le_rfl).exteriorGap hd.le hpk ht).exists_exact s hd.le
    (hk.trans inter_subset_left) hK ⟨p, hpk⟩
  exact husc K hk hK

/-- The density can vanish. Outside the local patch, the likelihood need
not be continuous or have a representation in terms of the density. -/
theorem exists_exact_of_local_density [TopologicalSpace X] [SecondCountableTopology X]
    [OpensMeasurableSpace X] [ProperSpace Θ] [BorelSpace Θ]
    (hp : p ∈ S) (hc : IsLocallyClosed S) (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal))
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t L) (S \ Metric.ball p r) δ)
    {R : Set Θ} (hR : R ∈ 𝓝 p) {g : X × Θ → ℝ}
    (hg : ContinuousOn g (univ ×ˢ (S ∩ R)))
    (he : ∀ x, ∀ q ∈ S ∩ R, L x q = ENNReal.log (ENNReal.ofReal (g (x, q)))) :
    ∃ m, ExactMaximum P (extendedTotal s L) S m := by
  apply exists_exact_of_local_usc hp hc ht hgap hR
  intro K hk _ n
  let L' := fun x q ↦ ENNReal.log (ENNReal.ofReal (g (x, q)))
  have htotal (z : (Fin n → X) × Θ) (hz : z ∈ univ ×ˢ K) :
      ∑ i, L (z.1 i) z.2 = ∑ i, L' (z.1 i) z.2 :=
    Finset.sum_congr rfl fun _ _ ↦ he _ _ (hk hz.2)
  have hcont := usc_extended_total (L := L') (K := K)
    (hg.mono (fun _ hz ↦ ⟨hz.1, hk hz.2⟩)) (fun _ _ ↦ rfl) n
  intro z hz y hy
  filter_upwards [hcont z hz y (lt_of_eq_of_lt (htotal z hz).symm hy), self_mem_nhdsWithin]
      with w hw hwK
  exact (htotal w hwK).trans_lt hw

end Asymptotics.Excludes

namespace Asymptotics

/-- Taking the extended log of a product preserves upper semicontinuity of
nonnegative finite factors. This also handles closed support boundaries
where the density itself jumps. -/
theorem usc_extended_total_of_usc {X Θ : Type*} [TopologicalSpace X] [TopologicalSpace Θ]
    {K : Set Θ} {g : X × Θ → ℝ} {L : X → Θ → EReal}
    (hg : UpperSemicontinuousOn g (univ ×ˢ K)) (hn : ∀ x, ∀ q ∈ K, 0 ≤ g (x, q))
    (he : ∀ x, ∀ q ∈ K, L x q = ENNReal.log (ENNReal.ofReal (g (x, q)))) (n : ℕ) :
    UpperSemicontinuousOn
      (fun z : (Fin n → X) × Θ ↦ ∑ i, L (z.1 i) z.2) (univ ×ˢ K) := by
  let f (z : (Fin n → X) × Θ) (t : ℝ) := ∏ i, (g (z.1 i, z.2) + t)
  have htotal (z : (Fin n → X) × Θ) (hz : z ∈ univ ×ˢ K) :
      ∑ i, L (z.1 i) z.2 = ENNReal.log (ENNReal.ofReal (f z 0)) := by
    simp only [f, add_zero]
    suffices ∀ I : Finset (Fin n), ∑ i ∈ I, L (z.1 i) z.2 =
        ENNReal.log (ENNReal.ofReal (∏ i ∈ I, g (z.1 i, z.2))) from this _
    intro I
    induction I using Finset.induction_on with
    | empty => simp
    | @insert i I hi ih =>
      rw [Finset.sum_insert hi, Finset.prod_insert hi, ENNReal.ofReal_mul (hn _ _ hz.2),
        ENNReal.log_mul_add, ih, he _ _ hz.2]
  intro w hw b hb
  have hc : Continuous (f w) := by unfold f; fun_prop
  have hevent : ∀ᶠ t in 𝓝[>] (0 : ℝ), ENNReal.log (ENNReal.ofReal (f w t)) < b :=
    ((ENNReal.continuous_log.comp (ENNReal.continuous_ofReal.comp hc))
      |>.continuousWithinAt.tendsto.eventually
        (gt_mem_nhds (lt_of_eq_of_lt (htotal w hw).symm hb)))
  obtain ⟨t, ht, ht'⟩ := (hevent.and self_mem_nhdsWithin).exists
  have hu : ∀ᶠ v in 𝓝[univ ×ˢ K] w, ∀ i, g (v.1 i, v.2) < g (w.1 i, w.2) + t := by
    refine eventually_all.mpr fun i ↦ ?_
    let a := fun v : (Fin n → X) × Θ ↦ (v.1 i, v.2)
    have ha : Continuous a := by unfold a; fun_prop
    have h := hg.comp ha.continuousOn
      (show MapsTo a (univ ×ˢ K) (univ ×ˢ K) from fun _ hv ↦ ⟨trivial, hv.2⟩)
    exact h w hw _ (lt_add_of_pos_right _ ht')
  filter_upwards [hu, self_mem_nhdsWithin] with v hv hvK
  apply lt_of_eq_of_lt (htotal v hvK)
  apply lt_of_le_of_lt _ ht
  apply ENNReal.log_monotone
  apply ENNReal.ofReal_le_ofReal
  simp only [f, add_zero]
  exact Finset.prod_le_prod₀ (fun _ _ ↦ hn _ _ hvK.2) (fun i _ ↦ (hv i).le)

end Asymptotics
end
