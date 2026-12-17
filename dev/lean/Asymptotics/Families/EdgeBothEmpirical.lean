module

public import Asymptotics.Families.EdgeBothFlat

set_option linter.style.header false

/-! # Empirical control with moving clipped observations

A compact interval covers all except a small integrable tail. On the
interval, joint continuity at the true parameter yields uniform control
of score changes. Two ordinary strong laws finish the comparison.

## Deviations

Joint continuity is needed only at positive observations and the fixed
truth. This permits a clipping point moving through the sample.
-/

public section

open MeasureTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L H : ℝ → ℝ} {c : ℝ}

private theorem tail_interval (hH : Integrable H (halfLaw L c)) {ε : ℝ} (hε : 0 < ε) :
    ∃ K : Set ℝ, IsCompact K ∧ K ⊆ Ioi 0 ∧
      (∫ x, Kᶜ.indicator H x ∂halfLaw L c) < ε := by
  let K (n : ℕ) := Icc ((n + 1 : ℝ)⁻¹) (n : ℝ)
  have hm (n : ℕ) : MeasurableSet (K n) := measurableSet_Icc
  have ht : Tendsto (fun n ↦ ∫ x, (K n)ᶜ.indicator H x ∂halfLaw L c) atTop
      (𝓝 (∫ _x, (0 : ℝ) ∂halfLaw L c)) := by
    apply tendsto_integral_of_dominated_convergence (fun x ↦ ‖H x‖)
      (fun n ↦ (hH.indicator (hm n).compl).aestronglyMeasurable) hH.norm
    · exact fun n ↦ ae_of_all _ fun x ↦ norm_indicator_le_norm_self _ _
    filter_upwards [halfLaw_pos L c] with x hx
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop x),
      tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop x⁻¹)] with n hn hn'
    have hx' : x ∈ K n :=
      ⟨(inv_le_comm₀ (by positivity) hx).mpr (hn'.trans (by linarith)), hn⟩
    exact (indicator_of_notMem (notMem_compl_iff.mpr hx') H).symm
  rw [integral_zero] at ht
  obtain ⟨n, hn⟩ := (ht.eventually (gt_mem_nhds hε)).exists
  exact ⟨K n, isCompact_Icc, fun x hx ↦ lt_of_lt_of_le (by positivity) hx.1, hn⟩

variable {T : Type*} [MetricSpace T] {t₀ : T} {f : ℝ → T → JointParam}

theorem joint_empirical_small (s : IIDSample P (halfLaw L c))
    (hc : ∀ x > 0, ContinuousAt (Function.uncurry f) (x, t₀))
    (hm : Measurable (fun x ↦ f x t₀)) (he : (∫ x, f x t₀ ∂halfLaw L c) = 0)
    (hH : Integrable H (halfLaw L c)) (hM : Measurable H)
    (hb : ∀ᶠ t in 𝓝 t₀, ∀ x > 0, ‖f x t‖ ≤ H x) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ t, dist t t₀ ≤ δ →
      ‖∑ i : Fin n, f (s.obs i ω) t‖ ≤ n * ε}) atTop (𝓝 0) := by
  obtain ⟨K, hk, hk', htail⟩ := tail_interval (hH.const_mul 2) (half_pos hε)
  let D := {p : ℝ × T | ‖f p.1 p.2 - f p.1 t₀‖ < ε / 2}
  have hs : K ×ˢ {t₀} ⊆ interior D := by
    rintro ⟨x,t⟩ ⟨hx, ht⟩
    have h := hc x (hk' hx)
    have ht' : t = t₀ := ht
    subst t
    have hl : ContinuousAt (fun p : ℝ × T ↦ f p.1 t₀) (x,t₀) := by
      exact h.comp (f := fun p : ℝ × T ↦ (p.1,t₀)) (x := (x,t₀)) (by fun_prop)
    have hf : ContinuousAt (fun p : ℝ × T ↦ ‖f p.1 p.2 - f p.1 t₀‖) (x,t₀) :=
      (h.sub hl).norm
    exact mem_interior_iff_mem_nhds.mpr
      (hf (Iio_mem_nhds (by simpa using half_pos hε)))
  obtain ⟨U, V, _, ho, hU, hV, hv⟩ :=
    generalized_tube_lemma hk isCompact_singleton isOpen_interior hs
  obtain ⟨δ, hd, hw⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp
    (hb.and (show ∀ᶠ t in 𝓝 t₀, t ∈ V from ho.mem_nhds (hV rfl)))
  let A := Kᶜ.indicator (fun x ↦ 2 * H x)
  have ha : Measurable A := (measurable_const.mul hM).indicator hk.measurableSet.compl
  let g x := f x t₀
  have hi : Integrable g (halfLaw L c) :=
    hH.mono' hm.aestronglyMeasurable ((halfLaw_pos L c).mono fun x hx ↦ hb.self_of_nhds x hx)
  let E n := {ω | ‖empiricalMean s g n ω‖ + empiricalMean s A n ω ≤ ε / 2}
  have hE (n : ℕ) : NullMeasurableSet (E n) P := by
    have h₁ : AEMeasurable (empiricalMean s g n) P :=
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
        (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
    have h₂ : AEMeasurable (empiricalMean s A n) P :=
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ ha.comp_aemeasurable
        (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
    exact nullMeasurableSet_le (h₁.norm.add h₂) aemeasurable_const
  have hgood : ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ω ∈ E n := by
    filter_upwards [s.empiricalMean_tendsto_ae hm hi,
      s.empiricalMean_tendsto_ae ha ((hH.const_mul 2).indicator hk.measurableSet.compl)]
      with ω h₁ h₂
    have h := h₁.norm.add h₂
    rw [he, norm_zero, zero_add] at h
    exact (h.eventually (gt_mem_nhds htail)).mono fun _ hn ↦ le_of_lt hn
  refine ⟨δ, hd, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (nullEvent_failure hE hgood) (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hpass
  apply hbad
  intro t ht
  have hdif (x : ℝ) (hx : 0 < x) : ‖f x t - g x‖ ≤ ε / 2 + A x := by
    obtain ⟨hh, ht'⟩ := hw (Metric.mem_closedBall.mpr ht)
    unfold A
    by_cases h : x ∈ K
    · rw [indicator_of_notMem (notMem_compl_iff.mpr h), add_zero]
      exact le_of_lt (show (x,t) ∈ D from interior_subset (hv ⟨hU h,ht'⟩))
    rw [indicator_of_mem h]
    refine (norm_sub_le _ _).trans ?_
    have h₁ := hh x hx
    have h₂ : ‖g x‖ ≤ H x := hb.self_of_nhds _ hx
    linarith
  have hbound : ‖∑ i : Fin n, g (s.obs i ω)‖ + ∑ i : Fin n, A (s.obs i ω) ≤ n * (ε / 2) := by
    change ‖empiricalMean s g n ω‖ + empiricalMean s A n ω ≤ ε / 2 at hpass
    rw [empiricalMean, empiricalMean, norm_smul, smul_eq_mul, Real.norm_eq_abs,
      abs_of_nonneg (by positivity : 0 ≤ (n : ℝ)⁻¹), ← mul_add,
      inv_mul_le_iff₀ (by positivity : 0 < (n : ℝ))] at hpass
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ g (s.obs i ω)),
      Fin.sum_univ_eq_sum_range (fun i ↦ A (s.obs i ω))]
    exact hpass
  have hsum := (norm_sum_le _ _).trans (Finset.sum_le_sum
    (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦ hdif (s.obs i ω) (hx i)))
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at hsum
  exact (norm_le_norm_sub_add _ (∑ i : Fin n, g (s.obs i ω))).trans (by linarith)

end Asymptotics.ThinEdge
