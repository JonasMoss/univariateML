module

public import Asymptotics.Basic.ShrinkingLaw

set_option linter.style.header false

/-!
# Shrinking empirical law on the open unit interval

Joint continuity at every interior observation gives uniform control on
closed subintervals. An integrable envelope controls the omitted endpoint
strips. Measurability at the centre follows after extension by zero.

## Deviations

Only candidate parameters satisfying the envelope at all observed points
are considered. No continuity at the two endpoints is needed.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics

local notation "U" => Ioo (0 : ℝ) 1

private theorem interior_compact_tail {h : ℝ → ℝ} (hi : IntegrableOn h U)
    {ε : ℝ} (he : 0 < ε) :
    ∃ K ⊆ U, IsCompact K ∧ (∫ x in Kᶜ, h x ∂volume.restrict U) < ε := by
  let a := fun n : ℕ ↦ 1 / ((n : ℝ) + 1)
  let K := fun n ↦ Icc (a n) (1 - a n)
  have ha : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have ht : Tendsto (fun n ↦ ∫ x, (K n)ᶜ.indicator h x ∂volume.restrict U)
      atTop (𝓝 (∫ _ : ℝ, (0 : ℝ) ∂volume.restrict U)) := by
    apply tendsto_integral_of_dominated_convergence (fun x ↦ ‖h x‖)
      (fun _ ↦ (hi.indicator measurableSet_Icc.compl).aestronglyMeasurable) hi.norm
    · intro n
      refine ae_of_all _ fun x ↦ ?_
      change ‖(K n)ᶜ.indicator h x‖ ≤ ‖h x‖
      by_cases hx : x ∈ (K n)ᶜ
      · rw [indicator_of_mem hx]
      · rw [indicator_of_notMem hx, norm_zero]; exact norm_nonneg _
    · filter_upwards [ae_restrict_mem (μ := volume) (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))]
        with x hx
      apply tendsto_const_nhds.congr'
      filter_upwards [ha.eventually_lt_const hx.1, ha.eventually_lt_const (sub_pos.mpr hx.2)]
        with n h₁ h₂
      have hK : x ∈ K n := ⟨h₁.le, by linarith⟩
      exact (indicator_of_notMem (notMem_compl_iff.mpr hK) h).symm
  rw [integral_zero] at ht
  obtain ⟨n, hn⟩ := (ht.eventually_lt_const he).exists
  have hpos : 0 < a n := by unfold a; positivity
  rw [integral_indicator (show MeasurableSet (K n)ᶜ from measurableSet_Icc.compl)] at hn
  exact ⟨K n, fun _ hx ↦ ⟨hpos.trans_le hx.1, hx.2.trans_lt (sub_lt_self _ hpos)⟩,
    isCompact_Icc, hn⟩

theorem interior_law {Ω E : Type*} [MeasurableSpace Ω] [NormedAddCommGroup E]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (volume.restrict U))
    {f : ℝ → E → ℝ} {p : E} {r : ℕ → ℝ} (hr : Tendsto r atTop (𝓝 0))
    {h : ℝ → ℝ} (hi : IntegrableOn h U) (hh : Measurable h)
    (hbound : ∀ x ∈ U, |f x p| ≤ h x)
    (hc : ∀ x ∈ U, ContinuousAt (fun z : ℝ × E ↦ f z.1 z.2) (x, p)) :
    ∀ ε > 0, Tendsto (fun n ↦ P {w | ∃ q, ‖q - p‖ ≤ r n ∧
      (∀ i : Fin n, |f (s.obs i w) q| ≤ h (s.obs i w)) ∧
      ε ≤ |empiricalMean s (fun x ↦ f x q) n w - ∫ x in U, f x p|}) atTop (𝓝 0) := by
  let g := fun x q ↦ (U).indicator (fun y ↦ f y q) x
  have he (x : ℝ) (hx : x ∈ U) (q : E) : g x q = f x q := indicator_of_mem hx _
  have hfm : Measurable (fun x ↦ g x p) := by
    have hc' : ContinuousOn (fun x ↦ f x p) U := by
      intro x hx
      exact ((hc x hx).comp (f := fun y : ℝ ↦ (y, p)) (x := x)
        (continuous_id.prodMk continuous_const).continuousAt).continuousWithinAt
    convert hc'.measurable_piecewise (continuousOn_const (c := (0 : ℝ))) measurableSet_Ioo using 1
    ext x
    by_cases hx : x ∈ U <;> simp [g, hx]
  have hsupp : ∀ᵐ x ∂volume.restrict U, x ∈ U := ae_restrict_mem measurableSet_Ioo
  have hb : ∀ᵐ x ∂volume.restrict U, |g x p| ≤ h x := by
    filter_upwards [hsupp] with x hx
    rw [he x hx]
    exact hbound x hx
  have hfi : Integrable (fun x ↦ g x p) (volume.restrict U) :=
    Integrable.mono' hi hfm.aestronglyMeasurable (by simpa only [Real.norm_eq_abs] using hb)
  have hgood : ∀ ε > 0, ∃ A : Set ℝ, MeasurableSet A ∧
      (∫ x in Aᶜ, h x ∂volume.restrict U) < ε ∧
      ∃ δ > 0, ∀ x ∈ A, ∀ q, ‖q - p‖ ≤ δ → |g x q - g x p| < ε := by
    intro ε hε
    obtain ⟨K, hKU, hK, htail⟩ := interior_compact_tail hi hε
    have hu : ∀ᶠ q in 𝓝 p, ∀ x ∈ K, |f x q - f x p| < ε := by
      apply hK.eventually_forall_of_forall_eventually
      intro x hx
      have h₁ : ContinuousAt (fun z : E × ℝ ↦ f z.2 z.1) (p, x) :=
        (hc x (hKU hx)).comp (f := Prod.swap) (x := (p, x)) continuous_swap.continuousAt
      have h₂ : ContinuousAt (fun z : E × ℝ ↦ f z.2 p) (p, x) :=
        (hc x (hKU hx)).comp (f := fun z : E × ℝ ↦ (z.2, p)) (x := (p, x))
          (continuous_snd.prodMk continuous_const).continuousAt
      exact (h₁.sub h₂).abs.eventually (gt_mem_nhds (by simpa using hε))
    obtain ⟨δ, hd, hδ⟩ := Metric.nhds_basis_closedBall.mem_iff.mp hu
    refine ⟨K, hK.measurableSet, htail, δ, hd, ?_⟩
    intro x hx q hq
    rw [he x (hKU hx), he x (hKU hx)]
    exact hδ (show q ∈ Metric.closedBall p δ by rwa [Metric.mem_closedBall, dist_eq_norm]) x hx
  have hobs : ∀ᵐ w ∂P, ∀ i, s.obs i w ∈ U := by
    apply ae_all_iff.mpr
    intro i
    have h' := hsupp
    rw [← (s.law i).map_eq] at h'
    exact ae_of_ae_map (s.law i).aemeasurable h'
  intro ε hε
  have hlln := shrinking_law s (f := g) hr hi hfi hfm hh hb hgood ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlln
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono_ae ?_
  filter_upwards [hobs] with w hw
  rintro ⟨q, hq, henv, hbad⟩
  refine ⟨q, hq, fun i ↦ by rw [he _ (hw i)]; exact henv i, ?_⟩
  have hint : (∫ x in U, g x p) = ∫ x in U, f x p :=
    integral_congr_ae (hsupp.mono fun x hx ↦ he x hx p)
  simpa only [hint, empiricalMean, he _ (hw _) q] using hbad

end Asymptotics
end
