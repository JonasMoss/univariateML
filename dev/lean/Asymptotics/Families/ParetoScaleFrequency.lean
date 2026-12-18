module

public import Asymptotics.Families.ParetoThresholdTransfer

set_option linter.style.header false

/-!
# The fraction of observations near a moving lower endpoint

For a prescribed small fraction, choose two nested intervals just above the
lower endpoint. The inner interval contains an observation, while at most
the prescribed fraction lies in the outer interval, with probability tending
to one. Every feasible threshold is therefore separated by a fixed amount
from all the observations above the outer interval.

## Deviations

The sample is iid at a fixed truth. The argument uses no power bound or
moment assumption. It applies at any lower endpoint without an atom.
-/

public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Most observations are uniformly separated from every feasible lower endpoint. -/
theorem frequency_at_lower_endpoint {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (t : ℝ) (s : IIDSample P ν)
    (ht : ∀ᵐ x ∂ν, t < x) (hpos : ∀ δ : ℝ, 0 < δ → 0 < ν (Iic (t + δ)))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ : ℝ, 0 < δ ∧ Tendsto (fun n ↦ P {ω | ¬ ((∃ i ∈ Finset.range n, s.obs i ω ≤ t + δ) ∧
      (∑ i ∈ Finset.range n, if s.obs i ω ≤ t + 2*δ then (1:ℝ) else 0) ≤ (n:ℝ)*ε)})
      atTop (𝓝 0) := by
  let f (r x : ℝ) := if x ≤ t + r then (1:ℝ) else 0
  have mf (r : ℝ) : Measurable (f r) :=
    Measurable.ite (measurableSet_le measurable_id measurable_const)
      measurable_const measurable_const
  have hf (r x : ℝ) : ‖f r x‖ ≤ 1 := by unfold f; split <;> simp
  have hi (r : ℝ) : Integrable (f r) ν :=
    (integrable_const (1:ℝ)).mono' (mf r).aestronglyMeasurable (ae_of_all _ (hf r))
  let H (n : ℕ) := exp (-(n:ℝ))
  have hH : Tendsto H atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp tendsto_natCast_atTop_atTop)
  have hc : Tendsto (fun n ↦ ∫ x, f (2*H n) x ∂ν) atTop (𝓝 (∫ _ : ℝ, (0:ℝ) ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence (fun _ : ℝ ↦ (1:ℝ))
    · exact fun n ↦ (mf _).aestronglyMeasurable
    · exact integrable_const _
    · exact fun n ↦ ae_of_all _ (hf _)
    filter_upwards [ht] with x hx
    have hh : Tendsto (fun n ↦ t + 2*H n) atTop (𝓝 t) := by
      simpa using (hH.const_mul 2).const_add t
    apply tendsto_const_nhds.congr'
    filter_upwards [hh.eventually (gt_mem_nhds hx)] with n hn
    exact (ite_eq_right (not_le.mpr hn)).symm
  rw [integral_zero] at hc
  obtain ⟨k,hk⟩ := (hc.eventually (gt_mem_nhds hε)).exists
  let δ := H k
  have hδ : 0 < δ := exp_pos _
  have hlow : 0 < ∫ x, f δ x ∂ν := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ by
      unfold f; split <;> norm_num) (hi δ)).mpr
    apply (hpos δ hδ).trans_le
    apply measure_mono
    intro x hx
    simp [Function.mem_support, f, mem_Iic.mp hx]
  let G (n : ℕ) := {ω | 0 < empiricalMean s (f δ) n ω} ∩
    {ω | empiricalMean s (f (2*δ)) n ω < ε}
  have hm (r : ℝ) (n : ℕ) : AEMeasurable (empiricalMean s (f r) n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (mf r).comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · exact fun n ↦ (nullMeasurableSet_lt aemeasurable_const (hm _ n)).inter
        (nullMeasurableSet_lt (hm _ n) aemeasurable_const)
    filter_upwards [s.empiricalMean_tendsto_ae (mf δ) (hi _),
      s.empiricalMean_tendsto_ae (mf (2*δ)) (hi _)] with ω h₁ h₂
    filter_upwards [h₁.eventually (lt_mem_nhds hlow), h₂.eventually (gt_mem_nhds hk)]
      with n hn₁ hn₂
    exact ⟨hn₁,hn₂⟩
  refine ⟨δ, hδ, ?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  rintro ω hbad ⟨h₁,h₂⟩
  simp only [mem_ofPred_eq, empiricalMean, smul_eq_mul] at h₁ h₂
  have hn' : 0 < (n:ℝ) := by positivity
  apply hbad
  refine ⟨?_, ((inv_mul_lt_iff₀ hn').mp h₂).le⟩
  by_contra! he
  have hz : ∀ i ∈ Finset.range n, f δ (s.obs i ω) = 0 := fun i hi ↦
    ite_eq_right (not_le.mpr (he i hi))
  rw [Finset.sum_eq_zero hz,mul_zero] at h₁
  exact lt_irrefl _ h₁

namespace ParetoScaleGlobal

open ParetoClanMoving

theorem frequency {p : GB2.Parameter} (hp : p ∈ GB2.domain) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ : ℝ, 0 < δ ∧ Tendsto (fun n ↦ P {ω | ¬ ((∃ i ∈ Finset.range n, s.obs i ω ≤ t + δ) ∧
      (∑ i ∈ Finset.range n, if s.obs i ω ≤ t + 2*δ then (1:ℝ) else 0) ≤ (n:ℝ)*ε)})
      atTop (𝓝 0) := by
  let := law_probability t (s := p 3) hp.1 hp.2.1 hp.2.2.1
  have hm : Measurable (fun y : ℝ ↦ t + exp y) := by fun_prop
  refine frequency_at_lower_endpoint t s ?_ ?_ hε
  · rw [law_eq_map]
    apply (ae_map_iff hm.aemeasurable (p := fun x ↦ t < x) measurableSet_Ioi).mpr
    exact ae_of_all _ fun _ ↦ lt_add_of_pos_right _ (exp_pos _)
  intro δ hδ
  rw [law_eq_map, Measure.map_apply hm measurableSet_Iic]
  apply pos_of_ne_zero
  intro he
  apply (isOpen_Iio.measure_pos volume (nonempty_Iio (a := log δ))).ne'
  apply measure_mono_null _ (GB2LogLaw.law_volume_ac _ _ _ _ he)
  intro y hy
  exact add_le_add_right ((lt_log_iff_exp_lt hδ).mp (mem_Iio.mp hy)).le t

end ParetoScaleGlobal
end Asymptotics
end
