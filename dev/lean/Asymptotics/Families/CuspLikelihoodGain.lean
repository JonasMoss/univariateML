module

public import Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X}

/-- Rate and shell control imply that the improvement of the profiled
location likelihood over the true join is O_P(1). This is what is
needed to show that profiling the cusp does not change a smooth
nuisance estimator at root-n scale. -/
theorem gain_bounded_of_shell {δ θ B : ℝ} (hδ : 0<δ) (hB : 0≤B)
    (φ : ℝ→ℝ) (hφ0 : φ 0=0) (hφc : ContinuousOn φ (Icc 0 δ))
    (hφm : StrictMonoOn φ (Icc 0 δ))
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (m : EstimatorSequence Ω ℝ)
    (hcons : Consistent P m.estimate θ)
    (hfit : MaximizesInProbability sample ℓ univ m)
    (hRate : ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*φ |m.estimate n w-θ|}<η)
    (hmean : ∀ t, |t-θ|≤δ → (∫ x,ℓ x t-ℓ x θ ∂ν)≤0)
    (htail : ∀ r>0, r≤δ → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x,ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*φ r/a^2)) :
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      sampleLogLikelihood sample ℓ n w θ) := by
  intro η hη
  obtain ⟨ζ,hζ,hζη⟩ : ∃ ζ : ℝ, 0<ζ ∧ ENNReal.ofReal ζ*4<η := by
    have ht : Tendsto (fun t : ℝ ↦ ENNReal.ofReal t*4) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto ENNReal.ofReal (𝓝[>] (0:ℝ)) (𝓝 (ENNReal.ofReal 0)) :=
        ENNReal.continuous_ofReal.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
      simpa [Function.comp_def] using
        (ENNReal.continuous_mul_const (by norm_num : (4:ℝ≥0∞)≠∞)).continuousAt.tendsto.comp h
    obtain ⟨t,ht',hp⟩ := ((ht.eventually (Iio_mem_nhds hη)).and
      (show ∀ᶠ t : ℝ in 𝓝[>] 0, 0<t from self_mem_nhdsWithin)).exists
    exact ⟨t,hp,ht'⟩
  obtain ⟨M,hM,hRate'⟩ := hRate (ENNReal.ofReal ζ) (by positivity)
  have hcons' := (tendstoInMeasure_iff_dist.mp hcons δ hδ).eventually
    (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  have hfit' := hfit.eventually (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  let R := sqrt (B*M/ζ+1)
  have hR : 0<R := by dsimp [R]; positivity
  have hRbound : B*M/R^2≤ζ := by
    rw [show R^2 = B*M/ζ+1 by dsimp [R]; rw [sq_sqrt (by positivity)]]
    apply (div_le_iff₀ (by positivity)).mpr
    rw [mul_add,mul_one,div_eq_mul_inv,← mul_assoc,mul_comm ζ (B*M),mul_assoc,mul_inv_cancel₀ hζ.ne',mul_one]
    linarith
  have hφδ : 0<φ δ := by rw [← hφ0]; exact hφm ⟨le_rfl,hδ.le⟩ ⟨hδ.le,le_rfl⟩ hδ
  have heN : ∀ᶠ n : ℕ in atTop, M/(φ δ)≤(n:ℝ) :=
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop _)
  refine ⟨R,hR.le,?_⟩
  filter_upwards [hRate',hcons',hfit',heN,eventually_gt_atTop (0:ℕ)] with n hnR hnC hnF hnG hn
  have hn0 : 0<(n:ℝ) := by exact_mod_cast hn
  have hMr : M/(n:ℝ)≤φ δ := by
    apply (div_le_iff₀ hn0).mpr
    have hl := (div_le_iff₀ hφδ).mp hnG
    linarith
  obtain ⟨r,hrI,hrφ⟩ := intermediate_value_Icc hδ.le hφc
    (show M/(n:ℝ) ∈ Icc (φ 0) (φ δ) from by rw [hφ0]; exact ⟨by positivity,hMr⟩)
  have hr : 0<r := by
    by_contra! h
    have he : r=0 := le_antisymm h hrI.1
    rw [he,hφ0] at hrφ
    exact (div_pos hM hn0).ne' hrφ.symm
  let BadS := {w | ∃ t : ℝ, |t-θ|≤r ∧
    R ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
      ∫ x,ℓ x t-ℓ x θ ∂ν)}
  have hS : P BadS≤ENNReal.ofReal ζ := by
    have h := htail r hr hrI.2 n R hR
    change P BadS≤_ at h
    rw [hrφ] at h
    have he : B*(n:ℝ)*(M/(n:ℝ))/R^2=B*M/R^2 := by field_simp [hn0.ne']
    rw [he] at h
    exact h.trans (ENNReal.ofReal_le_ofReal hRbound)
  let BadR := {w | M<(n:ℝ)*φ |m.estimate n w-θ|}
  let BadC := {w | δ≤dist (m.estimate n w) θ}
  let BadF := {w | ¬ (m.estimate n w∈(univ:Set ℝ) ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n w) univ (m.estimate n w))}
  have hsub : {w | R<‖sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      sampleLogLikelihood sample ℓ n w θ‖} ⊆ BadR ∪ BadC ∪ BadF ∪ BadS := by
    intro w hw
    by_contra hh
    let t := m.estimate n w
    have hC : |t-θ|<δ := by
      have h : w∉BadC := fun h ↦ hh (Or.inl (Or.inl (Or.inr h)))
      simpa [BadC,Real.dist_eq] using h
    have hR' : (n:ℝ)*φ |t-θ|≤M := not_lt.mp (fun h ↦ hh (Or.inl (Or.inl (Or.inl h))))
    have htr : |t-θ|≤r := by
      by_contra! h
      have hl := hφm hrI ⟨abs_nonneg _,hC.le⟩ h
      rw [hrφ] at hl
      exact not_lt_of_ge ((le_div_iff₀ hn0).mpr (by linarith only [hR'])) hl
    have hF : w∉BadF := fun h ↦ hh (Or.inl (Or.inr h))
    have hmax : IsMaxOn (sampleLogLikelihood sample ℓ n w) univ t := by simpa [BadF,t] using hF
    have hcmp := hmax (mem_univ θ)
    change sampleLogLikelihood sample ℓ n w θ≤sampleLogLikelihood sample ℓ n w t at hcmp
    change R<‖sampleLogLikelihood sample ℓ n w t-sampleLogLikelihood sample ℓ n w θ‖ at hw
    rw [Real.norm_eq_abs,abs_of_nonneg (sub_nonneg.mpr hcmp)] at hw
    have hS' : R ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
        ∫ x,ℓ x t-ℓ x θ ∂ν) := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      unfold sampleLogLikelihood at hw
      have hmean' := mul_nonpos_of_nonneg_of_nonpos hn0.le (hmean t hC.le)
      linarith only [hw,hmean']
    exact hh (Or.inr ⟨t,htr,hS'⟩)
  calc
    _ ≤ P (BadR∪BadC∪BadF∪BadS) := measure_mono hsub
    _ ≤ P (BadR∪BadC∪BadF)+P BadS := measure_union_le _ _
    _ ≤ (P (BadR∪BadC)+P BadF)+P BadS := add_le_add (measure_union_le _ _) le_rfl
    _ ≤ ((P BadR+P BadC)+P BadF)+P BadS := add_le_add (add_le_add (measure_union_le _ _) le_rfl) le_rfl
    _ ≤ ((ENNReal.ofReal ζ+ENNReal.ofReal ζ)+ENNReal.ofReal ζ)+ENNReal.ofReal ζ :=
      add_le_add (add_le_add (add_le_add hnR.le hnC.le) hnF.le) hS
    _ = ENNReal.ofReal ζ*4 := by ring
    _ < η := hζη

theorem bounded_div_rootN_negligible {G : ℕ → Ω → ℝ} (hG : BoundedInProbability P G) :
    TendstoInMeasure P (fun n w ↦ G n w / sqrt (n:ℝ)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hR'⟩ := hG η hη
  have ht : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hR',ht.eventually (eventually_gt_atTop (R/ε)),eventually_gt_atTop (0:ℕ)] with n hn ht hn0
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn0)
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change ε≤dist (G n w / sqrt (n:ℝ)) 0 at hw
  rw [Real.dist_eq,sub_zero,abs_div,abs_of_pos hs] at hw
  change R<‖G n w‖
  rw [Real.norm_eq_abs]
  exact ((div_lt_iff₀ hε).mp ht).trans_le (by rw [mul_comm]; exact (le_div_iff₀ hs).mp hw)

end Asymptotics.Cusp
end
