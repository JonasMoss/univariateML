module

public import Asymptotics.Families.HuberJointExpansion
import all UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # The Huber closure chart near the Laplace face

In a neighborhood of the Laplace truth the chart scale is the effective
scale. The core contribution to log likelihood is the normalized bump
evaluated on the residuals at this scale.

## Deviations

The identities apply through cutoff one and include the Laplace face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.HuberCore
open LeftHuberLaplaceMoments LeftHuberLaplaceExperiment HuberRegular
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def full (s : IIDSample P LeftHuberLaplaceMoments.law) (n : ℕ) (ω : Ω) (m b h : ℝ) :=
  HuberFaceScore.sharpGain NonSmooth.Laplace.loss s n ω m b +
    ∑ i ∈ Finset.range n, contrast h ((s.obs i ω - m)/b)

theorem near_chart {δ : ℝ} (hd : 0 < δ) :
    ∃ r > 0, ∀ q ∈ chartDomain, dist q 0 < r →
      |q 0| ≤ δ ∧ |exp (q 1) - 1| ≤ δ ∧ 0 ≤ (cut (q 2))^2 ∧
        (cut (q 2))^2 ≤ δ ∧ q 2 < 1 ∧ cut (q 2) ≤ 1 := by
  have ht (i : Fin 3) : Tendsto (fun q : V ↦ q i) (𝓝 0) (𝓝 0) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).tendsto 0
  have hm := (ht 0).abs
  have hb := (((ht 1).rexp).sub_const 1).abs
  have hc : Tendsto (fun q : V ↦ cut (q 2)) (𝓝 0) (𝓝 0) := by
    simpa [cut,Pi.div_def] using (ht 2).div ((ht 2).const_sub 1) (by norm_num)
  have hh := hc.pow 2
  simp only [exp_zero,sub_self,abs_zero,zero_pow (by decide : 2 ≠ 0)] at hm hb hh
  have he : ∀ᶠ q : V in 𝓝 0, |q 0| ≤ δ ∧ |exp (q 1) - 1| ≤ δ ∧ 0 ≤ (cut (q 2))^2 ∧
      (cut (q 2))^2 ≤ δ ∧ q 2 < 1 ∧ cut (q 2) ≤ 1 := by
    filter_upwards [hm.eventually (gt_mem_nhds hd),hb.eventually (gt_mem_nhds hd),
      hh.eventually (gt_mem_nhds hd),(ht 2).eventually (gt_mem_nhds one_pos),
      hc.eventually (gt_mem_nhds one_pos)] with q h₁ h₂ h₃ h₄ h₅
    exact ⟨h₁.le,h₂.le,sq_nonneg _,h₃.le,h₄,h₅.le⟩
  obtain ⟨r,hr,hh'⟩ := Metric.eventually_nhds_iff.mp he
  exact ⟨r,hr,fun _ _ e ↦ hh' e⟩

private theorem chart_log {q : V} (hq : q ∈ chartDomain) (ht : q 2 < 1)
    (hc : cut (q 2) ≤ 1) (x : ℝ) :
    chartLog x q = -log 2 - q 1 - |(x-q 0)/exp (q 1)| +
      contrast (cut (q 2)^2) ((x-q 0)/exp (q 1)) := by
  rw [chartLog,exp_neg,← div_eq_mul_inv]
  rcases hq.1.eq_or_lt with hz|hp
  · simp only [← hz,normExt,lossExt,ite_true,cut,zero_div,ne_eq,OfNat.ofNat_ne_zero,
      not_false_eq_true,zero_pow,zero_contrast]
    ring
  have he := cut_pos (show q 2 ∈ Ioo (0:ℝ) 1 from ⟨hp,ht⟩)
  rw [original_contrast he,normExt,lossExt,ite_eq_right hp.ne',ite_eq_right ht.ne,
    ite_eq_right hp.ne',ite_eq_right ht.ne,width,min_eq_right hc]
  simp [HuberRegular.logDensity,HuberRegular.z]
  ring

theorem chart_gain (s : IIDSample P LeftHuberLaplaceMoments.law) (n : ℕ) (ω : Ω)
    {q : V} (hq : q ∈ chartDomain) (ht : q 2 < 1) (hc : cut (q 2) ≤ 1) :
    sampleLogLikelihood s chartLog n ω q - sampleLogLikelihood s chartLog n ω 0 =
      full s n ω (q 0) (exp (q 1)) ((cut (q 2))^2) := by
  rw [sampleLogLikelihood,sampleLogLikelihood,full,HuberFaceScore.sharpGain,
    ← Finset.sum_sub_distrib,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  have hz : chartLog (s.obs i ω) 0 = -log 2 - |s.obs i ω| := by
    simp [chartLog,normExt,lossExt]
  rw [chart_log hq ht hc,hz,log_exp]
  unfold NonSmooth.Laplace.loss
  ring

end
end Asymptotics.HuberCore
end
