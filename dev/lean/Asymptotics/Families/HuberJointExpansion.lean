module

public import Asymptotics.Families.HuberLaplaceLAN
public import Asymptotics.Families.HuberCorePlug
public import Asymptotics.Families.HuberTailRefit
import all UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # Joint local Huber likelihoods at both endpoints

On each closed tuning window, the joint gain over the true endpoint
splits into the location and scale quadratic plus the gain process
with those nuisance parameters fixed. The expansion holds simultaneously
over bounded root-n boxes and all tuning values, including the endpoint.

## Deviations

Standardized truth. Scale at the Laplace face denotes effective scale.
The result concerns local trials and does not establish localization
of global maximizers.
-/

@[expose] public section

open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics
open HuberFaceScore
open GB2Cubic (Window width width_bounds step step_nonneg scaled_width)
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {T R ε : ℝ}

private theorem split_error {a b c d e : ℝ} (he : e ≤ |a + b - (c + d)|)
    (ha : ¬ e/2 ≤ |a-c|) : e/2 ≤ |b-d| := by
  rw [add_sub_add_comm] at he
  linarith only [lt_of_not_ge ha, he.trans (abs_add_le _ _)]

open UnivariateML.LocScaleHuber in
private theorem rescale {σ r c : ℝ} (hσ : 0 < σ) (hr : 0 < r) (hc : 0 < c) (m x : ℝ) :
    HuberRegular.logDensity x (WithLp.toLp 2 ![m,σ*r,c]) =
      -log σ + HuberRegular.logDensity ((x-m)/σ) (WithLp.toLp 2 ![0,r,c]) := by
  simp [HuberRegular.logDensity,HuberRegular.z,mul_assoc,
    log_mul hσ.ne' (mul_pos hr (normalizer_pos hc)).ne']
  ring_nf

namespace HuberCore
open LeftHuberLaplaceMoments LeftHuberLaplaceExperiment

def jointGain (hT : 0 < T) (s : IIDSample P law) (n : ℕ) (ω : Ω) (m σ : ℝ) (t : Window) :=
  sharpGain NonSmooth.Laplace.loss s n ω m σ + refitted hT s n ω m σ t

omit [IsProbabilityMeasure P] in
theorem jointGain_zero (hT : 0 < T) (s : IIDSample P law) (n : ℕ) (ω : Ω)
    (m σ : ℝ) {t : Window} (ht : width T t = 0) :
    jointGain hT s n ω m σ t = sharpGain NonSmooth.Laplace.loss s n ω m σ := by
  simp [jointGain,refitted,D,ht]

omit [IsProbabilityMeasure P] in
/-- A positive cutoff c gives physical scale σc at effective scale σ. -/
theorem jointGain_eq (hT : 0 < T) (s : IIDSample P law) (n : ℕ) (ω : Ω)
    (m : ℝ) {σ c : ℝ} (hσ : 0 < σ) (t : Window) (hc : 0 < c)
    (he : c ^ 2 = step n * width T t) :
    jointGain hT s n ω m σ t = ∑ i ∈ Finset.range n,
      (HuberRegular.logDensity (s.obs i ω) (WithLp.toLp 2 ![m,σ*c,c]) -
        (-log 2 - |s.obs i ω|)) := by
  simp only [jointGain,sharpGain,refitted,ContinuousMap.coe_mk,D,← he,original_contrast hc,
    ← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [rescale hσ hc hc]
  unfold NonSmooth.Laplace.loss
  ring

theorem joint_expansion (hT : 0 < T) (s : IIDSample P law) (hR : 0 ≤ R) (he : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R/sqrt n ∧ |σ-1| ≤ R/sqrt n ∧
      ∃ t : Window, ε ≤ |jointGain hT s n ω m σ t -
        (quadratic laplaceInfo (normalizedScore s laplaceScore n ω) (localParam n m σ) +
          likelihood hT s n ω t)|}) atTop (𝓝 0) := by
  have h := (laplaceLAN s hR (half_pos he)).add (uniform_gain hT s hR (half_pos he))
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
    (fun n ↦ (measure_mono ?_).trans (measure_union_le _ _))
  rintro ω ⟨m,σ,hm,hσ,t,hbad⟩
  by_cases hl : ε/2 ≤ |sharpGain NonSmooth.Laplace.loss s n ω m σ -
      quadratic laplaceInfo (normalizedScore s laplaceScore n ω) (localParam n m σ)|
  · exact Or.inl ⟨_,_,hm,hσ,hl⟩
  exact Or.inr ⟨m,σ,step n * width T t,hm,hσ,⟨scaled_width hT n t,
    mul_le_mul_of_nonneg_left (width_bounds hT t).2 (step_nonneg n)⟩,split_error hbad hl⟩

end HuberCore

namespace HuberTail

variable {b : ℕ → ℝ}
local notation "N" => gaussianReal 0 1

def jointGain (hb : Base b) (hT : 0 < T) (s : IIDSample P N)
    (n : ℕ) (ω : Ω) (m σ : ℝ) (t : Window) :=
  sharpGain LocScale.Normal.loss s n ω m σ + refitted hb hT s n ω (1/σ) (-m/σ) t

omit [IsProbabilityMeasure P] in
theorem jointGain_zero (hb : Base b) (hT : 0 < T) (s : IIDSample P N) (n : ℕ) (ω : Ω)
    (m σ : ℝ) {t : Window} (ht : width T t = 0) :
    jointGain hb hT s n ω m σ t = sharpGain LocScale.Normal.loss s n ω m σ := by
  rw [jointGain,refitted_zero hb hT s n ω _ _ ht,add_zero]

omit [IsProbabilityMeasure P] in
theorem jointGain_eq (hb : Base b) (hT : 0 < T) (s : IIDSample P N) :
    ∀ᶠ n in atTop, ∀ (ω : Ω) (m σ : ℝ), 0 < σ → ∀ t : Window, 0 < width T t →
      jointGain hb hT s n ω m σ t = ∑ i ∈ Finset.range n,
        (HuberRegular.logDensity (s.obs i ω)
          (WithLp.toLp 2 ![m,σ,cutoff (b n) (shift (width T t))]) -
            (-log (sqrt (2*π)) - (s.obs i ω)^2/2)) := by
  filter_upwards [refitted_eq hb hT s,(good_eventually hb T).choose_spec.2]
    with n hh hg ω m σ hσ t ht
  have hc := zero_lt_one.trans_le (hg.cut _ ht (width_bounds hT t).2)
  rw [jointGain,hh _ _ _ _ ht,sharpGain,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  have hr := rescale hσ one_pos hc m (s.obs i ω)
  rw [mul_one] at hr
  rw [hr,gain,show 1/σ * s.obs i ω + -m/σ = (s.obs i ω - m)/σ by ring]
  unfold LocScale.Normal.loss
  ring

theorem joint_expansion (hb : Base b) (hT : 0 < T) (s : IIDSample P N)
    (hR : 0 ≤ R) (he : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R/sqrt n ∧ |σ-1| ≤ R/sqrt n ∧
      ∃ t : Window, ε ≤ |jointGain hb hT s n ω m σ t -
        (quadratic normalInfo (normalizedScore s normalScore n ω) (localParam n m σ) +
          likelihood hb hT s n ω t)|}) atTop (𝓝 0) := by
  have ht := tendstoInMeasure_iff_norm.mp
    (refitBound_limit hb (shift T) (show 0 ≤ 2*R by positivity) s) _ (half_pos he)
  simp only [sub_zero,Real.norm_eq_abs] at ht
  have h := (normalLAN s hR (half_pos he)).add ht
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [refitted_locScale_uniform hb hT hR s] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  rintro ω ⟨m,σ,hm,hσ,t,hbad⟩
  by_cases hl : ε/2 ≤ |sharpGain LocScale.Normal.loss s n ω m σ -
      quadratic normalInfo (normalizedScore s normalScore n ω) (localParam n m σ)|
  · exact Or.inl ⟨_,_,hm,hσ,hl⟩
  have hpt := (ContinuousMap.norm_coe_le_norm _ t).trans (hn ω m σ hm hσ)
  rw [ContinuousMap.sub_apply,Real.norm_eq_abs] at hpt
  exact Or.inr ((split_error hbad hl).trans (hpt.trans (le_abs_self _)))

end HuberTail
end
end Asymptotics
end
