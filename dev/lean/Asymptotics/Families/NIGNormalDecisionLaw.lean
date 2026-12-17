module

public import Asymptotics.Families.NIGNormalDecision
public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Face.Halfspace
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Branch probabilities for the NIG normal experiment

The unrestricted nuisance projection retains the signed cubic score.
On the negative quartic half it selects either of two IG orientations,
with probability one quarter each. Holding the location makes this
whole half of the efficient score law select the normal.

## Deviations

The sample limit concerns the decision based on the normalized
Hermite scores of standardized observations. Transferring this to a
global maximizer requires an approximation that includes the indicators.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Set RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.NIGNormalDecision
open NIGBoundaryNormalInformation

noncomputable def law := multivariateGaussian (0 : V) information

instance : IsProbabilityMeasure law := by unfold law; infer_instance

theorem inward_law (m : Mask) :
    HasLaw (inward m) (gaussianReal 0 (info m).toNNReal) law := by
  have h := Face.gaussian_information_coordinate information_posDef.posSemidef (direction m)
  rw [← bil_eq,direction_info] at h
  exact h

private theorem signs {f : V → ℝ} {v : ℝ≥0} (hv : v ≠ 0)
    (h : HasLaw f (gaussianReal 0 v) law) :
    (∀ᵐ z ∂law, f z ≠ 0) ∧ law {z | f z ≤ 0} = 1/2 ∧ law {z | 0 < f z} = 1/2 := by
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hn : gaussianReal 0 v {0} = 0 := measure_singleton _
  rw [← h.map_eq, Measure.map_apply_of_aemeasurable h.aemeasurable
    (measurableSet_singleton _)] at hn
  have he := Face.gaussian_half_nonpositive _ hv
  have hp : gaussianReal 0 v (Ioi 0) = 1/2 := by
    rw [← compl_Iic,prob_compl_eq_one_sub measurableSet_Iic,he,
      ENNReal.sub_half ENNReal.one_ne_top]
  rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable measurableSet_Iic] at he
  rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable measurableSet_Ioi] at hp
  refine ⟨?_,he,hp⟩
  rw [ae_iff]
  simp only [ne_eq,not_not]
  exact hn

theorem inward_signs (m : Mask) :
    (∀ᵐ z ∂law, inward m z ≠ 0) ∧ law {z | inward m z ≤ 0} = 1/2 ∧
    law {z | 0 < inward m z} = 1/2 :=
  signs (Real.toNNReal_pos.mpr (info_pos m)).ne' (inward_law m)

private theorem cubic_signs :
    (∀ᵐ z ∂law, z 2 ≠ 0) ∧ law {z | z 2 ≤ 0} = 1/2 ∧ law {z | 0 < z 2} = 1/2 := by
  have hv : 0 < information 2 2 := information_posDef.diag_pos
  exact signs (Real.toNNReal_pos.mpr hv).ne'
    (measurePreserving_eval_multivariateGaussian (μ := (0 : V))
      (i := 2) information_posDef.posSemidef).hasLaw

theorem free_inward (z : V) : inward .free z = z 3 := by
  simp [inward,direction,PiLp.inner_apply,Fin.sum_univ_four]

theorem independent : IndepFun (fun z : V ↦ z 2) (inward .free) law := by
  rw [show inward .free = fun z : V ↦ z 3 from funext free_inward]
  have hg : HasGaussianLaw (fun z : V ↦ (z 2,z 3)) law := by
    unfold law
    apply IsGaussian.hasGaussianLaw_id.map_of_measurable
      ((EuclideanSpace.proj 2).prod (EuclideanSpace.proj 3))
    fun_prop
  have hc := covariance_eval_multivariateGaussian (μ := (0 : V))
    information_posDef.posSemidef 2 3
  exact hg.indepFun_of_covariance_eq_zero (by simpa [information,law] using hc)

inductive Component where
  | finite
  | rightIG
  | leftIG
  | gaussian
  deriving DecidableEq

instance : Fintype Component :=
  ⟨{.finite,.rightIG,.leftIG,.gaussian}, by intro c; cases c <;> simp⟩

open Component

noncomputable def component (x : V) : Component :=
  if 0 < x 3 then finite else if 0 < x 2 then rightIG else if x 2 < 0 then leftIG else gaussian

noncomputable def winner (m : Mask) (z : V) := component (fit m z)

def unrestricted : Mask → Bool
  | .free => true
  | _ => false

theorem winner_eq (m : Mask) (z : V) :
    winner m z = if 0 < inward m z then finite else if unrestricted m then
      if 0 < z 2 then rightIG else if z 2 < 0 then leftIG else gaussian
    else gaussian := by
  simp only [winner,component,finite_iff]
  by_cases h : 0 < inward m z
  · simp [h]
  have hz : fit m z 3 = 0 := by rw [fit_height,height,max_eq_right (not_lt.mp h),zero_div]
  have ht := (fit_mem m z).1
  cases m with
  | free =>
    have ha : fit .free z 2 = 2*z 2/3 := by simp [fit,nuisance,direction]
    have hp : 0 < fit .free z 2 ↔ 0 < z 2 := by rw [ha]; constructor <;> intro H <;> linarith
    have hn : fit .free z 2 < 0 ↔ z 2 < 0 := by rw [ha]; constructor <;> intro H <;> linarith
    simp [unrestricted,hp,hn]
  | location k =>
    have ha : fit (.location k) z 2 = 0 := by simpa [tangent,hz] using ht
    simp [unrestricted,ha]
  | both k =>
    have ha : fit (.both k) z 2 = 0 := by simpa [hz] using ht.1
    simp [unrestricted,ha]

noncomputable def probability (m : Mask) : Component → ℝ≥0∞
  | finite => 1/2
  | rightIG | leftIG => if unrestricted m then 1/4 else 0
  | gaussian => if unrestricted m then 0 else 1/2

private theorem quarter (s : Set ℝ) (hs : MeasurableSet s)
    (hp : law ((fun z : V ↦ z 2) ⁻¹' s) = 1/2) :
    law (((fun z : V ↦ z 2) ⁻¹' s) ∩ (inward .free ⁻¹' Iic 0)) = 1/4 := by
  have he : law (inward .free ⁻¹' Iic 0) = 1/2 := (inward_signs .free).2.1
  rw [independent.measure_inter_preimage_eq_mul _ _ hs measurableSet_Iic,hp,he]
  apply (ENNReal.toReal_eq_toReal_iff' (by finiteness) (by finiteness)).mp
  norm_num [ENNReal.toReal_div]

theorem winner_probability (m : Mask) (c : Component) :
    law {z | winner m z = c} = probability m c := by
  cases m with
  | location k | both k =>
    cases c <;> simp [winner_eq,unrestricted,probability,
      (inward_signs _).2.1,(inward_signs _).2.2,ite_eq_iff]
  | free =>
    cases c with
    | finite =>
      refine (measure_congr ?_).trans (inward_signs .free).2.2
      filter_upwards with z
      simp only [winner_eq]
      split_ifs <;> simp_all
    | rightIG =>
      refine (measure_congr ?_).trans (quarter (Ioi 0) measurableSet_Ioi cubic_signs.2.2)
      filter_upwards with z
      simp only [winner_eq,unrestricted,mem_inter_iff,mem_preimage,mem_Ioi,mem_Iic]
      split_ifs <;> simp_all
    | leftIG =>
      refine (measure_congr ?_).trans (quarter (Iic 0) measurableSet_Iic cubic_signs.2.1)
      filter_upwards [cubic_signs.1] with z hz
      simp only [winner_eq,unrestricted,mem_inter_iff,mem_preimage,mem_Iic]
      split_ifs <;> simp_all; grind
    | gaussian =>
      apply measure_mono_null (t := {z : V | z 2 = 0})
      · intro z
        simp only [mem_ofPred_eq,winner_eq,unrestricted]
        split_ifs <;> simp; linarith
      · simpa using ae_iff.mp cubic_signs.1

noncomputable def flags (c : Component) (j : Component) : ℝ :=
  if c = j then 1 else 0

theorem continuous_nuisance (m : Mask) : Continuous (nuisance m) := by
  cases m <;> unfold nuisance <;>
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp <;>
    apply continuous_pi <;> intro i <;> fin_cases i <;> dsimp <;> fun_prop

theorem continuous_fit (m : Mask) : Continuous (fit m) := by
  have := continuous_nuisance m
  unfold fit height inward
  fun_prop

theorem continuous_bestNormal (m : Mask) : Continuous (bestNormal m) := by
  cases m with
  | free => exact continuous_nuisance (.location 0)
  | location k => exact continuous_nuisance (.location k)
  | both k => exact continuous_nuisance (.both k)

abbrev Report := V × ℝ × ℝ × (Component → ℝ)

/-- Projected optimizer, doubled gains over the best compatible normal
and the specified truth, and the four exact component flags. -/
noncomputable def result (m : Mask) (z : V) : Report :=
  (fit m z, 2 * (objective z (fit m z) - objective z (bestNormal m z)),
    2 * objective z (fit m z), flags (winner m z))

private theorem measurable_flags (m : Mask) :
    Measurable (fun z ↦ flags (winner m z)) := by
  simp_rw [winner_eq]
  simp only [apply_ite flags]
  have he : Measurable (inward m) := by unfold inward; fun_prop
  refine Measurable.ite (measurableSet_lt measurable_const he) measurable_const ?_
  by_cases h : unrestricted m = true
  · simp only [h,↓reduceIte]
    exact Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
      (Measurable.ite (measurableSet_lt (by fun_prop) measurable_const)
        measurable_const measurable_const)
  · simp only [ite_eq_right h]
    exact measurable_const

private theorem continuousAt_flags (m : Mask) {z : V} (hz : inward m z ≠ 0) (ha : z 2 ≠ 0) :
    ContinuousAt (fun v ↦ flags (winner m v)) z := by
  apply (continuous_const (y := flags (winner m z))).continuousAt.congr
  have h (f : V → ℝ) (hf : Continuous f) (hi : f z ≠ 0) :
      ∀ᶠ v : V in 𝓝 z, (f v < 0 ↔ f z < 0) ∧ (0 < f v ↔ 0 < f z) := by
    rcases lt_or_gt_of_ne hi with hi | hi
    · filter_upwards [hf.continuousAt.eventually (gt_mem_nhds hi)] with v hv
      change f v < 0 at hv
      simp [hi,hv,hi.not_gt,hv.not_gt]
    · filter_upwards [hf.continuousAt.eventually (lt_mem_nhds hi)] with v hv
      change 0 < f v at hv
      simp [hi,hv,hi.not_gt,hv.not_gt]
  filter_upwards [h (fun x ↦ x 2) (by fun_prop) ha,
    h (inward m) (by unfold inward; fun_prop) hz] with v h₂ h₃
  simp only [winner_eq,h₂.1,h₂.2,h₃.2]

private theorem continuous_values (m : Mask) :
    Continuous (fun z ↦ (fit m z, 2 * (objective z (fit m z) - objective z (bestNormal m z)),
      2 * objective z (fit m z))) := by
  have := continuous_fit m
  have hh := continuous_bestNormal m
  unfold objective bil
  fun_prop

theorem measurable_result (m : Mask) : Measurable (result m) :=
  (continuous_values m).fst.measurable.prodMk ((continuous_values m).snd.fst.measurable.prodMk
    ((continuous_values m).snd.snd.measurable.prodMk (measurable_flags m)))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

theorem joint_of_score (m : Mask) {u : ℕ → Ω → V}
    (hu : TendstoInDistribution u atTop id (fun _ ↦ P) law) :
    TendstoInDistribution (fun n ω ↦ result m (u n ω))
      atTop (result m) (fun _ ↦ P) law := by
  apply hu.comp_of_ae_continuousAt_eval (measurable_result m)
  filter_upwards [(inward_signs m).1,cubic_signs.1] with z hz ha
  have h := continuous_values m
  exact h.fst.continuousAt.prodMk (h.snd.fst.continuousAt.prodMk
    (h.snd.snd.continuousAt.prodMk (continuousAt_flags m hz ha)))

theorem joint (m : Mask) (s : IIDSample P N) :
    TendstoInDistribution (fun n ω ↦ result m (normalizedScore s score n ω))
      atTop (result m) (fun _ ↦ P) law :=
  joint_of_score m (scoreMoments.clt s)

theorem transfer (m : Mask) (s : IIDSample P N) (Y : ℕ → Ω → Report)
    (hm : ∀ n, AEMeasurable (Y n) P)
    (he : TendstoInMeasure P (fun n ω ↦ Y n ω - result m (normalizedScore s score n ω))
      atTop (fun _ ↦ 0)) :
    TendstoInDistribution Y atTop (result m) (fun _ ↦ P) law :=
  limit_of_sub_tendstoInMeasure (joint m s) hm he

theorem branch_probability {Y : ℕ → Ω → Report} {C : ℕ → Ω → Component} {m : Mask}
    (hy : TendstoInDistribution Y atTop (result m) (fun _ ↦ P) law)
    (hc : ∀ n ω, (Y n ω).2.2.2 = flags (C n ω)) (c : Component) :
    Tendsto (fun n ↦ P {ω | C n ω = c}) atTop (𝓝 (probability m c)) := by
  rw [← winner_probability]
  apply BinaryDecision.indicator_tendsto
  let f := fun r : Report ↦ r.2.2.2 c
  have hf : Continuous f := by unfold f; fun_prop
  apply (hy.continuous_comp hf).congr
  · intro n
    exact ae_of_all _ fun ω ↦ by simp only [Function.comp_apply,f,hc,flags]
  · exact ae_of_all _ fun _ ↦ rfl

theorem score_probability (m : Mask) (s : IIDSample P N) (c : Component) :
    Tendsto (fun n ↦ P {ω | winner m (normalizedScore s score n ω) = c})
      atTop (𝓝 (probability m c)) :=
  branch_probability (joint m s) (fun _ _ ↦ rfl) c

end Asymptotics.NIGNormalDecision
