module

public import Asymptotics.Families.GenBetaRidgeScore
public import Asymptotics.Face.BoundProbability
import Asymptotics.Families.CuspChaining
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

/-! # The shape score at bounded powers

Write the desingularized kernel as the logarithm of an integral. Comparing
integrands gives a Lipschitz estimate across all nonnegative powers, including
the gamma limit at zero. The anchored chaining argument yields a uniform
quadratic tail bound on the normalized score over each bounded interval.

## Deviations

The pointwise estimates use positive observations. The score is centered
under the standard exponential law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
open scoped NNReal ENNReal

namespace Asymptotics.GenBetaRidge
noncomputable section

variable {a b y : ℝ}

/-- Removing the additive term log a extends the kernel to zero power. -/
def compactKernel (a y : ℝ) : ℝ := if a = 0 then log y else kernel (a*y) - log a

/-- The centered shape statistic, including the gamma endpoint. -/
def compactScore (a y : ℝ) : ℝ :=
  compactKernel a y - ∫ x, compactKernel a x ∂expMeasure 1

private theorem compactKernel_repr (ha : 0 ≤ a) (hy : 0 < y) :
    0 < (∫ t in (0:ℝ)..y, exp (-a*t)) ∧
    compactKernel a y = log (∫ t in (0:ℝ)..y, exp (-a*t)) := by
  rcases ha.eq_or_lt with h|h
  · subst a
    simp [compactKernel, hy]
  have hp : 0 < 1 - exp (-(a*y)) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_lt_zero.mpr (mul_pos h hy)))
  have he : (∫ t in (0:ℝ)..y, exp (-a*t)) = (1 - exp (-(a*y))) / a := by
    rw [intervalIntegral.integral_comp_mul_left exp (neg_ne_zero.mpr h.ne'),
      integral_exp, mul_zero, exp_zero, neg_mul, smul_eq_mul]
    ring
  rw [he, log_div hp.ne' h.ne']
  exact ⟨div_pos hp h, by simp [compactKernel, kernel, h.ne']⟩

private theorem compactKernel_sub (ha : 0 ≤ a) (hb : 0 ≤ b) (hy : 0 < y) :
    compactKernel a y - compactKernel b y ≤ y * |a-b| := by
  obtain ⟨ha', ea⟩ := compactKernel_repr ha hy
  obtain ⟨hb', eb⟩ := compactKernel_repr hb hy
  have hi : (∫ t in (0:ℝ)..y, exp (-a*t)) ≤
      exp (y * |a-b|) * (∫ t in (0:ℝ)..y, exp (-b*t)) := by
    rw [← intervalIntegral.integral_const_mul]
    refine intervalIntegral.integral_mono_on hy.le
      (Continuous.intervalIntegrable (by fun_prop) _ _)
      (Continuous.intervalIntegrable (by fun_prop) _ _) ?_
    intro t ht
    rw [← exp_add, exp_le_exp]
    have h : b-a ≤ |a-b| := by rw [abs_sub_comm]; exact le_abs_self _
    linarith [mul_le_mul h ht.2 ht.1 (abs_nonneg _)]
  have hl := log_le_log ha' hi
  rw [log_mul (exp_pos _).ne' hb'.ne', log_exp] at hl
  rw [ea, eb]
  linarith

theorem compactKernel_lip (ha : 0 ≤ a) (hb : 0 ≤ b) (hy : 0 < y) :
    |compactKernel a y - compactKernel b y| ≤ y * |a-b| := by
  have h := compactKernel_sub hb ha hy
  rw [abs_sub_comm] at h
  exact abs_le.mpr ⟨by linarith, compactKernel_sub ha hb hy⟩

theorem compactKernel_lipschitz (hy : 0 < y) :
    LipschitzOnWith ⟨y, hy.le⟩ (fun a ↦ compactKernel a y) (Ici 0) := by
  apply LipschitzOnWith.of_dist_le_mul
  intro a ha b hb
  simp only [Real.dist_eq]
  exact compactKernel_lip ha hb hy

theorem compactKernel_memLp (ha : 0 ≤ a) (p : ℝ≥0) :
    MemLp (compactKernel a) p (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  rcases ha.eq_or_lt with h|h
  · subst a
    simpa [show compactKernel 0 = log by ext; simp [compactKernel]] using
      memLp_log_expMeasure (r := 1) one_pos p
  have hm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior h) p
  have he : compactKernel a = fun y ↦ kernel (a*y) - log a := by
    ext y
    simp [compactKernel, h.ne']
  rw [he]
  exact hm.sub (memLp_const _)

theorem compactKernel_integrable (ha : 0 ≤ a) :
    Integrable (compactKernel a) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  exact (compactKernel_memLp ha 1).integrable (by norm_num)

theorem compactScore_memLp (ha : 0 ≤ a) (p : ℝ≥0) :
    MemLp (compactScore a) p (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  exact (compactKernel_memLp ha p).sub (memLp_const _)

theorem compactScore_centered (ha : 0 ≤ a) :
    (∫ y, compactScore a y ∂expMeasure 1) = 0 := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  unfold compactScore
  rw [integral_sub (compactKernel_integrable ha) (integrable_const _)]
  simp

theorem compactScore_zero (y : ℝ) :
    compactScore 0 y = log y + Real.eulerMascheroniConstant := by
  simp [compactScore, compactKernel, integral_log_expMeasure one_pos]

theorem compactScore_eq (ha : 0 < a) (y : ℝ) :
    compactScore a y = kernel (a*y) + center (1/a) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2
  simp only [compactScore, compactKernel, ite_eq_right ha.ne']
  rw [integral_sub (hm.integrable (by norm_num)) (integrable_const _), kernel_mean ha]
  simp

theorem compactScore_lip (ha : 0 ≤ a) (hb : 0 ≤ b) (hy : 0 < y) :
    |compactScore a y - compactScore b y| ≤ (y+1) * |a-b| := by
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure 1) := by
    simpa using integrable_pow_expMeasure (r := 1) one_pos 1
  have h : |(∫ x, compactKernel a x ∂expMeasure 1) -
      (∫ x, compactKernel b x ∂expMeasure 1)| ≤ |a-b| := by
    rw [← integral_sub (compactKernel_integrable ha) (compactKernel_integrable hb),
      ← Real.norm_eq_abs]
    refine (norm_integral_le_of_norm_le (hi.mul_const |a-b|) ?_).trans_eq ?_
    · filter_upwards [ae_pos_expMeasure 1] with x hx
      rw [Real.norm_eq_abs]
      exact compactKernel_lip ha hb hx
    · rw [integral_mul_const, integral_id_expMeasure one_pos, inv_one, one_mul]
  unfold compactScore
  rw [sub_sub_sub_comm, add_mul, one_mul]
  exact (abs_sub _ _).trans (add_le_add (compactKernel_lip ha hb hy) h)

theorem compactScore_lipschitz (hy : 0 < y) :
    LipschitzOnWith ⟨y+1, by positivity⟩ (fun a ↦ compactScore a y) (Ici 0) := by
  apply LipschitzOnWith.of_dist_le_mul
  intro a ha b hb
  simp only [Real.dist_eq]
  exact compactScore_lip ha hb hy

theorem compactScore_measurable (a : ℝ) : Measurable (compactScore a) := by
  apply Measurable.sub_const
  unfold compactKernel kernel
  by_cases h : a = 0 <;> simp only [h, ↓reduceIte] <;> fun_prop

open Chaining
local notation "W" => Metric.closedBall (0:ℝ) 1
local notation "Q" => expMeasure 1

/- Walk from the zero function to the gamma score, then from the gamma
score through all powers up to A. This permits a single anchored chaining
estimate, even though the score at power zero is nontrivial. -/
private def powerIndex (A : ℝ) (t : W) := A * max (2*(t:ℝ)-1) 0
private def ramp (t : W) := min (2*(t:ℝ)-1) 0
private def pathScore (A : ℝ) (t : W) := (Ioi (0:ℝ)).indicator
  (fun y ↦ compactScore (powerIndex A t) y + ramp t * compactScore 0 y)

private def pathBound (A y : ℝ) := (y+1)*(2*A) + 2*‖compactScore 0 y‖

variable {A : ℝ}

private theorem powerIndex_nonneg (hA : 0 < A) (t : W) : 0 ≤ powerIndex A t :=
  mul_nonneg hA.le (le_max_right _ _)

private theorem path_lip (hA : 0 < A) (u v : W) (hy : 0 < y) :
    |pathScore A u y - pathScore A v y| ≤ pathBound A y * dist u v := by
  have hd : dist (2*(u:ℝ)-1) (2*(v:ℝ)-1) = 2*dist u v := by
    rw [Subtype.dist_eq, Real.dist_eq, Real.dist_eq, show 2*(u:ℝ)-1-(2*(v:ℝ)-1) =
        2*((u:ℝ)-v) by ring, abs_mul, abs_of_pos (by norm_num : (0:ℝ)<2)]
  have hp : |powerIndex A u - powerIndex A v| ≤ (2*A)*dist u v := by
    have h := (LipschitzWith.id.max_const 0).dist_le_mul (2*(u:ℝ)-1) (2*(v:ℝ)-1)
    rw [hd, NNReal.coe_one, one_mul, Real.dist_eq] at h
    unfold powerIndex
    rw [← mul_sub, abs_mul, abs_of_pos hA, mul_comm 2 A, mul_assoc]
    exact mul_le_mul_of_nonneg_left h hA.le
  have hr : |ramp u - ramp v| ≤ 2*dist u v := by
    have h := (LipschitzWith.id.min_const 0).dist_le_mul (2*(u:ℝ)-1) (2*(v:ℝ)-1)
    rw [hd, NNReal.coe_one, one_mul, Real.dist_eq] at h
    exact h
  simp only [pathScore, indicator_of_mem (mem_Ioi.mpr hy)]
  rw [add_sub_add_comm, ← sub_mul]
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  refine (add_le_add ((compactScore_lip (powerIndex_nonneg hA u)
    (powerIndex_nonneg hA v) hy).trans (mul_le_mul_of_nonneg_left hp (by positivity)))
    (mul_le_mul_of_nonneg_right hr (abs_nonneg _))).trans_eq ?_
  rw [pathBound, Real.norm_eq_abs]
  ring

private theorem path_mean (hA : 0 < A) (t : W) :
    (∫ x, pathScore A t x ∂Q) = 0 := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hp := powerIndex_nonneg hA t
  have h (a : ℝ) (ha : 0 ≤ a) : Integrable (compactScore a) Q :=
    (compactScore_memLp ha 1).integrable (by norm_num)
  have he : pathScore A t =ᵐ[Q] (fun y ↦ compactScore (powerIndex A t) y +
      ramp t * compactScore 0 y) := by
    filter_upwards [ae_pos_expMeasure 1] with x hx
    exact indicator_of_mem (mem_Ioi.mpr hx) _
  rw [integral_congr_ae he, integral_add (h _ hp) ((h _ le_rfl).const_mul _),
    integral_const_mul, compactScore_centered hp, compactScore_centered le_rfl]
  simp

private theorem pathBound_memLp (A : ℝ) : MemLp (pathBound A) 2 Q := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hs : MemLp (compactScore 0) 2 Q := by simpa using compactScore_memLp le_rfl 2
  exact (((memLp_id_expMeasure one_pos).add (memLp_const 1)).mul_const _).add
    (hs.norm.const_mul _)

private theorem path_memLp (hA : 0 < A) (t : W) : MemLp (pathScore A t) 2 Q := by
  have hs (a : ℝ) (ha : 0 ≤ a) : MemLp (compactScore a) 2 Q := by
    simpa using compactScore_memLp ha 2
  exact ((hs _ (powerIndex_nonneg hA t)).add ((hs _ le_rfl).const_mul _)).indicator
    measurableSet_Ioi.nullMeasurableSet

private theorem path_index (hA : 0 < A) (ha : a ∈ Icc 0 A) :
    ∃ t : W, ∀ y : ℝ, 0 < y → pathScore A t y = compactScore a y := by
  have hl : 0 ≤ a/A := div_nonneg ha.1 hA.le
  have hu : a/A ≤ 1 := (div_le_one hA).mpr ha.2
  let t : W := ⟨(a/A + 1)/2, by
    rw [Metric.mem_closedBall, Real.dist_eq, sub_zero, abs_le]
    constructor <;> linarith⟩
  have ht : 2*(t:ℝ)-1 = a/A := by dsimp [t]; ring
  have hp : powerIndex A t = a := by
    rw [powerIndex, ht, max_eq_left hl]
    field_simp
  refine ⟨t,fun y hy ↦ ?_⟩
  rw [pathScore, indicator_of_mem (mem_Ioi.mpr hy), hp, ramp, ht, min_eq_right hl,
    zero_mul, add_zero]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The normalized compact score is uniformly tight, including the gamma
endpoint. The same outer probability bound holds at every sample size. -/
theorem compactScore_tail (s : IIDSample P Q) (hA : 0 < A) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ n (r : ℝ), 0 < r →
      P {ω | ∃ a ∈ Icc 0 A, r ≤ |normalizedScore s (compactScore a) n ω|} ≤
        ENNReal.ofReal (C/r^2) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  obtain ⟨C,hC,h⟩ := scalar_power_shell_tail (by norm_num : (1:ℝ)<2) s
  let L : ℝ≥0 := ⟨∫ y, pathBound A y ^ 2 ∂Q, integral_nonneg (fun _ ↦ sq_nonneg _)⟩
  refine ⟨C.toReal * L, by positivity, ?_⟩
  intro n r hr
  have hm (t : W) : Measurable (pathScore A t) :=
    ((compactScore_measurable _).add ((compactScore_measurable _).const_mul _)).indicator
      measurableSet_Ioi
  have hi (u v : W) : (∫ x, (pathScore A u x - pathScore A v x)^2 ∂Q) ≤
      (L:ℝ) * dist u v ^ (2:ℝ) := by
    rw [rpow_two]
    change _ ≤ (∫ y, pathBound A y ^ 2 ∂Q) * _
    rw [← integral_mul_const]
    refine integral_mono_ae ((path_memLp hA u).sub (path_memLp hA v)).integrable_sq
      ((pathBound_memLp A).integrable_sq.mul_const _) ?_
    filter_upwards [ae_pos_expMeasure 1] with x hx
    rw [← mul_pow, ← sq_abs (pathScore A u x - pathScore A v x)]
    exact pow_le_pow_left₀ (abs_nonneg _) (path_lip hA u v hx) _
  have ho (x : ℝ) : Continuous (fun t ↦ pathScore A t x) := by
    by_cases hx : 0 < x
    · have hb : 0 ≤ pathBound A x := by unfold pathBound; positivity
      apply LipschitzWith.continuous (K := ⟨pathBound A x,hb⟩)
      apply LipschitzWith.of_dist_le_mul
      intro u v
      rw [Real.dist_eq]
      exact path_lip hA u v hx
    simp [pathScore, hx, continuous_const]
  have hc (k : ℕ) (ω : Ω) : Continuous (fun t ↦ empiricalProcess s (pathScore A) k t ω) := by
    simp only [empiricalProcess, normalizedScore, path_mean hA, sub_zero, smul_eq_mul]
    exact continuous_const.mul (continuous_finsetSum _ fun i _ ↦ ho (s.obs i ω))
  have hz (x : ℝ) : pathScore A ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x = 0 := by
    simp [pathScore, powerIndex, ramp, indicator]
  have ht := h (pathScore A) L hm (path_memLp hA) hi hc hz n r hr
  refine (measure_mono_ae ?_).trans (ht.trans_eq ?_)
  · have hp : ∀ᵐ ω ∂P, ∀ j, 0 < s.obs j ω :=
      ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (p := fun y ↦ 0 < y) (by fun_prop)).mpr
        (ae_pos_expMeasure 1)
    filter_upwards [hp] with ω hw
    rintro ⟨a,ha,hbad⟩ hgood
    obtain ⟨t,he⟩ := path_index hA ha
    have he' : empiricalProcess s (pathScore A) n t ω =
        normalizedScore s (compactScore a) n ω := by
      simp only [empiricalProcess, normalizedScore, path_mean hA, sub_zero, he _ (hw _)]
    exact hbad.not_gt (he' ▸ hgood t)
  rw [ENNReal.ofReal_div_of_pos (sq_pos_of_pos hr), ENNReal.ofReal_pow hr.le,
    ENNReal.ofReal_mul ENNReal.toReal_nonneg, ENNReal.ofReal_toReal hC.ne,
    ENNReal.ofReal_coe_nnreal]

open Face

/-- Every diverging envelope covers all powers in the fixed interval
with probability tending to one. -/
theorem compactScore_small (s : IIDSample P Q) (hA : 0 < A)
    {R : ℕ → ℝ} (hR : Tendsto R atTop atTop) :
    ∀ᶠ i in highProbability P, ∀ a ∈ Icc 0 A,
      |normalizedScore s (compactScore a) i.1 i.2| ≤ R i.1 := by
  obtain ⟨C, _, h⟩ := compactScore_tail s hA
  rw [highProbability_iff]
  have ht : Tendsto (fun n ↦ ENNReal.ofReal (C/(R n)^2)) atTop (𝓝 0) := by
    simpa only [ENNReal.ofReal_zero, Function.comp_def] using ENNReal.tendsto_ofReal
      (tendsto_const_nhds.div_atTop (a := C) ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hR))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hR.eventually (eventually_gt_atTop 0)] with n hn
  refine (measure_mono ?_).trans (h n _ hn)
  intro w hw
  change ¬ ∀ a ∈ Icc 0 A, |normalizedScore s (compactScore a) n w| ≤ R n at hw
  push Not at hw
  obtain ⟨a,ha,hh⟩ := hw
  exact ⟨a,ha,hh.le⟩

omit [IsProbabilityMeasure P] in
theorem compactScore_normalized (s : IIDSample P Q) (ha : 0 < a) (n : ℕ) (w : Ω) :
    normalizedScore s (compactScore a) n w =
      shapeSum (fun j : Fin n ↦ s.obs j w) a / sqrt n := by
  simp only [normalizedScore, smul_eq_mul, compactScore_eq ha, shapeSum,
    ← Fin.sum_univ_eq_sum_range, div_eq_inv_mul]

theorem compact_shape_small (s : IIDSample P Q) (hA : 0 < A)
    {R : ℕ → ℝ} (hR : Tendsto R atTop atTop) :
    ∀ᶠ i in highProbability P, ∀ a ∈ Ioc 0 A,
      |shapeSum (fun j : Fin i.1 ↦ s.obs j i.2) a / sqrt i.1| ≤ R i.1 := by
  filter_upwards [compactScore_small s hA hR] with i hi a ha
  rw [← compactScore_normalized s ha.1]
  exact hi a ⟨ha.1.le,ha.2⟩

end
end Asymptotics.GenBetaRidge
end
