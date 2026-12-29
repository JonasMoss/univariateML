module

public import Asymptotics.Families.FKMLDoubleGain
public import Asymptotics.Families.FKMLJointGainSample
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform double-critical sample comparison at fixed shapes

## Deviations
Issue #142. Both endpoints may move, with the shapes held at truth.
The comparison uses the original sample for the two smooth score sums.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem smooth_small {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |∑ j ∈ Finset.range i.1, smoothTerm c c (s.obs j i.2)| ≤ ε * criticalRate i.1 := by
  let f := smoothTerm c c
  have hf : Measurable f := by
    have hg := measurable_gap c c
    have hm := basePole_measurable c c
    unfold f smoothTerm FKMLFractional.endpointScore FKMLFractionalDensity.score
    fun_prop
  have h2 : MemLp f 2 unitLaw := by
    apply MemLp.of_bound hf.aestronglyMeasurable (5/2 + |∫ x, x⁻¹ ∂gapLaw c c|)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    unfold f
    rw [norm_eq_abs,smooth_eq hp]
    apply (abs_add_le _ _).trans
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]
    exact add_le_add_left (by gcongr; exact residual_bound (gap_unit hp)) _
  have hzero : ∫ p, f p ∂unitLaw = 0 := by
    unfold f smoothTerm
    rw [integral_sub ((endpointScore_integrable half_mem half_mem).div_const _)
      (basePole_integrable half_mem half_domain),integral_div,
      endpointScore_mean_zero half_mem half_mem,basePole_mean_zero half_mem half_domain,
      zero_div,sub_zero]
  let X := fun i ↦ f ∘ s.obs i
  have hm : (∫ w, X 0 w ∂P) = 0 :=
    ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hzero
  have hg : HasLaw id (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 Var[X 0; P].toNNReal) := ⟨aemeasurable_id,Measure.map_id⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)) (fun i ↦ (s.identDistrib i 0).comp hf)
  rw [hm] at hc
  apply highProbability_of_bounded (boundedInProbability_of_limit hc)
  intro R hR
  have ht := (Real.tendsto_sqrt_atTop.comp
    (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).eventually
      (eventually_ge_atTop (R/ε))
  filter_upwards [highProbability_atTop P ht,highProbability_atTop P
    (eventually_gt_atTop 0)] with i hi hn hb
  change R/ε ≤ √(log (i.1:ℝ)) at hi
  change ‖(√(i.1:ℝ))⁻¹ * ((∑ j ∈ Finset.range i.1, X j i.2) - (i.1:ℝ)*0)‖ ≤ R at hb
  have hp : 0 < √(i.1:ℝ) := by positivity
  rw [mul_zero,sub_zero,norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hp),
    inv_mul_le_iff₀ hp] at hb
  rw [criticalRate,sqrt_mul (by positivity : 0 ≤ (i.1:ℝ))]
  exact hb.trans ((mul_le_mul_of_nonneg_left ((div_le_iff₀ hε).mp hi) hp.le).trans_eq
    (by ring))

open Asymptotics.FKMLJoint

omit [IsProbabilityMeasure P] in
private theorem centered (y : IIDSample P (gapLaw c c)) {n : ℕ} (hn : 1 < n)
    (w : Ω) (p : ℕ → ℝ) (hy : ∀ j, y.obs j w = gap c c (p j)) (h : ℝ) :
    ∑ j ∈ Finset.range n, centeredGain c c (p j) h = gain y n w (criticalRate n*h) := by
  have hn' : 0 < n := by omega
  have hs : 0 < (n:ℝ)^c := by positivity
  rw [centeredGain_sum y hn' hy,← convert_gain y hn]
  have he : factor n * ((n:ℝ)^c*h) = criticalRate n*h := by
    unfold factor Edge.scale
    rw [one_mul,one_div,inv_inv,← mul_assoc,div_mul_cancel₀ _ hs.ne']
  rw [he]

def actual (n : ℕ) (w : Ω) (h k : ℝ) :=
  ∑ j ∈ Finset.range n, fixedGain c c (inside (s.obs j w)) h k

/-- A single high-probability event covers every feasible displacement. -/
theorem sample_bound {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h k : ℝ, |h|+|k| ≤ 1 →
      (∀ j < i.1, 0 < gap c c (inside (s.obs j i.2))+h) →
      (∀ j < i.1, 0 < gap c c (1-inside (s.obs j i.2))+k) →
      |actual s i.1 i.2 h k - poleGain s i.1 i.2
        (vec (criticalRate i.1*h,criticalRate i.1*k))| ≤
        ε * criticalRate i.1 * (|h|+|k|) + i.1 * (32*(|h|+|k|)^2) := by
  filter_upwards [smooth_small (orientedLeft s) hε,smooth_small (orientedRight s) hε,
    highProbability_atTop P (eventually_gt_atTop 1)] with i hl hr hn
  intro h k hw hh hk
  let p := fun j ↦ inside (s.obs j i.2)
  let A := fun j ↦ fixedGain c c (p j) h k
  let B := fun j ↦ centeredGain c c (p j) h + centeredGain c c (1-p j) k
  let D := fun j ↦ h*smoothTerm c c (p j) + k*smoothTerm c c (1-p j)
  let S := Finset.range i.1
  have hu : |∑ j ∈ S, (A j-B j-D j)| ≤ i.1 * (32*(|h|+|k|)^2) := by
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    apply le_trans (Finset.sum_le_sum (fun j hj ↦ fixed_bound (inside_mem (s.obs j i.2))
      (hh j (Finset.mem_range.mp hj)) (hk j (Finset.mem_range.mp hj)) hw))
    simp
  have hd : |∑ j ∈ S, D j| ≤ ε * criticalRate i.1 * (|h|+|k|) := by
    unfold D
    rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul]
    exact (add_le_add (mul_le_mul_of_nonneg_left hl (abs_nonneg h))
      (mul_le_mul_of_nonneg_left hr (abs_nonneg k))).trans_eq (by ring)
  have hb : ∑ j ∈ S, B j = poleGain s i.1 i.2
      (vec (criticalRate i.1*h,criticalRate i.1*k)) := by
    unfold S B
    rw [Finset.sum_add_distrib,centered (leftGaps s c c) hn i.2 p (fun _ ↦ rfl),
      centered (rightGaps s c c) hn i.2 (fun j ↦ 1-p j) (fun _ ↦ rfl)]
    rfl
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,hb] at hu
  rw [show actual s i.1 i.2 h k = ∑ j ∈ S, A j from rfl]
  exact (abs_sub_le _ ((∑ j ∈ S, A j) - (∑ j ∈ S, D j)) _).trans (by
    rw [sub_sub_cancel,sub_right_comm]
    exact add_le_add hd hu)

def localGain (n : ℕ) (w : Ω) (e : V) :=
  actual s n w (e 0 / criticalRate n) (e 1 / criticalRate n)

private theorem costs {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ n in atTop, 0 < criticalRate n ∧ ∀ d : ℝ, 0 ≤ d → criticalRate n*d ≤ 2*R →
      d ≤ 1 ∧ ε/(8*R)*criticalRate n*d + n*(32*d^2) ≤ ε/2 := by
  filter_upwards [criticalRate_atTop.eventually (eventually_ge_atTop (2*R)),
    (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (512*R^2/ε))] with n hn hl
  change 512*R^2/ε ≤ log (n:ℝ) at hl
  have hp : 0 < criticalRate n := by linarith
  have hl' : 0 < log (n:ℝ) := lt_of_lt_of_le (by positivity) hl
  refine ⟨hp,fun d hd hb ↦ ⟨(mul_le_mul_iff_right₀ hp).mp (by linarith),?_⟩⟩
  have ht := pow_le_pow_left₀ (mul_nonneg hp.le hd) hb 2
  rw [mul_pow,criticalRate,sq_sqrt (by positivity)] at ht
  have hq : (n:ℝ)*(32*d^2) ≤ ε/4 := by
    apply (mul_le_mul_iff_right₀ hl').mp
    linarith only [ht,(div_le_iff₀ hε).mp hl]
  have ha := mul_le_mul_of_nonneg_left hb (by positivity : 0 ≤ ε/(8*R))
  rw [show ε/(8*R)*(2*R) = ε/4 by field_simp; ring] at ha
  linarith

theorem actual_window (f : Free) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ e ∈ ends f, ‖e‖ ≤ R →
      e ∈ feasibleEnds s f i.1 i.2 ∧
      |localGain s i.1 i.2 e + endCost (scores s i.1 i.2) e| < ε := by
  filter_upwards [sample_bound s (show 0 < ε/(8*R) by positivity),
    pair_window s f hR (half_pos hε),highProbability_atTop P (costs hR hε)]
    with i hs hw hc e he hn
  obtain ⟨hf,hu⟩ := hw e he hn
  let r := criticalRate i.1
  have hp : 0 < r := hc.1
  have hb (j : Fin 2) : r * |e j / r| ≤ R := by
    rw [abs_div,abs_of_pos hp,mul_div_cancel₀ _ hp.ne']
    exact (PiLp.norm_apply_le e j).trans hn
  obtain ⟨hd,ha⟩ := hc.2 (|e 0/r|+|e 1/r|) (by positivity)
    (by rw [mul_add]; exact (add_le_add (hb 0) (hb 1)).trans_eq (by ring))
  have hx {d v : ℝ} (h : 0 < r*d+v) : 0 < d+v/r := by
    apply pos_of_mul_pos_right _ hp.le
    rwa [mul_add,mul_div_cancel₀ _ hp.ne']
  have H := (hs _ _ hd (fun j hj ↦ hx (hf.2.1 j hj))
    (fun j hj ↦ hx (hf.2.2 j hj))).trans ha
  have hv : vec (criticalRate i.1*(e 0/r),criticalRate i.1*(e 1/r)) = e := by
    rw [mul_div_cancel₀ _ hp.ne',mul_div_cancel₀ _ hp.ne']
    ext j
    fin_cases j <;> rfl
  rw [hv] at H
  refine ⟨hf,?_⟩
  unfold localGain
  exact abs_lt.mpr (by constructor <;> linarith only [abs_le.mp H,abs_lt.mp hu])

end Asymptotics.FKMLDouble
