module

public import Asymptotics.Families.FKMLDoubleCompare
public import Asymptotics.Families.FKMLJointMovement
public import Asymptotics.Families.FKMLJointUniform
public import Asymptotics.Families.FKMLJointPopulation
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Integrable envelope for critical endpoint movement

## Deviations
Issue #142. On bounded critical windows both sample gaps stay above
half their true values with high probability. The logarithmic factors
are integrated observation by observation.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)

theorem half_range : c ∈ ShapeRange := by constructor <;> norm_num

def envelope (p : ℝ) := L p * (1 + (gap c c p)⁻¹ + (gap c c (1-p))⁻¹)

theorem measurable_envelope : Measurable envelope := by
  have hg := measurable_gap c c
  unfold envelope L
  fun_prop

private theorem integrable_L : Integrable L unitLaw := by
  apply L_integrable.mono' (by apply Measurable.aestronglyMeasurable; unfold L; fun_prop)
  filter_upwards with p
  rw [norm_eq_abs,abs_of_pos (L_pos p)]
  exact le_self_pow₀ (by unfold L; linarith [abs_nonneg (log p),abs_nonneg (log (1-p))])
      (by norm_num)

private theorem weighted :
    Integrable (fun p ↦ L p * (gap c c p)⁻¹) unitLaw := by
  have hi := integrable_L
  have ht : Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) * L p) (𝓝[>] 0) (𝓝 0) := by
    have h := FKMLRegular.power_zero (by norm_num : (0:ℝ) < 1/4)
    have hlog := (tendsto_log_mul_rpow_nhdsGT_zero (by norm_num : (0:ℝ) < 1/4)).abs
    have hr : Tendsto (fun p : ℝ ↦ 1-p) (𝓝[>] 0) (𝓝 1) := by
      simpa using (show Continuous (fun p : ℝ ↦ 1-p) by fun_prop).continuousAt
        (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
    have hu := (h.add hlog).add (h.mul (hr.log one_ne_zero).abs)
    simp only [abs_zero,zero_add,zero_mul] at hu
    apply hu.congr'
    filter_upwards [self_mem_nhdsWithin] with p hp
    rw [abs_mul,abs_of_pos (rpow_pos_of_pos (show 0 < p from hp) _)]
    unfold L
    ring
  let M := ∫ x, x⁻¹ ∂gapLaw c c
  apply ((pole_product half_domain hi ht).add (hi.abs.const_mul |M|)).mono'
  · have hg := measurable_gap c c
    apply Measurable.aestronglyMeasurable
    unfold L
    fun_prop
  filter_upwards with p
  simp only [Pi.add_apply,norm_eq_abs,abs_mul,basePole,poleTerm,add_zero,show 1/c-1 = 1 by norm_num,one_mul]
  rw [← add_mul,mul_comm |L p|]
  exact mul_le_mul_of_nonneg_right (by simpa only [sub_zero,M] using abs_sub_le (gap c c p)⁻¹ M 0) (abs_nonneg _)

theorem integrable_envelope : Integrable envelope unitLaw := by
  have h := reflected weighted
  simp only [L_flip] at h
  have hi := integrable_L
  unfold envelope
  simp only [mul_add,mul_one]
  exact (hi.add weighted).add h

private theorem side {p h : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) (hh : |h| ≤ gap c c p/2) :
    let y := gap c c p
    0 < y+h ∧ |log y| + |log (y+h)| ≤ 4+2*|log p| ∧ (y+h)⁻¹ ≤ 2*y⁻¹ := by
  let y := gap c c p
  have hy : p ≤ y := (gap_power_sandwich half_range half_range hp).1
  have h0 := hp.1.trans_le hy
  have h1 : y < 2 := by simpa [y,show (1:ℝ)+1=2 by norm_num] using (gap_inside half_mem.1 half_mem.1 hp).2
  change |h| ≤ y/2 at hh
  rw [abs_le] at hh
  have ha {x : ℝ} (hx : y/2 ≤ x) (hx' : x ≤ 3) : |log x| ≤ 2+|log p| := by
    have ht : p/2 ≤ x := by linarith
    have hu := log_le_log (half_pos hp.1) ht
    rw [log_div hp.1.ne' (by norm_num)] at hu
    rw [abs_le]
    constructor
    · linarith [log_le_sub_one_of_pos (by norm_num : (0:ℝ)<2),neg_le_abs (log p)]
    · linarith [log_le_sub_one_of_pos ((half_pos hp.1).trans_le ht),abs_nonneg (log p)]
  have hb : y/2 ≤ y+h := by linarith
  refine ⟨(half_pos h0).trans_le hb,?_,?_⟩
  · change |log y| + |log (y+h)| ≤ _
    linarith [ha (half_le_self h0.le) (by linarith),ha hb (by linarith)]
  exact (inv_anti₀ (half_pos h0) hb).trans_eq (by rw [inv_div,div_eq_mul_inv])

theorem envelope_bound {p h k : ℝ} (hp : p ∈ Ioo (0:ℝ) 1)
    (hh : |h| ≤ gap c c p/2) (hk : |k| ≤ gap c c (1-p)/2) :
    let y := gap c c p
    let z := gap c c (1-p)
    0 < y+h ∧ 0 < z+k ∧
    (1+|log y|+|log z|+|log (y+h)|+|log (z+k)|) *
      (1+y⁻¹+z⁻¹+(y+h)⁻¹+(z+k)⁻¹) ≤ 27*envelope p := by
  have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  obtain ⟨hl,ha,hb⟩ := side hp hh
  obtain ⟨hr,hd,he⟩ := side hp' hk
  have hy := (gap_inside half_mem.1 half_mem.1 hp).1
  have hz := (gap_inside half_mem.1 half_mem.1 hp').1
  refine ⟨hl,hr,?_⟩
  unfold envelope
  rw [show ∀ a b : ℝ, 27*(a*b) = 9*a*(3*b) by intro _ _; ring]
  apply mul_le_mul
  · unfold L; linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
  · linarith
  · positivity
  exact mul_nonneg (by norm_num) (L_pos _).le

end Asymptotics.FKMLDouble
