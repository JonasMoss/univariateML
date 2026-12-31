module

public import Asymptotics.Families.FKMLCriticalJoint
public import Asymptotics.Families.FKMLJointInformation
import all Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed moments at the double-critical FKML point

## Deviations
Issue #142. Both poles are computed from a single quantile draw.
Their product is integrable even though neither pole is square integrable.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

theorem half_closed : (1/2:ℝ) ∈ Ico (1/2) 1 := by constructor <;> norm_num
theorem half_domain : (1/2:ℝ) ∈ Icc (-1) 1 := by constructor <;> norm_num

def pole := basePole (1/2) (1/2)
def shape := central (1/2) (1/2)

theorem shape_moments : ScoreMoments unitLaw shape (info (1/2) (1/2)) :=
  moments_closed half_closed half_closed

theorem reflected {g : ℝ → ℝ} (hg : Integrable g unitLaw) :
    Integrable (fun p ↦ g (1-p)) unitLaw :=
  (FKMLJoint.flip.integrable_comp hg.aestronglyMeasurable).mpr hg

theorem poles_cross :
    Integrable (fun p ↦ |pole p| * |pole (1-p)|) unitLaw := by
  apply pole_product half_domain (reflected (basePole_integrable half_mem half_domain))
  let M := ∫ x, x⁻¹ ∂gapLaw (1/2) (1/2)
  have h := (FKMLRegular.power_zero (by norm_num : (0:ℝ) < 1/4)).mul_const (2+|M|)
  rw [zero_mul] at h
  apply squeeze_zero_norm' _ h
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0:ℝ) < 1/2)] with p hp
  have hx := hp.1
  have hy : 0 < 1-p := by linarith [hp.2]
  have hg : 1/2 ≤ gap (1/2) (1/2) (1-p) := by
    refine (show 1/2 ≤ 1-p by linarith [hp.2]).trans
      ((self_le_rpow_of_le_one hy.le (by linarith) half_mem.2.le).trans
        (power_le_gap half_mem.1 half_domain ⟨hy.le,by linarith⟩))
  rw [norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hx _)]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rw [basePole,poleTerm,add_zero,show 1/(1/2:ℝ)-1 = 1 by norm_num,one_mul]
  apply (abs_sub _ _).trans
  rw [abs_of_pos (inv_pos.mpr (by linarith : 0 < gap (1/2) (1/2) (1-p)))]
  exact add_le_add_left ((inv_anti₀ (by norm_num) hg).trans (by norm_num)) _

private theorem scaled_shape {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) • central (1/2) t p) (𝓝[>] 0) (𝓝 0) := by
  have h := FKMLRegular.power_zero (by norm_num : (0:ℝ) < 1/4)
  have hlog := (tendsto_log_mul_rpow_nhdsGT_zero (by norm_num : (0:ℝ) < 1/4)).abs
  rw [abs_zero] at hlog
  have hr : Tendsto (fun p : ℝ ↦ 1-p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1-p) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  have hl := ((h.mul_const 10).add (hlog.mul_const 7))
  have hu := h.mul (((hr.log one_ne_zero).abs.const_mul 7).const_add 10)
  simp only [zero_mul,zero_add] at hl hu
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ) |>.tendsto (0 : Fin 2 → ℝ)).comp
    (f := fun p ↦ WithLp.ofLp (p ^ ((1:ℝ)/4) • central (1/2) t p))
  rw [tendsto_pi_nhds]
  intro i
  fin_cases i
  · apply squeeze_zero_norm' _ hl
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    change ‖p ^ ((1:ℝ)/4) * component (1/2) t p‖ ≤ _
    rw [norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hp.1 _), abs_mul,
      abs_of_pos (rpow_pos_of_pos hp.1 _)]
    linarith only [mul_le_mul_of_nonneg_left (component_bound_closed half_closed ht hp)
      (rpow_pos_of_pos hp.1 ((1:ℝ)/4)).le]
  apply squeeze_zero_norm' _ hu
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  change ‖p ^ ((1:ℝ)/4) * component t (1/2) (1-p)‖ ≤ _
  rw [norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hp.1 _)]
  exact mul_le_mul_of_nonneg_left (component_bound_closed ht half_closed
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩) (rpow_pos_of_pos hp.1 _).le

theorem critical_shape_cross {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) :
    Integrable (fun p ↦ |basePole (1/2) t p| * |‖central (1/2) t p‖|) unitLaw := by
  apply pole_product ⟨by linarith [ht.1],ht.2.le⟩
    ((moments_closed half_closed ht).memLp.integrable one_le_two).norm
  have h := (scaled_shape ht).norm
  rw [norm_zero] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with p hp
  rw [norm_smul,norm_eq_abs,abs_of_pos (rpow_pos_of_pos (show 0 < p from hp) _)]

theorem shape_cross : Integrable (fun p ↦ |pole p| * |‖shape p‖|) unitLaw :=
  critical_shape_cross half_closed

theorem reflected_cross : Integrable (fun p ↦ |pole (1-p)| * |‖shape p‖|) unitLaw := by
  have h (p : ℝ) : ‖shape (1-p)‖ = ‖shape p‖ := by
    simp [shape,central,vec,score,EuclideanSpace.norm_eq,Fin.sum_univ_two,add_comm]
  simpa only [h] using reflected shape_cross

end Asymptotics.FKMLDouble
