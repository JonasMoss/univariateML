module

public import Asymptotics.Families.FKMLContactTripleInfo
public import Asymptotics.Families.FKMLFastDerivative
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular FKML scores with a varying contact shape, issue #142

Physical scale, contact shape and opposite shape serve as coordinates.
The location is adjusted to keep the contact endpoint fixed. This
subtracts the location score from the contact shape score and cancels
the boundary contribution to its mean.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

abbrev V := EuclideanSpace ℝ (Fin 3)

def contactScore (t p : ℝ) := leftScore 1 t p - locationScore 1 t p

def scores (t p : ℝ) : V := !₂[anchoredScore t p,contactScore t p,rightScore 1 t p]

def info (t : ℝ) := scoreCovariance unitLaw (scores t)

variable {t p : ℝ}

theorem contact_measurable (t : ℝ) : Measurable (contactScore t) := by
  apply (measurable_leftScore 1 t).sub
  unfold locationScore contribution
  fun_prop

theorem scores_measurable (t : ℝ) : Measurable (scores t) := by
  change Measurable (WithLp.toLp 2 ∘ fun p ↦ ![anchoredScore t p,contactScore t p,rightScore 1 t p])
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i
  · exact anchored_measurable t
  · exact contact_measurable t
  · exact (measurable_leftScore t 1).comp (measurable_const.sub measurable_id)

theorem scores_inner (t p : ℝ) (v : V) :
    ⟪scores t p,v⟫ =
      anchoredScore t p*v 0 + contactScore t p*v 1 + rightScore 1 t p*v 2 := by
  simp [scores,PiLp.inner_apply,Fin.sum_univ_succ]
  ring

theorem contact_eq (t p : ℝ) : contactScore t p =
    log p * displacement 1 t p + (velocity 1 p-1) * locationScore 1 t p := by
  simp [contactScore,leftScore]
  ring

theorem contact_velocity (hp : p ∈ Ioo (0:ℝ) 1) :
    velocity 1 p-1 = p*log p-p := by
  rw [FKMLMixed.fast_velocity one_pos hp]
  simp
  ring

theorem velocity_near_zero : Tendsto (fun p ↦ velocity 1 p-1) (𝓝[>] 0) (𝓝 0) := by
  have h := (tendsto_log_mul_rpow_nhdsGT_zero one_pos).sub
    (nhdsWithin_le_nhds : Tendsto id (𝓝[>] (0:ℝ)) (𝓝 0))
  rw [sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [contact_velocity hp,rpow_one,mul_comm]

theorem displacement_cont (t : ℝ) : ContinuousAt (displacement 1 t) 0 := by
  unfold displacement
  simp only [sub_self,rpow_zero]
  fun_prop (disch := norm_num)

theorem location_cont (t : ℝ) : ContinuousAt (locationScore 1 t) 0 := by
  unfold locationScore contribution
  simp only [sub_self,rpow_zero,zero_mul,zero_div,sub_zero]
  fun_prop (disch := norm_num)

theorem velocity_bound (hp : p ∈ Ioo (0:ℝ) 1) : |velocity 1 p-1| ≤ 1 := by
  rw [contact_velocity hp,abs_le]
  have h := log_le_sub_one_of_pos (inv_pos.mpr hp.1)
  rw [log_inv] at h
  have h' := mul_le_mul_of_nonneg_left h hp.1.le
  rw [mul_sub,mul_inv_cancel₀ hp.1.ne'] at h'
  constructor <;> linarith [mul_neg_of_pos_of_neg hp.1 (log_neg hp.1 hp.2),hp.1]

theorem location_memLp (ht : t < 1/2) : MemLp (locationScore 1 t) 2 unitLaw := by
  rw [show locationScore 1 t = contribution t 1 ∘ (fun p ↦ 1-p) by
    ext; simp [locationScore,contribution]]
  exact (contribution_memLp ht).comp_measurePreserving reflection

theorem contact_memLp (ht : t < 1/2) : MemLp (contactScore t) 2 unitLaw := by
  apply (FKMLJoint.log_memLp.abs.add (location_memLp ht).abs).mono'
    (contact_measurable t).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [norm_eq_abs,contact_eq]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul]
  have hD : |displacement 1 t p| ≤ 1 := by
    simp only [displacement,sub_self,rpow_zero,abs_neg,abs_inv]
    apply inv_le_one_of_one_le₀
    exact (le_add_of_nonneg_right (rpow_nonneg (sub_pos.mpr hp.2).le _)).trans (le_abs_self _)
  exact add_le_add (mul_le_of_le_one_right (abs_nonneg _) hD)
    (mul_le_of_le_one_left (abs_nonneg _) (velocity_bound hp))

theorem contact_mean (ht : t < 1/2) : ∫ p, contactScore t p ∂unitLaw = 0 := by
  let f := fun p ↦ (velocity 1 p-1)*displacement 1 t p
  have hd (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) : HasDerivAt f (contactScore t p) p := by
    rw [contact_eq]
    simpa only [sub_self,rpow_zero,one_mul] using!
      (((velocity_deriv ⟨hp.1,hp.2.le⟩ 1).sub_const 1).mul
        (displacement_deriv (a:=1) (b:=t) hp))
  have hl : Tendsto f (𝓝[>] 0) (𝓝 0) := by
    simpa only [zero_mul] using velocity_near_zero.mul
      ((displacement_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
  have hr : Tendsto f (𝓝[<] 1) (𝓝 0) := by
    have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
      rw [tendsto_nhdsWithin_iff]
      constructor
      · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
          (x:=1)).continuousWithinAt (s:=Iio 1) |>.tendsto
      filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
    have hD : Tendsto (displacement 1 t) (𝓝[<] 1) (𝓝 0) := by
      unfold displacement
      simpa [Function.comp_def,displacement,add_comm] using
        (left_limit (a:=t) (b:=1) (by linarith)).comp hf
    have hv := ((velocity_deriv ⟨zero_lt_one,le_rfl⟩ 1).continuousAt.continuousWithinAt
      (s:=Iio 1)).tendsto
    simpa only [mul_zero] using (hv.sub_const 1).mul hD
  have hi : IntervalIntegrable (contactScore t) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (contact_memLp ht).integrable one_le_two
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hd hi hl hr
  rwa [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at h

end Asymptotics.FKMLContact.Vector
