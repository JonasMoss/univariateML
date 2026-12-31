module

public import Asymptotics.Families.FKMLContactFastScoreBounds
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Moments of the fast FKML score with the contact shape held, issue #142

Integrating the fixed-endpoint score recovers the probability displacement.
This displacement is positive at interior probabilities and vanishes at one.
-/

public section
noncomputable section
open Real MeasureTheory Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact.Fast

variable {t p : ℝ} (ht : t ∈ Ioo (1/3:ℝ) 1)

theorem J_measurable (t : ℝ) : Measurable (fun p ↦ J t (log p)) := by
  unfold J
  fun_prop

include ht

theorem J_memLp_wide : MemLp (fun p ↦ J t (log p)) 2 unitLaw := by
  obtain ⟨C,hC,h⟩ := J_bounds
  have ht0 : 0 < t := by linarith [ht.1]
  apply ((memLp_const |J t 0|).add (log_memLp.abs.const_mul C)).mono'
    (J_measurable t).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hp' := log_neg hp.1 hp.2
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope (J t) (Jx t) hp'
    (fun x _ ↦ (has_Jx ht0 x).continuousAt.continuousWithinAt)
    (fun x _ ↦ has_Jx ht0 x)
  rw [eq_div_iff (sub_pos.mpr hp').ne'] at he
  have hb := (h t ⟨by linarith [ht.1],ht.2.le⟩ x hx.2.le).1
  change |J t (log p)| ≤ |J t 0| + C * |log p|
  rw [add_comm,← sub_le_iff_le_add]
  apply (abs_sub_abs_le_abs_sub _ _).trans
  rw [abs_sub_comm,← he,abs_mul,zero_sub,abs_neg]
  exact mul_le_mul_of_nonneg_right hb (abs_nonneg _)

private theorem flux_left_contact : Tendsto (flux t 1) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h := (((hx.rpow_const (p:=t) (.inr ht0.le)).sub hx).div_const (t+1)).sub
    (tendsto_log_mul_rpow_nhdsGT_zero ht0)
  simp only [Real.zero_rpow ht0.ne',sub_zero,zero_div] at h
  have hn : Tendsto (numerator t 1) (𝓝[>] 0) (𝓝 0) := by
    apply h.congr
    intro x
    simp only [numerator,rpow_one]
    ring
  have hh := hn.abs.div_const t
  rw [abs_zero,zero_div] at hh
  apply squeeze_zero_norm' _ hh
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [flux,norm_eq_abs,abs_div,abs_of_pos (jac_pos ht0 hp)]
  apply div_le_div_of_nonneg_left (abs_nonneg _) ht0
  simp only [jac,sub_self,rpow_zero]
  exact le_mul_of_one_le_right ht0.le (le_add_of_nonneg_left (rpow_nonneg hp.1.le _))

theorem J_integral (hp : p ∈ Ioc (0:ℝ) 1) :
    (∫ u in Ioo 0 p, J t (log u)) = flux t 1 p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hi : IntervalIntegrable (fun u ↦ J t (log u)) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (fun u ↦ J t (log u)) (Ioo 0 1) volume from
      (J_memLp_wide ht).integrable (by norm_num)).mono_set (Ioo_subset_Ioo le_rfl hp.2)
  have hc : ContinuousAt (flux t 1) p := by
    change ContinuousAt (fun u ↦ flux t 1 u) p
    simp only [flux,numerator,jac,sub_self,rpow_zero,rpow_one]
    have hp' := hp.1
    apply ContinuousAt.div
    · fun_prop (disch := first | exact Or.inl hp'.ne' | positivity)
    · fun_prop (disch := first | exact Or.inl hp'.ne' | positivity)
    · positivity
  have hd (u : ℝ) (hu : u ∈ Ioo (0:ℝ) p) :
      HasDerivAt (flux t 1) (J t (log u)) u := by
    rw [← component_eq t ⟨hu.1,hu.2.le.trans hp.2⟩]
    exact flux_deriv ht0 one_pos ⟨hu.1,hu.2.trans_le hp.2⟩
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1 hd hi
    (flux_left_contact ht) hc.continuousWithinAt.tendsto
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo,sub_zero] at h

theorem J_mean_wide : (∫ p, J t (log p) ∂unitLaw) = 0 := by
  rw [unitLaw,J_integral ht ⟨one_pos,le_rfl⟩]
  simp [flux,numerator]

theorem J_pos_wide : 0 < ∫ p, J t (log p) ^ 2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (J_memLp_wide ht).integrable_sq).mp hz
  have hp : (1/2:ℝ) ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  have hu : flux t 1 (1/2) = 0 := by
    rw [← J_integral ht ⟨hp.1,hp.2.le⟩]
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 (1/2:ℝ)) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl) he] with u h
    exact sq_eq_zero_iff.mp h
  have ht0 : 0 < t := by linarith [ht.1]
  apply ne_of_gt _ hu
  apply div_pos _ (jac_pos ht0 hp)
  rw [numerator,rpow_one]
  apply sub_pos.mpr
  apply lt_of_lt_of_le (mul_neg_of_pos_of_neg (rpow_pos_of_pos hp.1 _) (log_neg hp.1 hp.2))
  exact div_nonneg (by linarith [self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le]) (by positivity)

omit ht
theorem J_memLp (ht : t ∈ Ico (1/2:ℝ) 1) : MemLp (fun p ↦ J t (log p)) 2 unitLaw :=
  J_memLp_wide ⟨by linarith [ht.1],ht.2⟩

theorem J_mean (ht : t ∈ Ico (1/2:ℝ) 1) : (∫ p, J t (log p) ∂unitLaw) = 0 :=
  J_mean_wide ⟨by linarith [ht.1],ht.2⟩

theorem J_pos (ht : t ∈ Ico (1/2:ℝ) 1) : 0 < ∫ p, J t (log p) ^ 2 ∂unitLaw :=
  J_pos_wide ⟨by linarith [ht.1],ht.2⟩

end Asymptotics.FKMLContact.Fast
