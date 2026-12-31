module

public import Asymptotics.Families.FKMLContactGapFastTransfer
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Conditional joint FKML transfer at the critical and fractional rates, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact.Fast

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2:ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem critical_triple_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locScaleOpposite Q)
    (hY : TendstoInMeasure P (fun n w ↦ criticalRate n * tripleShift s c Q n w -
      FKMLCritical.reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0))
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-c) -
      normalizedScore s (S c) n w / info c) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      criticalRate n * tripleShift s c Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-c))) atTop (target c) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (gaussianReal 0 (info c).toNNReal))) := by
  refine triple_transfer s (Z:=id) (a:=criticalRate) FKMLDouble.half_closed hm h ?_ ?_ ?_ he
  · filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ) < n := by exact_mod_cast hn
    exact sqrt_pos.mpr (mul_pos (by positivity) (log_pos hn'))
  · apply (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp
      tendsto_natCast_atTop_atTop)).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change (√(log (n:ℝ)))⁻¹ = _
    rw [criticalRate,Real.sqrt_mul (by positivity : 0 ≤ (n:ℝ)),div_eq_mul_inv,mul_inv,
      ← mul_assoc,mul_inv_cancel₀ (by positivity),one_mul]
  have hl := critical_score_joint s
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦ (hl.forall_aemeasurable n).fst.prodMk
    ((aemeasurable_const.mul (shift_meas s hm c n)).prodMk
      (hl.forall_aemeasurable n).snd.snd)) ?_
  rw [tendstoInMeasure_iff_norm] at hY ⊢
  intro ε hε
  simpa only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,
    max_eq_right (norm_nonneg _),max_eq_left (norm_nonneg _)] using hY ε hε

theorem fractional_triple_of_error (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t * tripleShift s t Q i.1 i.2) ε)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      normalizedScore s (S t) n w / info t) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t * tripleShift s t Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ × ℝ ↦ target t (z.2.1,poissonRoot (1/t) z.1,z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (info t).toNNReal))) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  refine triple_transfer s (a:=fun n ↦ (n:ℝ)^t)
    (Z:=fun z : PoissonSpace × ℝ × ℝ ↦ (z.2.1,poissonRoot (1/t) z.1,z.2.2)) ht' hm h ?_ ?_ ?_ he
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  · apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn : (0:ℝ)<n),sqrt_eq_rpow]
  have hl := fractional_transfer s ht (S_measurable t) (S_memLp ht') (clt s ht')
    (Y:=fun n w ↦ (n:ℝ)^t * tripleShift s t Q n w)
    (fun n ↦ aemeasurable_const.mul (shift_meas s hm t n)) hY
  exact hl.continuous_comp (show Continuous
    (fun x : (ℝ × ℝ) × ℝ × ℝ ↦ (x.2.1,x.1.1,x.2.2)) by fun_prop)

theorem critical_triple_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c locScaleOpposite Q)
    (hY : TendstoInMeasure P (fun n w ↦ criticalRate n *
      tripleShift (orientedRight s) c (FKMLTransition.reflected Q) n w -
      FKMLCritical.reference (rightGaps (orientedRight s) 1 c) n w) atTop (fun _ ↦ 0))
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.1-c) -
      normalizedScore (orientedRight s) (S c) n w / info c) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      criticalRate n * tripleShift (orientedRight s) c (FKMLTransition.reflected Q) n w,
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.1-c))) atTop (mirror ∘ target c) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (gaussianReal 0 (info c).toNNReal))) := by
  have hl := critical_triple_of_error (orientedRight s)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hY he
  refine (hl.continuous_comp (show Continuous mirror by unfold mirror; fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,mirror,FKMLTransition.reflected,FKMLTransition.reflectChart,
    Prod.mk.injEq,true_and,and_true]
  ring

theorem fractional_triple_right_of_error (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScaleOpposite Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps (orientedRight s) 1 t) i.1 i.2
        ((i.1:ℝ)^t * tripleShift (orientedRight s) t (FKMLTransition.reflected Q) i.1 i.2) ε)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.1-t) -
      normalizedScore (orientedRight s) (S t) n w / info t) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t * tripleShift (orientedRight s) t (FKMLTransition.reflected Q) n w,
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ × ℝ ↦ mirror (target t (z.2.1,poissonRoot (1/t) z.1,z.2.2)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (info t).toNNReal))) := by
  have hl := fractional_triple_of_error (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hY he
  refine (hl.continuous_comp (show Continuous mirror by unfold mirror; fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,mirror,FKMLTransition.reflected,FKMLTransition.reflectChart,
    Prod.mk.injEq,true_and,and_true]
  ring

end Asymptotics.FKMLContact.Fast
