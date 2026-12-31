module

public import Asymptotics.Families.FKMLTransitionCriticalControl
public import Asymptotics.Families.FKMLTransitionPeak
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint convergence of the two endpoint displacements, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.FKMLCritical Asymptotics.Endpoint
open Asymptotics.Edge Asymptotics.Edge.Joint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2:ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t : ℝ} {H K : ℕ → Ω → ℝ}

theorem joint_endpoints (s : IIDSample P unitLaw) (ht : t ∈ Ioo c 1)
    (hc : Control (orientedLeft s) (leftGaps s c t) H K)
    (hf : Control (orientedRight s) (rightGaps s c t) K H)
    (hm : ∀ n, AEMeasurable (H n) P) (hm' : ∀ n, AEMeasurable (K n) P) :
    TendstoInDistribution (fun n w ↦ (criticalRate n * H n w,scaled t K n w))
      atTop (fun z : Input ↦ (z.2.1,poissonRoot (1/t) z.1)) (fun _ ↦ P) (experiment t) := by
  obtain ⟨Z,hz,he⟩ := preliminary _ _ ht FKMLDouble.half_closed hf hm' hm
  have herr := critical_error _ _ ht hc hm hm' hz he
  let Y := fun n w ↦ factor n * scaled c H n w
  have hy (n) : AEMeasurable (Y n) P := aemeasurable_const.mul (aemeasurable_const.mul (hm n))
  have hb := boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure
    (reference_limit (leftGaps s c t) (dom ⟨ht.1.le,ht.2⟩)) hy herr)
  have hp := peak_transfer s ht (Y := scaled t K) (fun n ↦ aemeasurable_const.mul (hm' n)) (by
    intro ε hε
    apply highProbability_of_bounded hb
    intro B hB
    filter_upwards [fast_event _ _ ht FKMLDouble.half_closed hf hm' hm hB.le hε,
      highProbability_atTop P (eventually_gt_atTop 0),
      highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop 1))]
      with i hi hn hfac hbound
    apply hi
    apply le_add_of_nonneg_of_le (abs_nonneg _)
    have hp := sqrt_pos.mpr (Nat.cast_pos.mpr hn : (0:ℝ)< i.1)
    rw [le_div_iff₀ hp,mul_comm]
    unfold Y scaled at hbound
    rw [norm_eq_abs,abs_mul,abs_of_pos (by linarith : 0 < factor i.1),abs_mul,
      ←sqrt_eq_rpow,abs_of_pos hp] at hbound
    exact (le_mul_of_one_le_left (by positivity) hfac).trans hbound)
  have hpair := hp.continuous_comp (continuous_snd.fst.prodMk continuous_fst.fst)
  refine limit_of_sub_tendstoInMeasure hpair
    (fun n ↦ (aemeasurable_const.mul (hm n)).prodMk (aemeasurable_const.mul (hm' n))) ?_
  rw [tendstoInMeasure_iff_norm] at herr ⊢
  intro ε hε
  refine (herr ε hε).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hpos : 0 < (n:ℝ)^c := by positivity
  have heq : factor n * (n:ℝ)^c = criticalRate n := by
    rw [factor,rate,div_mul_cancel₀ _ hpos.ne']
  simp only [statistic,scores,Function.comp_apply,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_zero,sub_self,norm_zero,max_eq_left (norm_nonneg _),scaled,←mul_assoc,heq]

end Asymptotics.FKMLTransition
