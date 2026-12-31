module

public import Asymptotics.Families.FKMLDoubleCross
import Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLCriticalJoint
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint score law at the double-critical FKML point

## Deviations
Issue #142. The two critical scores use the same iid observations as
the regular shape vector. No independence of the finite rows is assumed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Edge.Joint Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

def law := (gaussianReal 0 1).prod ((gaussianReal 0 1).prod
  (multivariateGaussian 0 (info (1/2) (1/2))))

instance : IsProbabilityMeasure law := by unfold law; infer_instance

def scores (n : ℕ) (w : Ω) :=
  (reference (leftGaps s (1/2) (1/2)) n w, reference (rightGaps s (1/2) (1/2)) n w,
    normalizedScore s shape n w)

private theorem both_rates :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (|(criticalRate n)⁻¹| * |(criticalRate n)⁻¹|))
      atTop (𝓝 0) := by
  apply (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hp : 0 < (n:ℝ) := by linarith
  have hl := log_pos hn'
  change (log (n:ℝ))⁻¹ = _
  rw [← sq,sq_abs,inv_pow,criticalRate,sq_sqrt (by positivity)]
  field_simp

theorem joint_score : TendstoInDistribution (scores s) atTop id (fun _ ↦ P) law := by
  let u (n : ℕ) := (criticalRate n)⁻¹
  let v (n : ℕ) := (√(n:ℝ))⁻¹
  let F (n : ℕ) (p : ℝ) := u n * pole p
  let G (n : ℕ) (p : ℝ) := u n * pole (1-p)
  let H (n : ℕ) (p : ℝ) := v n • shape p
  have hm : Measurable pole := basePole_measurable _ _
  have hf (n : ℕ) : Measurable (F n) := measurable_const.mul hm
  have hg (n : ℕ) : Measurable (G n) := measurable_const.mul
    (hm.comp (measurable_const.sub measurable_id))
  have hh (n : ℕ) : Measurable (H n) := by
    have h := shape_moments.measurable_score
    unfold H; fun_prop
  have hi : Integrable pole unitLaw := basePole_integrable half_mem half_domain
  have hj := (shape_moments.memLp.integrable one_le_two).norm
  have hF (n) : ∀ᵐ p ∂unitLaw, ‖F n p‖ ≤ |u n| * |pole p| :=
    ae_of_all _ fun p ↦ by simp [F]
  have hG (n) : ∀ᵐ p ∂unitLaw, ‖G n p‖ ≤ |u n| * |pole (1-p)| :=
    ae_of_all _ fun p ↦ by simp [G]
  have hH (n) : ∀ᵐ p ∂unitLaw, ‖H n p‖ ≤ |v n| * |‖shape p‖| :=
    ae_of_all _ fun p ↦ by simp [H,norm_smul]
  have hfg := Separated.of_bound hf hg hi (reflected hi) poles_cross hF hG both_rates
  have hfh := Separated.of_bound hf hh hi hj shape_cross hF hH FKMLCritical.cross_scale
  have hgh := Separated.of_bound hg hh (reflected hi) hj reflected_cross hG hH FKMLCritical.cross_scale
  have he (n : ℕ) : ∀ᵐ w ∂P, (rows s F n w,rows s G n w,rows s H n w) = scores s n w := by
    filter_upwards [FKMLRegular.sample_interior s] with w hw
    simp only [scores,rows,F,G,H,u,v,normalizedScore,Finset.smul_sum,← Finset.mul_sum,
      reference,Edge.score,leftGaps,rightGaps,pole,basePole,poleTerm,inside,hw,ite_true,
      add_zero,mul_inv,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    exact Prod.ext (by dsimp; ring) (Prod.ext (by dsimp; ring) rfl)
  have hl := (reference_limit (leftGaps s (1/2) (1/2)) half_domain).congr
    (Y := rows s F) (fun n ↦ (he n).mono fun _ h ↦ congrArg Prod.fst h.symm)
    (ae_of_all _ fun _ ↦ rfl)
  have hr := (reference_limit (rightGaps s (1/2) (1/2)) half_domain).congr
    (Y := rows s G) (fun n ↦ (he n).mono fun _ h ↦ congrArg (fun p ↦ p.2.1) h.symm)
    (ae_of_all _ fun _ ↦ rfl)
  have hc := (shape_moments.clt s).congr (Y := rows s H)
    (fun n ↦ (he n).mono fun _ h ↦ congrArg (fun p ↦ p.2.2) h.symm)
    (ae_of_all _ fun _ ↦ rfl)
  exact (two_endpoints_score s hf hg hh hfg hfh hgh hl hr hc).congr he (ae_of_all _ fun _ ↦ rfl)

end Asymptotics.FKMLDouble
