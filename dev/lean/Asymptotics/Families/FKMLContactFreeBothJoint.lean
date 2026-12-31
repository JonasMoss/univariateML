module

public import Asymptotics.Families.FKMLContactFreeBothMoments
public import Asymptotics.Families.FKMLContactFreeSpanJoint
import all Asymptotics.Families.FKMLContactFreeSpanJoint
import all Asymptotics.Families.FKMLContactGapFastScore
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint limits for both FKML shape scores and both endpoints, issue #142

The two shape scores have a multivariate Gaussian limit. This vector
is independent of the exponential spacing and the opposite endpoint,
whose limit is either Gaussian or a Poisson likelihood root.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Window Asymptotics.RandomDomain
namespace Asymptotics.FKMLContact

local notation "c" => (1/2:ℝ)

private theorem cross_integrable :
    Integrable (fun p ↦ |basePole c 1 (1-p)| * ‖central 1 c p‖) unitLaw := by
  have h1 : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hl : Integrable (fun p ↦ |basePole c 1 (1-p)| * |J c p|) unitLaw := by
    simpa only [sub_sub_cancel] using FKMLDouble.reflected
      (pole_product h1 (FKMLDouble.reflected ((J_memLp FKMLDouble.half_closed).integrable one_le_two))
        reflected_scaled_J)
  have hr : Integrable (fun p ↦ |basePole c 1 (1-p)| * |Fast.S c p|) unitLaw :=
    FKMLDouble.reflected (pole_product h1
      ((Fast.J_memLp FKMLDouble.half_closed).integrable one_le_two) Fast.scaled_J)
  have hm := measurable_central 1 c
  have hb := basePole_measurable c 1
  apply (hl.add hr).mono' (Measurable.aestronglyMeasurable (by fun_prop))
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [norm_eq_abs,abs_of_nonneg (by positivity),Pi.add_apply,← mul_add]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  rw [central,both_score_eq (by norm_num : 0 < c) hp]
  have he : ‖vec (J c p,Fast.S c p)‖^2 = |J c p|^2 + |Fast.S c p|^2 := by
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    simp [vec,norm_eq_abs]
  nlinarith only [he,mul_nonneg (abs_nonneg (J c p)) (abs_nonneg (Fast.S c p)),
    abs_nonneg (J c p),abs_nonneg (Fast.S c p)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ}

theorem critical_both_joint :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      reference (rightGaps s 1 c) n w,normalizedScore s (central 1 c) n w)) atTop id
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod
        (multivariateGaussian 0 (info 1 c)))) :=
  critical_joint s (measurable_central 1 c) (both_moments FKMLDouble.half_closed).memLp
    (both_clt s FKMLDouble.half_closed) cross_integrable

attribute [local instance] poissonLaw_probability

theorem fractional_both_joint (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,empiricalRoot s t n w,
      normalizedScore s (central 1 t) n w)) atTop
      (fun z : PoissonSpace × ℝ × V ↦ (z.2.1,poissonRoot (1/t) z.1,z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod
        (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have hl := fractional_transfer s ht (measurable_central 1 t) (both_moments ht').memLp
    (both_clt s ht') (empirical_meas s ht) (fun _ he ↦ empirical_accurate s ht he)
  exact hl.continuous_comp (show Continuous
    (fun x : (ℝ × ℝ) × ℝ × V ↦ (x.2.1,x.1.1,x.2.2)) by fun_prop)

end Asymptotics.FKMLContact
