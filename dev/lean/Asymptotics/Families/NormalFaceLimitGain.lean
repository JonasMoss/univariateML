module

public import Asymptotics.Families.NormalFaceLimit
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon

set_option linter.style.header false

/-! # Equal mixture law for both convolution likelihood ratios

The fifth coordinate of the joint limit is the square of the positive
part of the standardized Gaussian shape score. Hence the gain over the
fitted normal has the same limit in both convolution models and for
either centring mask in the uniform convolution.

## Deviations

The gain is twice the log likelihood difference. The continuous half
of the mixture is expressed as the law of a squared standard normal.
-/

public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NormalFaceFit
open EMGNormalMoments (information law)
open FaceHessianCommon (chiBarLaw)

theorem gain_law (held : Bool) (i : Fin 4) {b : ℝ} (he : information i i = 2 * b) :
    HasLaw (fun z ↦ (result held i b z).2.2.2.2) chiBarLaw law := by
  have hp : 0 < information i i := EMGNormalMoments.scoreMoments.posDef.diag_pos
  have hN : HasLaw (fun z ↦ z i / √(information i i)) (gaussianReal 0 1) law := by
    have h := gaussianReal_div_const (EMGNormalMoments.coordinate i) (√(information i i))
    simp only [zero_div] at h
    convert h using 1
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_div, NNReal.coe_mk, NNReal.coe_one, Real.coe_toNNReal _ hp.le,
      Real.sq_sqrt hp.le]
    exact (div_self hp.ne').symm
  unfold chiBarLaw
  rw [← Face.gaussian_positive_square]
  have h := HasLaw.comp (Y := fun x : ℝ ↦ (max 0 x)^2)
    ⟨(show Measurable (fun x : ℝ ↦ (max 0 x)^2) by fun_prop).aemeasurable,rfl⟩ hN
  apply h.congr
  apply ae_of_all
  intro z
  symm
  change (max 0 (z i / √(information i i)))^2 =
    2 * b * (BoundaryQuadratic.projected b (z i))^2
  unfold BoundaryQuadratic.projected
  rw [← he]
  have hs := sqrt_pos.mpr hp
  rcases le_total (z i) 0 with ht | ht
  · rw [max_eq_right ht, max_eq_left (div_nonpos_of_nonpos_of_nonneg ht hs.le)]
    simp
  · rw [max_eq_left ht, max_eq_right (div_nonneg ht hs.le), div_pow, sq_sqrt hp.le]
    field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Y : ℕ → Ω → Report}

theorem gain_limit {held : Bool} {i : Fin 4} {b : ℝ}
    (hy : TendstoInDistribution Y atTop (result held i b) (fun _ ↦ P) law)
    (he : information i i = 2 * b) :
    TendstoInDistribution (fun n ω ↦ (Y n ω).2.2.2.2) atTop id (fun _ ↦ P) chiBarLaw := by
  have h := hy.continuous_comp (show Continuous (fun y : Report ↦ y.2.2.2.2) by fun_prop)
  refine ⟨h.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert h.tendsto using 1
  simp [(gain_law held i he).map_eq, Function.comp_def]

theorem emg_gain (hy : TendstoInDistribution Y atTop
    (result false 2 (1 / 3)) (fun _ ↦ P) law) :
    TendstoInDistribution (fun n ω ↦ (Y n ω).2.2.2.2) atTop id (fun _ ↦ P) chiBarLaw :=
  gain_limit hy (by norm_num [information])

theorem bhatt_gain {held : Bool} (hy : TendstoInDistribution Y atTop
    (result held 3 (1 / 2700)) (fun _ ↦ P) law) :
    TendstoInDistribution (fun n ω ↦ (Y n ω).2.2.2.2) atTop id (fun _ ↦ P) chiBarLaw :=
  gain_limit hy (by norm_num [information])

end Asymptotics.NormalFaceFit
