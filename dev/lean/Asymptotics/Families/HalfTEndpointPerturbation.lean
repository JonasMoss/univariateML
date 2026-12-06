module
public import Asymptotics.Families.HalfTMovingEndpoint
import UnivariateML.Family.TDist

set_option linter.style.header false

public section
open Real Set MeasureTheory Filter Topology
namespace Asymptotics.HalfTEndpointPerturbation

/-- The actual translated half-t likelihood perturbation is positive
and bounded on the entire fitted shape branch. The bound is uniform
in degrees of freedom, including along the half-normal escape. -/
theorem endpoint_shift_bound {n : ℕ} (x : Fin n → ℝ)
    {μ m ν s : ℝ} (hν : 1≤ν) (hs : 0<s) (hm : μ≤m)
    (hx : ∀ i,m≤x i) :
    0 ≤ UnivariateML.SkewLSHalfT.logLik x m ν s -
        UnivariateML.SkewLSHalfT.logLik x μ ν s ∧
    UnivariateML.SkewLSHalfT.logLik x m ν s -
        UnivariateML.SkewLSHalfT.logLik x μ ν s ≤
      2*(m-μ)/(s^2) * ∑ i,(x i-μ) := by
  have hν0 : 0<ν := by linarith
  have hden : 0<ν*s^2 := by positivity
  unfold UnivariateML.SkewLSHalfT.logLik UnivariateML.TDist.logLik
  rw [add_sub_add_right_eq_sub,←Finset.sum_sub_distrib,Finset.mul_sum]
  constructor
  · apply Finset.sum_nonneg
    intro i hi
    have hsq : (x i-m)^2≤(x i-μ)^2 :=
      pow_le_pow_left₀ (sub_nonneg.mpr (hx i)) (by linarith) 2
    have hl := log_le_log (show 0<1+(x i-m)^2/(ν*s^2) by positivity)
      (add_le_add_right (div_le_div_of_nonneg_right hsq hden.le) 1)
    have := mul_le_mul_of_nonneg_left hl (show 0≤(ν+1)/2 by positivity)
    linarith
  · apply Finset.sum_le_sum
    intro i hi
    let A := 1+(x i-μ)^2/(ν*s^2)
    let B := 1+(x i-m)^2/(ν*s^2)
    have hA : 0<A := by dsimp [A]; positivity
    have hB : 0<B := by dsimp [B]; positivity
    have hB1 : 1≤B := by dsimp [B]; exact le_add_of_nonneg_right (by positivity)
    have hBA : B≤A := by
      dsimp [A,B]
      gcongr
      exact sub_nonneg.mpr (hx i)
    have hlog := log_le_sub_one_of_pos (div_pos hA hB)
    rw [log_div hA.ne' hB.ne',div_sub_one hB.ne'] at hlog
    have hr : (A-B)/B≤A-B := div_le_self (sub_nonneg.mpr hBA) hB1
    have hL : log A-log B≤A-B := hlog.trans hr
    have hd : A-B≤2*(m-μ)*(x i-μ)/(ν*s^2) := by
      dsimp [A,B]
      rw [add_sub_add_left_eq_sub,←sub_div]
      apply div_le_div_of_nonneg_right _ hden.le
      nlinarith [sq_nonneg (m-μ)]
    have hmul := mul_le_mul_of_nonneg_left (hL.trans hd)
      (show 0≤(ν+1)/2 by positivity)
    have hC : (ν+1)/2*(2*(m-μ)*(x i-μ)/(ν*s^2))≤
        2*(m-μ)/s^2*(x i-μ) := by
      apply (le_of_mul_le_mul_right _ hden)
      field_simp
      nlinarith [mul_nonneg (sub_nonneg.mpr hm)
        (sub_nonneg.mpr (show μ≤x i from hm.trans (hx i))),
        mul_nonneg (sub_nonneg.mpr hν)
          (mul_nonneg (sub_nonneg.mpr hm)
            (sub_nonneg.mpr (show μ≤x i from hm.trans (hx i))))]
    change _ - _ ≤ _
    dsimp [A,B] at hmul
    linarith

/-- With both shape and endpoint estimated the principal branch has
df at least one, so the below-one part of the nominal interior row
cannot have a consistent reported df. -/
theorem below_one_incompatible {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : ℝ} (hν : ν<1)
    (m : EstimatorSequence Ω ℝ)
    (hm : Tendsto (fun n ↦ P {w | 1≤m.estimate n w}) atTop (𝓝 1)) :
    ¬ Consistent P m.estimate ν := by
  intro hc
  have h := (tendstoInMeasure_iff_norm.mp hc) (1-ν) (sub_pos.mpr hν)
  have hle (n : ℕ) : P {w | 1≤m.estimate n w} ≤
      P {w | 1-ν≤‖m.estimate n w-ν‖} := by
    apply measure_mono
    intro w hw
    change 1≤m.estimate n w at hw
    change 1-ν≤‖m.estimate n w-ν‖
    rw [Real.norm_eq_abs,abs_of_nonneg (by linarith)]
    linarith
  have H := le_of_tendsto_of_tendsto hm h (Eventually.of_forall hle)
  exact one_ne_zero (le_antisymm H zero_le)

#print axioms endpoint_shift_bound
#print axioms below_one_incompatible

end Asymptotics.HalfTEndpointPerturbation
end
