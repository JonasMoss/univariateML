module

public import Asymptotics.Families.HuberTailRow
public import Asymptotics.Families.HuberTailFunctional

set_option linter.style.header false

/-! # Functional convergence of centered normal Huber gains

## Deviations

Location and scale stay fixed. Width zero denotes the normal face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous radius radius_pos radius_limit near width_near best best_max outcome)

variable {b : ℕ → ℝ} {T u v : ℝ}
variable {a K : ℝ} {n : ℕ}
local notation "N" => gaussianReal 0 1

def fluct (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) (z : ℝ) :=
  row b T K n s z - mean b T K n s

theorem fluct_eq (hT : 0 < T) (hg : Good (b n) T n K) {s : Window}
    (hs : 0 < width T s) :
    fluct b T K n s = noise b n (shift (width T s)) := by
  funext z
  simp only [fluct,mean,row_eq hT hg hs,noise]

theorem fluct_small (hb : Base b) (hT : 0 < T) (hk : Active b T K) (s : Window) :
    RareProjection.Small N (fun n ↦ fluct b T K n s) := by
  rcases (width_bounds hT s).1.eq_or_lt with he|hs
  · simp only [show (fun n ↦ fluct b T K n s) = (fun _ _ ↦ 0) by
      funext n z; simp [fluct,mean,row_zero he.symm]]
    exact ⟨fun _ ↦ measurable_const,fun _ ↦ integrable_const _,by simp⟩
  have H := noise_small hb (shift (width T s))
  refine ⟨fun n ↦ (row_meas b T K n s).sub_const _,fun n ↦ ?_,?_⟩
  · by_cases hg : Good (b n) T n K
    · rw [fluct_eq hT hg hs]
      exact H.int n
    simp [fluct,mean,row,hg]
  apply H.lim.congr'
  filter_upwards [hk] with n hg
  rw [fluct_eq hT hg hs]

theorem fluct_cov (hb : Base b) (hT : 0 < T) (hk : Active b T K) (s t : Window) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ z,fluct b T K n s z * fluct b T K n t z ∂N)
      atTop (𝓝 (covariance T s t)) := by
  rcases (width_bounds hT s).1.eq_or_lt with he|hs
  · simp [fluct,mean,row_zero he.symm,covariance,cov,← he]
  rcases (width_bounds hT t).1.eq_or_lt with he|ht
  · simp [fluct,mean,row_zero he.symm,covariance,cov,← he]
  simp only [covariance,cov,ite_eq_left (And.intro hs ht)]
  apply (noise_cov hb _ _).congr'
  filter_upwards [hk] with n hg
  rw [fluct_eq hT hg hs,fluct_eq hT hg ht]

theorem cov_psd (hb : Base b) (hT : 0 < T) (I : Finset Window) :
    (Matrix.of (fun s t : I ↦ covariance T s t)).PosSemidef := by
  obtain ⟨K,_,hk⟩ := good_eventually hb T
  exact RateupGaussianProcess.kernel_posSemidef_of_moments (fluct b T K)
    (fun n s ↦ (row_two hT b K n s).sub (memLp_const _)) _ (fluct_cov hb hT hk) I

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open RateupCompactCusp

theorem centered_limit (hb : Base b) (hT : 0 < T) (hK : 0 < K) (hk : Active b T K)
    (sample : IIDSample P N) :
    ∃ Q : ProbabilityMeasure Paths, TendstoInDistribution
      (centeredPath sample (row b T K) (row_cont b T K) (mean_cont hT b K))
      atTop id (fun _ ↦ P) (Q : Measure Paths) ∧
      CubicGaussian.Marginals (covariance T) Q := by
  obtain ⟨c,hc,hcov⟩ := Chaining.scalar_unit_cover
  refine RareProjection.functional_limit sample (row b T K) (row_meas b T K)
    (row_two hT b K) (row_cont b T K) (mean_cont hT b K) lo
    (fun n z ↦ by simp [row_zero (width_lo T)]) hc hcov one_pos (by norm_num : (1:ℝ)<2)
    (72*K*T*(T/2)^2).toNNReal ?_ _ (fluct_small hb hT hk) (fluct_cov hb hT hk)
  intro n s t
  rw [Real.coe_toNNReal _ (by positivity),Real.rpow_two]
  exact row_inc hT b hK n s t

end
end Asymptotics.HuberTail
end
