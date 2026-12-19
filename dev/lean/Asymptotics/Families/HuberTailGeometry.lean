module

public import Asymptotics.Families.HuberTailProcess
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Covariance geometry at the exact normal face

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

def tilt (T u : ℝ) :=
  u^3 * (12 + 6 * (shift u - shift T) + (shift u - shift T)^2)

theorem cov_ordered (hu : 0 ≤ u) (h : u ≤ v) : cov u v = tilt v u := by
  rcases hu.eq_or_lt with rfl|hp
  · simp [cov,tilt]
  have hs := shift_anti hp h
  simp [cov,hp,hp.trans_le h,kernel,max_eq_left hs,exp_shift hp,
    abs_of_nonneg (sub_nonneg.mpr hs),tilt]

theorem cov_symm (u v : ℝ) : cov u v = cov v u := by
  simp only [cov,kernel,max_comm (shift u),abs_sub_comm (shift u),and_comm]

theorem cov_diag (hu : 0 ≤ u) : cov u u = 12 * u ^ 3 := by
  rw [cov_ordered hu le_rfl]
  simp [tilt,mul_comm]

theorem cov_bound (hu : 0 ≤ u) (h : u ≤ v) :
    cov u v ∈ Icc 0 (18*v*u^2) := by
  rw [cov_ordered hu h]
  rcases hu.eq_or_lt with rfl|hp
  · simp [tilt]
  have hx := sub_nonneg.mpr (log_le_log hp h)
  have he := Real.sum_le_exp_of_nonneg hx 3
  rw [exp_sub,exp_log (hp.trans_le h),exp_log hp] at he
  norm_num [Finset.sum_range_succ] at he
  unfold tilt
  have hh := sub_nonneg.mpr (shift_anti hp h)
  refine ⟨by positivity,?_⟩
  calc
    _ ≤ u^3 * (18*(v/u)) := by
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      unfold shift
      nlinarith only [he]
    _ = _ := by field_simp

private theorem tilt_deriv (T : ℝ) (hu : 0 < u) :
    HasDerivAt (tilt T) (3*u^2*((shift u - shift T + 2)^2 + 2)) u := by
  have hd := (((Real.hasDerivAt_log hu.ne').const_mul (-3)).sub_const (shift T))
  have hp := ((hasDerivAt_id' u).pow 3).mul
    (((hd.const_mul 6).const_add 12).add (hd.pow 2))
  convert hp using 1
  · rfl
  simp only [shift,Nat.cast_ofNat,Pi.add_apply,Pi.pow_apply]
  field_simp
  ring

theorem tilt_strict (hT : 0 < T) : StrictMono (fun s ↦ covariance T s hi) := by
  have hm : StrictMonoOn (tilt T) (Ioi 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
    · exact fun x hx ↦ (tilt_deriv T hx).continuousAt.continuousWithinAt
    intro x hx
    have hp : 0 < x := interior_subset hx
    rw [(tilt_deriv T hp).deriv]
    positivity
  intro s t h
  have hst := width_strict hT h
  obtain ⟨hs,hs'⟩ := width_bounds hT s
  obtain ⟨_,ht'⟩ := width_bounds hT t
  have ht := hs.trans_lt hst
  simp only [covariance,width_hi,cov_ordered hs hs',cov_ordered ht.le ht']
  rcases hs.eq_or_lt with hz|hp
  · rw [← hz]
    simp only [tilt,zero_pow (by decide : 3 ≠ 0),zero_mul]
    have := sub_nonneg.mpr (shift_anti ht ht')
    positivity
  exact hm hp ht hst

theorem tilt_cont (hT : 0 < T) : Continuous (fun s ↦ covariance T s hi) := by
  apply continuous_iff_continuousAt.mpr
  intro s
  rcases (width_bounds hT s).1.eq_or_lt with he|hp
  · simp only [ContinuousAt,covariance,width_hi]
    rw [← he,show cov 0 T = 0 by simp [cov]]
    have H := (((width_continuous T).continuousAt (x:=s)).tendsto.pow 2).const_mul (18*T)
    rw [← he,show 18*T*(0:ℝ)^2 = 0 by ring] at H
    exact squeeze_zero (fun t ↦ (cov_bound (width_bounds hT t).1 (width_bounds hT t).2).1)
      (fun t ↦ (cov_bound (width_bounds hT t).1 (width_bounds hT t).2).2) H
  have he : (fun s ↦ covariance T s hi) = tilt T ∘ width T := by
    funext t
    rw [covariance,width_hi]
    exact cov_ordered (width_bounds hT t).1 (width_bounds hT t).2
  rw [he]
  exact (tilt_deriv T hp).continuousAt.comp (width_continuous T).continuousAt

theorem cov_vanish (hT : 0 < T) (s : Window) :
    Tendsto (fun n ↦ (radius n ^ 3)⁻¹ * covariance T s (near n)) atTop (𝓝 0) := by
  rcases (width_bounds hT s).1.eq_or_lt with he|hp
  · simp [covariance,← he,cov]
  have ht : Tendsto (fun n ↦ T * radius n ^ 2) atTop (𝓝 0) := by
    simpa using (radius_limit.pow 2).const_mul T
  have h : Tendsto (fun n ↦ radius n * (18 * width T s * T^2)) atTop (𝓝 0) := by
    simpa using radius_limit.mul_const (18 * width T s * T^2)
  simp only [covariance,width_near,cov_symm (width T s)]
  refine squeeze_zero' ?_ ?_ h
  · filter_upwards [ht.eventually (gt_mem_nhds hp)] with n hn
    have hr := radius_pos n
    exact mul_nonneg (by positivity) (cov_bound (by positivity) hn.le).1
  filter_upwards [ht.eventually (gt_mem_nhds hp)] with n hn
  have hr := radius_pos n
  refine (mul_le_mul_of_nonneg_left (cov_bound (by positivity) hn.le).2
    (inv_nonneg.mpr (pow_pos hr 3).le)).trans_eq ?_
  field_simp

theorem conditions (hb : Base b) (hT : 0 < T) :
    CubicGaussian.Conditions T 12 (covariance T) :=
  ⟨cov_psd hb hT,by simp [covariance,cov],by simp [covariance,cov],
    fun s ↦ cov_diag (width_bounds hT s).1,tilt_cont hT,tilt_strict hT,cov_vanish hT⟩

end
end Asymptotics.HuberTail
end
