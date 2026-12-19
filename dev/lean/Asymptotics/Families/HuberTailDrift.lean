module

public import Asymptotics.Families.HuberTailMoment

set_option linter.style.header false

/-! # Uniform normalizing drift for the tail likelihood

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

def bias (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :=
  (n:ℝ) * (mean b T K n s - log (mass b T K n s))

def logError (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :=
  (n:ℝ) * (mass b T K n s - 1 - log (mass b T K n s))

def expError (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :=
  (n:ℝ) * (mass b T K n s - 1 - mean b T K n s) - second b T K n s / 2

theorem error_eq (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :
    logError b T K n s =
      bias b T K n s + second b T K n s / 2 + expError b T K n s := by
  unfold logError bias expError
  ring

theorem log_bounds {x y : ℝ} (hx : 1 ≤ x) (hy : x ≤ y) :
    x - 1 - log x ∈ Icc 0 (y - 1 - log y) := by
  have hp : 0 < x := zero_lt_one.trans_le hx
  have h := log_le_sub_one_of_pos (div_pos (hp.trans_le hy) hp)
  rw [log_div (hp.trans_le hy).ne' hp.ne',show y / x - 1 = (y-x)/x by field_simp] at h
  have h' := div_le_self (sub_nonneg.mpr hy) hx
  exact ⟨sub_nonneg.mpr (log_le_sub_one_of_pos hp),by linarith⟩

theorem log_error_bound (hT : 0 < T) (hg : Good (b n) T n K) (s : Window) :
    logError b T K n s ∈ Icc 0 (logError b T K n hi) := by
  have hi' (t : Window) : Integrable (fun z ↦ exp (row b T K n t z)) N :=
    Integrable.of_integral_ne_zero (mass_pos hT b K n t).ne'
  have hl : 1 ≤ mass b T K n s := by
    have h := integral_mono (integrable_const (μ := N) (1:ℝ)) (hi' s)
      (fun z ↦ one_le_exp_iff.mpr (row_bounds hT b K n s z).1)
    simpa [mass] using h
  have hu : mass b T K n s ≤ mass b T K n hi := by
    apply integral_mono (hi' s) (hi' hi)
    intro z
    simp only [row,ite_eq_left hg,width_hi]
    exact exp_le_exp.mpr (raw_mono hg.pos (width_bounds hT s).2 z)
  have H := log_bounds hl hu
  exact ⟨mul_nonneg (Nat.cast_nonneg _) H.1,mul_le_mul_of_nonneg_left H.2 (Nat.cast_nonneg n)⟩

theorem exp_error_bound (hb : Base b) (hT : 0 < T) (hk : Active b T K) :
    ∃ r : ℕ → ℝ, Tendsto r atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ s, expError b T K n s ∈ Icc 0 (r n) := by
  obtain ⟨C,hC,hR⟩ := exp_positive_remainder
  let c := fun n ↦ level b n (shift T)
  let f (a z : ℝ) := bump a z ^ 3 * exp (bump a z)
  refine ⟨fun n ↦ C * ((n:ℝ) * ∫ z,f (c n) z ∂N),?_,?_⟩
  · simpa [f,c] using (scaled_third _ (level_limit hb (shift T))
      (d:=1) le_rfl (level_scale hb (shift T))).const_mul C
  filter_upwards [hk] with n hg s
  have hi' (a : ℝ) (ha : 0 < a) : Integrable (f a) N := by
    simpa [f] using moment_integrable ha (d:=1) le_rfl (by norm_num : 0<3)
  rcases (width_bounds hT s).1.eq_or_lt with hz|hs
  · have h : 0 ≤ ∫ z,f (c n) z ∂N := integral_nonneg fun z ↦ by unfold f bump; positivity
    simpa [expError,mass,mean,second,row_zero hz.symm] using
      (show 0 ≤ C * ((n:ℝ) * ∫ z,f (c n) z ∂N) by positivity)
  let d := level b n (shift (width T s))
  have hcd : c n ≤ d :=
    max_le_max le_rfl (cut_mono hg.pos hs (width_bounds hT s).2)
  have hle : (∫ z,f d z ∂N) ≤ ∫ z,f (c n) z ∂N := by
    apply integral_mono (hi' d (level_pos _ _ _)) (hi' _ (level_pos _ _ _))
    intro z
    have hd : 0 ≤ bump d z := by unfold bump; positivity
    have h := bump_le hcd z
    unfold f
    gcongr
    unfold bump; positivity
  have H := integral_exp_remainder (show 0 < d from level_pos _ _ _) hC hR
  have H' := H.2.trans (mul_le_mul_of_nonneg_left hle hC.le)
  simp only [expError,mean,mass,second,row_eq hT hg hs]
  unfold Z at H H'
  unfold f at H'
  unfold d at H H'
  constructor
  · linarith only [mul_nonneg (Nat.cast_nonneg (α := ℝ) n) H.1]
  · unfold f
    linarith only [mul_le_mul_of_nonneg_left H' (Nat.cast_nonneg (α := ℝ) n)]

theorem log_error_limit (hb : Base b) (hT : 0 < T) (hk : Active b T K) :
    Tendsto (fun n ↦ logError b T K n hi) atTop (𝓝 0) := by
  obtain ⟨r,hr,h⟩ := exp_error_bound hb hT hk
  have he : Tendsto (fun n ↦ expError b T K n hi) atTop (𝓝 0) :=
    squeeze_zero' (h.mono fun _ hn ↦ (hn hi).1) (h.mono fun _ hn ↦ (hn hi).2) hr
  have hd : Tendsto (fun n ↦ bias b T K n hi) atTop (𝓝 (-6 * T^3)) := by
    have H := shift_drift hb (shift T)
    rw [exp_shift hT] at H
    apply H.congr'
    filter_upwards [hk] with n hg
    have hp : 0 < width T hi := by simpa using hT
    simp only [bias,mean,mass,row_eq hT hg hp,width_hi,drift,
      ← normalizer_identity (level_pos b n _),Z]
  have H := (hd.add ((second_limit hb hT hk hi).div_const 2)).add he
  rw [width_hi,show -6 * T^3 + 12 * T^3 / 2 + 0 = 0 by ring] at H
  exact H.congr fun n ↦ (error_eq b T K n hi).symm

def driftPath (b : ℕ → ℝ) (hT : 0 < T) (K : ℝ) (n : ℕ) : Paths :=
  ⟨bias b T K n,((mean_cont hT b K n).sub
    ((mass_cont hT b K n).log fun s ↦ (mass_pos hT b K n s).ne')).const_mul _⟩

theorem drift_uniform (hb : Base b) (hT : 0 < T) (hK : 0 < K) (hk : Active b T K) :
    Tendsto (driftPath b hT K) atTop (𝓝 (CubicGaussian.penalty T 12)) := by
  obtain ⟨r,hr,h⟩ := exp_error_bound hb hT hk
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have hε' : 0 < ε/4 := by positivity
  filter_upwards [hk,h,hr.eventually (gt_mem_nhds hε'),
    (log_error_limit hb hT hk).eventually (gt_mem_nhds hε'),
    second_uniform hb hT hK hk _ hε'] with n hg he hr' hl' hq
  refine lt_of_le_of_lt ((ContinuousMap.dist_le (half_pos hε).le).mpr ?_) (half_lt_self hε)
  intro s
  obtain ⟨h₁,h₂⟩ := log_error_bound hT hg s
  obtain ⟨h₃,h₄⟩ := he s
  obtain ⟨h₅,h₆⟩ := abs_lt.mp (hq s)
  rw [Real.dist_eq]
  change |bias b T K n s - -12/2 * width T s ^ 3| ≤ _
  apply abs_le.mpr
  constructor <;> linarith [error_eq b T K n s]

end
end Asymptotics.HuberTail
end
