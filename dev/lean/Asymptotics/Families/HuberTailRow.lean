module

public import Asymptotics.Families.HuberTailIncrement

set_option linter.style.header false

/-! # Continuous paths including the exact normal density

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

theorem raw_cont (ha : 0 < a) (z : ℝ) : Continuous (fun u ↦ raw a u z) := by
  apply continuous_iff_continuousAt.mpr
  intro u
  by_cases hu : 0 < u
  · have hc : ContinuousAt (fun x ↦ bump (cutoff a (shift x)) z) u := by
      unfold bump cutoff shift
      fun_prop (disch := exact hu.ne')
    exact hc.congr (by filter_upwards [lt_mem_nhds hu] with x hx; simp [raw,hx])
  have hδ : u < exp (-(a*(|z|-a))/3) := (le_of_not_gt hu).trans_lt (exp_pos _)
  refine (continuousAt_const (y := (0:ℝ))).congr ?_
  filter_upwards [gt_mem_nhds hδ] with x hx
  by_cases hp : 0 < x
  · have hh := (log_lt_iff_lt_exp hp).mpr hx
    have hz : |z| ≤ cutoff a (shift x) := by
      unfold cutoff shift
      rw [← sub_le_iff_le_add',le_div_iff₀ ha]
      linarith
    simp [raw,hp,bump,max_eq_right (sub_nonpos.mpr hz)]
  simp [raw,hp]

open scoped Classical in
def row (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) (z : ℝ) :=
  if Good (b n) T n K then raw (b n) (width T s) z else 0

def Active (b : ℕ → ℝ) (T K : ℝ) :=
  ∀ᶠ n : ℕ in atTop, Good (b n) T n K

theorem row_cont (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (z : ℝ) :
    Continuous (fun s ↦ row b T K n s z) := by
  by_cases h : Good (b n) T n K
  · simpa only [row,ite_eq_left h,Function.comp_def] using
      (raw_cont h.pos z).comp (width_continuous T)
  simp only [row,ite_eq_right h]
  exact continuous_const

theorem row_meas (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :
    Measurable (row b T K n s) := by
  unfold row raw bump
  split_ifs <;> fun_prop

theorem row_bounds (hT : 0 < T) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) (s : Window) (z : ℝ) :
    row b T K n s z ∈ Icc 0 (bump 1 z) := by
  have hp : 0 ≤ bump 1 z := by unfold bump; positivity
  unfold row raw
  split_ifs with hg hw
  · exact ⟨by unfold bump; positivity,bump_le (hg.cut _ hw (width_bounds hT s).2) z⟩
  all_goals exact ⟨le_rfl,hp⟩

theorem row_two (hT : 0 < T) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) (s : Window) :
    MemLp (row b T K n s) 2 N := by
  refine (bump_memLp zero_lt_one).mono' (row_meas b T K n s).aestronglyMeasurable ?_
  filter_upwards with z
  obtain ⟨hl,hu⟩ := row_bounds hT b K n s z
  rwa [norm_of_nonneg hl]

def mean (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) := ∫ z,row b T K n s z ∂N

def mass (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) := ∫ z,exp (row b T K n s z) ∂N

theorem mean_cont (hT : 0 < T) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) :
    Continuous (mean b T K n) := by
  apply continuous_of_dominated (bound := bump 1)
  · exact fun s ↦ (row_meas b T K n s).aestronglyMeasurable
  · intro s
    filter_upwards with z
    obtain ⟨hl,hu⟩ := row_bounds hT b K n s z
    rwa [norm_of_nonneg hl]
  · exact (bump_memLp zero_lt_one).integrable (by norm_num)
  · exact ae_of_all _ (row_cont b T K n)

theorem mass_cont (hT : 0 < T) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) :
    Continuous (mass b T K n) := by
  apply continuous_of_dominated (bound := fun z ↦ exp (bump 1 z))
  · exact fun s ↦ (measurable_exp.comp (row_meas b T K n s)).aestronglyMeasurable
  · intro s
    filter_upwards with z
    rw [norm_of_nonneg (exp_pos _).le]
    exact exp_le_exp.mpr (row_bounds hT b K n s z).2
  · exact Integrable.of_integral_ne_zero (Z_pos zero_lt_one).ne'
  · exact ae_of_all _ fun z ↦ continuous_exp.comp (row_cont b T K n z)

theorem row_eq (hT : 0 < T) (hg : Good (b n) T n K) {s : Window}
    (hs : 0 < width T s) :
    row b T K n s = bump (level b n (shift (width T s))) := by
  funext z
  simp [row,hg,raw,hs,level,max_eq_right (hg.cut _ hs (width_bounds hT s).2)]

theorem row_zero {s : Window} (h : width T s = 0) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) :
    row b T K n s = fun _ ↦ 0 := by funext z; simp [row,h,raw]

theorem mass_pos (hT : 0 < T) (b : ℕ → ℝ) (K : ℝ) (n : ℕ) (s : Window) :
    0 < mass b T K n s := by
  by_cases hg : Good (b n) T n K
  · rcases (width_bounds hT s).1.eq_or_lt with he|hs
    · simp [mass,row_zero he.symm]
    rw [mass,row_eq hT hg hs]
    exact Z_pos (level_pos b n _)
  simp [mass,row,hg]

theorem row_inc (hT : 0 < T) (b : ℕ → ℝ) (hK : 0 < K) (n : ℕ) (s t : Window) :
    (n:ℝ) * (∫ z,(row b T K n s z - row b T K n t z)^2 ∂N) ≤
      72*K*T*(T/2)^2 * dist s t ^ 2 := by
  by_cases hg : Good (b n) T n K
  · simp only [row,ite_eq_left hg,mul_assoc _ ((T/2)^2),← mul_pow]
    have he : (T/2*dist s t)^2 = (width T s - width T t)^2 := by
      rw [show width T s - width T t = T/2*((s:ℝ)-(t:ℝ)) by unfold width; ring,
        mul_pow,mul_pow]
      change _ * |(s:ℝ)-(t:ℝ)|^2 = _
      rw [sq_abs]
    rw [he]
    rcases le_total (width T t) (width T s) with h|h
    · exact ordered_increment hg hK (width_bounds hT t).1 h (width_bounds hT s).2
    simp_rw [sub_sq_comm (raw _ (width T s) _),sub_sq_comm (width T s)]
    exact ordered_increment hg hK (width_bounds hT s).1 h (width_bounds hT t).2
  simpa [row,hg] using (show 0 ≤ 72*K*T*(T/2)^2 * dist s t ^ 2 by positivity)

end
end Asymptotics.HuberTail
end
