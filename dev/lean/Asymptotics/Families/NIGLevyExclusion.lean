module

public import Asymptotics.Families.NIGLevyProfile
import Mathlib.Tactic

set_option linter.style.header false

/-! # Profiling the Lévy rate preserves strict exclusion of positive noise

At a fixed shape and supported threshold, the optimized tempering gain
decreases strictly with noise. A weak comparison of the two zero-rate
likelihoods therefore becomes a strict comparison after profiling.
The same identity bounds the cost of positive noise on the other branch.

## Deviations

The observations must all lie above the trial threshold. The base
likelihood comparison is an explicit hypothesis.
-/

@[expose] public section
open Real
namespace Asymptotics.NIGLevyProfile

variable {h r w t : ℝ}

theorem gain_difference (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) :
    gain h 0 w - gain h r w = h^2*r / (2*w*(D h r w + w)^2) := by
  have hd := D_pos hh hr hw
  have he : D h r w ^ 2 = w^2+h*r := sq_sqrt (by positivity)
  have h0 : D h 0 w = w := by simp [D,sqrt_sq hw.le]
  rw [gain,gain,h0]
  field_simp
  linear_combination 2 * he

theorem gain_cost (hh : 0 < h) (hr : 0 < r) (hw : 0 < w) :
    0 < gain h 0 w - gain h r w ∧ gain h 0 w - gain h r w ≤ h^2*r / (8*w^3) := by
  have hd : w ≤ D h r w := by
    rw [D]
    exact (sqrt_sq hw.le).symm.le.trans (sqrt_le_sqrt (le_add_of_nonneg_right (by positivity)))
  rw [gain_difference hh hr.le hw]
  refine ⟨by have := hw.trans_le hd; positivity,div_le_div_of_nonneg_left
    (by positivity) (by positivity) ?_⟩
  rw [show 8*w^3 = 2*w*(w+w)^2 by ring]
  gcongr

theorem exclude_noise {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 < y i)
    (hh : 0 < h) (hr : 0 < r) (ht : t ∈ domain r)
    (hb : logLik y h r 0 ≤ logLik y h 0 0) :
    logLik y h r t < logLik y h 0 (rate h 0 (average y)) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hw : 0 < average y := div_pos (Finset.sum_pos (fun i _ ↦ hy i)
    (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hn))) hn'
  have hs := (optimal hh hr.le hw ht).1.trans_lt (sub_pos.mp (gain_cost hh hr hw).1)
  have hg := (profile hn y hh le_rfl (fun _ ↦ hy) hw).2.2.1
  have he := logLik_diff hn y hh hr.le ht (fun _ ↦ hy)
  linarith only [hg,he,hb,mul_lt_mul_of_pos_left hs hn']

end Asymptotics.NIGLevyProfile
