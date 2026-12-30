module

public import UnivariateML.Family.ZipfMandelbrot
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Identification of finite Zipf–Mandelbrot shapes

The first log odds are the exponent times the first log spacing.
For three ranks, dividing the next log odds by the first removes the
exponent. Strict monotonicity and continuity of the inverse at each
finite truth follow from a strict secant inequality.

## Deviations

Joint shape recovery requires three available ranks and nonzero power.
At power zero the entire distribution is independent of the shift.
-/

@[expose] public section

open Set Real Filter Topology

namespace UnivariateML.ZipfMandelbrot

noncomputable section

def spacing (v : ℝ) := log ((v + 2) / (v + 1))
def stepLog (t : ℝ) := log (2 - exp (-t))
def ratio (v : ℝ) := stepLog (spacing v) / spacing v

theorem spacing_pos {v : ℝ} (hv : -1 < v) : 0 < spacing v :=
  log_pos ((one_lt_div (by linarith : 0 < v + 1)).mpr (by linarith))

theorem spacing_anti : StrictAntiOn spacing (Ioi (-1)) := by
  intro x hx y hy h
  change -1 < x at hx
  change -1 < y at hy
  have hx' : 0 < x + 1 := by linarith
  have hy' : 0 < y + 1 := by linarith
  apply Real.log_lt_log (div_pos (by linarith) hy')
  rw [div_lt_div_iff₀ hy' hx']
  linarith

theorem step_eq {v : ℝ} (hv : -1 < v) :
    stepLog (spacing v) = log ((v + 3) / (v + 2)) := by
  have h1 : 0 < v + 1 := by linarith
  have h2 : 0 < v + 2 := by linarith
  rw [stepLog, spacing, exp_neg, exp_log (div_pos h2 h1), inv_div]
  congr 1
  field_simp
  ring

private theorem secant {x y : ℝ} (hx : 0 < x) (hxy : x < y) :
    stepLog y / y < stepLog x / x := by
  have hy := hx.trans hxy
  let t := x / y
  have ht : 0 < t := div_pos hx hy
  have ht' : t < 1 := (div_lt_one hy).mpr hxy
  have hsum : 1 - t + t = 1 := by ring
  have hty : t * y = x := div_mul_cancel₀ _ hy.ne'
  have h := strictConvexOn_exp.2 (mem_univ (0 : ℝ)) (mem_univ (-y)) (by linarith)
    (sub_pos.mpr ht') ht hsum
  simp only [smul_eq_mul, mul_zero, zero_add, mul_neg, hty, exp_zero, mul_one] at h
  have h₂ : 0 < 2 - exp (-y) := by linarith [exp_le_one_iff.mpr (neg_nonpos.mpr hy.le)]
  have hl := strictConcaveOn_log_Ioi.concaveOn.2 (show (1 : ℝ) ∈ Ioi 0 from zero_lt_one)
    (show 2 - exp (-y) ∈ Ioi 0 from h₂) (sub_pos.mpr ht').le ht.le hsum
  simp only [smul_eq_mul, log_one, mul_zero, zero_add, mul_one] at hl
  have hlt : t * stepLog y < stepLog x :=
    hl.trans_lt (Real.log_lt_log (by nlinarith) (by linarith))
  rw [div_lt_div_iff₀ hy hx]
  nth_rw 1 [← hty]
  nlinarith only [mul_lt_mul_of_pos_right hlt hy]

theorem ratio_mono : StrictMonoOn ratio (Ioi (-1)) := by
  intro x hx y hy h
  exact secant (spacing_pos hy) (spacing_anti hx hy h)

theorem recover_monotone {f : ℝ → ℝ} (hf : StrictMonoOn f (Ioi (-1))) {v : ℝ}
    (hv : -1 < v) {b : ℕ → ℝ} (hb : ∀ᶠ n in atTop, -1 < b n)
    (h : Tendsto (fun n ↦ f (b n)) atTop (𝓝 (f v))) : Tendsto b atTop (𝓝 v) := by
  refine tendsto_order.mpr ⟨fun c hc ↦ ?_, fun c hc ↦ ?_⟩
  · rcases le_or_gt c (-1) with hle | hgt
    · exact hb.mono fun _ hn ↦ hle.trans_lt hn
    filter_upwards [hb, h.eventually (lt_mem_nhds (hf hgt hv hc))] with n hn he
    exact (hf.lt_iff_lt hgt hn).mp he
  · have hgt := hv.trans hc
    filter_upwards [hb, h.eventually (gt_mem_nhds (hf hv hgt hc))] with n hn he
    exact (hf.lt_iff_lt hn hgt).mp he

variable {N : ℕ} {s v : ℝ}

theorem first_odds (hN : 2 ≤ N) (hv : -1 < v) (s : ℝ) :
    log (mass s v N 1) - log (mass s v N 2) = s * spacing v := by
  have h1 : 0 < v + 1 := by linarith
  have h2 : 0 < v + 2 := by linarith
  have hp := partition_pos s v (m := N) (by omega)
  rw [mass, ite_eq_left ⟨by decide, by omega⟩, mass, ite_eq_left ⟨by decide, hN⟩,
    weight, weight, log_div (exp_pos _).ne' hp.ne', log_div (exp_pos _).ne' hp.ne',
    log_exp, log_exp, spacing, log_div h2.ne' h1.ne']
  push_cast
  rw [add_comm 1 v, add_comm 2 v]
  ring

theorem second_odds (hN : 3 ≤ N) (hv : -1 < v) (s : ℝ) :
    log (mass s v N 2) - log (mass s v N 3) = s * stepLog (spacing v) := by
  have h2 : 0 < v + 2 := by linarith
  have h3 : 0 < v + 3 := by linarith
  have hp := partition_pos s v (m := N) (by omega)
  rw [mass, ite_eq_left ⟨by decide, by omega⟩, mass, ite_eq_left ⟨by decide, hN⟩,
    weight, weight, log_div (exp_pos _).ne' hp.ne', log_div (exp_pos _).ne' hp.ne',
    log_exp, log_exp, step_eq hv, log_div h3.ne' h2.ne']
  push_cast
  rw [add_comm 2 v, add_comm 3 v]
  ring

theorem zero_power (v w : ℝ) (N k : ℕ) : mass 0 v N k = mass 0 w N k := by
  simp [mass, partition, weight]

theorem log_mass_tendsto {a b : ℕ → ℝ} {j : ℕ} (hj : 0 < j) (hj' : j ≤ N)
    (h : Tendsto (fun n ↦ mass (a n) (b n) N j) atTop (𝓝 (mass s v N j))) :
    Tendsto (fun n ↦ log (mass (a n) (b n) N j)) atTop (𝓝 (log (mass s v N j))) := by
  apply h.log
  rw [mass, ite_eq_left ⟨hj, hj'⟩]
  exact (div_pos (exp_pos _) (partition_pos _ _ (hj.trans_le hj'))).ne'

theorem first_recovery (hN : 2 ≤ N) (hv : -1 < v) {a b : ℕ → ℝ}
    (hb : ∀ᶠ n in atTop, -1 < b n)
    (h : ∀ j, 0 < j → j ≤ N →
      Tendsto (fun n ↦ mass (a n) (b n) N j) atTop (𝓝 (mass s v N j))) :
    Tendsto (fun n ↦ a n * spacing (b n)) atTop (𝓝 (s * spacing v)) := by
  have hl (j : ℕ) (hj : 0 < j) (hj' : j ≤ N) :=
    log_mass_tendsto hj hj' (h j hj hj')
  rw [← first_odds hN hv s]
  apply ((hl 1 (by decide) (by omega)).sub (hl 2 (by decide) hN)).congr'
  exact hb.mono fun n hn ↦ first_odds hN hn (a n)

theorem held_power_recovery (hN : 2 ≤ N) (hs : s ≠ 0) (hv : -1 < v) {b : ℕ → ℝ}
    (hb : ∀ᶠ n in atTop, -1 < b n)
    (h : ∀ j, 0 < j → j ≤ N →
      Tendsto (fun n ↦ mass s (b n) N j) atTop (𝓝 (mass s v N j))) :
    Tendsto b atTop (𝓝 v) := by
  have he := (first_recovery (a := fun _ ↦ s) hN hv hb h).div_const s
  apply recover_monotone (f := fun u ↦ -spacing u)
    (fun _ hx _ hy hxy ↦ neg_lt_neg (spacing_anti hx hy hxy)) hv hb
  simpa [hs] using he.neg

theorem joint_recovery (hN : 3 ≤ N) (hs : s ≠ 0) (hv : -1 < v) {a b : ℕ → ℝ}
    (hb : ∀ᶠ n in atTop, -1 < b n)
    (h : ∀ j, 0 < j → j ≤ N →
      Tendsto (fun n ↦ mass (a n) (b n) N j) atTop (𝓝 (mass s v N j))) :
    Tendsto a atTop (𝓝 s) ∧ Tendsto b atTop (𝓝 v) := by
  have h₁ := first_recovery (by omega) hv hb h
  have hl (j : ℕ) (hj : 0 < j) (hj' : j ≤ N) :=
    log_mass_tendsto hj hj' (h j hj hj')
  have h₂ : Tendsto (fun n ↦ a n * stepLog (spacing (b n))) atTop
      (𝓝 (s * stepLog (spacing v))) := by
    rw [← second_odds hN hv s]
    apply ((hl 2 (by decide) (by omega)).sub (hl 3 (by decide) hN)).congr'
    exact hb.mono fun n hn ↦ second_odds hN hn (a n)
  have hn := mul_ne_zero hs (spacing_pos hv).ne'
  have hratio := h₂.div h₁ hn
  rw [mul_div_mul_left _ _ hs] at hratio
  have hshift : Tendsto b atTop (𝓝 v) := by
    apply recover_monotone ratio_mono hv hb
    apply hratio.congr'
    filter_upwards [h₁.eventually (eventually_ne_nhds hn)] with n hu
    exact mul_div_mul_left _ _ (left_ne_zero_of_mul hu)
  have hspacing : Tendsto (fun n ↦ spacing (b n)) atTop (𝓝 (spacing v)) := by
    have hc : ContinuousAt spacing v := by
      unfold spacing
      exact ContinuousAt.log (by fun_prop (disch := linarith))
        (div_pos (by linarith) (by linarith)).ne'
    exact hc.tendsto.comp hshift
  refine ⟨?_, hshift⟩
  have ht := h₁.div hspacing (spacing_pos hv).ne'
  rw [mul_div_cancel_right₀ _ (spacing_pos hv).ne'] at ht
  apply ht.congr'
  exact hb.mono fun n hu ↦ mul_div_cancel_right₀ _ (spacing_pos hu).ne'

end

end UnivariateML.ZipfMandelbrot
