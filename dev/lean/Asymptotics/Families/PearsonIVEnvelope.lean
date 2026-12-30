module

public import Asymptotics.Families.PearsonIVRecovery
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A uniform bound from the Pearson IV mode

The quadratic in the spatial derivative controls both the width of the
peak and the decrease on either side of the mode. The bounds involve no
skew cutoff, and hold with the original locations and scales unrestricted.

## Deviations

The peak and distance bounds apply to all proper powers. The stronger
power law requires the power to stay uniformly above one half.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p : V} {e t : ℝ}

def H (p : V) := L (mode p) p

def width (p : V) := sqrt (Q (coeff p) (mode p))

def ray (p : V) (e t : ℝ) := L (mode p + e * t) p

theorem width_pos (hp : p ∈ proper) : 0 < width p := sqrt_pos.mpr (Q_pos hp _)

theorem width_sq (hp : p ∈ proper) : (width p)^2 = Q (coeff p) (mode p) :=
  sq_sqrt (Q_pos hp _).le

theorem exists_ray (p : V) (x : ℝ) : ∃ e : ℝ, |e| = 1 ∧ mode p + e * |x - mode p| = x := by
  rcases le_total (mode p) x with h | h
  · exact ⟨1,abs_one,by rw [abs_of_nonneg (sub_nonneg.mpr h)]; ring⟩
  · exact ⟨-1,by simp,by rw [abs_of_nonpos (sub_nonpos.mpr h)]; ring⟩

theorem ray_deriv (hp : p ∈ proper) (he : |e| = 1) (t : ℝ) :
    HasDerivAt (ray p e) (-t / Q (coeff p) (mode p + e * t)) t := by
  have h := (deriv_L hp (mode p + e * t)).comp t
    (((hasDerivAt_id' t).const_mul e).const_add (mode p))
  rcases eq_or_eq_neg_of_abs_eq (he.trans abs_one.symm) with rfl | rfl <;>
    convert h using 1 <;> first | rfl | ring

theorem ray_anti (hp : p ∈ proper) (he : |e| = 1) : AntitoneOn (ray p e) (Ici 0) := by
  have hd := ray_deriv hp he
  refine antitoneOn_of_deriv_nonpos (convex_Ici _) (fun x _ ↦
    (hd x).continuousAt.continuousWithinAt) (fun x _ ↦
      (hd x).differentiableAt.differentiableWithinAt) ?_
  intro x hx
  rw [(hd x).deriv]
  exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (interior_subset hx)) (Q_pos hp _).le

theorem peak (hp : p ∈ proper) (x : ℝ) : L x p ≤ H p := by
  obtain ⟨e,he,h⟩ := exists_ray p x
  have ha := ray_anti hp he (mem_Ici.mpr le_rfl) (mem_Ici.mpr (abs_nonneg (x - mode p)))
    (abs_nonneg (x - mode p))
  simpa [ray,h,H] using ha

theorem integral_exp (hp : p ∈ proper) : (∫ x, exp (L x p)) = 1 := by
  have hc : Continuous (fun x ↦ L x p) := continuous_iff_continuousAt.mpr fun x ↦
    (deriv_L hp x).continuousAt
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
    (Real.continuous_exp.comp hc).aestronglyMeasurable]
  unfold L
  rw [normalized (p 0) hp.1 hp.2 (p 3), ENNReal.toReal_one]

theorem ray_distance (hp : p ∈ proper) (he : |e| = 1) (ht : 0 < t) :
    ray p e t ≤ -log t := by
  have hi : (∫ y, exp (ray p e y)) = 1 := by
    unfold ray
    rw [Measure.integral_comp_mul_left (fun x ↦ exp (L (mode p + x) p)) e,
      integral_add_left_eq_self (fun x ↦ exp (L x p)),abs_inv,he,inv_one,one_smul,integral_exp hp]
  have hint : Integrable (fun y ↦ exp (ray p e y)) volume := by
    by_contra h
    exact zero_ne_one ((integral_undef h).symm.trans hi)
  have hu := setIntegral_mono_on (μ := volume) (s := Icc 0 t)
    (integrableOn_const (by simp)) hint.integrableOn measurableSet_Icc
    (fun y hy ↦ exp_le_exp.mpr (ray_anti hp he (mem_Ici.mpr hy.1) (mem_Ici.mpr ht.le) hy.2))
  have hw := hu.trans (setIntegral_le_integral hint (ae_of_all _ fun _ ↦ (exp_pos _).le))
  rw [setIntegral_const,volume_real_Icc,sub_zero,max_eq_left ht.le,smul_eq_mul,hi] at hw
  have hlog := log_le_log (mul_pos ht (exp_pos _)) hw
  rw [log_mul ht.ne' (exp_pos _).ne',log_exp,log_one] at hlog
  linarith

theorem distance (hp : p ∈ proper) {x : ℝ} (hx : x ≠ mode p) : L x p ≤ -log |x - mode p| := by
  obtain ⟨e,he,h⟩ := exists_ray p x
  simpa only [ray,h] using ray_distance hp he (abs_pos.mpr (sub_ne_zero.mpr hx))

theorem height (hp : p ∈ proper) : H p + log (width p) ≤ 1 := by
  have hw := width_pos hp
  obtain ⟨e,he,hdir⟩ : ∃ e : ℝ, |e| = 1 ∧ 0 ≤ (mode p - p 0) * e := by
    rcases le_total (p 0) (mode p) with h | h
    · exact ⟨1,abs_one,by linarith⟩
    · exact ⟨-1,by simp,by linarith⟩
  have hd := ray_deriv hp he
  obtain ⟨u,hu,h⟩ := exists_hasDerivAt_eq_slope (ray p e)
    (fun t ↦ -t / Q (coeff p) (mode p + e * t)) hw
    (fun z _ ↦ (hd z).continuousAt.continuousWithinAt) (fun z _ ↦ hd z)
  have hq : (width p)^2 ≤ Q (coeff p) (mode p + e * u) := by
    rw [width_sq hp,Q_eq hp,Q_eq hp]
    apply div_le_div_of_nonneg_right _ (by linarith [hp.2])
    nlinarith [mul_nonneg hdir hu.1.le,sq_nonneg (e*u)]
  have hm := (div_eq_div_iff (Q_pos hp _).ne' (sub_pos.mpr hw).ne').mp h
  rw [show ray p e 0 = H p by simp [ray,H]] at hm
  have hh : H p ≤ ray p e (width p) + 1 := by
    apply le_of_mul_le_mul_right _ (Q_pos hp (mode p + e*u))
    nlinarith [mul_le_mul_of_nonneg_right hu.2.le hw.le]
  linarith [ray_distance hp he hw]

theorem loc_width (hp : p ∈ proper) :
    |mode p - p 0| ≤ sqrt (2 * p 2) * width p := by
  have hm : 0 < p 2 := by linarith [hp.2]
  apply le_of_sq_le_sq _ (mul_nonneg (sqrt_nonneg _) (width_pos hp).le)
  rw [sq_abs,mul_pow,sq_sqrt (by positivity),width_sq hp,Q_eq hp,
    mul_div_cancel₀ _ (by positivity)]
  exact le_add_of_nonneg_right (sq_nonneg _)

theorem Q_bound (hp : p ∈ proper) (he : |e| = 1) (ht : 0 ≤ t) :
    Q (coeff p) (mode p + e * t) ≤ (width p + t / sqrt (2 * p 2))^2 := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have h : (mode p - p 0)*e ≤ sqrt (2 * p 2) * width p := (le_abs_self ((mode p - p 0)*e)).trans (by
    rw [abs_mul,he,mul_one]; exact loc_width hp)
  have hd := mul_le_mul_of_nonneg_right h ht
  have he' : e^2 = 1 := by rw [← sq_abs, he,one_pow]
  have hs : 0 < sqrt (2 * p 2) := by positivity
  rw [Q_eq hp,div_le_iff₀ (by positivity),← sq_sqrt (show 0 ≤ 2 * p 2 by positivity),
    sqrt_sq hs.le,← mul_pow,add_mul,div_mul_cancel₀ _ hs.ne']
  have hw := width_sq hp
  rw [Q_eq hp,eq_div_iff (by positivity)] at hw
  have hw' : (width p * sqrt (2 * p 2))^2 = (mode p - p 0)^2 + (p 1)^2 := by
    rwa [mul_pow, sq_sqrt (by positivity)]
  rw [add_sq (width p * _),hw']
  nlinarith [congrArg (fun r : ℝ ↦ r * t^2) he']

theorem ray_decay (hp : p ∈ proper) (he : |e| = 1) {T a r : ℝ}
    (hT : 0 < T) (hr : 0 < r) (ha : 0 < a)
    (hc : r * (a + 1 / sqrt (2 * p 2)) ^ 2 ≤ 1) (hw : width p ≤ a * T) :
    AntitoneOn (fun y ↦ ray p e y + r * log y) (Ici T) := by
  have hd (y : ℝ) (hy : y ∈ Ici T) := (ray_deriv hp he y).add
    ((hasDerivAt_log (hT.trans_le hy).ne').const_mul r)
  refine antitoneOn_of_deriv_nonpos (convex_Ici _)
    (fun y hy ↦ (hd y hy).continuousAt.continuousWithinAt)
    (fun y hy ↦ (hd y (interior_subset hy)).differentiableAt.differentiableWithinAt) ?_
  intro y hy
  have hy' : T ≤ y := interior_subset hy
  have hy₀ := hT.trans_le hy'
  have hq := Q_pos hp (mode p + e*y)
  have h : r * Q (coeff p) (mode p + e*y) ≤ y^2 := by
    calc
      _ ≤ r * (width p + y / sqrt (2 * p 2))^2 :=
        mul_le_mul_of_nonneg_left (Q_bound hp he hy₀.le) hr.le
      _ ≤ r * (a*y + y / sqrt (2 * p 2))^2 := by
        have hw' := hw.trans (mul_le_mul_of_nonneg_left hy' ha.le)
        have hw₀ := width_pos hp
        gcongr
      _ = r * (a + 1 / sqrt (2 * p 2))^2 * y^2 := by ring
      _ ≤ _ := mul_le_of_le_one_left (sq_nonneg _) hc
  change deriv (ray p e + fun y ↦ r * log y) y ≤ 0
  rw [(hd y hy').deriv]
  rw [neg_div,add_comm,← sub_eq_add_neg,sub_nonpos,← div_eq_mul_inv,div_le_div_iff₀ hy₀ hq,← sq]
  exact h

theorem tail (hp : p ∈ proper) {x : ℝ} (hx : x ≠ mode p) {a r : ℝ}
    (hr : 0 < r) (ha : 0 < a) (hc : r * (a + 1 / sqrt (2 * p 2)) ^ 2 ≤ 1) :
    L x p ≤ r * (1 - log a) - (r-1) * H p - r * log |x - mode p| := by
  let T := width p / a
  have hw := width_pos hp
  have hT : 0 < T := div_pos hw ha
  have ht : log T ≤ 1 - H p - log a := by
    rw [show log T = _ from log_div hw.ne' ha.ne']
    linarith [height hp]
  rcases le_total |x - mode p| T with h | h
  · have h' := log_le_log (abs_pos.mpr (sub_ne_zero.mpr hx)) h
    linarith [peak hp x,mul_le_mul_of_nonneg_left (h'.trans ht) hr.le]
  obtain ⟨e,he,hy⟩ := exists_ray p x
  have hh := ray_decay hp he hT hr ha hc (by unfold T; rw [mul_div_cancel₀ _ ha.ne'])
    (mem_Ici.mpr le_rfl) (mem_Ici.mpr h) h
  simp only [ray,hy] at hh
  linarith [peak hp (mode p + e*T),mul_le_mul_of_nonneg_left ht hr.le]

end
end Asymptotics.PearsonIV.Mixed
end
