module

public import Asymptotics.Families.FKMLFractionalDensity
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional FKML derivative remainders

The spatial score uses inward distance in units σ/t. Its pole approximation
has a power saving of 1/t − 1. All constants apply to the full opposite shape
range, with either endpoint oriented as the active side.

## Deviations
These are deterministic bounds on the half of the quantile interval near
the active endpoint. They do not bound derivatives in the shape parameters.
-/

@[expose] public section
noncomputable section

open Real Set Asymptotics.FKMLWindows
namespace Asymptotics.FKMLFractionalDensity

private theorem pole_algebra {u v w b t a : ℝ}
    (hu : u ∈ Icc 0 (2 * a)) (hv : v ∈ Icc 0 (4 * a))
    (hw : w ∈ Icc 0 (2 * v)) (hb : b ∈ Icc 0 1)
    (ht : 1 / 2 ≤ t) (ha : a ∈ Icc 0 1) :
    |(1 + u) * (b - w / t) / (1 + v)^2 - b| ≤ 56 * a := by
  have h1 : 0 ≤ 1 + u := by linarith [hu.1]
  have h2 : 1 ≤ (1 + v)^2 := by nlinarith [hv.1]
  have h3 : 0 < (1 + v)^2 := by linarith
  have h4 : 0 ≤ w / t := div_nonneg hw.1 (by linarith)
  have h5 : w / t ≤ 4 * v := (div_le_iff₀ (by linarith : 0 < t)).mpr
    (by nlinarith [hw.2, hv.1])
  have h6 : (1 + u) * (w / t) ≤ 12 * v :=
    calc
      _ ≤ 3 * (4 * v) := mul_le_mul (by linarith [hu.2, ha.2]) h5 h4 (by norm_num)
      _ = _ := by ring
  have h7 : (1 + u) * b ≥ b := by nlinarith [hu.1, hb.1]
  have h8 : ((1 + v)^2 - 1) * b ≤ 2 * v * (1 + v)^2 :=
    calc
      _ ≤ (1 + v)^2 - 1 := mul_le_of_le_one_right (by linarith) hb.2
      _ ≤ _ := by nlinarith [sq_nonneg v, mul_nonneg hv.1 (sq_nonneg v)]
  rw [abs_le, le_sub_iff_add_le, sub_le_iff_le_add, le_div_iff₀ h3, div_le_iff₀ h3]
  constructor
  · have hx := mul_le_mul_of_nonneg_right hv.2 h3.le
    have hy : v ≤ v * (1 + v)^2 := le_mul_of_one_le_right hv.1 h2
    linarith
  · have hx := mul_le_mul_of_nonneg_left h2 (show 0 ≤ 56 * a + b by linarith [ha.1,hb.1])
    have hy := mul_nonneg h1 h4
    nlinarith [hu.1,hu.2,hb.2,ha.1]

variable {t r p : ℝ}

private theorem power_bound (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    p ^ (1 - t) ∈ Icc 0 1 ∧ p ^ (1 - t) ≤ gap t r p ^ (1 / t - 1) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hβ : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  refine ⟨⟨rpow_nonneg hp.1.le _, rpow_le_one hp.1.le (by linarith [hp.2])
    (by linarith [ht.2])⟩, ?_⟩
  have h := rpow_le_rpow (rpow_nonneg hp.1.le t)
    (gap_lower_closed ht hr ⟨hp.1, by linarith [hp.2]⟩) hβ.le
  rwa [← rpow_mul hp.1.le, show t * (1/t-1) = 1-t by field_simp] at h

/-- Multiplying the score by the normalized inward distance exposes the
pole coefficient and a uniform error of order p^(1−t). -/
theorem pole_error_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |gap t r p * score t r p - (1/t-1)| ≤ 56 * p ^ (1-t) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h1 := hp.1
  have h2 : 0 < 1-p := by linarith [hp.2]
  let w := (1-r)*(1-p) ^ (r-2) / p ^ (t-2)
  have hw : w ∈ Icc 0 (2 * ((1-p) ^ (r-1) / p ^ (t-1))) := by
    unfold w
    constructor
    · have h3 := sub_nonneg.mpr hr.2
      positivity
    · rw [show r-2 = (r-1)-1 by ring, show t-2 = (t-1)-1 by ring,
        rpow_sub h2, rpow_sub h1, rpow_one, rpow_one]
      have aux : (1-r)*p ≤ 2*(1-p) := by nlinarith [hr.1, hp.2]
      field_simp
      nlinarith
  have hb : 1/t-1 ∈ Icc (0:ℝ) 1 := by
    constructor
    · rw [sub_nonneg, le_div_iff₀ ht0]
      linarith [ht.2]
    · rw [sub_le_iff_le_add, div_le_iff₀ ht0]
      linarith [ht.1]
  obtain ⟨hu,hv⟩ := factor_bounds_closed ht hr hp
  have he := pole_algebra hu hv hw hb ht.1 (power_bound ht hr hp).1
  rw [score_factor hp.1]
  convert he using 3
  unfold w
  field_simp

theorem pole_error (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |gap t r p * score t r p - (1/t-1)| ≤ 56 * p ^ (1-t) :=
  pole_error_closed ⟨ht.1.le, ht.2⟩ hr hp

/-- Spatial score residual in distance units. -/
theorem score_error_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |score t r p - (1/t-1) / gap t r p| ≤ 56 * gap t r p ^ (1/t-2) := by
  have hg := (rpow_pos_of_pos hp.1 t).trans_le
    (gap_lower_closed ht hr ⟨hp.1, by linarith [hp.2]⟩)
  have he := (pole_error_closed ht hr hp).trans (mul_le_mul_of_nonneg_left
    (power_bound ht hr hp).2 (by norm_num))
  rw [show 1/t-2 = (1/t-1)-1 by ring, rpow_sub hg, rpow_one, ← mul_div_assoc,
    le_div_iff₀ hg, ← abs_of_pos hg, ← abs_mul]
  simpa only [sub_mul, div_mul_cancel₀ _ hg.ne', abs_of_pos hg, mul_comm (score t r p)] using he

theorem score_error (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |score t r p - (1/t-1) / gap t r p| ≤ 56 * gap t r p ^ (1/t-2) :=
  score_error_closed ⟨ht.1.le, ht.2⟩ hr hp

/-- The normalized second derivative of the log density. -/
def curvature (t r p : ℝ) : ℝ :=
  2 * (score t r p)^2 -
  ((1-t)*(2-t)*p ^ (t-3) + (1-r)*(2-r)*(1-p) ^ (r-3)) /
    (t^2 * (p ^ (t-1) + (1-p) ^ (r-1))^3)

/-- Differentiating the spatial score with respect to tail probability. -/
theorem curvature_derivative (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (score t r)
      (curvature t r p * (t * (p ^ (t-1) + (1-p) ^ (r-1)))) p := by
  have h1 := hp.1
  have h2 := sub_pos.mpr hp.2
  have hid := hasDerivAt_id' p
  have hv := hid.const_sub 1
  have hd := (hid.rpow_const (p := t-1) (.inl h1.ne')).add
    (hv.rpow_const (p := r-1) (.inl h2.ne'))
  have hg := ((hid.rpow_const (p := t-2) (.inl h1.ne')).const_mul (1-t)).sub
    ((hv.rpow_const (p := r-2) (.inl h2.ne')).const_mul (1-r))
  have he := hg.div ((hd.pow 2).const_mul t)
    (show t * (p ^ (t-1) + (1-p) ^ (r-1))^2 ≠ 0 by positivity)
  simp only [one_mul, neg_mul, Pi.add_apply, Pi.sub_apply,
    show t-1-1 = t-2 by ring, show r-1-1 = r-2 by ring,
    show t-2-1 = t-3 by ring, show r-2-1 = r-3 by ring] at he
  convert he using 1
  · rfl
  unfold curvature score
  norm_num
  field_simp
  ring

private theorem curvature_algebra {u v b w a : ℝ}
    (hu : u ∈ Icc 0 (2 * a)) (hv : v ∈ Icc 0 (4 * a))
    (hw : w ∈ Icc 0 (24 * v)) (hb : b ∈ Icc 0 3)
    (ha : a ∈ Icc 0 1) :
    |(1+u)^2 * (b+w) / (1+v)^3 - b| ≤ 900 * a := by
  have h1 : 1 ≤ (1+u)^2 := by nlinarith [hu.1]
  have h2 : (1+u)^2 ≤ 9 := by nlinarith [hu.1,hu.2,ha.2]
  have h3 : (1+u)^2 - 1 ≤ 8 * a := by nlinarith [hu.1,hu.2,ha.2]
  have h4 : 1 ≤ (1+v)^3 := one_le_pow₀ (by linarith [hv.1])
  have h5 : 0 < (1+v)^3 := by linarith
  have h6 : (1+v)^3 - 1 ≤ 3*v*(1+v)^3 := by
    nlinarith [sq_nonneg v, mul_nonneg hv.1 (sq_nonneg v), sq_nonneg (v^2)]
  rw [abs_le, le_sub_iff_add_le, sub_le_iff_le_add, le_div_iff₀ h5, div_le_iff₀ h5]
  constructor
  · have hb' : ((1+v)^3 - 1) * b ≤ 36 * a * (1+v)^3 := by
      calc
        _ ≤ (3*v*(1+v)^3) * 3 := mul_le_mul h6 hb.2 hb.1
          (by have := hv.1; positivity)
        _ ≤ _ := by linarith [mul_le_mul_of_nonneg_right hv.2 h5.le]
    have h7 := le_mul_of_one_le_left hb.1 h1
    linarith [mul_nonneg (sq_nonneg (1+u)) hw.1, mul_nonneg ha.1 h5.le]
  · have hb' := mul_le_mul h3 hb.2 hb.1 (by linarith [ha.1])
    have hw' := mul_le_mul h2 (hw.2.trans (show 24*v ≤ 96*a by linarith [hv.2]))
      hw.1 (by norm_num : (0:ℝ) ≤ 9)
    have h8 := le_mul_of_one_le_right (show 0 ≤ 900*a+b by linarith [hb.1,ha.1]) h4
    linarith [ha.1]

private theorem curvature_factor (ht : 0 < t) (hp : 0 < p) (hp' : p < 1) :
    (gap t r p)^2 * curvature t r p =
      2 * (gap t r p * score t r p)^2 -
      (1 + t * opposite r p / p ^ t)^2 *
        ((1-t)*(2-t)/t^2 + (1-r)*(2-r)*(1-p) ^ (r-3) / (p ^ (t-3) * t^2)) /
          (1 + (1-p) ^ (r-1) / p ^ (t-1))^3 := by
  have hv := sub_pos.mpr hp'
  have h1 : p ^ (t-1) + (1-p) ^ (r-1) =
      p ^ (t-1) * (1 + (1-p) ^ (r-1) / p ^ (t-1)) := by
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have h2 : gap t r p = p ^ t * (1 + t * opposite r p / p ^ t) := by
    unfold gap
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have h3 : (p ^ t)^2 * p ^ (t-3) = (p ^ (t-1)) ^ 3 := by
    rw [sq, ← rpow_add hp, ← rpow_add hp, pow_succ, sq, ← rpow_add hp, ← rpow_add hp]
    congr 1
    ring
  unfold curvature
  rw [mul_sub, mul_left_comm, ← mul_pow]
  congr 1
  rw [h1, h2, mul_pow, mul_pow, ← h3]
  field_simp

private theorem curvature_upper {a u v w z : ℝ} (ha : a ∈ Ioo (0:ℝ) 1)
    (hu : 0 ≤ u) (hv : v ∈ Icc (0:ℝ) 1) (hw : w ∈ Icc 0 (1-a)) (hz : 0 ≤ z) :
    2 * ((1 + u) * ((1-a) - w) / (a * (1+v)^2))^2 -
      (1+u)^2 * ((1-a)*(2-a)/a^2 + z) / (1+v)^3 ≤ -(1-a)/16 := by
  have ha₀ := ha.1
  have hv₀ := hv.1
  have hb := sub_pos.mpr ha.2
  have hc : 0 < 2-a := by linarith
  have hn : 0 ≤ 1-a-w := sub_nonneg.mpr hw.2
  calc
    _ ≤ 2 * ((1+u) * (1-a) / (a * (1+v)^2))^2 -
        (1+u)^2 * ((1-a)*(2-a)/a^2) / (1+v)^4 := by
      apply sub_le_sub
      · have h := sub_le_self (1-a) hw.1
        gcongr 2 * ((1+u) * ?_ / _) ^ 2
      · gcongr <;> first | exact le_add_of_nonneg_right hz | linarith
    _ = -((1+u)^2 * (1-a) / (a * (1+v)^4)) := by field_simp; ring
    _ ≤ _ := by
      rw [neg_div, neg_le_neg_iff]
      have h1 : (1:ℝ) ≤ (1+u)^2 := one_le_pow₀ (by linarith)
      have h2 : a * (1+v)^4 ≤ 16 := by
        calc
          _ ≤ 1 * (1+1:ℝ)^4 := by gcongr <;> linarith [hv.2]
          _ = _ := by norm_num
      exact div_le_div₀ (by positivity) (le_mul_of_one_le_left hb.le h1) (by positivity) h2

/-- Uniform negative curvature even when the fitted shape crosses one half. -/
theorem curvature_negative (ht : t ∈ Ioo (0:ℝ) 1) (hr : r ∈ Icc (-1:ℝ) 1)
    (hp : p ∈ Ioc (0:ℝ) (1/2)) (hs : 8 * p ^ (1-t) ≤ 1-t) :
    gap t r p ^ 2 * curvature t r p ≤ -(1-t)/16 := by
  have h1 := hp.1
  have h2 : 0 < 1-p := by linarith [hp.2]
  let w := (1-r)*(1-p) ^ (r-2) / p ^ (t-2)
  have hw : w ∈ Icc 0 (2 * ((1-p) ^ (r-1) / p ^ (t-1))) := by
    unfold w
    constructor
    · have h3 := sub_nonneg.mpr hr.2
      positivity
    · rw [show r-2 = (r-1)-1 by ring, show t-2 = (t-1)-1 by ring,
        rpow_sub h2, rpow_sub h1, rpow_one, rpow_one]
      have aux : (1-r)*p ≤ 2*(1-p) := by nlinarith [hr.1, hp.2]
      field_simp
      nlinarith
  obtain ⟨hu, hv⟩ := factor_bounds_positive ht hr hp
  have h3 := sub_nonneg.mpr hr.2
  have h4 : 0 ≤ 2-r := by linarith
  rw [curvature_factor ht.1 h1 (by linarith), score_factor h1]
  exact curvature_upper ht hu.1 ⟨hv.1, by linarith [hv.2,ht.1]⟩
    ⟨hw.1, by linarith [hw.2,hv.2]⟩ (by positivity)

private theorem curvature_opposite (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    (1-r)*(2-r)*(1-p) ^ (r-3) / (p ^ (t-3) * t^2) ∈
      Icc 0 (24 * ((1-p) ^ (r-1) / p ^ (t-1))) := by
  have h1 := hp.1
  have h2 : 0 < 1-p := by linarith [hp.2]
  have h3 := sub_nonneg.mpr hr.2
  have h4 : 0 ≤ 2-r := by linarith
  have ht0 : 0 < t := by linarith [ht.1]
  constructor
  · positivity
  · rw [show r-3 = (r-1)-2 by ring, show t-3 = (t-1)-2 by ring,
        rpow_sub h2, rpow_sub h1, rpow_two, rpow_two]
    have aux : (1-r)*(2-r)*p^2 ≤ (24*t^2)*(1-p)^2 := by
      have hb : (1-r)*(2-r) ≤ 6 := by nlinarith [hr.1,hr.2]
      exact mul_le_mul (hb.trans (by nlinarith [ht.1])) (by nlinarith [hp.2])
        (sq_nonneg _) (by positivity)
    field_simp
    linarith

private theorem curvature_combine {y b a e : ℝ} (ha : a ∈ Icc 0 1) (hb : b ∈ Icc 0 1)
    (hy : |y - b| ≤ 56 * a) (he : |e - (2 * b ^ 2 + b)| ≤ 900 * a) :
    |(2 * y^2 - e) + b| ≤ 7400 * a := by
  have h1 : |y+b| ≤ 58 := by
    rw [abs_le] at hy ⊢
    constructor <;> linarith [hb.1,hb.2,ha.2]
  have h2 := mul_le_mul hy h1 (abs_nonneg _) (show 0 ≤ 56 * a by linarith [ha.1])
  rw [← abs_mul, mul_comm (y - b), ← sq_sub_sq, abs_le] at h2
  rw [abs_le] at he ⊢
  constructor <;> linarith [ha.1]

/-- The spatial derivative of the score has the same power saving as the score. -/
theorem curvature_error_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |curvature t r p + (1/t-1) / (gap t r p)^2| ≤ 7400 * gap t r p ^ (1/t-3) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hb : 1/t-1 ∈ Icc (0:ℝ) 1 := by
    constructor
    · rw [sub_nonneg, le_div_iff₀ ht0]
      linarith [ht.2]
    · rw [sub_le_iff_le_add, div_le_iff₀ ht0]
      linarith [ht.1]
  have hp' : p < 1 := by linarith [hp.2]
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (gap_lower_closed ht hr ⟨hp.1,hp'⟩)
  obtain ⟨hu,hv⟩ := factor_bounds_closed ht hr hp
  obtain ⟨ha,ha'⟩ := power_bound ht hr hp
  have hb' : (1-t)*(2-t)/t^2 ∈ Icc (0:ℝ) 3 := by
    rw [show (1-t)*(2-t)/t^2 = 2*(1/t-1)^2 + (1/t-1) by field_simp; ring]
    constructor <;> nlinarith [hb.1,hb.2]
  have hh := curvature_algebra hu hv (curvature_opposite ht hr hp) hb' ha
  rw [show (1-t)*(2-t)/t^2 = 2*(1/t-1)^2 + (1/t-1) by field_simp; ring] at hh
  have hf := curvature_combine ha hb (pole_error_closed ht hr hp) hh
  rw [show 2*(1/t-1)^2 + (1/t-1) = (1-t)*(2-t)/t^2 by field_simp; ring,
    ← curvature_factor ht0 hp.1 hp'] at hf
  have hg' := hf.trans (mul_le_mul_of_nonneg_left ha' (by norm_num))
  rw [show 1/t-3 = (1/t-1)-2 by ring, rpow_sub hg, rpow_two, ← mul_div_assoc,
    le_div_iff₀ (by positivity), ← abs_of_pos (sq_pos_of_pos hg), ← abs_mul]
  simpa only [add_mul, div_mul_cancel₀ _ (sq_pos_of_pos hg).ne', abs_of_pos (sq_pos_of_pos hg),
    mul_comm (curvature t r p)] using hg'

theorem curvature_error (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |curvature t r p + (1/t-1) / (gap t r p)^2| ≤ 7400 * gap t r p ^ (1/t-3) :=
  curvature_error_closed ⟨ht.1.le, ht.2⟩ hr hp

end Asymptotics.FKMLFractionalDensity
