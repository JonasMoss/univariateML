module

public import Asymptotics.Families.SkewTHalfArgLip
public import Asymptotics.Families.SkewTHalfDensityLip
public import Asymptotics.Families.SkewTHalfPenalty
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Dependence of the skew-t tail loss on inverse degrees of freedom

Integrating the density difference in the upper tail preserves a
summable power of the depth. The selection distribution has one more
degree of freedom than the bulk, so its inverse degrees of freedom range
only from zero to one half. Its CDF is at least one half at every
nonnegative argument.

## Deviations

The estimates here concern positive depths of at least one. The
density difference estimate is a separate input to the integration step.
-/

@[expose] public section

open Real Set MeasureTheory
namespace Asymptotics.SkewTHalfTailLip

open SkewStudentNormalCDF (kernelExt ordinaryCDFExt cdfInv_eq)
open Twopiece3StudentMills (kernel_integrable cdf_integral)
open SkewStudentCDF (cdfInv)
open SkewTHalfPenalty (loss cdf_strictMono cdf_zero)

private theorem log_bound {a b : ℝ} (ha : 1 / 2 ≤ a) (hb : 1 / 2 ≤ b) :
    |log a - log b| ≤ 2 * |a-b| := by
  wlog h : b ≤ a generalizing a b
  · rw [abs_sub_comm, abs_sub_comm a b]
    exact this hb ha (le_of_not_ge h)
  have hb' : 0 < b := by linarith
  have ha' := hb'.trans_le h
  rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hb' h)),
    abs_of_nonneg (sub_nonneg.mpr h), ← log_div ha'.ne' hb'.ne']
  refine (log_le_sub_one_of_pos (div_pos ha' hb')).trans ?_
  rw [sub_le_iff_le_add, div_le_iff₀ hb']
  nlinarith only [mul_nonneg (sub_nonneg.mpr h) (sub_nonneg.mpr hb)]

private theorem transform_mem {s : ℝ} (hs : s ∈ Icc (0 : ℝ) 1) :
    s / (1+s) ∈ Icc (0 : ℝ) (1 / 2) := by
  have hp : 0 < 1+s := by linarith [hs.1]
  exact ⟨div_nonneg hs.1 hp.le, (div_le_iff₀ hp).mpr (by linarith [hs.2])⟩

private theorem contraction {s t : ℝ} (hs : 0 ≤ s) (ht : 0 ≤ t) :
    |s / (1+s) - t / (1+t)| ≤ |s-t| := by
  have hp : 1 ≤ (1+s)*(1+t) := by nlinarith
  rw [show s / (1+s) - t / (1+t) = (s-t) / ((1+s)*(1+t)) by field_simp; ring,
    abs_div, abs_of_pos (zero_lt_one.trans_le hp)]
  exact div_le_self (abs_nonneg _) hp

private theorem survival {s : ℝ} (hs : s ∈ Icc (0 : ℝ) 1) (z : ℝ) :
    1 - ordinaryCDFExt s z = ∫ x in Ioi z, kernelExt s x := by
  rw [cdf_integral hs, ← HalfStudentSelectionTail.kernel_mass hs]
  have h := integral_add_compl (s := Iic z) measurableSet_Iic (kernel_integrable hs)
  rw [compl_Iic] at h
  linarith only [h]

theorem cdf_bound {C : ℝ} (hC : 0 < C)
    (h : ∀ s ∈ Icc (0 : ℝ) (1 / 2), ∀ t ∈ Icc (0 : ℝ) (1 / 2), ∀ z : ℝ, 1 ≤ z →
      |kernelExt s z - kernelExt t z| ≤ C * |s-t| / z ^ (5/2 : ℝ))
    {s t z : ℝ} (hs : s ∈ Icc (0 : ℝ) 1) (ht : t ∈ Icc (0 : ℝ) 1) (hz : 1 ≤ z) :
    |cdfInv s z - cdfInv t z| ≤ (2/3*C) * |s-t| / z ^ (3/2 : ℝ) := by
  have hz' := zero_lt_one.trans_le hz
  let a := s/(1+s)
  let b := t/(1+t)
  have ha := transform_mem hs
  have hb := transform_mem ht
  have ha' : a ∈ Icc (0 : ℝ) 1 := ⟨ha.1, ha.2.trans (by norm_num)⟩
  have hb' : b ∈ Icc (0 : ℝ) 1 := ⟨hb.1, hb.2.trans (by norm_num)⟩
  have he : cdfInv s z - cdfInv t z = ∫ x in Ioi z, kernelExt b x - kernelExt a x := by
    rw [cdfInv_eq hs.1, cdfInv_eq ht.1,
      integral_sub (kernel_integrable hb').integrableOn (kernel_integrable ha').integrableOn,
      ← survival hb', ← survival ha']
    unfold a b
    ring
  have hi : IntegrableOn (fun x : ℝ ↦ C * |s-t| * x ^ (-(5/2) : ℝ)) (Ioi z) :=
    (integrableOn_Ioi_rpow_of_lt (by norm_num : (-(5/2) : ℝ) < -1) hz').const_mul _
  rw [he, ← Real.norm_eq_abs]
  refine (norm_integral_le_of_norm_le hi ?_).trans_eq ?_
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    have hx' : 0 < x := hz'.trans hx
    rw [Real.norm_eq_abs, abs_sub_comm, rpow_neg hx'.le, ← div_eq_mul_inv]
    exact (h a ha b hb x (hz.trans hx.le)).trans
      (div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_left (contraction hs.1 ht.1) hC.le) (by positivity))
  · rw [integral_const_mul, integral_Ioi_rpow_of_lt (by norm_num : (-(5/2) : ℝ) < -1) hz',
      show (-(5/2) : ℝ) + 1 = -(3/2) by norm_num, rpow_neg hz'.le]
    ring

theorem tail_of_density
    (h : ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) (1 / 2), ∀ t ∈ Icc (0 : ℝ) (1 / 2),
      ∀ z : ℝ, 1 ≤ z → |kernelExt s z - kernelExt t z| ≤ C * |s-t| / z ^ (5/2 : ℝ)) :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) 1, ∀ t ∈ Icc (0 : ℝ) 1,
      ∀ z : ℝ, 1 ≤ z → |loss s z - loss t z| ≤ C * |s-t| / z ^ (3/2 : ℝ) := by
  obtain ⟨C,hC,h⟩ := h
  refine ⟨4/3*C, by positivity, ?_⟩
  intro s hs t ht z hz
  have hl {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) : 1/2 ≤ cdfInv u z :=
    (cdf_zero hu).symm.le.trans ((cdf_strictMono hu).monotone (zero_le_one.trans hz))
  rw [loss, loss, neg_sub_neg, abs_sub_comm]
  exact (log_bound (hl hs) (hl ht)).trans
    ((mul_le_mul_of_nonneg_left (cdf_bound hC h hs ht hz) (by norm_num : (0 : ℝ) ≤ 2)).trans_eq
      (by ring))

/-- Uniform tail sensitivity for the negative log selection CDF in the
bulk inverse degrees of freedom, including both endpoints. -/
theorem tail :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) 1, ∀ t ∈ Icc (0 : ℝ) 1,
      ∀ z : ℝ, 1 ≤ z → |loss s z - loss t z| ≤ C * |s-t| / z ^ (3/2 : ℝ) :=
  tail_of_density SkewTHalfDensityLip.tail

/-- Moving both the selection argument and the distribution gives
a summable one-sided estimate at either endpoint. -/
theorem shift : ∃ C > (0 : ℝ), ∀ t ∈ ({0,1} : Set ℝ), ∀ k ∈ Icc (0 : ℝ) 1,
    |k - t| ≤ 1 / 2 → ∀ v w : ℝ, 1 ≤ v / sqrt (1 + w^2) →
      loss t (v / sqrt (1 + t*w^2)) - loss k (v / sqrt (1 + k*w^2)) ≤
        C * |k - t| / (v / sqrt (1 + w^2)) ^ (3/2 : ℝ) := by
  obtain ⟨A,hA,ha⟩ := SkewTHalfArgLip.shift
  obtain ⟨B,hB,hb⟩ := tail
  refine ⟨A+B, by positivity, ?_⟩
  intro t ht k hk hkt v w hv
  have ht' : t ∈ Icc (0 : ℝ) 1 := by
    rcases ht with rfl | ht
    · norm_num
    rw [mem_singleton_iff] at ht
    simp [ht]
  have hp : 0 < v := (sqrt_pos.mpr (by positivity : 0 < 1+w^2)).trans_le
    (by simpa using (le_div_iff₀ (by positivity : 0 < sqrt (1+w^2))).mp hv)
  have hm : v / sqrt (1 + w^2) ≤ v / sqrt (1 + k*w^2) :=
    div_le_div_of_nonneg_left hp.le (by positivity [hk.1])
      (sqrt_le_sqrt (add_le_add le_rfl (mul_le_of_le_one_left (sq_nonneg _) hk.2)))
  have h1 := ha t ht k hk hkt v w hv
  have h2 := hb t ht' k hk _ (hv.trans hm)
  rw [abs_sub_comm t k] at h2
  have hu : (v / sqrt (1 + w^2)) ^ (3/2 : ℝ) ≤ (v / sqrt (1 + w^2)) ^ 2 := by
    rw [← rpow_two (v / sqrt (1 + w^2))]
    exact rpow_le_rpow_of_exponent_le hv (by norm_num)
  have h3 := h1.trans (div_le_div_of_nonneg_left (by positivity) (by positivity) hu)
  have h4 := (le_trans (le_abs_self _) h2).trans
    (div_le_div_of_nonneg_left (by positivity) (by positivity)
      (rpow_le_rpow (by positivity) hm (by norm_num : 0 ≤ (3/2 : ℝ))))
  rw [add_mul, add_div]
  exact (sub_add_sub_cancel _ _ _).symm.le.trans (add_le_add h3 h4)

end Asymptotics.SkewTHalfTailLip
