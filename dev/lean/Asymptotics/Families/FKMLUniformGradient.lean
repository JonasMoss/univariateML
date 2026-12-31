module

public import Asymptotics.Families.FKMLUniformScore
import all Asymptotics.Families.FKMLUniformMotion
import all Asymptotics.Families.FKMLUniformLift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A secant bound for releasing one FKML shape at fixed endpoints

Instead of differentiating through an arbitrarily small rank, compare a
positive deficit with zero at the very same fitted endpoints.

## Deviations
The rank equations hold at interior points. The opposite endpoint with
shape one is treated separately in the sample bound.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Secant

variable {c d U V R q x : ℝ}

def kernel (c d U V R q x : ℝ) :=
  -(1 / (2 * (2 + d))) + (1 + d) * (-R * log R / x) / 4 +
  (log R * log q) / (2 * (1 + R ^ d)) +
  ((-U * log U + (U - x)) / V) / ((1 - 2 * c) * (1 + R ^ d) ^ 2)

def limit (x : ℝ) := kernel 0 0 x (1 - x) (1 - x) x x

structure Eqns (c d U V R q x : ℝ) : Prop where
  hc : 0 ≤ c
  hc' : c ≤ 1 / 4
  hd : 0 ≤ d
  hU : U ∈ Ioo 0 1
  hV : V ∈ Ioo 0 1
  hR : R ∈ Ioo 0 1
  hq : q ∈ Ioo 0 1
  hx : x ∈ Ioo 0 1
  hp : U ^ (1 + c) + V ^ (1 + d) = 1
  hq' : q + R ^ (1 + d) = 1
  he : (2 + c + d) * x = (1 + c) * U + (1 + d) * (1 - V)
  he' : (2 + d) * x = q + (1 + d) * (1 - R)

private theorem loss {a t : ℝ} (ha : 0 ≤ a) (ht : t ∈ Ioo (0 : ℝ) 1) :
    0 ≤ t - t ^ (1 + a) ∧ t - t ^ (1 + a) ≤ a * (-t * log t) ∧ -t * log t ≤ 1 - t := by
  have ht0 := ht.1
  have h := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (inv_pos.mpr ht0)) ht0.le
  rw [log_inv, mul_sub, mul_inv_cancel₀ ht0.ne'] at h
  have h1 := mul_le_mul_of_nonneg_left (add_one_le_exp (log t * a)) ht0.le
  rw [← rpow_def_of_pos ht0, mul_comm t (t ^ a), ← rpow_add_one ht0.ne', add_comm a 1] at h1
  have h2 := rpow_le_rpow_of_exponent_ge ht0 ht.2.le (show (1 : ℝ) ≤ 1 + a by linarith)
  rw [rpow_one] at h2
  exact ⟨by linarith, by linarith, by linarith⟩

theorem Eqns.order (h : Eqns c d U V R q x) :
    1 - V ≤ x ∧ x ≤ U ∧ 1 - R ≤ x ∧ x ≤ q ∧ R ≤ V ∧ U ^ (1 + c) ≤ q := by
  have hu := (loss h.hc h.hU).1
  have hv := (loss h.hd h.hV).1
  have hr := (loss h.hd h.hR).1
  have h1 : 1 - V ≤ U := by linarith [h.hp]
  have h2 : 1 - R ≤ q := by linarith [h.hq']
  have hc := h.hc
  have hd := h.hd
  have he := h.he
  have he' := h.he'
  have hx : x ≤ U := by
    apply le_of_mul_le_mul_left _ (show 0 < 2 + c + d by positivity)
    nlinarith
  have ht : R ≤ V := by
    by_contra! heq
    have hl : U < q := by nlinarith
    have hm := rpow_lt_rpow h.hV.1.le heq (show 0 < 1 + d by positivity)
    linarith [h.hp, h.hq']
  have hxq := rpow_le_rpow h.hR.1.le ht (show 0 ≤ 1 + d by positivity)
  refine ⟨?_, hx, ?_, ?_, ht, by linarith [h.hp, h.hq']⟩
  · apply le_of_mul_le_mul_left _ (show 0 < 2 + c + d by positivity)
    nlinarith
  · apply le_of_mul_le_mul_left _ (show 0 < 2 + d by positivity)
    nlinarith
  · apply le_of_mul_le_mul_left _ (show 0 < 2 + d by positivity)
    nlinarith

private theorem secant_V (h : Eqns c d U V R q x) :
    log V - log R ≤ c * (((-U * log U + (U - x)) / V) / ((1 - 2 * c) * (1 + R ^ d))) := by
  obtain ⟨h1, h2, _, _, hr, _⟩ := h.order
  have hd := h.hd
  have hc := h.hc
  have hv := h.hV.1
  have hR := h.hR.1
  have h0 : 0 < 1 - 2 * c := by linarith [h.hc']
  have h3 : (V - R) * R ^ d ≤ V ^ (1 + d) - R ^ (1 + d) := by
    rw [add_comm (1 : ℝ) d, rpow_add_one hv.ne', rpow_add_one hR.ne', sub_mul]
    nlinarith [mul_le_mul_of_nonneg_left (rpow_le_rpow hR.le hr hd) hv.le]
  have h4 : (V - R) * (1 + R ^ d) ≤ c * (-U * log U + (U - x)) := by
    linarith [h.he, h.he', h.hp, h.hq', (loss hc h.hU).2.1, mul_nonneg hd (sub_nonneg.mpr hr)]
  have h5 : -U * log U + (U - x) ≤ 2 * V := by linarith [(loss hc h.hU).2.2]
  have h6 : (1 - 2 * c) * V ≤ R := by
    linarith [mul_le_mul_of_nonneg_left h5 hc,
      mul_nonneg (sub_nonneg.mpr hr) (rpow_pos_of_pos hR d).le]
  have ht := log_le_sub_one_of_pos (div_pos hv hR)
  rw [log_div hv.ne' hR.ne', div_sub_one hR.ne'] at ht
  apply ht.trans
  calc
    _ ≤ (V - R) / ((1 - 2 * c) * V) := div_le_div_of_nonneg_left (by linarith) (by positivity) h6
    _ ≤ _ := by
      field_simp
      linarith

private theorem secant_U (h : Eqns c d U V R q x) {t : ℝ} (ht : log x ≤ t) :
    R ^ d / (1 + R ^ d) * log U ≤ t / 2 + c * (-t) / 2 +
      d * ((1 + d) * (-R * log R / x) / 4 + (log R * log q) / (2 * (1 + R ^ d))) + c ^ 2*|t| := by
  obtain ⟨_, _, hl, hx, _, hu⟩ := h.order
  have hc := h.hc
  have hd := h.hd
  have hR := h.hR.1
  have hq := h.hq.1
  have hx0 := h.hx.1
  have hq1 := log_nonpos hq.le h.hq.2.le
  have hR1 := log_nonpos hR.le h.hR.2.le
  have h1 : log q - log x ≤ d * ((1 + d) * (-R * log R / x) / 2) := by
    have hh := log_le_sub_one_of_pos (div_pos hq hx0)
    rw [log_div hq.ne' hx0.ne', div_sub_one hx0.ne'] at hh
    apply hh.trans
    field_simp
    linarith [h.he', h.hq', mul_le_mul_of_nonneg_left (loss hd h.hR).2.1
      (show 0 ≤ 1 + d by positivity),
      mul_nonneg hd (sub_nonneg.mpr hx), congrArg (fun t => d * t) h.hq']
  have h2 : 1 / 2 - R ^ d / (1 + R ^ d) ≤ d * (-log R) / (2 * (1 + R ^ d)) := by
    have hh := add_one_le_exp (log R * d)
    rw [← rpow_def_of_pos hR] at hh
    field_simp
    linarith
  have h3 : (1 + c) * log U ≤ log q := by
    rw [← log_rpow h.hU.1]
    exact log_le_log (rpow_pos_of_pos h.hU.1 _) hu
  have h4 := mul_le_mul_of_nonneg_left h3 (show 0 ≤ R ^ d / (1 + R ^ d) by positivity)
  have h5 := mul_le_mul_of_nonpos_right h2 hq1
  have he : d * (-log R) / (2 * (1 + R ^ d)) * log q =
      -d * (log R * log q / (2 * (1 + R ^ d))) := by ring
  rw [he] at h5
  have h6 : 0 ≤ d * ((1 + d) * (-R * log R / x) / 4 + (log R * log q) / (2 * (1 + R ^ d))) := by
    rw [neg_mul, ← mul_neg]
    have hh := mul_nonneg_of_nonpos_of_nonpos hR1 hq1
    have := neg_nonneg.mpr hR1
    positivity
  apply le_of_mul_le_mul_left _ (show 0 < 1 + c by positivity)
  linarith only [ht, h1, h4, h5, mul_nonneg hc h6,
    mul_nonneg (pow_nonneg hc 3) (abs_nonneg t),
    mul_le_mul_of_nonneg_left (le_abs_self t) (sq_nonneg c),
    mul_nonneg (sq_nonneg c) (abs_nonneg t)]

def value (c d U V : ℝ) :=
  log (2 + c + d) - log (U ^ (-c) + V ^ (-d))

theorem secant (h : Eqns c d U V R q x) {u e : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) (he : 0 ≤ e)
    (ht : log x ≤ log u + e) :
    value c d U V - value 0 d q R ≤
      c * ((1 + log u) / 2 + e + c * (-log u) + d * kernel c d U V R q x) := by
  have hc := h.hc
  have hd := h.hd
  have hR := h.hR.1
  have hU := h.hU.1
  have hV := h.hV.1
  have h1 := tangent zero_lt_one (rpow_pos_of_pos hR (-d)) (rpow_pos_of_pos hU (-c))
    (rpow_pos_of_pos hV (-d))
  have h2 := log_le_sub_one_of_pos (show 0 < (2 + c + d) / (2 + d) by positivity)
  rw [log_div (by positivity) (by positivity), div_sub_one (by positivity),
    show 2 + c + d - (2 + d)=c by ring] at h2
  rw [log_one, sub_zero, one_mul, log_rpow hU, log_rpow hV, log_rpow hR] at h1
  have hh : (-c * log U + R ^ (-d) * (-d * log V - -d * log R)) / (1 + R ^ (-d)) =
      -(c * (R ^ d / (1 + R ^ d) * log U)) - d * (log V - log R) / (1 + R ^ d) := by
    rw [rpow_neg hR.le]
    have h3 := rpow_pos_of_pos hR d
    field_simp
    ring
  rw [hh] at h1
  have hv := mul_le_mul_of_nonneg_left (secant_V h) (show 0 ≤ d / (1 + R ^ d) by positivity)
  have hu' := secant_U h ht
  have ht' : (log u + e) / 2 + c * (-(log u + e)) / 2 + c ^ 2*|log u + e| ≤
      log u / 2 + e + c * (-log u) := by
    have hn := log_nonpos hu.1.le hu.2.le
    have h3 := abs_add_le (log u) e
    rw [abs_of_nonpos hn, abs_of_nonneg he] at h3
    have hc2 : c ^ 2 ≤ c / 2 := by nlinarith [h.hc']
    linarith [mul_le_mul_of_nonneg_left h3 (sq_nonneg c),
      mul_le_mul_of_nonneg_right hc2 (show 0 ≤ -log u + e by linarith)]
  have h4 := mul_le_mul_of_nonneg_left (show
      R ^ d / (1 + R ^ d) * log U ≤ log u / 2 + e + c * (-log u) +
      d * ((1 + d) * (-R * log R / x) / 4 + (log R * log q) / (2 * (1 + R ^ d))) by linarith) hc
  have h5 : c / (2 + d) = c / 2 - c * d * (1 / (2 * (2 + d))) := by field_simp; ring
  unfold value kernel
  rw [neg_zero, rpow_zero, add_zero]
  rw [h5] at h2
  have h6 : d / (1 + R ^ d) * (c * ((-U * log U + (U - x)) / V / ((1 - 2 * c) * (1 + R ^ d)))) =
      c * d * ((-U * log U + (U - x)) / V / ((1 - 2 * c) * (1 + R ^ d) ^ 2)) := by
    have : 0 < 1 - 2 * c := by linarith [h.hc']
    field_simp
  rw [h6, div_mul_eq_mul_div] at hv
  linarith only [h1, h2, hv, h4]

theorem kernel_bound (h : Eqns c d U V R q x) (hd' : d ≤ 1) :
    |kernel c d U V R q x| ≤ 6 := by
  obtain ⟨hl, hu, hr, _, _, _⟩ := h.order
  have hc := h.hc
  have hd := h.hd
  have hU := h.hU.1
  have hR := h.hR.1
  have hV := h.hV.1
  have hx := h.hx.1
  have h1 : 1 / (2 * (2 + d)) ≤ 1 := by rw [div_le_iff₀ (by positivity)]; linarith
  have h2 : (1 + d) * (-R * log R / x) ≤ 2 := by
    have h := (div_le_one hx).mpr ((loss hd h.hR).2.2.trans hr)
    nlinarith
  have h3 : log R * log q ≤ 1 := by
    have hq := h.hq.1
    have hh : 1 - q ≤ R := by linarith [(loss hd h.hR).1, h.hq']
    have ht := mul_le_mul_of_nonpos_right
      (log_le_log (sub_pos.mpr h.hq.2) hh) (log_nonpos hq.le h.hq.2.le)
    linarith [log_pair h.hq]
  have hp := rpow_pos_of_pos hR d
  have h0 : 1 / 2 ≤ 1 - 2 * c := by linarith [h.hc']
  have h4 : (log R * log q) / (2 * (1 + R ^ d)) ≤ 1 := by
    rw [div_le_iff₀ (by positivity)]
    linarith
  have hk : 0 < 1 - 2 * c := by linarith
  have h5 : ((-U * log U + (U - x)) / V) / ((1 - 2 * c) * (1 + R ^ d) ^ 2) ≤ 4 := by
    rw [div_le_iff₀ (by positivity)]
    have h6 : (-U * log U + (U - x)) / V ≤ 2 := by
      rw [div_le_iff₀ hV]; linarith [(loss hc h.hU).2.2]
    nlinarith [mul_le_mul_of_nonneg_left
      (show 1 ≤ (1 + R ^ d) ^ 2 by nlinarith) hk.le]
  unfold kernel
  rw [abs_le]
  refine ⟨?_, by linarith [show 0 ≤ 1 / (2 * (2 + d)) by positivity]⟩
  have hh := mul_nonneg_of_nonpos_of_nonpos
    (log_nonpos hR.le h.hR.2.le) (log_nonpos h.hq.1.le h.hq.2.le)
  have hh' := mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr hR.le) (log_nonpos hR.le h.hR.2.le)
  have hh'' := mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr hU.le) (log_nonpos hU.le h.hU.2.le)
  have := sub_nonneg.mpr hu
  exact le_trans (by linarith : (-6 : ℝ) ≤ -(1 / (2 * (2 + d))))
    (le_trans (le_add_of_nonneg_right (by positivity))
      (le_trans (le_add_of_nonneg_right (by positivity)) (le_add_of_nonneg_right (by positivity))))

theorem Eqns.close (h : Eqns c d U V R q x) :
    |U - x| ≤ c + d ∧ |V - (1 - x)| ≤ c + d ∧ |R - (1 - x)| ≤ d ∧ |q - x| ≤ d := by
  obtain ⟨hl, hu, hr, hq, _, _⟩ := h.order
  have hu' : U - U ^ (1 + c) ≤ c := (loss h.hc h.hU).2.1.trans
    (mul_le_of_le_one_right h.hc (by linarith [(loss h.hc h.hU).2.2, h.hU.1]))
  have hv' : V - V ^ (1 + d) ≤ d := (loss h.hd h.hV).2.1.trans
    (mul_le_of_le_one_right h.hd (by linarith [(loss h.hd h.hV).2.2, h.hV.1]))
  have hr' : R - R ^ (1 + d) ≤ d := (loss h.hd h.hR).2.1.trans
    (mul_le_of_le_one_right h.hd (by linarith [(loss h.hd h.hR).2.2, h.hR.1]))
  simp only [abs_le]
  refine ⟨⟨?_, ?_⟩, ⟨?_, ?_⟩, ⟨?_, ?_⟩, ⟨?_, ?_⟩⟩ <;> linarith [h.hp, h.hq', h.hc, h.hd]

theorem limit_bound (hx : x ∈ Ioo (0 : ℝ) 1) : |limit x| ≤ 6 := by
  have hv : 1 - x ∈ Ioo (0 : ℝ) 1 := by constructor <;> linarith [hx.1, hx.2]
  exact kernel_bound ⟨le_rfl, by norm_num, le_rfl, hx, hv, hv, hx, hx,
    by simp, by simp, by ring, by ring⟩ zero_le_one

end Asymptotics.FKMLGlobal.Uniform.Cone.Secant
