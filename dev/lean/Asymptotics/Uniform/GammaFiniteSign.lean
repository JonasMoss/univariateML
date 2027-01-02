module

public import Asymptotics.Uniform.GammaFiniteKernel
import Mathlib.Analysis.Convex.SpecificFunctions.Pow
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Integral.ExpDecay
import Mathlib.Tactic

set_option linter.style.header false

/-! # The strict inequality behind Lemma 1

Let `n ≥ 3`, `c = n - 1`, `a > 0`, `β = 1 / m a` and `F t = (1 - β t)₊ ^ (c / β - 1)`.

* `kernel_integral_gt`: `1 + a k a (c - β) < c / 2 + ∫ r x F (a x) dx` over `x > 0`, where `r` is
  the derivative `kernelDeriv n` of the renewal kernel.

The difference of the two sides is `∫ g y B (a y) dy` for an elementary function `B`, which is
first nonnegative and then nonpositive and has a positive integral. As `g` is antitone and
positive, the integral is positive.

These are Steps 6 (the last part), 7 and 8 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

* On `(1 / β, n / β)` the chapter finds the sign pattern of `L'` from that of `L''`. Here the
  numerator of `L'` is a concave quadratic in `β t`, positive at zero.
-/

public section

open Filter Set MeasureTheory Topology UnivariateML.Gamma

namespace Asymptotics.Uniform.GammaCorner

/-- The function `F`. -/
@[expose] noncomputable def cutPow (c β t : ℝ) : ℝ := max (1 - β * t) 0 ^ (c / β - 1)

theorem cutPow_nonneg (c β t : ℝ) : 0 ≤ cutPow c β t := Real.rpow_nonneg (le_max_right _ _) _

theorem measurable_cutPow (c β : ℝ) : Measurable (cutPow c β) := by
  unfold cutPow
  fun_prop

private noncomputable def bb (n : ℕ) (β t : ℝ) : ℝ :=
  n * cutPow (n - 1) β (t / n) - cutPow (n - 1) β t - Real.exp (-t) * (n - 1 + β * t)

/-! ## The sign pattern -/

private theorem pow_sub_le {x y : ℝ} (hx : 0 ≤ x) (hxy : x ≤ y) (hy : y ≤ 1) (n : ℕ) :
    y ^ n - x ^ n ≤ n * (y - x) := by
  induction n with
  | zero => simp
  | succ n ih =>
    have h1 : x ^ n ≤ 1 := pow_le_one₀ hx (hxy.trans hy)
    have h2 : 0 ≤ y ^ n - x ^ n := sub_nonneg.mpr (pow_le_pow_left₀ hx hxy n)
    have e : y ^ (n + 1) - x ^ (n + 1) = y * (y ^ n - x ^ n) + x ^ n * (y - x) := by ring
    rw [e]
    push_cast
    have h3 := mul_le_of_le_one_left h2 hy
    have h4 := mul_le_of_le_one_left (sub_nonneg.mpr hxy) h1
    linarith

private theorem bb_nonneg_left {n : ℕ} (hn : 3 ≤ n) {β t : ℝ} (hβ : 1 < β) (hβ2 : β < 2)
    (ht : 0 < t) (hβt : β * t < 1) : 0 ≤ bb n β t := by
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  have hβ0 : 0 < β := by linarith
  have hz : 0 < β * t := by positivity
  set z := β * t with hzd
  have hzn : 0 < 1 - z / n := by
    rw [sub_pos, div_lt_one (by linarith)]
    linarith
  have hr : 0 < ((n : ℝ) - 1) / β - 1 := by
    rw [sub_pos, one_lt_div hβ0]
    linarith
  have e1 : cutPow (n - 1) β (t / n) = (1 - z / n) ^ (((n : ℝ) - 1) / β - 1) := by
    rw [cutPow, ← mul_div_assoc, max_eq_left hzn.le]
  have e2 : cutPow (n - 1) β t = (1 - z) ^ (((n : ℝ) - 1) / β - 1) := by
    rw [cutPow, max_eq_left (by linarith)]
  have hexp := Real.add_one_le_exp t
  have hee : Real.exp (-t) * Real.exp t = 1 := by rw [← Real.exp_add]; simp
  have hep := Real.exp_pos (-t)
  rw [bb, e1, e2]
  rcases hn.eq_or_lt with rfl | hn4
  · have h1 : ((3 : ℕ) : ℝ) = 3 := by norm_num
    rw [h1] at hr ⊢
    have hc := Real.concaveOn_rpow hr.le (show ((3 : ℝ) - 1) / β - 1 ≤ 1 by
      rw [sub_le_iff_le_add, div_le_iff₀ hβ0]
      linarith)
    have h2 := hc.2 (show (1 - z : ℝ) ∈ Ici 0 from sub_nonneg.mpr hβt.le)
      (show (1 : ℝ) ∈ Ici 0 from zero_le_one) (show (0 : ℝ) ≤ 1 / 3 by norm_num)
      (show (0 : ℝ) ≤ 2 / 3 by norm_num) (by norm_num)
    have e3 : (1 / 3 : ℝ) • (1 - z) + (2 / 3 : ℝ) • 1 = 1 - z / 3 := by
      simp only [smul_eq_mul]
      ring
    simp only [e3] at h2
    simp only [smul_eq_mul, Real.one_rpow] at h2
    have h3 : Real.exp (-t) * (2 + z) ≤ 2 := by
      have : 2 + z ≤ 2 * Real.exp t := by nlinarith
      nlinarith
    have e4 : (3 : ℝ) - 1 + z = 2 + z := by ring
    rw [e4]
    linarith
  · have hn4' : (4 : ℝ) ≤ n := by exact_mod_cast hn4
    set r := ((n : ℝ) - 1) / β - 1 with hrd
    set y := (1 - z / n) ^ r with hy
    have hy1 : y ≤ 1 := Real.rpow_le_one hzn.le (by
      have : 0 ≤ z / n := by positivity
      linarith) hr.le
    have hyp : 0 < y := Real.rpow_pos_of_pos hzn r
    have h1 : (1 - z) ^ r ≤ y ^ n := by
      have h2 := one_add_mul_le_pow (a := -(z / n)) (by linarith) n
      have e3 : 1 + (n : ℝ) * -(z / n) = 1 - z := by
        field_simp
        ring
      rw [e3, ← sub_eq_add_neg] at h2
      have h3 := Real.rpow_le_rpow (by linarith) h2 hr.le
      refine h3.trans_eq ?_
      rw [hy, ← Real.rpow_natCast, ← Real.rpow_natCast, ← Real.rpow_mul hzn.le,
        ← Real.rpow_mul hzn.le, mul_comm]
    set Y := Real.exp (-(r * z / (n - 1))) with hY
    have hYy : Y ≤ y := by
      have h2 := Real.one_sub_inv_le_log_of_pos hzn
      have h3 : -(z / (n - 1)) ≤ 1 - (1 - z / n)⁻¹ := by
        have e3 : 1 - (1 - z / n)⁻¹ = -(z / (n - z)) := by
          have : (n : ℝ) - z ≠ 0 := by linarith
          have e5 : 1 - z / n = (n - z) / n := by field_simp
          rw [e5, inv_div]
          field_simp
          ring
        rw [e3, neg_le_neg_iff]
        exact div_le_div_of_nonneg_left hz.le (by linarith) (by linarith)
      have h4 := mul_le_mul_of_nonneg_left (h3.trans h2) hr.le
      rw [hY, hy, Real.rpow_def_of_pos hzn]
      refine Real.exp_le_exp.mpr ?_
      calc -(r * z / (n - 1)) = r * -(z / (n - 1)) := by ring
        _ ≤ _ := by rw [mul_comm (Real.log _)]; exact h4
    have hYp : 0 < Y := Real.exp_pos _
    have h5 := pow_sub_le hYp.le hYy hy1 n
    -- The exponents.
    have hn1 : (0 : ℝ) < n - 1 := by linarith
    have e3 : r * z / (n - 1) = t - z / (n - 1) := by
      rw [hrd, hzd]
      field_simp
    have h6 : n * Y ≥ Real.exp (-t) * (n + z + z / (n - 1)) := by
      have e4 : Y = Real.exp (-t) * Real.exp (z / (n - 1)) := by
        rw [hY, e3, ← Real.exp_add]
        congr 1
        ring
      have h7 := Real.add_one_le_exp (z / (n - 1))
      have h8 : n + z + z / (n - 1) = n * (z / (n - 1) + 1) := by
        field_simp
        ring
      rw [e4, h8]
      have h9 := mul_le_mul_of_nonneg_left h7 (show 0 ≤ Real.exp (-t) * n by positivity)
      linarith
    have h7 : Y ^ n ≤ Real.exp (-t) := by
      rw [hY, ← Real.exp_nat_mul]
      refine Real.exp_le_exp.mpr ?_
      rw [e3]
      have h8 : n * (z / (n - 1)) ≤ (n - 1) * t := by
        rw [← mul_div_assoc, div_le_iff₀ hn1, hzd]
        have h9 : n * β ≤ (n - 1) * (n - 1) := by nlinarith
        nlinarith
      linarith
    have h8 : 0 ≤ Real.exp (-t) * (z / (n - 1)) := by positivity
    nlinarith

private noncomputable def ell (n : ℕ) (β t : ℝ) : ℝ :=
  Real.log n + (((n : ℝ) - 1) / β - 1) * Real.log (1 - β * t / n) + t - Real.log (n - 1 + β * t)

private theorem exists_sign_ell {n : ℕ} (hn : 3 ≤ n) {β : ℝ} (hβ : 1 < β) (hβ2 : β < 2) :
    ∃ t₀ ≤ n / β, ∀ t, 0 < t → β * t < n → (t < t₀ → 0 ≤ ell n β t) ∧ (t₀ < t → ell n β t ≤ 0) := by
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  have hβ0 : 0 < β := by linarith
  have hd (t : ℝ) (ht : 0 ≤ t) (htn : β * t < n) : HasDerivAt (ell n β)
      ((-(β * t) ^ 2 + (2 * β + 2 - n) * (β * t) + (n - 1 - β)) /
        ((n - β * t) * (n - 1 + β * t))) t := by
    have h1 : 0 < 1 - β * t / n := by
      rw [sub_pos, div_lt_one (by linarith)]
      exact htn
    have h2 : 0 < (n : ℝ) - 1 + β * t := by
      have : 0 ≤ β * t := by positivity
      linarith
    have h3 : 0 < (n : ℝ) - β * t := by linarith
    have h4 := (hasDerivAt_id t).const_mul β
    refine ((((((h4.div_const (n : ℝ)).const_sub 1).log h1.ne').const_mul
      (((n : ℝ) - 1) / β - 1)).const_add (Real.log n)).add (hasDerivAt_id t)).sub
      ((h4.const_add ((n : ℝ) - 1)).log h2.ne') |>.congr_deriv ?_
    simp only [id]
    have e : 1 - β * t / n = (n - β * t) / n := by field_simp
    rw [e]
    have := h3.ne'
    have := h2.ne'
    field_simp
    ring
  -- The positive root of the quadratic.
  set p := 2 * β + 2 - n with hp
  set R := (p + √(p ^ 2 + 4 * (n - 1 - β))) / 2 with hR
  have hdisc : 0 < p ^ 2 + 4 * (n - 1 - β) := by nlinarith [sq_nonneg p]
  have hsq := Real.sq_sqrt hdisc.le
  have hsp := Real.sqrt_pos.mpr hdisc
  have habs : |p| < √(p ^ 2 + 4 * (n - 1 - β)) :=
    Real.lt_sqrt_of_sq_lt (by rw [sq_abs]; linarith)
  have hR0 : 0 < R := by
    have := neg_abs_le p
    linarith
  have hR1 : p - R < 0 := by
    have := le_abs_self p
    linarith
  have hroot : R ^ 2 = p * R + (n - 1 - β) := by
    rw [hR]
    linear_combination hsq / 4
  have hq (z : ℝ) : -z ^ 2 + p * z + (n - 1 - β) = (R - z) * (z - (p - R)) := by
    linear_combination -hroot
  have hup : MonotoneOn (ell n β) (Ico 0 (n / β) ∩ Iic (R / β)) := by
    refine monotoneOn_of_deriv_nonneg ((convex_Ico _ _).inter (convex_Iic _))
      (fun t ht ↦ (hd t ht.1.1 ((lt_div_iff₀' hβ0).mp ht.1.2)).continuousAt.continuousWithinAt)
      (fun t ht ↦ ?_) fun t ht ↦ ?_ <;>
    · have ht' := interior_subset ht
      have h1 := hd t ht'.1.1 ((lt_div_iff₀' hβ0).mp ht'.1.2)
      first
      | exact h1.differentiableAt.differentiableWithinAt
      | have h2 : β * t ≤ R := (le_div_iff₀' hβ0).mp ht'.2
        have h3 := (lt_div_iff₀' hβ0).mp ht'.1.2
        have h4 : 0 ≤ β * t := mul_nonneg hβ0.le ht'.1.1
        rw [h1.deriv, hq]
        exact div_nonneg (mul_nonneg (by linarith) (by linarith))
          (mul_nonneg (by linarith) (by linarith))
  have hdown : AntitoneOn (ell n β) (Ico 0 (n / β) ∩ Ici (R / β)) := by
    refine antitoneOn_of_deriv_nonpos ((convex_Ico _ _).inter (convex_Ici _))
      (fun t ht ↦ (hd t ht.1.1 ((lt_div_iff₀' hβ0).mp ht.1.2)).continuousAt.continuousWithinAt)
      (fun t ht ↦ ?_) fun t ht ↦ ?_ <;>
    · have ht' := interior_subset ht
      have h1 := hd t ht'.1.1 ((lt_div_iff₀' hβ0).mp ht'.1.2)
      first
      | exact h1.differentiableAt.differentiableWithinAt
      | have h2 : R ≤ β * t := (div_le_iff₀' hβ0).mp ht'.2
        have h3 := (lt_div_iff₀' hβ0).mp ht'.1.2
        have h4 : 0 ≤ β * t := mul_nonneg hβ0.le ht'.1.1
        rw [h1.deriv, hq]
        exact div_nonpos_of_nonpos_of_nonneg
          (mul_nonpos_of_nonpos_of_nonneg (by linarith) (by linarith))
          (mul_nonneg (by linarith) (by linarith))
  have h0 : 0 ≤ ell n β 0 := by
    have := Real.log_le_log (show (0 : ℝ) < n - 1 by linarith) (show (n : ℝ) - 1 ≤ n by linarith)
    simpa [ell] using this
  have hzero : (0 : ℝ) ∈ Ico 0 ((n : ℝ) / β) := ⟨le_rfl, by positivity⟩
  have hleft (t : ℝ) (ht : t ∈ Ico 0 ((n : ℝ) / β)) (hR' : t ≤ R / β) : 0 ≤ ell n β t := by
    have h1 : (0 : ℝ) ∈ Ico 0 ((n : ℝ) / β) ∩ Iic (R / β) :=
      ⟨hzero, mem_Iic.mpr (div_pos hR0 hβ0).le⟩
    exact h0.trans (hup h1 ⟨ht, hR'⟩ ht.1)
  set T := {t ∈ Ico 0 ((n : ℝ) / β) | 0 ≤ ell n β t} with hT
  have hbdd : BddAbove T := ⟨n / β, fun t ht ↦ ht.1.2.le⟩
  refine ⟨sSup T, csSup_le ⟨0, hzero, h0⟩ fun t ht ↦ ht.1.2.le, fun t ht htn ↦ ?_⟩
  have htI : t ∈ Ico 0 ((n : ℝ) / β) := ⟨ht.le, (lt_div_iff₀' hβ0).mpr htn⟩
  refine ⟨fun h ↦ ?_, fun h ↦ ?_⟩
  · rcases le_total t (R / β) with h1 | h1
    · exact hleft t htI h1
    · obtain ⟨u, hu, htu⟩ := exists_lt_of_lt_csSup (⟨0, hzero, h0⟩ : T.Nonempty) h
      exact hu.2.trans (hdown ⟨htI, h1⟩ ⟨hu.1, h1.trans htu.le⟩ htu.le)
  · by_contra! h1
    exact (le_csSup hbdd ⟨htI, h1.le⟩).not_gt h

private theorem exists_sign_bb {n : ℕ} (hn : 3 ≤ n) {β : ℝ} (hβ : 1 < β) (hβ2 : β < 2) :
    ∃ t₀ > 0, ∀ t > 0, (t < t₀ → 0 ≤ bb n β t) ∧ (t₀ < t → bb n β t ≤ 0) := by
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  have hβ0 : 0 < β := by linarith
  have hr : 0 < ((n : ℝ) - 1) / β - 1 := by
    rw [sub_pos, one_lt_div hβ0]
    linarith
  obtain ⟨t₀, hle, h0⟩ := exists_sign_ell hn hβ hβ2
  have hzero (t : ℝ) (ht : 1 ≤ β * t) : cutPow (n - 1) β t = 0 := by
    rw [cutPow, max_eq_right (by linarith), Real.zero_rpow hr.ne']
  have hmid (t : ℝ) (ht : 0 < t) (h1 : 1 ≤ β * t) (h2 : β * t < n) :
      (0 ≤ ell n β t → 0 ≤ bb n β t) ∧ (ell n β t ≤ 0 → bb n β t ≤ 0) := by
    have h3 : 0 < 1 - β * t / n := by
      rw [sub_pos, div_lt_one (by linarith)]
      exact h2
    have h4 : 0 < (n : ℝ) - 1 + β * t := by linarith
    have hP : 0 < n * (1 - β * t / n) ^ (((n : ℝ) - 1) / β - 1) :=
      mul_pos (by linarith) (Real.rpow_pos_of_pos h3 _)
    have hQ : 0 < Real.exp (-t) * (n - 1 + β * t) := mul_pos (Real.exp_pos _) h4
    have e1 : bb n β t = n * (1 - β * t / n) ^ (((n : ℝ) - 1) / β - 1) -
        Real.exp (-t) * (n - 1 + β * t) := by
      rw [bb, hzero t h1, cutPow, ← mul_div_assoc, max_eq_left h3.le, sub_zero]
    have e2 : ell n β t = Real.log (n * (1 - β * t / n) ^ (((n : ℝ) - 1) / β - 1)) -
        Real.log (Real.exp (-t) * (n - 1 + β * t)) := by
      rw [Real.log_mul (by linarith) (Real.rpow_pos_of_pos h3 _).ne', Real.log_rpow h3,
        Real.log_mul (Real.exp_pos _).ne' h4.ne', Real.log_exp, ell]
      ring
    rw [e1, e2, sub_nonneg, sub_nonneg, sub_nonpos, sub_nonpos]
    exact ⟨(Real.log_le_log_iff hQ hP).mp, (Real.log_le_log_iff hP hQ).mp⟩
  refine ⟨max t₀ (1 / β), lt_max_of_lt_right (by positivity), fun t ht ↦ ⟨fun h ↦ ?_, fun h ↦ ?_⟩⟩
  · rcases lt_or_ge (β * t) 1 with h1 | h1
    · exact bb_nonneg_left hn hβ hβ2 ht h1
    · have h2 : t < t₀ := by
        rcases lt_max_iff.mp h with h2 | h2
        · exact h2
        · rw [lt_div_iff₀' hβ0] at h2
          linarith
      rcases lt_or_ge (β * t) n with h3 | h3
      · exact (hmid t ht h1 h3).1 ((h0 t ht h3).1 h2)
      · rw [le_div_iff₀' hβ0] at hle
        nlinarith
  · obtain ⟨h1, h2⟩ := max_lt_iff.mp h
    rw [div_lt_iff₀' hβ0] at h2
    rcases lt_or_ge (β * t) n with h3 | h3
    · exact (hmid t ht h2.le h3).2 ((h0 t ht h3).2 h1)
    · have e : cutPow (n - 1) β (t / n) = 0 := by
        refine hzero _ ?_
        rw [← mul_div_assoc, le_div_iff₀ (by linarith)]
        linarith
      have h4 := mul_nonneg (Real.exp_pos (-t)).le (show 0 ≤ (n : ℝ) - 1 + β * t by linarith)
      rw [bb, e, hzero t h2.le]
      linarith

/-! ## The integral -/

theorem continuous_cutPow {c β : ℝ} (hβ : 0 < β) (hc : β < c) (l : ℝ) :
    Continuous fun t ↦ cutPow c β (l * t) := by
  have hr : 0 < c / β - 1 := by rwa [sub_pos, one_lt_div hβ]
  unfold cutPow
  exact Continuous.rpow_const (by fun_prop) fun _ ↦ Or.inr hr.le

theorem cutPow_eq_zero {c β t : ℝ} (hβ : 0 < β) (hc : β < c) (ht : 1 ≤ β * t) :
    cutPow c β t = 0 := by
  have hr : 0 < c / β - 1 := by rwa [sub_pos, one_lt_div hβ]
  rw [cutPow, max_eq_right (by linarith), Real.zero_rpow hr.ne']

theorem intervalIntegral_cutPow {c β l y : ℝ} (hβ : 0 < β) (hc : β < c) (hl : 0 < l)
    (hy : 0 ≤ y) (hy1 : β * l * y ≤ 1) :
    ∫ t in (0 : ℝ)..y, cutPow c β (l * t) = (l * c)⁻¹ * (1 - (1 - β * l * y) ^ (c / β)) := by
  have hr : 0 < c / β - 1 := by rwa [sub_pos, one_lt_div hβ]
  have hd (t : ℝ) (ht : t ∈ Ioo 0 y) :
      HasDerivAt (fun t ↦ -(l * c)⁻¹ * (1 - β * l * t) ^ (c / β)) (cutPow c β (l * t)) t := by
    have h1 : 0 < 1 - β * l * t := by
      have := mul_lt_mul_of_pos_left ht.2 (show 0 < β * l by positivity)
      linarith
    have h2 := (((hasDerivAt_id t).const_mul (β * l)).const_sub 1).rpow_const
      (p := c / β) (Or.inl h1.ne')
    refine (h2.const_mul (-(l * c)⁻¹)).congr_deriv ?_
    have hc0 : 0 < c := hβ.trans hc
    rw [cutPow, max_eq_left (by rw [← mul_assoc]; exact h1.le)]
    simp only [id, ← mul_assoc]
    field_simp
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hy ?_ hd
    ((continuous_cutPow hβ hc l).intervalIntegrable _ _)]
  · rw [mul_zero, sub_zero, Real.one_rpow]
    ring
  · exact (Continuous.mul continuous_const (Continuous.rpow_const (by fun_prop) fun _ ↦
      Or.inr (by linarith))).continuousOn

private theorem integral_cutPow {c β l : ℝ} (hβ : 0 < β) (hc : β < c) (hl : 0 < l) :
    IntegrableOn (fun t ↦ cutPow c β (l * t)) (Ioi 0) ∧
      ∫ t in Ioi 0, cutPow c β (l * t) = (l * c)⁻¹ := by
  set X := (β * l)⁻¹ with hX
  have hX0 : 0 < X := by positivity
  have hbX : β * l * X = 1 := mul_inv_cancel₀ (by positivity)
  have hzero (t : ℝ) (ht : t ∉ Ioc 0 X) (ht0 : 0 < t) : cutPow c β (l * t) = 0 := by
    have h1 : X < t := by
      by_contra! h
      exact ht ⟨ht0, h⟩
    refine cutPow_eq_zero hβ hc ?_
    rw [← hbX, ← mul_assoc]
    gcongr
  have hi : IntegrableOn (fun t ↦ cutPow c β (l * t)) (Ioc 0 X) :=
    ((continuous_cutPow hβ hc l).integrableOn_Icc (a := 0) (b := X)).mono_set Ioc_subset_Icc_self
  refine ⟨hi.of_forall_sdiff_eq_zero measurableSet_Ioi fun t ht ↦ hzero t ht.2 ht.1, ?_⟩
  rw [setIntegral_eq_of_subset_of_forall_sdiff_eq_zero measurableSet_Ioi Ioc_subset_Ioi_self
    fun t ht ↦ hzero t ht.2 ht.1, ← intervalIntegral.integral_of_le hX0.le,
    intervalIntegral_cutPow hβ hc hl hX0.le hbX.le, hbX, sub_self,
    Real.zero_rpow (div_pos (hβ.trans hc) hβ).ne', sub_zero, mul_one]

private theorem integral_exp_poly {a c β : ℝ} (ha : 0 < a) :
    IntegrableOn (fun t ↦ Real.exp (-(a * t)) * (c + β * (a * t))) (Ioi 0) ∧
      ∫ t in Ioi 0, Real.exp (-(a * t)) * (c + β * (a * t)) = (c + β) / a := by
  have h1 : IntegrableOn (fun t : ℝ ↦ Real.exp (-(a * t))) (Ioi 0) := by
    simpa using exp_neg_integrableOn_Ioi 0 ha
  have h2 : ∫ t in Ioi (0 : ℝ), Real.exp (-(a * t)) = a⁻¹ := by
    simpa using integral_exp_mul_Ioi (neg_neg_of_pos ha) 0
  have h3 := Real.integral_rpow_mul_exp_neg_mul_Ioi (a := 2) (r := a) two_pos ha
  have e : (2 : ℝ) - 1 = 1 := by norm_num
  have hG : Real.Gamma 2 = 1 := Real.Gamma_two
  simp only [e, Real.rpow_one, hG, mul_one] at h3
  have h4 : IntegrableOn (fun t : ℝ ↦ t * Real.exp (-(a * t))) (Ioi 0) :=
    Integrable.of_integral_ne_zero (by rw [h3]; positivity)
  have e2 : (fun t ↦ Real.exp (-(a * t)) * (c + β * (a * t))) =
      fun t ↦ c * Real.exp (-(a * t)) + β * a * (t * Real.exp (-(a * t))) := by
    funext t
    ring
  rw [e2]
  refine ⟨(h1.const_mul c).add (h4.const_mul _), ?_⟩
  rw [integral_add (h1.const_mul c) (h4.const_mul _), integral_const_mul, integral_const_mul, h2,
    h3, show (1 / a : ℝ) ^ (2 : ℝ) = (1 / a) ^ 2 from Real.rpow_two _]
  field_simp

theorem cutPow_le_one {c β t : ℝ} (hr : 0 ≤ c / β - 1) (h : 0 ≤ β * t) :
    cutPow c β t ≤ 1 :=
  Real.rpow_le_one (le_max_right _ _) (max_le (by linarith) zero_le_one) hr

/-- **The strict inequality (C').** -/
theorem kernel_integral_gt {n : ℕ} (hn : 3 ≤ n) {a : ℝ} (ha : 0 < a) :
    1 + a * scoreGap a * (n - 1 - (curv a)⁻¹) <
      (n - 1) / 2 + ∫ x in Ioi 0, kernelDeriv n x * cutPow (n - 1) (curv a)⁻¹ (a * x) := by
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  have hn0 : (0 : ℝ) < n := by linarith
  have hm := curv_pos ha
  set β := (curv a)⁻¹ with hβd
  have hβ : 1 < β := (one_lt_inv₀ hm).mpr (curv_lt_one ha)
  have hβ2 : β < 2 := by
    rw [hβd, inv_lt_comm₀ hm two_pos]
    linarith [half_lt_curv ha]
  have hβ0 : 0 < β := by linarith
  have hr : 0 ≤ ((n : ℝ) - 1) / β - 1 := by
    rw [sub_nonneg, one_le_div hβ0]
    linarith
  have hmF := measurable_cutPow ((n : ℝ) - 1) β
  have hmg := measurable_binetDeriv
  -- The function `F` at the two scales.
  have i1 := integral_cutPow (c := (n : ℝ) - 1) hβ0 (by linarith) ha
  have i2 := integral_cutPow (c := (n : ℝ) - 1) hβ0 (by linarith) (div_pos ha hn0)
  have i3 := integral_exp_poly (c := (n : ℝ) - 1) (β := β) ha
  have hb {l : ℝ} (hl : 0 < l) :
      IntegrableOn (fun t ↦ binetDeriv t * cutPow (n - 1) β (l * t)) (Ioi 0) := by
    refine integrableOn_binetDeriv.mono' (by fun_prop) ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t)
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (binetDeriv_pos ht).le (cutPow_nonneg _ _ _))]
    exact mul_le_of_le_one_right (binetDeriv_pos ht).le (cutPow_le_one hr (by positivity))
  have g1 := hb ha
  have g2 := hb (div_pos ha hn0)
  have g3 := integrableOn_binetDeriv_exp ha.le
  have g4 := integrableOn_mul_binetDeriv ha
  -- The right side.
  have hR : ∫ x in Ioi 0, kernelDeriv n x * cutPow (n - 1) β (a * x) =
      n * (∫ t in Ioi 0, binetDeriv t * cutPow (n - 1) β (a / n * t)) -
        ∫ t in Ioi 0, binetDeriv t * cutPow (n - 1) β (a * t) := by
    have h1 := integral_comp_mul_left_Ioi
      (fun t ↦ binetDeriv t * cutPow (n - 1) β (a / n * t)) 0 hn0
    have h2 := (integrableOn_Ioi_comp_mul_left_iff
      (fun t ↦ binetDeriv t * cutPow (n - 1) β (a / n * t)) 0 hn0).mpr (by simpa using g2)
    rw [mul_zero, smul_eq_mul] at h1
    have h3 : ∫ x in Ioi 0, kernelDeriv n x * cutPow (n - 1) β (a * x) =
        n ^ 2 * (∫ x in Ioi 0, binetDeriv (n * x) * cutPow (n - 1) β (a / n * (n * x))) -
          ∫ t in Ioi 0, binetDeriv t * cutPow (n - 1) β (a * t) := by
      rw [← integral_const_mul, ← integral_sub (h2.const_mul _) g1]
      refine integral_congr_ae (ae_of_all _ fun x ↦ ?_)
      have e : a / n * (n * x) = a * x := by field_simp
      simp only [kernelDeriv, e]
      ring
    rw [h3, h1]
    field_simp
  -- The left side.
  have hL : 1 + a * scoreGap a * (n - 1 - β) - (n - 1) / 2 =
      (n - 1) * (∫ t in Ioi 0, binetDeriv t * Real.exp (-(a * t))) +
        β * a * ∫ t in Ioi 0, t * binetDeriv t * Real.exp (-(a * t)) := by
    have h1 := mul_scoreGap_eq ha
    have h2 := curv_sub_eq ha
    have h3 : β * curv a = 1 := inv_mul_cancel₀ hm.ne'
    linear_combination ((n : ℝ) - 1) * h1 + β * h2 - h3
  -- The function `B`.
  have e1 (t : ℝ) : bb n β (a * t) = n * cutPow (n - 1) β (a / n * t) - cutPow (n - 1) β (a * t) -
      Real.exp (-(a * t)) * (n - 1 + β * (a * t)) := by
    rw [bb, show a * t / n = a / n * t by ring]
  have j1 : IntegrableOn (fun t ↦ n * cutPow (n - 1) β (a / n * t) - cutPow (n - 1) β (a * t))
      (Ioi 0) := (i2.1.const_mul _).sub i1.1
  have jB : IntegrableOn (fun t ↦ bb n β (a * t)) (Ioi 0) := by
    simp only [e1]
    exact j1.sub i3.1
  have hB : ∫ t in Ioi 0, bb n β (a * t) = (2 - β) / a := by
    simp only [e1]
    rw [integral_sub j1 i3.1, integral_sub (i2.1.const_mul _) i1.1, integral_const_mul, i1.2, i2.2,
      i3.2]
    have : (n : ℝ) - 1 ≠ 0 := by linarith
    field_simp
    ring
  have e2 (t : ℝ) : binetDeriv t * bb n β (a * t) =
      (n * (binetDeriv t * cutPow (n - 1) β (a / n * t)) -
        binetDeriv t * cutPow (n - 1) β (a * t)) -
      ((n - 1) * (binetDeriv t * Real.exp (-(a * t))) +
        β * a * (t * binetDeriv t * Real.exp (-(a * t)))) := by
    rw [e1]
    ring
  have k1 : IntegrableOn (fun t ↦ n * (binetDeriv t * cutPow (n - 1) β (a / n * t)) -
      binetDeriv t * cutPow (n - 1) β (a * t)) (Ioi 0) := (g2.const_mul (n : ℝ)).sub g1
  have k2 : IntegrableOn (fun t ↦ (n - 1) * (binetDeriv t * Real.exp (-(a * t))) +
      β * a * (t * binetDeriv t * Real.exp (-(a * t)))) (Ioi 0) :=
    (g3.const_mul ((n : ℝ) - 1)).add (g4.const_mul (β * a))
  have jgB : IntegrableOn (fun t ↦ binetDeriv t * bb n β (a * t)) (Ioi 0) := by
    simp only [e2]
    exact k1.sub k2
  have hgB : ∫ t in Ioi 0, binetDeriv t * bb n β (a * t) =
      (n * (∫ t in Ioi 0, binetDeriv t * cutPow (n - 1) β (a / n * t)) -
        ∫ t in Ioi 0, binetDeriv t * cutPow (n - 1) β (a * t)) -
      ((n - 1) * (∫ t in Ioi 0, binetDeriv t * Real.exp (-(a * t))) +
        β * a * ∫ t in Ioi 0, t * binetDeriv t * Real.exp (-(a * t))) := by
    simp only [e2]
    rw [integral_sub k1 k2, integral_sub (g2.const_mul _) g1,
      integral_add (g3.const_mul _) (g4.const_mul _), integral_const_mul, integral_const_mul,
      integral_const_mul]
  obtain ⟨t₀, ht₀, hs⟩ := exists_sign_bb hn hβ hβ2
  have hy : 0 < t₀ / a := div_pos ht₀ ha
  have hmain : ∫ t in Ioi 0, binetDeriv (t₀ / a) * bb n β (a * t) ≤
      ∫ t in Ioi 0, binetDeriv t * bb n β (a * t) := by
    refine setIntegral_mono_on (jB.const_mul _) jgB measurableSet_Ioi fun t (ht : 0 < t) ↦ ?_
    have hat : 0 < a * t := mul_pos ha ht
    rcases lt_trichotomy (a * t) t₀ with h | h | h
    · have h1 : t ≤ t₀ / a := by
        rw [le_div_iff₀' ha]
        exact h.le
      exact mul_le_mul_of_nonneg_right (antitoneOn_binetDeriv ht hy h1) ((hs _ hat).1 h)
    · rw [← h, mul_div_cancel_left₀ _ ha.ne']
    · have h1 : t₀ / a ≤ t := by
        rw [div_le_iff₀' ha]
        exact h.le
      exact mul_le_mul_of_nonpos_right (antitoneOn_binetDeriv hy ht h1) ((hs _ hat).2 h)
  rw [integral_const_mul, hB, hgB] at hmain
  have hpos : 0 < binetDeriv (t₀ / a) * ((2 - β) / a) :=
    mul_pos (binetDeriv_pos hy) (div_pos (by linarith) ha)
  rw [hR]
  linarith

end Asymptotics.Uniform.GammaCorner

end
