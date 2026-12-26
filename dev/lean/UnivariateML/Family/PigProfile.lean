module

public import UnivariateML.Family.PigCut
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Poisson–inverse Gaussian profile

Use the reciprocal argument y so that the variance barrier extends to zero.
At a nonnegative maximum away from zero its derivative would be negative.

## Deviations

The finite sums use the half-integer polynomial form of the mass in the dossier.
-/

@[expose] public noncomputable section
namespace UnivariateML.PigCut
open Finset Set Filter
open scoped Topology
variable {n : ℕ}

/-- Coefficient at degree j for observation m + 1. -/
def A (m j : ℕ) : ℝ := coeff (m+1) j
def C (m : ℕ) : ℝ := (m+1:ℝ)*m

lemma step {m j : ℕ} (h : j < m) :
    2 * A m (j+1) * (j+1:ℝ) = (C m - j*(j+1:ℝ))*A m j := by
  unfold A coeff C
  simp only [Nat.add_sub_cancel, Rat.cast_div, Rat.cast_mul, Rat.cast_pow,
    Rat.cast_natCast, Rat.cast_ofNat, ← Nat.add_assoc m j 1,
    Nat.factorial_succ (m+j), Nat.factorial_succ j, pow_succ]
  have t : (Nat.factorial (m-j) : ℝ) =
      (m-j:ℝ) * Nat.factorial (m-(j+1)) := by
    have eq : m-j = m-(j+1)+1 := by omega
    conv => lhs; rw [eq, Nat.factorial_succ]
    rw [← Nat.cast_sub h.le, eq, Nat.cast_mul]
  rw [t]
  push_cast
  have : (j:ℝ) < m := by exact_mod_cast h
  field_simp
  ring

def Q (m : ℕ) (y : ℝ) := ∑ j ∈ range (m+1), A m j*y^j
def J (m : ℕ) (y : ℝ) := ∑ j ∈ range (m+1), A m j*j*y^j
def D (m : ℕ) (y : ℝ) := ∑ j ∈ range (m+1), A m j*j*y^(j-1)
def E (m : ℕ) (y : ℝ) := J m y / Q m y

lemma derivPoly (a : ℕ → ℝ) (m : ℕ) (y : ℝ) :
    HasDerivAt (fun t => ∑ j ∈ range (m+1), a j*t^j)
      (∑ j ∈ range (m+1), a j*j*y^(j-1)) y := by
  apply HasDerivAt.fun_sum
  intro j _
  simpa only [mul_assoc] using (hasDerivAt_pow j y).const_mul (a j)

lemma mulD (m : ℕ) (y : ℝ) : y * D m y = J m y := by
  unfold D J
  rw [mul_sum]
  apply sum_congr rfl
  intro j _
  cases j <;> simp [pow_succ]; ring

/-- Coefficient recurrence summed over the polynomial. D is the derivative of Q. -/
lemma ode (m : ℕ) (y : ℝ) :
    2 * D m y = ∑ j ∈ range (m+1), (C m - j*(j+1:ℝ))*A m j*y^j := by
  unfold D
  rw [sum_range_succ', sum_range_succ (fun j => (C m - j*(j+1:ℝ))*A m j*y^j)]
  simp only [Nat.cast_zero, mul_zero, zero_mul, add_zero, mul_sum]
  have : C m - m*(m+1:ℝ) = 0 := by unfold C; ring
  rw [this, zero_mul, zero_mul, add_zero]
  apply sum_congr rfl
  intro j hj
  rw [← step (mem_range.mp hj)]
  push_cast
  ring

lemma posA (m j : ℕ) : 0 < A m j := by
  apply Rat.cast_pos.mpr
  unfold coeff
  dsimp
  positivity

lemma posQ (m : ℕ) {y : ℝ} (h : 0 ≤ y) : 0 < Q m y := by
  apply sum_pos'
  · exact fun j _ => mul_nonneg (posA m j).le (by positivity)
  exact ⟨0, by simp, by simpa using posA m 0⟩

lemma posE {m : ℕ} (hm : 0 < m) {y : ℝ} (h : 0 < y) : 0 < E m y := by
  refine div_pos ?_ (posQ m h.le)
  apply sum_pos'
  · exact fun j _ => mul_nonneg (mul_nonneg (posA m j).le (by positivity)) (by positivity)
  exact ⟨1, mem_range.mpr (by omega), by simpa using mul_pos (posA m 1) h⟩

/-- Degree variance after the differential equation eliminates the second moment. -/
def V (m : ℕ) (y : ℝ) := C m - 2*(D m y / Q m y) - E m y - E m y ^ 2

lemma derivE (m : ℕ) {y : ℝ} (h : 0 < y) : HasDerivAt (E m) (V m y / y) y := by
  have q := posQ m h.le
  let t := ∑ j ∈ range (m+1), A m j*j*j*y^(j-1)
  have eq : y*t = C m * Q m y - J m y - 2 * D m y := by
    unfold t Q J
    rw [ode, mul_sum, mul_sum, ← sum_sub_distrib, ← sum_sub_distrib]
    apply sum_congr rfl
    intro j _
    cases j <;> simp [pow_succ]; ring
  have dj : HasDerivAt (J m) t y := derivPoly (fun j => A m j*j) m y
  have dq : HasDerivAt (Q m) (D m y) y := derivPoly (A m) m y
  unfold E
  convert dj.div dq q.ne' using 1
  unfold V E
  field_simp
  linear_combination -Q m y * eq + J m y * mulD m y

lemma ltE (m : ℕ) {y : ℝ} (h : 0 < y) : E m y < m+1 := by
  apply (div_lt_iff₀ (posQ m h.le)).mpr
  unfold J Q
  rw [mul_sum]
  apply sum_lt_sum_of_nonempty (nonempty_range_iff.mpr (by omega))
  intro j hj
  have : (j:ℝ) < m+1 := by exact_mod_cast mem_range.mp hj
  have a := posA m j
  rw [mul_assoc, ← mul_assoc _ (A m j), mul_comm _ (A m j), mul_assoc]
  gcongr

/-- E plus the variance barrier, expressed as a single rational function. -/
def B (k e : ℝ) := 2*e*k^2/(k^2+e^2)
def B' (k e : ℝ) := 2*k^2*(k^2-e^2)/(k^2+e^2)^2

/-- The derivative of V + E - B is negative wherever this difference is nonnegative. -/
lemma barrier {k y e v : ℝ} (hy : 0 < y) (he : 0 < e) (hk : e < k)
    (eq : v = k * (k - 1) - 2 * (e / y) - e - e ^ 2) (hv : B k e - e ≤ v) :
    -(2 * ((v / y * y - e) / y ^ 2)) - 2 * e * (v / y) - B' k e * (v / y) < 0 := by
  have kp := he.trans hk
  have t : 0 < k^2-e^2 := by nlinarith
  have bp : 0 < B' k e := by unfold B'; positivity
  have u : 2*(e/y) ≤ k*(k-1)-e^2-B k e := by linarith
  have h₁ := mul_le_mul_of_nonneg_right u (show 0 ≤ 2*e^2/(k^2+e^2) by positivity)
  have h₂ := mul_le_mul_of_nonneg_left hv (show 0 ≤ 2/y + 2*e + B' k e by positivity)
  have id₁ : 2*(e/y)*(2*e^2/(k^2+e^2)) = (2/y)*(2*e-B k e) := by
    unfold B
    field_simp
    ring
  have id₂ : (k*(k-1)-e^2-B k e)*(2*e^2/(k^2+e^2)) -
      (2*e+B' k e)*(B k e-e) =
      -(2*e*k*(e+k)^2*(e^3+e^2*k+k^2*(k-e))/(e^2+k^2)^3) := by
    unfold B B'
    rw [add_comm (e^2) (k^2)]
    field_simp
    ring
  have p : 0 < 2*e*k*(e+k)^2*(e^3+e^2*k+k^2*(k-e))/(e^2+k^2)^3 := by
    have := sub_pos.mpr hk
    positivity
  have neg : (2/y)*e - (2/y + 2*e + B' k e)*v < 0 := by
    linarith only [h₁, h₂, id₁, id₂, p]
  convert div_neg_of_neg_of_pos neg hy using 1
  field_simp
  ring

lemma no_max {f : ℝ → ℝ} {x : ℝ} (hx : 0 < x) (hf : ContinuousOn f (Icc 0 x))
    (hz : f 0 = 0) (hd : ∀ y ∈ Ioc 0 x, 0 ≤ f y → ∃ d < 0, HasDerivAt f d y) :
    f x < 0 := by
  by_contra! h
  obtain ⟨y, hy, hm⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hx.le) hf
  obtain ⟨t, ht, ht', hmax⟩ : ∃ t, t ∈ Ioc 0 x ∧ 0 ≤ f t ∧ IsMaxOn f (Icc 0 x) t := by
    have a : f x ≤ f y := hm (right_mem_Icc.mpr hx.le)
    rcases hy.1.eq_or_lt with e|e
    · exact ⟨x, ⟨hx, le_rfl⟩, h, fun z hz' => (hm hz').trans (by rw [← e, hz]; exact h)⟩
    exact ⟨y, ⟨e, hy.2⟩, h.trans a, hm⟩
  obtain ⟨d, dn, der⟩ := hd t ht ht'
  have ev := (der.tendsto_slope.mono_left (nhdsLT_le_nhdsNE t)).eventually (gt_mem_nhds dn)
  obtain ⟨s, sl, sp, hn⟩ := ((eventually_mem_nhdsWithin).and
    ((eventually_nhdsWithin_of_eventually_nhds (lt_mem_nhds ht.1)).and ev)).exists
  change s < t at sl
  rw [slope_def_field] at hn
  exact hn.not_ge (div_nonneg_of_nonpos (sub_nonpos.mpr (hmax ⟨sp.le, sl.le.trans ht.2⟩))
    (sub_nonpos.mpr sl.le))

lemma derivB {k : ℝ} (hk : 0 < k) (e : ℝ) : HasDerivAt (B k) (B' k e) e := by
  unfold B B'
  convert (((hasDerivAt_id' e).const_mul 2).mul_const (k^2)).div
    (((hasDerivAt_id' e).pow 2).const_add (k^2)) (by simp only [Pi.pow_apply]; positivity) using 1
  simp only [Pi.pow_apply]
  ring

/-- Strict bound on the degree variance for counts ≥ 2. -/
theorem variance_bound {m : ℕ} (hm : 0 < m) {x : ℝ} (hx : 0 < x) :
    V m x < B (m+1) (E m x) - E m x := by
  let k : ℝ := m+1
  have kp : 0 < k := by unfold k; positivity
  let f := fun y => C m - 2*(D m y / Q m y) - E m y ^ 2 - B k (E m y)
  have hf : ContinuousOn f (Icc 0 x) := by
    intro y hy
    have q := posQ m hy.1
    have e : ContinuousAt (E m) y :=
      ((derivPoly (fun j => A m j*j) m y).continuousAt.div
        (derivPoly (A m) m y).continuousAt q.ne')
    have d : Continuous (D m) := by unfold D; fun_prop
    exact (((continuousAt_const.sub ((d.continuousAt.div
      (derivPoly (A m) m y).continuousAt q.ne').const_mul 2)).sub (e.pow 2)).sub
        ((derivB kp _).continuousAt.comp e)).continuousWithinAt
  have hz : f 0 = 0 := by
    have z : J m 0 = 0 := by rw [← mulD]; simp
    have dz : 2*D m 0 = C m * Q m 0 := by
      rw [ode, Q, mul_sum]
      apply sum_congr rfl
      intro j _
      cases j <;> simp
    have q := posQ m (le_refl (0:ℝ))
    simp only [f, E, z, zero_div, B, mul_zero, zero_mul, zero_pow (by decide : 2 ≠ 0),
      ← mul_div_assoc, dz, mul_div_cancel_right₀ _ q.ne', sub_self]
  have eq (y : ℝ) (hy : 0 < y) : D m y / Q m y = E m y / y := by
    unfold E
    rw [← mulD]
    field_simp
  have r : f x < 0 := by
    apply no_max hx hf hz
    intro y hy fy
    have h := hy.1
    have de := derivE m h
    have fe : f =ᶠ[𝓝 y] fun t => C m - 2*(E m t/t) - E m t ^ 2 - B k (E m t) := by
      filter_upwards [lt_mem_nhds h] with t ht
      simp only [f, eq t ht]
    refine ⟨_, barrier (v := V m y) h (posE hm h) (ltE m h) ?_ ?_, ?_⟩
    · unfold V C
      rw [eq y h, add_sub_cancel_right]
    · unfold V
      dsimp only [f, k] at fy
      linarith
    · apply HasDerivAt.congr_of_eventuallyEq _ fe
      convert ((((de.div (hasDerivAt_id' y) h.ne').const_mul 2).const_sub (C m)).sub
        (de.pow 2)).sub ((derivB kp _).comp y de) using 1
      · rfl
      · norm_num [k]
  dsimp only [f, k] at r
  unfold V
  linarith

end UnivariateML.PigCut
