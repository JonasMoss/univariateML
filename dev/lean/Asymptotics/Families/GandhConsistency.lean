module

public import Asymptotics.Families.GQuantileTransport
public import UnivariateML.Family.Gandh

/-!
# Global consistency for the Tukey g-and-h location-scale problem

With h > 0 the law has full real support. In normal coordinates the term
h z²/2 enters both the logarithm of the absolute observation and the log
Jacobian. Thus every fixed order strictly between 1 and 1 + 1/h gives a
polynomial density bound.

## Deviations

This result is for fixed shapes and global maximizers. The one-sided
lognormal section h = 0, g ≠ 0 is outside its scope.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald

namespace Asymptotics.GandhConsistency

noncomputable section

private theorem reaches (g : ℝ) {h : ℝ} (hh : 0 < h) :
    Function.Surjective (forward (Gandh.shape g) 0 1 h) := by
  intro x
  let B := Gandh.base g
  let d := min (-(B (-1))) (B 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hb : StrictMono B := by
    apply strictMono_of_deriv_pos
    intro z
    have he : HasDerivAt B (exp (g*z)) z := Gandh.deriv_B g z
    rw [he.deriv]
    exact exp_pos _
  let R := max 1 (2 * |x| / (h*d))
  have hr : 1 ≤ R := le_max_left _ _
  have hrd : 2 * |x| ≤ R * (h*d) :=
    (div_le_iff₀ (by positivity)).mp (le_max_right _ _)
  have hl : |x| ≤ exp (h * (R^2 / 2)) * d := by
    have hsq : R ≤ R^2 := by nlinarith
    have he := mul_le_mul_of_nonneg_right (add_one_le_exp (h * (R^2 / 2))) hd.le
    linarith [mul_le_mul_of_nonneg_right hsq (mul_pos hh hd).le]
  have h1 : d ≤ B R := (min_le_right _ _).trans (hb.monotone hr)
  have h2 : B (-R) ≤ -d := (hb.monotone (neg_le_neg hr)).trans
    (le_neg.mpr (min_le_left _ _))
  let F := forward (Gandh.shape g) 0 1 h
  have cf : Continuous F :=
    continuous_const.add ((continuous_const.mul
      (continuous_const.mul (Gandh.regular g).contL).rexp).mul (Gandh.regular g).contB)
  have hx : x ∈ Icc (F (-R)) (F R) := by
    change x ∈ Icc (0 + 1 * exp (h * ((-R)^2/2)) * B (-R))
      (0 + 1 * exp (h * (R^2/2)) * B R)
    rw [neg_sq]
    constructor
    · linarith [mul_le_mul_of_nonneg_left h2 (exp_pos (h * (R^2/2))).le, neg_le_abs x]
    · linarith [mul_le_mul_of_nonneg_left h1 (exp_pos (h * (R^2/2))).le, le_abs_self x]
  obtain ⟨z,_,hz⟩ := intermediate_value_Icc (by linarith) cf.continuousOn hx
  exact ⟨z,hz⟩

theorem transport (g : ℝ) {h : ℝ} (hh : 0 < h) : Transport (Gandh.shape g) h :=
  ⟨Gandh.regular g, hh.le, Gandh.deriv_B g, Gandh.deriv_L g, reaches g hh⟩

private theorem exp_diff (u : ℝ) : |exp u - 1| ≤ |u| * exp |u| := by
  have he := mul_le_mul_of_nonneg_right (add_one_le_exp (-u)) (exp_pos u).le
  rw [add_mul, one_mul, ← exp_add, neg_add_cancel, exp_zero] at he
  rcases le_total 0 u with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr (one_le_exp_iff.mpr h)), abs_of_nonneg h]
    linarith
  · rw [abs_of_nonpos (sub_nonpos.mpr (exp_le_one_iff.mpr h)), abs_of_nonpos h]
    linarith [add_one_le_exp u,
      le_mul_of_one_le_right (neg_nonneg.mpr h) (one_le_exp_iff.mpr (neg_nonneg.mpr h))]

private theorem B_bound (g z : ℝ) : |Gandh.base g z| ≤ exp ((1 + |g|)*|z|) := by
  have he : |z| ≤ exp |z| := by linarith [add_one_le_exp |z|]
  rw [add_mul, one_mul, exp_add, ← abs_mul]
  by_cases hg : g = 0
  · simpa [Gandh.base,hg] using he
  · simp only [Gandh.base, hg, ↓reduceIte, abs_div]
    rw [div_le_iff₀ (abs_pos.mpr hg)]
    have hb := exp_diff (g*z)
    calc
      _ ≤ |g*z| * exp |g*z| := hb
      _ = |z| * exp |g*z| * |g| := by rw [abs_mul]; ring
      _ ≤ _ := by gcongr

private theorem low (g z : ℝ) {h : ℝ} (hh : 0 < h) :
    log (jac (Gandh.shape g) 1 h z) ≥ h * (z^2/2) + g*z := by
  have hj := mul_le_mul_of_nonneg_left
    (show exp (g*z) ≤ exp (g*z) + h * ((Gandh.shape g).P z * (Gandh.shape g).B z) from
      le_add_of_nonneg_right (mul_nonneg hh.le ((Gandh.regular g).monoP z)))
    (exp_pos (h*(z^2/2))).le
  have hl := log_le_log (mul_pos (exp_pos _) (exp_pos _)) hj
  rw [log_mul (exp_pos _).ne' (exp_pos _).ne', log_exp, log_exp] at hl
  rw [jac, one_mul]
  exact hl

private theorem high (g z : ℝ) {h : ℝ} (hh : 0 < h) :
    log (jac (Gandh.shape g) 1 h z) ≤
      h * (z^2/2) + (log (1 + h) + (2+|g|)*|z|) := by
  let a := (2 + |g|) * |z|
  have he : exp (g*z) ≤ exp a := exp_le_exp.mpr (by
    have hg := le_abs_self (g*z)
    rw [abs_mul] at hg
    unfold a
    linarith [abs_nonneg z])
  have hb : z * Gandh.base g z ≤ exp a := by
    calc
      _ ≤ |z * Gandh.base g z| := le_abs_self _
      _ ≤ exp |z| * exp ((1 + |g|)*|z|) := by
        rw [abs_mul]
        exact mul_le_mul (by linarith [add_one_le_exp |z|]) (B_bound g z)
          (abs_nonneg _) (exp_pos _).le
      _ = _ := by rw [← exp_add]; unfold a; congr 1; ring
  have hj : exp (g*z) + h * (z * Gandh.base g z) ≤ (1 + h) * exp a :=
    by linarith [mul_le_mul_of_nonneg_left hb hh.le]
  have hl : jac (Gandh.shape g) 1 h z ≤ exp (h * (z^2/2)) * ((1 + h) * exp a) := by
    rw [jac, one_mul]
    exact mul_le_mul_of_nonneg_left hj (exp_pos _).le
  have hu := log_le_log ((Gandh.regular g).positive zero_lt_one hh.le z) hl
  rw [log_mul (exp_pos _).ne' (by positivity), log_exp,
    log_mul (by positivity) (exp_pos _).ne', log_exp] at hu
  exact hu

theorem entropy_bound (g z : ℝ) {h : ℝ} (hh : 0 < h) :
    |score (Gandh.shape g) 1 h z| ≤
      (2 + |g|) ^ 2 + log (1 + h) + (1 + h)*z^2 := by
  have hl := log_nonneg (show 1 ≤ 1 + h by linarith)
  have hg : - (g*z) ≤ |g| * |z| := by rw [← abs_mul]; exact neg_le_abs _
  have hb := sq_nonneg (2+|g|-|z|)
  rw [sub_sq, sq_abs] at hb
  unfold score
  rw [abs_le]
  constructor
  · linarith [high g z hh, sq_nonneg (2+|g|), mul_nonneg hh.le (sq_nonneg z)]
  · linarith [low g z hh, abs_nonneg z, sq_nonneg (2+|g|), mul_nonneg hh.le (sq_nonneg z),
      sq_nonneg z]

private theorem score_small (g z : ℝ) {h : ℝ} (hh : 0 < h) :
    score (Gandh.shape g) 1 h z ≤ g^2 / 2 := by
  unfold score
  linarith [low g z hh, sq_nonneg (g + z), mul_nonneg hh.le (sq_nonneg z)]

/-- For any prescribed degree r in (1, 1 + 1/h), the corresponding
polynomial upper tail bound holds. -/
theorem tail (g : ℝ) {h r : ℝ} (hh : 0 < h) (hr : 1 < r) (hr' : r * h < 1 + h) :
    ∃ C, Tail (base (Gandh.shape g) h) C r := by
  let a := |g| + r * (1 + |g|)
  let d := 1 + h-r * h
  have hd : 0 < d := sub_pos.mpr hr'
  have ht := transport g hh
  have hr0 : 0 < r := zero_lt_one.trans hr
  refine ⟨g^2/2 + a^2/(2*d), ht.base_cont, hr, ?_, ?_⟩
  · intro y
    obtain ⟨z,rfl⟩ := ht.onto y
    rw [ht.base_eq]
    exact (score_small g z hh).trans (le_add_of_nonneg_right (by positivity))
  · intro y hy
    obtain ⟨z,rfl⟩ := ht.onto y
    rw [ht.base_eq]
    have hb : |forward (Gandh.shape g) 0 1 h z| ≤
        exp (h * (z^2/2) + (1 + |g|)*|z|) := by
      rw [forward, zero_add, one_mul, exp_add, abs_mul, abs_of_pos (exp_pos _)]
      exact mul_le_mul_of_nonneg_left (B_bound g z) (exp_pos _).le
    have hl := log_le_log (abs_pos.mpr hy) hb
    rw [log_exp] at hl
    have hs : a * |z| - d * z^2/2 ≤ a^2 / (2*d) := by
      rw [le_div_iff₀ (by positivity)]
      have he := sq_nonneg (a - d * |z|)
      rw [sub_sq, mul_pow, sq_abs] at he
      linarith
    have hg : -(g*z) ≤ |g| * |z| := by rw [← abs_mul]; exact neg_le_abs _
    unfold score
    unfold a d at hs ⊢
    linarith [low g z hh, sq_nonneg g, mul_le_mul_of_nonneg_left hl hr0.le]

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (g : ℝ) {h : ℝ} (hh : 0 < h) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (Gandh.shape g) h p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L (base (Gandh.shape g) h)) D m) :
    Consistent P m.estimate p := by
  have hr : 1 < 1 + 1 / (2*h) := by exact lt_add_of_pos_right _ (by positivity)
  have hr' : (1 + 1 / (2*h))*h < 1 + h := by field_simp; linarith
  obtain ⟨C,ht⟩ := tail g hh hr hr'
  exact (transport g hh).consistent hp (fun z ↦ entropy_bound g z hh) ht sample m hm

end
end Asymptotics.GandhConsistency
end
