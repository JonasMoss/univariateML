module
public import Asymptotics.Families.LeftEMGHighPolynomial
public import Asymptotics.Families.LeftEMGNormalConfine
set_option linter.style.header false

/-! # EMG versus normal at a common total mean and scale

## Deviations

The data are in standard normal coordinates. The likelihood gain is
per observation. It is used only for positive exponential width fractions.
-/

@[expose] public section
namespace Asymptotics.EMGNormalSample
open LeftEMGHighPolynomial LeftEMGNormalMgf LeftEMGNormalConfine EMGRegular

variable {n : ℕ}

noncomputable def score (x : Fin n → ℝ) := (∑ i, p3 (x i)) / (n : ℝ)

noncomputable def gain (x : Fin n → ℝ) (m s t : ℝ) :=
  (∑ i, (logDensity ((x i - m) / s) (matched t) - truthLog ((x i - m) / s))) / (n : ℝ)

variable {r m s M : ℝ}

noncomputable def avg (x : Fin n → ℝ) := (∑ i, x i) / (n : ℝ)

theorem avg_add (x y : Fin n → ℝ) :
    avg (fun i ↦ x i + y i) = avg x + avg y := by
  simp [avg, Finset.sum_add_distrib, add_div]

theorem avg_sub (x y : Fin n → ℝ) :
    avg (fun i ↦ x i - y i) = avg x - avg y := by
  simp [avg, Finset.sum_sub_distrib, sub_div]

theorem avg_mul (c : ℝ) (x : Fin n → ℝ) :
    avg (fun i ↦ c * x i) = c * avg x := by
  simp [avg, ← Finset.mul_sum, mul_div_assoc]

theorem avg_div (x : Fin n → ℝ) (c : ℝ) :
    avg (fun i ↦ x i / c) = avg x / c := by
  simp [avg, ← Finset.sum_div]
  ring

theorem avg_const (hn : 0 < n) (c : ℝ) :
    avg (fun _ : Fin n ↦ c) = c := by
  simp [avg]
  field_simp

theorem bound (x f : Fin n → ℝ) {C : ℝ} (hC : 0 ≤ C)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (h : ∀ i, |f i| ≤ C * (1 + |x i|) ^ 13) : |avg f| ≤ C * M := by
  apply le_trans _ (mul_le_mul_of_nonneg_left hM hC)
  rw [← avg_mul]
  unfold avg
  rw [abs_div, abs_of_nonneg (show 0 ≤ (n : ℝ) by positivity)]
  exact div_le_div_of_nonneg_right ((Finset.abs_sum_le_sum_abs ..).trans
    (Finset.sum_le_sum (fun i _ ↦ h i))) (by positivity)

theorem box (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) (x : ℝ) :
    |(x - m)/s| ≤ 2*(1+|x|) ∧ |(x - m)/s-x| ≤ 2*(|m|+|s - 1|)*(1+|x|) := by
  have h : 1 / 2 ≤ s := by linarith [(abs_le.mp hs).1]
  have h' : 0 < s := by linarith
  constructor
  · rw [abs_div, abs_of_pos h']
    apply (div_le_iff₀ h').mpr
    nlinarith only [abs_sub x m, hm, mul_le_mul_of_nonneg_left h (show 0 ≤ 1+|x| by positivity)]
  · rw [show (x - m)/s-x = -(m+(s - 1)*x)/s by field_simp; ring, abs_div, abs_neg,
      abs_of_pos h']
    apply (div_le_iff₀ h').mpr
    apply (abs_add_le ..).trans
    rw [abs_mul]
    nlinarith only [abs_nonneg (s - 1), mul_nonneg (abs_nonneg m) (abs_nonneg x),
      mul_le_mul_of_nonneg_left h (show 0 ≤ (|m|+|s - 1|)*(1+|x|) by positivity)]

theorem power (d B z x : ℝ) (hd : 0 ≤ d) (hB : 0 ≤ B)
    (hz : |z| ≤ B) (hx : |x| ≤ B) (hh : |z - x| ≤ d * B) (k : ℕ) :
    |z^k-x^k| ≤ k*d*B^k := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [show z^(k+1)-x^(k+1) = (z^k-x^k)*z + x^k*(z-x) by ring, pow_succ,
      Nat.cast_succ]
    apply (abs_add_le ..).trans
    rw [abs_mul, abs_mul, abs_pow]
    refine (add_le_add (mul_le_mul ih hz (abs_nonneg _) (by positivity))
      (mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) hx k) hh (abs_nonneg _)
        (by positivity))).trans ?_
    exact le_of_eq (by ring)

theorem transformed (x : Fin n → ℝ)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2)
    (k : ℕ) (hk : k ≤ 8) (c : ℝ) (hc : |avg (fun i ↦ x i ^ k) - c| ≤ r) :
    |avg (fun i ↦ ((x i - m)/s)^k) - c| ≤ 2048*(|m|+|s - 1|)*M + r := by
  apply (abs_sub_le _ (avg (fun i ↦ x i ^ k)) _).trans
  refine add_le_add ?_ hc
  rw [← avg_sub]
  apply bound x _ (by positivity) hM
  intro i
  obtain ⟨hz, hh⟩ := box hm hs (x i)
  rw [mul_assoc, mul_left_comm] at hh
  apply (power (|m|+|s - 1|) (2*(1 + |x i|)) _ _ (by positivity) (by positivity) hz
    (by linarith [abs_nonneg (x i)]) hh k).trans
  have hB : 1 ≤ 1 + |x i| := by linarith [abs_nonneg (x i)]
  have h2 : (2 : ℝ)^k ≤ 256 := (pow_le_pow_right₀ (by norm_num : (1:ℝ) ≤ 2) hk).trans
    (by norm_num)
  have hk' : (k : ℝ) ≤ 8 := by exact_mod_cast hk
  rw [mul_pow, ← mul_assoc]
  exact (mul_le_mul (mul_le_mul (mul_le_mul_of_nonneg_right hk' (by positivity)) h2
    (by positivity) (by positivity)) (pow_le_pow_right₀ hB (show k ≤ 13 by omega))
    (by positivity) (by positivity)).trans (by exact le_of_eq (by ring))

end Asymptotics.EMGNormalSample
