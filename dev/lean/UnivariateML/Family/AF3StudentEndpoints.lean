module

public import UnivariateML.Generic.AF3Bounds
public import Mathlib.Analysis.Real.Pi.Bounds
public import Mathlib.Analysis.Complex.ExponentialBounds

/-! Exact width profiles and endpoint comparisons for the two-level
Student half family. The argument does not compare either endpoint to
the optimized profile over all finite shapes. -/

@[expose] public section

namespace UnivariateML.AF3StudentEndpoints

open Real Set

noncomputable section

/-- The mean log height of a half Student at denominator width `a`.
The normalizer is `exp C` in denominator-width units. -/
def half (C h d q a : ℝ) : ℝ :=
  C - log a - h*(q+1)/2*log (1+(d/a)^2)

/-- At any shape with positive width-score root, the half profile has
the exact optimal width and the stated profiled mean log height. -/
theorem student_width_profile {h d q C : ℝ} (hd : 0 < d) (hr : 0 < h*(q+1)-1) :
    let r := h*(q+1)-1
    let a := d*sqrt r
    a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (half C h d q) (Ioi 0) a ∧
      half C h d q a =
        C-log d+(r*log r-(r+1)*log (1+r))/2 := by
  intro r a
  have ha : 0 < a := mul_pos hd (sqrt_pos.mpr hr)
  have hformula (u : ℝ) (hu : 0 < u) :
      half C h d q u =
        C-log d+(r*log ((u/d)^2)-(r+1)*log (1+(u/d)^2))/2 := by
    have hx := div_pos hu hd
    have hq : 0 < (u/d)^2 := pow_pos hx 2
    have he : 1+(d/u)^2 = (1+(u/d)^2)/(u/d)^2 := by
      field_simp [hd.ne',hu.ne'] <;> ring
    rw [half,he,log_div (by positivity : 1+(u/d)^2 ≠ 0) hq.ne',log_pow,
      log_div hu.ne' hd.ne']
    dsimp [r]
    ring
  have hA : (a/d)^2 = r := by
    have he : a/d = sqrt r := by dsimp [a]; field_simp [hd.ne']
    rw [he,sq_sqrt hr.le]
  have he := hformula a ha
  rw [hA] at he
  refine ⟨ha, ?_, he⟩
  intro u hu
  change half C h d q u ≤ half C h d q a
  rw [he,hformula u hu]
  have h := AF3Bounds.student_width hr (pow_pos (div_pos hu hd) 2)
  linarith only [h]

/-- At the critical exponent, each finite denominator width lies
strictly below the collapse height. -/
theorem student_critical_width {h d q C a : ℝ} (hd : 0 < d) (ha : 0 < a)
    (hr : h*(q+1)=1) : half C h d q a < C-log d := by
  have hp : 0 < (a/d)^2 := pow_pos (div_pos ha hd) 2
  have he : 1+(d/a)^2 = (1+(a/d)^2)/(a/d)^2 := by
    field_simp [hd.ne',ha.ne'] <;> ring
  have hh := AF3Bounds.student_width_critical hp
  rw [half,hr,he,log_div (by positivity : 1+(a/d)^2 ≠ 0) hp.ne'] 
  rw [log_pow, log_div ha.ne' hd.ne']
  push_cast at hh ⊢
  linarith only [hh]

/-- The log-height difference, twice the optimized shape-two height
minus twice the optimized normal height. The common gap term cancels. -/
def endpointDifference (h : ℝ) : ℝ :=
  let r := 3*h-1
  log (π*h/2)+1+r*log r-(r+1)*log (1+r)

/-- For rational minority mass the comparison, including exact ties, is
equivalent to comparing a positive integer-power expression with one. -/
theorem endpoint_rational_comparison {A B M : ℕ} (hB : 0 < B) (hM : 0 < M)
    (hAB : M+B=3*A) :
    let h := (A : ℝ)/B
    let R := ((π*h/2)*exp 1)^B * ((M : ℝ)/B)^M / ((3*(A : ℝ))/B)^(3*A)
    ((0 < endpointDifference h) ↔ 1 < R) ∧
    ((endpointDifference h = 0) ↔ R = 1) ∧
    ((endpointDifference h < 0) ↔ R < 1) := by
  intro h R
  have hB' : 0 < (B : ℝ) := by exact_mod_cast hB
  have hM' : 0 < (M : ℝ) := by exact_mod_cast hM
  have hA : 0 < A := by omega
  have hA' : 0 < (A : ℝ) := by exact_mod_cast hA
  have hAB' : (M : ℝ)+B=3*(A : ℝ) := by exact_mod_cast hAB
  have hp : 0 < π*h/2 := by dsimp [h]; positivity
  have hm : 0 < (M : ℝ)/B := div_pos hM' hB'
  have hq : 0 < (3*(A : ℝ))/B := by positivity
  have hR : 0 < R := by dsimp [R]; positivity
  have he : 3*h-1=(M : ℝ)/B := by
    dsimp [h]
    field_simp
    linarith
  have he' : 1+(M : ℝ)/B=(3*(A : ℝ))/B := by field_simp; linarith
  have hlog : log R=(B : ℝ)*endpointDifference h := by
    unfold R endpointDifference
    rw [log_div (by positivity) (by positivity),log_mul (by positivity) (by positivity),
      log_pow,log_pow,log_pow,log_mul hp.ne' (exp_pos _).ne',log_exp,
      he]
    dsimp only
    simp only [he',show (M : ℝ)/B+1=(3*(A : ℝ))/B by rw [add_comm, he']]
    push_cast
    field_simp [hB'.ne'] <;> ring
  constructor
  · rw [← log_lt_log_iff one_pos hR,hlog,log_one,mul_pos_iff_of_pos_left hB']
  constructor
  · constructor
    · intro e
      apply (strictMonoOn_log.injOn hR one_pos)
      rw [hlog,e,mul_zero,log_one]
    · intro e
      have heq := congrArg log e
      rw [hlog,log_one,mul_eq_zero] at heq
      exact heq.resolve_left hB'.ne'
  · rw [← log_lt_log_iff hR one_pos,hlog,log_one]
    constructor
    · exact mul_neg_of_pos_of_neg hB'
    · intro h
      exact lt_of_not_ge fun h' ↦ h.not_ge (mul_nonneg hB'.le h')

/-- The three rational examples distinguish the shape-two and normal
endpoint heights by exact rational inequalities. -/
theorem exact_endpoint_examples :
    0 < endpointDifference (3/8) ∧ endpointDifference (1/2) < 0 ∧
      endpointDifference (4/9) < 0 := by
  have hπl : (314/100 : ℝ) ≤ π := by convert pi_gt_d2.le using 1 <;> norm_num
  have hπu : π ≤ (315/100 : ℝ) := by convert pi_lt_d2.le using 1 <;> norm_num
  have hel : (271/100 : ℝ) ≤ exp 1 := by linarith [exp_one_gt_d9]
  have heu : exp 1 ≤ (272/100 : ℝ) := by linarith [exp_one_lt_d9]
  have hlo : (314/100 : ℝ)*(271/100) ≤ π*exp 1 :=
    mul_le_mul hπl hel (by norm_num) pi_pos.le
  have hhi : π*exp 1 ≤ (315/100 : ℝ)*(272/100) :=
    mul_le_mul hπu heu (exp_pos _).le (by norm_num)
  constructor
  · apply (endpoint_rational_comparison (A := 3) (B := 8) (M := 1)
      (by decide) (by decide) (by decide)).1.mpr
    push_cast
    have h := pow_le_pow_left₀ (by norm_num : 0 ≤ (3/16 : ℝ)*((314/100)*(271/100)))
      (mul_le_mul_of_nonneg_left hlo (by norm_num : 0 ≤ (3/16 : ℝ))) 8
    have h' := mul_le_mul_of_nonneg_right h (by norm_num : 0 ≤ (1/8 : ℝ))
    apply (lt_div_iff₀ (by norm_num : 0 < (3 * (3 : ℝ)/8)^(3*3 : ℕ))).mpr
    calc
      _ < ((3/16 : ℝ)*((314/100)*(271/100)))^8*(1/8) := by norm_num
      _ ≤ _ := by simpa only [one_pow, pow_one, show π*(3/8)/2*exp 1 =
        (3/16)*(π*exp 1) by ring] using h'
  constructor
  · have htest := (endpoint_rational_comparison (A := 1) (B := 2) (M := 1)
      (by decide) (by decide) (by decide)).2.2
    push_cast at htest
    apply htest.mpr
    have h := pow_le_pow_left₀ (by positivity : 0 ≤ (1/4 : ℝ)*(π*exp 1))
      (mul_le_mul_of_nonneg_left hhi (by norm_num : 0 ≤ (1/4 : ℝ))) 2
    have h' := mul_le_mul_of_nonneg_right h (by norm_num : 0 ≤ (1/2 : ℝ))
    apply (div_lt_iff₀ (by norm_num : 0 < (3*(1 : ℝ)/2)^(3*1 : ℕ))).mpr
    calc
      _ ≤ ((1/4 : ℝ)*((315/100)*(272/100)))^2*(1/2) := by
        simpa only [pow_one, one_mul, show π*(1/2)/2*exp 1 = (1/4)*(π*exp 1) by ring] using h'
      _ < _ := by norm_num
  · apply (endpoint_rational_comparison (A := 4) (B := 9) (M := 3)
      (by decide) (by decide) (by decide)).2.2.mpr
    push_cast
    have h := pow_le_pow_left₀ (by positivity : 0 ≤ (2/9 : ℝ)*(π*exp 1))
      (mul_le_mul_of_nonneg_left hhi (by norm_num : 0 ≤ (2/9 : ℝ))) 9
    have h' := mul_le_mul_of_nonneg_right h (by norm_num : 0 ≤ (3/9 : ℝ)^3)
    apply (div_lt_iff₀ (by norm_num : 0 < (3*(4 : ℝ)/9)^(3*4 : ℕ))).mpr
    calc
      _ ≤ ((2/9 : ℝ)*((315/100)*(272/100)))^9*(3/9)^3 := by
        simpa only [one_mul, show π*(4/9)/2*exp 1 = (2/9)*(π*exp 1) by ring] using h'
      _ < _ := by norm_num


end
end UnivariateML.AF3StudentEndpoints
end
