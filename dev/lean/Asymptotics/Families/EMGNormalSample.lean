module
public import Asymptotics.Families.EMGNormalSampleDefs
public import Asymptotics.Families.LeftEMGGlobalExpansion
set_option linter.style.header false

/-! # The EMG cubic coordinate at normal truth

Uniform comparison with the normal fit at the same total mean and scale.
The cubic coefficient changes only to second order in the joint errors
of the nuisance parameters and empirical moments. Retaining the cubic
factor in the remainder permits exact sign comparisons arbitrarily close
to the normal face.

## Deviations

This is a deterministic bound for standardized data. It assumes explicit
moment controls and does not assert localization of a maximizer.
-/

@[expose] public section
namespace Asymptotics.EMGNormalSample
open LeftEMGHighPolynomial LeftEMGNormalMgf LeftEMGNormalConfine EMGRegular

variable {n : ℕ} {r m s t M : ℝ}

private theorem avg_neg (x : Fin n → ℝ) : avg (fun i ↦ -x i) = -avg x := by
  simp [avg, Finset.sum_neg_distrib, neg_div]

/-- Orthogonality of the cubic term against the two nuisance scores. -/
private theorem cubic (hn : 0 < n) (x : Fin n → ℝ)
    (h1 : |avg x| ≤ r) (h2 : |avg (fun i ↦ x i ^ 2) - 1| ≤ r)
    (h3 : |avg (fun i ↦ x i ^ 3)| ≤ r)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) :
    |avg (fun i ↦ p3 ((x i - m)/s)) - score x| ≤
      4*(|m|+|s - 1|)*r + 8*(|m|+|s - 1|)^2*M := by
  let z i := (x i - m) / s
  let L i := -(m * (x i ^ 2 - 1) + (s - 1)*(x i ^ 3 - x i)) / s
  let Q i := ((z i + 2*x i)/3) * (z i - x i)^2
  have hs' : 1 / 2 ≤ s := by linarith [(abs_le.mp hs).1]
  have hs0 : 0 < s := by linarith
  have hr := (abs_nonneg _).trans h1
  have hL : |avg L| ≤ 4*(|m|+|s - 1|)*r := by
    have eq : avg L = -(m * (avg (fun i ↦ x i ^ 2) - 1) +
        (s - 1) * (avg (fun i ↦ x i ^ 3) - avg x)) / s := by
      unfold L
      simp only [avg_neg, avg_div, avg_mul, avg_add, avg_sub, avg_const hn]
    rw [eq, abs_div, abs_neg, abs_of_pos hs0]
    apply (div_le_iff₀ hs0).mpr
    apply (abs_add_le ..).trans
    rw [abs_mul, abs_mul]
    have h31 := (abs_sub _ _).trans (add_le_add h3 h1)
    nlinarith only [mul_le_mul_of_nonneg_left h2 (abs_nonneg m),
      mul_le_mul_of_nonneg_left h31 (abs_nonneg (s - 1)), mul_nonneg (abs_nonneg m) hr,
      mul_le_mul_of_nonneg_left hs' (show 0 ≤ (|m|+|s - 1|)*r by positivity)]
  have hQ : |avg Q| ≤ 8*(|m|+|s - 1|)^2*M := by
    apply bound x _ (by positivity) hM
    intro i
    obtain ⟨hz, hh⟩ := box hm hs (x i)
    have hlin : |(z i + 2*x i)/3| ≤ 2*(1 + |x i|) := by
      rw [abs_div, abs_of_pos (by norm_num : (0:ℝ)<3)]
      apply (div_le_iff₀ (by norm_num : (0:ℝ)<3)).mpr
      apply (abs_add_le ..).trans
      rw [abs_mul, abs_of_pos (by norm_num : (0:ℝ)<2)]
      unfold z
      linarith [abs_nonneg (x i)]
    unfold Q
    rw [abs_mul, abs_pow]
    apply (mul_le_mul hlin (pow_le_pow_left₀ (abs_nonneg _) hh 2) (by positivity)
      (by positivity)).trans
    have hB : 1 ≤ 1 + |x i| := by linarith [abs_nonneg (x i)]
    exact (le_of_eq (by ring : 2*(1 + |x i|)*(2*(|m|+|s - 1|)*(1 + |x i|))^2 =
        8*(|m|+|s - 1|)^2 * (1 + |x i|)^3)).trans
      (mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hB (by decide)) (by positivity))
  have eq : (fun i ↦ p3 ((x i - m)/s) - p3 (x i)) = fun i ↦ L i + Q i := by
    funext i
    unfold L Q z p3
    field_simp
    ring
  change |avg _ - avg (fun i ↦ p3 (x i))| ≤ _
  rw [← avg_sub, eq, avg_add]
  exact (abs_add_le ..).trans (add_le_add hL hQ)

private theorem higher (hn : 0 < n) (z : Fin n → ℝ) {D : ℝ}
    (h1 : |avg z| ≤ D) (h2 : |avg (fun i ↦ z i ^ 2) - 1| ≤ D)
    (h3 : |avg (fun i ↦ z i ^ 3)| ≤ D) (h4 : |avg (fun i ↦ z i ^ 4) - 3| ≤ D)
    (h5 : |avg (fun i ↦ z i ^ 5)| ≤ D) (h6 : |avg (fun i ↦ z i ^ 6) - 15| ≤ D) :
    |avg (fun i ↦ p4 (z i))| ≤ 2 * D ∧ |avg (fun i ↦ p5 (z i))| ≤ 6 * D ∧
    |avg (fun i ↦ p6 (z i)) + 1 / 3| ≤ 13 * D := by
  have hD := (abs_nonneg _).trans h1
  have h := And.intro (abs_le.mp h1) (abs_le.mp h2)
  have h' := And.intro (abs_le.mp h3) (abs_le.mp h4)
  have h'' := And.intro (abs_le.mp h5) (abs_le.mp h6)
  simp only [p4, p5, p6, avg_add, avg_sub, avg_div, avg_mul, avg_const hn, abs_le]
  constructor
  · constructor <;> linarith only [h.2, h'.2, hD]
  constructor
  · constructor <;> linarith only [h.1, h'.1, h''.1, hD]
  constructor <;> linarith only [h.2, h'.2, h''.2, hD]

private theorem series_error (z : Fin n → ℝ) {a B D : ℝ}
    (h3 : |avg (fun i ↦ p3 (z i)) - a| ≤ B)
    (h4 : |avg (fun i ↦ p4 (z i))| ≤ 2 * D) (h5 : |avg (fun i ↦ p5 (z i))| ≤ 6 * D)
    (h6 : |avg (fun i ↦ p6 (z i)) + 1 / 3| ≤ 13 * D)
    (ht : 0 < t) (ht1 : t ≤ 1) :
    |avg (fun i ↦ series t (z i)) - t^3*(a-t^3/3)| ≤ t^3*(B + 21*t*D) := by
  let P (p : ℝ → ℝ) := avg (fun i ↦ p (z i))
  have eq : avg (fun i ↦ series t (z i)) - t^3*(a-t^3/3) =
      t^3*(P p3 - a) + t^4*P p4 + t^5*P p5 + t^6*(P p6 + 1/3) := by
    simp only [P, series, avg_add, avg_mul]
    ring
  rw [eq]
  have estimate (k : ℕ) (hk : 4 ≤ k) (p b : ℝ) (hp : |p| ≤ b) : |t^k*p| ≤ t^4*b := by
    rw [abs_mul, abs_of_pos (pow_pos ht k)]
    exact mul_le_mul (pow_le_pow_of_le_one ht.le ht1 hk) hp (abs_nonneg _) (by positivity)
  have g3 : |t^3*(P p3 - a)| ≤ t^3*B := by
    rw [abs_mul, abs_of_pos (pow_pos ht 3)]
    exact mul_le_mul_of_nonneg_left h3 (by positivity)
  have g4 := estimate 4 le_rfl (P p4) _ h4
  have g5 := estimate 5 (by decide) (P p5) _ h5
  have g6 := estimate 6 (by decide) (P p6 + 1/3) _ h6
  apply (abs_add_le ..).trans
  apply (add_le_add ((abs_add_le ..).trans (add_le_add
    ((abs_add_le ..).trans (add_le_add g3 g4)) g5)) g6).trans
  exact le_of_eq (by ring)

private theorem combine {K d : ℝ} (hK : 0 < K) (hM : 0 ≤ M) (hd : 0 ≤ d)
    (hr : 0 ≤ r) (ht : 0 < t) :
    K*t^7*3^13*M + t^3*(4*d*r + 8*d^2*M + 21*t*(2048*d*M + r)) ≤
      (K*3^13*M + 50000*M + 25)*t^3*((r+d)^2 + t*(r+d+t^3)) := by
  let C := K*3^13*M + 50000*M + 25
  have hC : K*3^13*M ≤ C := by unfold C; linarith
  have hB : 4+8*M ≤ C := by unfold C; linarith [mul_nonneg hK.le hM]
  have hD : 21*(2048*M+1) ≤ C := by unfold C; linarith [mul_nonneg hK.le hM]
  have hd' : d ≤ r+d := by linarith
  have hr' : r ≤ r+d := by linarith
  have h1 : 4*d*r + 8*d^2*M ≤ C*(r+d)^2 := by
    apply le_trans _ (mul_le_mul_of_nonneg_right hB (sq_nonneg _))
    nlinarith only [mul_le_mul hd' hr' hr (by positivity),
      mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hd hd' 2) hM]
  have h2 : 21*(2048*d*M + r) ≤ C*(r+d) := by
    apply le_trans _ (mul_le_mul_of_nonneg_right hD (by positivity))
    nlinarith only [hr', mul_le_mul_of_nonneg_right hd' hM]
  nlinarith only [mul_le_mul_of_nonneg_right hC (pow_nonneg ht.le 7),
    mul_le_mul_of_nonneg_left h1 (pow_nonneg ht.le 3),
    mul_le_mul_of_nonneg_left h2 (pow_nonneg ht.le 4)]

/-- Uniform sample expansion including arbitrarily small positive widths. -/
theorem expansion (hM : 0 ≤ M) :
    ∃ C : ℝ, 0 < C ∧ ∀ {n : ℕ} (_ : 0 < n) (x : Fin n → ℝ) {r m s t : ℝ},
    |(∑ i, x i)/(n : ℝ)| ≤ r → |(∑ i, x i ^ 2)/(n : ℝ) - 1| ≤ r →
    |(∑ i, x i ^ 3)/(n : ℝ)| ≤ r → |(∑ i, x i ^ 4)/(n : ℝ) - 3| ≤ r →
    |(∑ i, x i ^ 5)/(n : ℝ)| ≤ r → |(∑ i, x i ^ 6)/(n : ℝ) - 15| ≤ r →
    (∑ i, (1 + |x i|) ^ 13)/(n : ℝ) ≤ M → |m| ≤ 1 → |s - 1| ≤ 1 / 2 → 0 < t → t ≤ 1 / 16 →
    |gain x m s t - t^3*(score x - t^3/3)| ≤
      C*t^3*((r+|m|+|s - 1|)^2 + t*(r+|m|+|s - 1|+t^3)) := by
  obtain ⟨K,hK,h⟩ := LeftEMGGlobalExpansion.uniform_expansion
  refine ⟨K*3^13*M + 50000*M + 25, by positivity, ?_⟩
  intro n hn x r m s t h1 h2 h3 h4 h5 h6 hE hm hs ht ht1
  let z i := (x i - m)/s
  have hT := transformed (M := M) (r := r) x hE hm hs
  obtain ⟨g4,g5,g6⟩ := higher hn z
    (by simpa only [pow_one, sub_zero] using
      hT 1 (by decide) 0 (by simpa only [pow_one, sub_zero, avg] using h1))
    (hT 2 (by decide) 1 h2)
    (by simpa only [sub_zero] using hT 3 (by decide) 0 (by rw [sub_zero]; exact h3))
    (hT 4 (by decide) 3 h4)
    (by simpa only [sub_zero] using hT 5 (by decide) 0 (by rw [sub_zero]; exact h5))
    (hT 6 (by decide) 15 h6)
  have g3 := cubic hn x h1 h2 h3 hE hm hs
  have g := series_error z g3 g4 g5 g6 ht (by linarith)
  have hR : |gain x m s t - avg (fun i ↦ series t (z i))| ≤ K*t^7*3^13*M := by
    change |avg (fun i ↦ logDensity (z i) (matched t) - truthLog (z i)) - avg _| ≤ _
    rw [← avg_sub]
    apply bound x _ (by positivity) hE
    intro i
    apply (h t ht ht1 (z i)).trans
    rw [mul_assoc (K*t^7), ← mul_pow]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity)
      (by unfold z; linarith only [(box hm hs (x i)).1, abs_nonneg (x i)]) 13) (by positivity)
  apply ((abs_sub_le _ (avg (fun i ↦ series t (z i))) _).trans (add_le_add hR g)).trans
  rw [add_assoc r |m| |s - 1|]
  exact combine hK hM (by positivity) ((abs_nonneg _).trans h1) ht

end Asymptotics.EMGNormalSample
