module

public import UnivariateML.Family.GB4Failure
public import UnivariateML.Family.GT3FellerPareto
public import UnivariateML.Family.ClosedForm

set_option linter.style.header false

/-! Evaluating the Gaussian and exponential components of the GB2 boundary
envelope. -/

@[expose] public section

open Real Set

namespace UnivariateML.GB4FaceHeights

open GB4Failure GB4LargePower

noncomputable section

private theorem normal_height_eq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (m : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    (Face.normal m (σ ^ 2)⁻¹).height y = Normal.logLik y m σ / n := by
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  have hπ : 0 < 2 * π := by positivity
  have hs : sqrt (π / ((σ ^ 2)⁻¹ / 2)) = sqrt (2 * π) * σ := by
    rw [show π / ((σ ^ 2)⁻¹ / 2) = (2 * π) * σ ^ 2 by
      field_simp [hσ.ne'], sqrt_mul hπ.le, sqrt_sq_eq_abs, abs_of_pos hσ]
  have hterm (i : Fin n) :
      log ((Face.normal m (σ ^ 2)⁻¹).trace 1 (y i)) =
        -log (2 * π) / 2 - log σ - (y i - m) ^ 2 / (2 * σ ^ 2) := by
    change log (exp (-((σ ^ 2)⁻¹ / 2) * (y i - m) ^ 2) /
      sqrt (π / ((σ ^ 2)⁻¹ / 2))) = _
    rw [hs, log_div (exp_pos _).ne' (by positivity), log_exp,
      log_mul (sqrt_pos.mpr hπ).ne' hσ.ne', log_sqrt hπ.le]
    field_simp [hσ.ne']
    ring
  rw [Face.height, Normal.logLik_formula y m hσ]
  simp only [hterm, Normal.residual, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, Finset.sum_div]
  ring

/-- The Gaussian face is optimized at the sample mean and the reciprocal
of the sample variance. -/
theorem normal_face_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    let μ := Normal.mean y
    let C := (Normal.sd y μ ^ 2)⁻¹
    (Face.normal μ C).supported y ∧
      ∀ m C' : ℝ, 0 < C' → (Face.normal m C').height y ≤ (Face.normal μ C).height y := by
  intro μ C
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  have hnormal := (Normal.jointMLE hn hne (μ, Normal.sd y μ)).mpr rfl
  have hs : 0 < Normal.sd y μ := hnormal.1.2
  have hC : 0 < C := by dsimp [C]; positivity
  refine ⟨⟨hC, fun i ↦ ?_⟩, fun m C' hC' ↦ ?_⟩
  · change 0 < exp (-(C / 2) * (y i - μ) ^ 2) / sqrt (π / (C / 2))
    positivity
  · let σ := sqrt (C'⁻¹)
    have hσ : 0 < σ := sqrt_pos.mpr (inv_pos.mpr hC')
    have hσeq : (σ ^ 2)⁻¹ = C' := by
      dsimp [σ]
      rw [sq_sqrt (inv_pos.mpr hC').le, inv_inv]
    rw [← hσeq, normal_height_eq hn y m hσ, normal_height_eq hn y μ hs]
    exact div_le_div_of_nonneg_right
      (hnormal.2 (show (m, σ) ∈ Normal.domain from ⟨mem_univ _, hσ⟩)) hnR.le

/-- Average left and right distances from a log cutoff. -/
def leftDeviation {n : ℕ} (y : Fin n → ℝ) (m : ℝ) : ℝ :=
  (∑ i, max (m - y i) 0) / n

def rightDeviation {n : ℕ} (y : Fin n → ℝ) (m : ℝ) : ℝ :=
  (∑ i, max (y i - m) 0) / n

def exponentialCost {n : ℕ} (y : Fin n → ℝ) (m : ℝ) : ℝ :=
  sqrt (leftDeviation y m) + sqrt (rightDeviation y m)

private theorem term_average_pos {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {i : Fin n}
    (hx : ∀ j, 0 ≤ x j) (hi : 0 < x i) :
    0 < (∑ j, x j) / n :=
  div_pos (hi.trans_le (Finset.single_le_sum (f := x) (fun j _ ↦ hx j)
    (Finset.mem_univ i))) (by exact_mod_cast hn)

private theorem cost_pos {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (m : ℝ) :
    0 < exponentialCost y m := by
  obtain ⟨i, hi⟩ : ∃ i, y i ≠ m := by
    by_contra! he
    obtain ⟨i, j, hij⟩ := hne
    exact hij ((he i).trans (he j).symm)
  rcases lt_or_gt_of_ne hi with h | h
  · have hl := term_average_pos hn (fun j ↦ max (m - y j) 0)
      (fun _ ↦ le_max_right _ _) ((sub_pos.mpr h).trans_le (le_max_left _ _))
    exact add_pos_of_pos_of_nonneg (sqrt_pos.mpr hl) (sqrt_nonneg _)
  · have hr := term_average_pos hn (fun j ↦ max (y j - m) 0)
      (fun _ ↦ le_max_right _ _) ((sub_pos.mpr h).trans_le (le_max_left _ _))
    exact add_pos_of_nonneg_of_pos (sqrt_nonneg _) (sqrt_pos.mpr hr)

private theorem supported_exponential {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    (u w : ℝ) (h : (Face.exponential m u w).valid) :
    (Face.exponential m u w).supported y ↔
      (u = 0 → ∀ i, m ≤ y i) ∧ (w = 0 → ∀ i, y i ≤ m) := by
  have hsum : 0 < u + w := h.2.2
  constructor
  · intro hs
    constructor
    · intro hu i
      by_contra! hi
      have hz := hs.2 i
      change 0 < (if y i = m then 1 else kernel u w (y i - m)) / (u + w) at hz
      simp only [ite_eq_right hi.ne, kernel, ite_eq_left (sub_neg.mpr hi),
        ite_eq_left hu, zero_div, lt_irrefl] at hz
    · intro hw i
      by_contra! hi
      have hz := hs.2 i
      change 0 < (if y i = m then 1 else kernel u w (y i - m)) / (u + w) at hz
      have hh := sub_pos.mpr hi
      simp only [ite_eq_right hi.ne', kernel, ite_eq_right hh.not_gt, ite_eq_left hh,
        ite_eq_left hw, zero_div, lt_irrefl] at hz
  · rintro ⟨hL, hR⟩
    refine ⟨h, fun i ↦ div_pos ?_ hsum⟩
    change 0 < (if y i = m then 1 else kernel u w (y i - m))
    rcases lt_trichotomy (y i) m with hi | hi | hi
    · have hu : u ≠ 0 := fun hu ↦ hi.not_ge (hL hu i)
      simp only [kernel, ite_eq_right hi.ne, ite_eq_left (sub_neg.mpr hi), ite_eq_right hu]
      exact exp_pos _
    · simp [hi]
    · have hw : w ≠ 0 := fun hw ↦ hi.not_ge (hR hw i)
      have hh := sub_pos.mpr hi
      simp only [kernel, ite_eq_right hi.ne', ite_eq_right hh.not_gt, ite_eq_left hh,
        ite_eq_right hw]
      exact exp_pos _

private theorem exponential_height_eq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {m u w : ℝ} (h : (Face.exponential m u w).supported y) :
    (Face.exponential m u w).height y =
      -log (u + w) - leftDeviation y m / u - rightDeviation y m / w := by
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hs : 0 < u + w := h.1.2.2
  obtain ⟨hL, hR⟩ := (supported_exponential y m u w h.1).mp h
  have ht (i : Fin n) : log ((Face.exponential m u w).trace 1 (y i)) =
      -log (u + w) - max (m - y i) 0 / u - max (y i - m) 0 / w := by
    change log ((if y i = m then 1 else kernel u w (y i - m)) / (u + w)) = _
    rcases lt_trichotomy (y i) m with hi | hi | hi
    · have hu : u ≠ 0 := fun hu ↦ hi.not_ge (hL hu i)
      rw [ite_eq_right hi.ne, kernel, ite_eq_left (sub_neg.mpr hi), ite_eq_right hu,
        log_div (exp_pos _).ne' hs.ne', log_exp, max_eq_left (sub_nonneg.mpr hi.le),
        max_eq_right (sub_nonpos.mpr hi.le), zero_div, sub_zero]
      ring
    · simp [hi, one_div, log_inv]
    · have hw : w ≠ 0 := fun hw ↦ hi.not_ge (hR hw i)
      have hh := sub_pos.mpr hi
      rw [ite_eq_right hi.ne', kernel, ite_eq_right hh.not_gt, ite_eq_left hh,
        ite_eq_right hw, log_div (exp_pos _).ne' hs.ne', log_exp,
        max_eq_right (sub_nonpos.mpr hi.le), max_eq_left hh.le, zero_div, sub_zero, neg_div]
      ring
  simp only [Face.height, ht, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, Finset.sum_div, sub_div, mul_div_cancel_left₀ _ hnR,
    leftDeviation, rightDeviation]
  simp only [div_eq_mul_inv, ← Finset.sum_mul]
  ring

private theorem rate_height_bound {L R u w : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R)
    (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w) (hS : 0 < sqrt L + sqrt R)
    (hLu : u = 0 → L = 0) (hRw : w = 0 → R = 0) :
    -log (u + w) - L / u - R / w ≤ -1 - 2 * log (sqrt L + sqrt R) := by
  have hsingle {d b : ℝ} (hd : 0 < d) (hb : 0 < b) :
      -log b - d / b ≤ -1 - 2 * log (sqrt d) := by
    have h := log_le_sub_one_of_pos (div_pos hd hb)
    rw [log_div hd.ne' hb.ne'] at h
    rw [log_sqrt hd.le]
    linarith only [h]
  rcases eq_or_lt_of_le hu with rfl | hu'
  · have hw' : 0 < w := by simpa only [zero_add] using hsum
    rw [hLu rfl, zero_add, zero_div, sub_zero, sqrt_zero, zero_add]
    apply hsingle _ hw'
    simpa only [hLu rfl, sqrt_zero, zero_add, sqrt_pos] using hS
  · rcases eq_or_lt_of_le hw with rfl | hw'
    · rw [hRw rfl, add_zero, zero_div, sub_zero, sqrt_zero, add_zero]
      apply hsingle _ hu'
      simpa only [hRw rfl, sqrt_zero, add_zero, sqrt_pos] using hS
    · have h := GB2CCurvatureChart.asymmetric_laplace_height_bound hL hR hS
        (inv_pos.mpr hu') (inv_pos.mpr hw')
      have he : u⁻¹ * w⁻¹ / (u⁻¹ + w⁻¹) = (u + w)⁻¹ := by
        field_simp [hu'.ne', hw'.ne', hsum.ne',
          (add_pos (inv_pos.mpr hu') (inv_pos.mpr hw')).ne']
        ring
      rw [he, log_inv] at h
      simpa only [div_eq_mul_inv, mul_comm L, mul_comm R] using h

private theorem optimum_at_cutoff {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (m : ℝ) :
    ∃ u w, (Face.exponential m u w).supported y ∧
      (Face.exponential m u w).height y = -1 - 2 * log (exponentialCost y m) := by
  let L := leftDeviation y m
  let R := rightDeviation y m
  let s := exponentialCost y m
  let u := sqrt L * s
  let w := sqrt R * s
  have hL : 0 ≤ L := by unfold L leftDeviation; positivity
  have hR : 0 ≤ R := by unfold R rightDeviation; positivity
  have hs := cost_pos hn y hne m
  have he : u + w = s ^ 2 := by
    unfold u w
    rw [← add_mul, pow_two]
    rfl
  have hvalid : (Face.exponential m u w).valid :=
    ⟨mul_nonneg (sqrt_nonneg _) hs.le, mul_nonneg (sqrt_nonneg _) hs.le,
      by rw [he]; exact sq_pos_of_pos hs⟩
  have hsup : (Face.exponential m u w).supported y := by
    apply (supported_exponential y m u w hvalid).mpr
    constructor
    · intro hu i
      by_contra! hi
      have hp := term_average_pos hn (fun j ↦ max (m - y j) 0)
        (fun _ ↦ le_max_right _ _) ((sub_pos.mpr hi).trans_le (le_max_left _ _))
      exact (mul_pos (sqrt_pos.mpr hp) hs).ne' hu
    · intro hw i
      by_contra! hi
      have hp := term_average_pos hn (fun j ↦ max (y j - m) 0)
        (fun _ ↦ le_max_right _ _) ((sub_pos.mpr hi).trans_le (le_max_left _ _))
      exact (mul_pos (sqrt_pos.mpr hp) hs).ne' hw
  have hd {x : ℝ} (hx : 0 ≤ x) : x / (sqrt x * s) = sqrt x / s := by
    rcases eq_or_lt_of_le hx with rfl | hx
    · simp
    · nth_rw 1 [← sq_sqrt hx.le]
      field_simp [(sqrt_pos.mpr hx).ne', hs.ne']
  refine ⟨u, w, hsup, ?_⟩
  rw [exponential_height_eq hn y hsup, he, log_pow]
  change - (2 * log s) - L / u - R / w = -1 - 2 * log s
  rw [show L / u = sqrt L / s from hd hL, show R / w = sqrt R / s from hd hR]
  have hsum : sqrt L / s + sqrt R / s = 1 := by
    rw [← add_div]
    exact div_self hs.ne'
  linarith only [hsum]

/-- The maximum over the two-sided and one-sided exponential faces is
attained at an observed log cutoff. Its optimized height uses the
square-root cost of the left and right mean deviations. -/
theorem exponential_face_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ i u w, (Face.exponential (y i) u w).supported y ∧
      (Face.exponential (y i) u w).height y = -1 - 2 * log (exponentialCost y (y i)) ∧
      ∀ m u' w', (Face.exponential m u' w').supported y →
        (Face.exponential m u' w').height y ≤ -1 - 2 * log (exponentialCost y (y i)) := by
  obtain ⟨i, hi⟩ := GT3FellerPareto.min_exponential_cost_at_observation hn
    (fun i ↦ exp (y i)) 0 (fun _ ↦ exp_pos _)
  simp only [sub_zero, log_exp] at hi
  obtain ⟨u, w, hs, hv⟩ := optimum_at_cutoff hn y hne (y i)
  refine ⟨i, u, w, hs, hv, fun m u' w' hs' ↦ ?_⟩
  rw [exponential_height_eq hn y hs']
  obtain ⟨hu, hw⟩ := (supported_exponential y m u' w' hs'.1).mp hs'
  have hL : 0 ≤ leftDeviation y m := by unfold leftDeviation; positivity
  have hR : 0 ≤ rightDeviation y m := by unfold rightDeviation; positivity
  have hLu (e : u' = 0) : leftDeviation y m = 0 := by
    simp [leftDeviation, max_eq_right (sub_nonpos.mpr (hu e _))]
  have hRw (e : w' = 0) : rightDeviation y m = 0 := by
    simp [rightDeviation, max_eq_right (sub_nonpos.mpr (hw e _))]
  have h := rate_height_bound hL hR hs'.1.1 hs'.1.2.1 hs'.1.2.2
    (cost_pos hn y hne m) hLu hRw
  have hlog := log_le_log (cost_pos hn y hne (y i))
    (show exponentialCost y (y i) ≤ exponentialCost y m from hi m)
  change _ ≤ -1 - 2 * log (exponentialCost y m) at h
  exact h.trans (by linarith only [hlog])

end
end UnivariateML.GB4FaceHeights
end
