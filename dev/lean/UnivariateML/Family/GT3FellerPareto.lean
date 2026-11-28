module

public import UnivariateML.Family.GB2CJoined
public import UnivariateML.Family.GB2CExponential
public import UnivariateML.Generic.GB2CCurvature
public import UnivariateML.Family.GBTFellerPareto

import Mathlib.Analysis.Convex.SpecificFunctions.Pow
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Feller–Pareto with a held threshold and a held beta shape

Subtracting the threshold gives the GB2 sample of positive excesses.
The chart uses log-excess densities. The original observation density
adds the common log-Jacobian `-log (x i - threshold)` at each observation.
For held shape1, reflection places the held shape on the rising side.

## Deviations

The held-shape criteria use stationary witnesses without counting
stationary components. With both shapes free, the failure result covers
constant divergence and the two-finite-rate path. The traces and
concentration in the failure statements
are expressed in the oriented log-excess coordinate.
-/

@[expose] public section

open Real Set Filter Topology
open UnivariateML.GB2CHeld

namespace UnivariateML.GT3FellerPareto

noncomputable section

/-- The held-threshold likelihood is the GB2 log-excess likelihood plus
the Jacobian of the original observation coordinate. -/
theorem likelihood_chart {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (v a p q : ℝ) :
    ShapeFacesFellerPareto.logLikelihood x threshold a (exp v) (p, q) +
        ∑ i, log (x i - threshold) =
      ∑ i, GBTGB2.logDensity v a p q (log (x i - threshold)) := by
  rw [GBTFellerPareto.logLik_positive_excess hx (exp_pos v) a (p, q)]
  simpa only [log_exp] using GBTGB2.logLik_log_chart
    (x := fun i ↦ x i - threshold) (fun i ↦ sub_pos.mpr (hx i)) (exp_pos v) a p q

/-- Held threshold and shape1, including the unbounded constant-excess branch. -/
theorem shape1_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {q : ℝ}
    (hq : 0 < q) :
    let y := fun i ↦ log (x i - threshold)
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y i ≤ y j) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y' q b t ≤ gammaFace y' q a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (y j - Gamma.avg y) ≤ F z ∧ gammaFace y' q a m ≤ F z)) :=
  GB2CHeld.shape1_criterion hn (fun i ↦ log (x i - threshold)) hq

/-- Positive limiting faces and constant concentration with threshold and shape1 held. -/
theorem shape1_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {q : ℝ} (hq : 0 < q) :
    GB2CJoined.HeldFailure (fun i ↦ -(log (x i - threshold))) q :=
  GB2CJoined.shape1_failure hn (fun i ↦ log (x i - threshold)) hq

/-- Held threshold and shape3, including the unbounded constant-excess branch. -/
theorem shape3_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {p : ℝ}
    (hp : 0 < p) :
    let y := fun i ↦ log (x i - threshold)
    let F := heldObjective y p
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y j ≤ y i) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (Gamma.avg y - y j) ≤ F z ∧ gammaFace y p a m ≤ F z)) :=
  GB2CHeld.shape3_criterion hn (fun i ↦ log (x i - threshold)) hp

/-- Positive limiting faces and constant concentration with threshold and shape3 held. -/
theorem shape3_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {p : ℝ} (hp : 0 < p) :
    GB2CJoined.HeldFailure (fun i ↦ log (x i - threshold)) p :=
  GB2CJoined.shape3_failure hn (fun i ↦ log (x i - threshold)) hp

private def deviation {n : ℕ} (y : Fin n → ℝ) (s m : ℝ) : ℝ :=
  (∑ i, max (s * (m - y i)) 0) / n

private theorem deviation_nonneg {n : ℕ} (y : Fin n → ℝ) (s m : ℝ) :
    0 ≤ deviation y s m :=
  div_nonneg (Finset.sum_nonneg fun _ _ ↦ le_max_right _ _) (Nat.cast_nonneg _)

private theorem deviation_affine {n : ℕ} (y : Fin n → ℝ)
    {l m r a b : ℝ} (hl : l ≤ m) (hr : m ≤ r) (hab : a + b = 1)
    (hm : m = a * l + b * r)
    (hgap : ∀ i, y i ≤ l ∨ r ≤ y i) {s : ℝ} (hs : s = 1 ∨ s = -1) :
    deviation y s m = a * deviation y s l + b * deviation y s r := by
  have he (i : Fin n) : m - y i = a * (l - y i) + b * (r - y i) := by
    linear_combination hm + y i * hab
  have hpoint (i : Fin n) :
      max (s * (m - y i)) 0 =
        a * max (s * (l - y i)) 0 + b * max (s * (r - y i)) 0 := by
    rcases hgap i with h | h <;> rcases hs with rfl | rfl
    · simp only [one_mul, max_eq_left (sub_nonneg.mpr h),
        max_eq_left (sub_nonneg.mpr (h.trans hl)),
        max_eq_left (sub_nonneg.mpr (h.trans (hl.trans hr)))]
      exact he i
    · simp only [neg_one_mul, neg_sub, max_eq_right (sub_nonpos.mpr h),
        max_eq_right (sub_nonpos.mpr (h.trans hl)),
        max_eq_right (sub_nonpos.mpr (h.trans (hl.trans hr))),
        mul_zero, add_zero]
    · simp only [one_mul, max_eq_right (sub_nonpos.mpr h),
        max_eq_right (sub_nonpos.mpr (hr.trans h)),
        max_eq_right (sub_nonpos.mpr (hl.trans (hr.trans h))),
        mul_zero, add_zero]
    · simp only [neg_one_mul, neg_sub, max_eq_left (sub_nonneg.mpr h),
        max_eq_left (sub_nonneg.mpr (hr.trans h)),
        max_eq_left (sub_nonneg.mpr (hl.trans (hr.trans h)))]
      linarith only [he i]
  simp only [deviation, hpoint, Finset.sum_add_distrib, ← Finset.mul_sum, add_div,
    mul_div_assoc]

private def cutoffCost {n : ℕ} (y : Fin n → ℝ) (m : ℝ) : ℝ :=
  sqrt (deviation y 1 m) + sqrt (deviation y (-1) m)

private theorem cost_above_sample {n : ℕ} (y : Fin n → ℝ) {a b : ℝ}
    (h : ∀ i, y i ≤ a) (hab : a ≤ b) : cutoffCost y a ≤ cutoffCost y b := by
  have hzero {m : ℝ} (hm : ∀ i, y i ≤ m) : deviation y (-1) m = 0 := by
    simp only [deviation, neg_one_mul, neg_sub,
      fun i ↦ max_eq_right (sub_nonpos.mpr (hm i)), Finset.sum_const_zero, zero_div]
  unfold cutoffCost
  rw [hzero h, hzero (fun i ↦ (h i).trans hab)]
  simp only [sqrt_zero, add_zero]
  apply sqrt_le_sqrt
  exact div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ by
    simp only [one_mul]
    exact max_le_max_right _ (sub_le_sub_right hab _)) (Nat.cast_nonneg _)

private theorem cost_below_sample {n : ℕ} (y : Fin n → ℝ) {a b : ℝ}
    (h : ∀ i, b ≤ y i) (hab : a ≤ b) : cutoffCost y b ≤ cutoffCost y a := by
  have hzero {m : ℝ} (hm : ∀ i, m ≤ y i) : deviation y 1 m = 0 := by
    simp only [deviation, one_mul, fun i ↦ max_eq_right (sub_nonpos.mpr (hm i)),
      Finset.sum_const_zero, zero_div]
  unfold cutoffCost
  rw [hzero h, hzero (fun i ↦ hab.trans (h i))]
  simp only [sqrt_zero, zero_add]
  apply sqrt_le_sqrt
  exact div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ by
    simp only [neg_one_mul, neg_sub]
    exact max_le_max_right _ (sub_le_sub_left hab _)) (Nat.cast_nonneg _)

private theorem cutoff_cost_knot {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (m : ℝ) :
    ∃ i, cutoffCost y (y i) ≤ cutoffCost y m := by
  classical
  by_cases hL : ∃ i, y i ≤ m
  · by_cases hR : ∃ i, m ≤ y i
    · let L := Finset.univ.filter fun i ↦ y i ≤ m
      let R := Finset.univ.filter fun i ↦ m ≤ y i
      have hL' : L.Nonempty := by simpa [L, Finset.Nonempty] using hL
      have hR' : R.Nonempty := by simpa [R, Finset.Nonempty] using hR
      obtain ⟨l, hl, hmax⟩ := Finset.exists_max_image L y hL'
      obtain ⟨r, hr, hmin⟩ := Finset.exists_min_image R y hR'
      have hl' : y l ≤ m := (Finset.mem_filter.mp hl).2
      have hr' : m ≤ y r := (Finset.mem_filter.mp hr).2
      have hgap (i : Fin n) : y i ≤ y l ∨ y r ≤ y i := by
        by_cases hi : y i ≤ m
        · exact Or.inl (hmax i (Finset.mem_filter.mpr ⟨Finset.mem_univ _, hi⟩))
        · exact Or.inr (hmin i (Finset.mem_filter.mpr ⟨Finset.mem_univ _, (le_of_not_ge hi)⟩))
      by_cases he : y l = m
      · exact ⟨l, by rw [he]⟩
      have hspan := (lt_of_le_of_ne hl' he).trans_le hr'
      let a := (y r - m) / (y r - y l)
      let b := (m - y l) / (y r - y l)
      have ha : 0 ≤ a := div_nonneg (sub_nonneg.mpr hr') (sub_nonneg.mpr hspan.le)
      have hb : 0 ≤ b := div_nonneg (sub_nonneg.mpr hl') (sub_nonneg.mpr hspan.le)
      have hab : a + b = 1 := by
        dsimp [a, b]
        rw [← add_div]
        field_simp [sub_ne_zero.mpr hspan.ne']
        ring
      have hm : m = a * y l + b * y r := by
        dsimp [a, b]
        field_simp [sub_ne_zero.mpr hspan.ne']
        ring
      have hconc {s : ℝ} (hs : s = 1 ∨ s = -1) :
          a * sqrt (deviation y s (y l)) + b * sqrt (deviation y s (y r)) ≤
            sqrt (deviation y s m) := by
        have h := strictConcaveOn_sqrt.concaveOn.2
          (show deviation y s (y l) ∈ Ici 0 from deviation_nonneg y s (y l))
          (show deviation y s (y r) ∈ Ici 0 from deviation_nonneg y s (y r)) ha hb hab
        simp only [smul_eq_mul] at h
        rwa [← deviation_affine y hl' hr' hab hm hgap hs] at h
      have h := add_le_add (hconc (Or.inl rfl)) (hconc (Or.inr rfl))
      have hbnd : a * cutoffCost y (y l) + b * cutoffCost y (y r) ≤ cutoffCost y m := by
        unfold cutoffCost
        linarith only [h]
      rcases le_total (cutoffCost y (y l)) (cutoffCost y (y r)) with hle | hle
      · refine ⟨l, ?_⟩
        have hb' := mul_le_mul_of_nonneg_left hle hb
        calc
          cutoffCost y (y l) = (a + b) * cutoffCost y (y l) := by rw [hab, one_mul]
          _ ≤ _ := by rw [add_mul]; linarith only [hbnd, hb']
      · refine ⟨r, ?_⟩
        have ha' := mul_le_mul_of_nonneg_left hle ha
        calc
          cutoffCost y (y r) = (a + b) * cutoffCost y (y r) := by rw [hab, one_mul]
          _ ≤ _ := by rw [add_mul]; linarith only [hbnd, ha']
    · obtain ⟨i, _, hi⟩ := Finset.exists_max_image Finset.univ y ⟨⟨0, hn⟩, Finset.mem_univ _⟩
      exact ⟨i, cost_above_sample y (fun j ↦ hi j (Finset.mem_univ _))
        (le_of_not_ge fun h ↦ hR ⟨i, h⟩)⟩
  · obtain ⟨i, _, hi⟩ := Finset.exists_min_image Finset.univ y ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    exact ⟨i, cost_below_sample y (fun j ↦ hi j (Finset.mem_univ _))
      (le_of_not_ge fun h ↦ hL ⟨i, h⟩)⟩

/-- The square-root cost controlling the optimized asymmetric-Laplace
height is minimized over all log cutoffs at an observed log excess. -/
theorem min_exponential_cost_at_observation {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (_hx : ∀ i, threshold < x i) :
    let y := fun i ↦ log (x i - threshold)
    let C := fun m ↦ sqrt ((∑ i, max (m - y i) 0) / n) +
      sqrt ((∑ i, max (y i - m) 0) / n)
    ∃ j, ∀ m, C (y j) ≤ C m := by
  classical
  intro y C
  have he (m : ℝ) : C m = cutoffCost y m := by
    simp only [C, cutoffCost, deviation, one_mul, neg_one_mul, neg_sub]
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ cutoffCost y (y i))
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  refine ⟨j, fun m ↦ ?_⟩
  rw [he, he]
  obtain ⟨i, hi⟩ := cutoff_cost_knot hn y m
  exact (hj i (Finset.mem_univ _)).trans hi

/-- With only threshold held, constants diverge at fixed beta shapes.
The two finite rate family has a realizing path at each log cutoff. -/
theorem min_constant_and_two_rates {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) :
    let L := ShapeFacesFellerPareto.logLikelihood x threshold
    let y := fun i ↦ log (x i - threshold)
    ((∀ i j, x i = x j) → ∀ i p q,
      Tendsto (fun a : ℝ ↦ L a (x i - threshold) (p, q)) atTop atTop) ∧
    (∀ A > 0, ∀ D > 0, ∀ μ : ℝ,
      Tendsto (fun a : ℝ ↦ L a (exp μ) (A / a, D / a)) atTop
        (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (μ - y i) 0 -
          D * max (y i - μ) 0 - y i)))) := by
  intro L y
  constructor
  · intro hc i p q
    have he : (fun _ : Fin n ↦ x i) = x := funext fun j ↦ hc i j
    exact (GBTFellerPareto.constant_excess_concentration hn (hx i) (p, q)).congr
      (fun a ↦ congrArg (fun z ↦ ShapeFacesFellerPareto.logLikelihood z threshold a
        (x i - threshold) (p, q)) he)
  · intro A hA D hD μ
    have ht := (GB2CExponential.two_finite_rates_path y (μ := μ) hA hD).sub_const (∑ i, y i)
    rw [Finset.sum_sub_distrib]
    apply ht.congr
    intro a
    rw [← likelihood_chart hx μ a (A / a) (D / a), add_sub_cancel_right]

private def mode (v a p q : ℝ) : ℝ :=
  v + log (p / q) / a

private def modalLoss (v a p q d : ℝ) : ℝ :=
  let m := mode v a p q
  GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + d)

private theorem modal_loss_convex (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    ConvexOn ℝ univ (modalLoss v a p q) ∧ modalLoss v a p q 0 = 0 ∧
      ∀ d, 0 ≤ modalLoss v a p q d := by
  let A := a * p
  let D := a * q
  have hA : 0 < A := mul_pos ha hp
  have hD : 0 < D := mul_pos ha hq
  let U := modalLoss v a p q
  have hd (d : ℝ) :
      HasDerivAt U (A * D * (exp (a * d) - 1) / (D + A * exp (a * d))) d :=
    GB2CModal.modal_potential_deriv v ha hp hq d
  have he (d : ℝ) :
      deriv U d = D - D * (A + D) / (D + A * exp (a * d)) := by
    rw [(hd d).deriv]
    field_simp [(add_pos hD (mul_pos hA (exp_pos _))).ne']
    ring
  have hmono : Monotone (deriv U) := by
    intro x y hxy
    rw [he, he]
    exact sub_le_sub_left (div_le_div_of_nonneg_left (mul_nonneg hD.le (add_pos hA hD).le)
      (add_pos hD (mul_pos hA (exp_pos _))) (by
        gcongr)) _
  have hc := hmono.convexOn_univ_of_deriv fun d ↦ (hd d).differentiableAt
  have h0 : U 0 = 0 := by simp only [U, modalLoss, add_zero, sub_self]
  refine ⟨hc, h0, fun d ↦ ?_⟩
  have hd0 : HasDerivAt U 0 0 := by
    simpa only [mul_zero, exp_zero, sub_self, zero_div] using hd 0
  rcases lt_trichotomy d 0 with ht | rfl | ht
  · have hz := hc.slope_le_of_hasDerivAt (mem_univ d) (mem_univ 0) ht hd0
    rw [slope_def_field, h0, zero_sub, zero_sub] at hz
    exact by linarith only [(div_le_iff₀ (neg_pos.mpr ht)).mp hz]
  · change 0 ≤ U 0
    rw [h0]
  · have hz := hc.le_slope_of_hasDerivAt (mem_univ 0) (mem_univ d) ht hd0
    rw [slope_def_field, h0, sub_zero, sub_zero] at hz
    simpa only [zero_mul] using (le_div_iff₀ ht).mp hz

private theorem density_reflect (v a p q y : ℝ) :
    GBTGB2.logDensity (-v) a q p (-y) = GBTGB2.logDensity v a p q y := by
  have hb : Beta.logBeta (q, p) = Beta.logBeta (p, q) := by
    simp [Beta.logBeta, Beta.normalizer, mul_comm, add_comm]
  unfold GBTGB2.logDensity
  rw [show a * (-y - -v) = -(a * (y - v)) by ring, sigmoid_neg, hb]
  ring_nf

private theorem mode_reflect (v a : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    mode (-v) a q p = -(mode v a p q) := by
  unfold mode
  rw [log_div hp.ne' hq.ne', log_div hq.ne' hp.ne']
  ring

private theorem modal_loss_reflect (v a d : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    modalLoss (-v) a q p d = modalLoss v a p q (-d) := by
  simp only [modalLoss, mode_reflect v a hp hq, density_reflect]
  rw [show -(mode v a p q) + d = -(mode v a p q + -d) by ring, density_reflect]

private theorem modal_loss_positive_distance {a p q v : ℕ → ℝ} {d u : ℝ}
    (hd : 0 < d) (ha : Tendsto a atTop atTop)
    (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) atTop (𝓝 u))
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop) :
    Tendsto (fun j ↦ modalLoss (v j) (a j) (p j) (q j) d) atTop atTop := by
  let A (j : ℕ) := a j * p j
  let D (j : ℕ) := a j * q j
  let S (j : ℕ) (d : ℝ) := A j * D j * (exp (a j * d) - 1) / (D j + A j * exp (a j * d))
  have hap := ha.eventually (eventually_gt_atTop (0 : ℝ))
  have hAp : ∀ᶠ j in atTop, 0 < A j := hap.mono fun j hj ↦ mul_pos hj (hp j)
  have hDp : ∀ᶠ j in atTop, 0 < D j := hap.mono fun j hj ↦ mul_pos hj (hq j)
  have hinv := GB2CCurvature.inverse_slope_large_power (half_pos hd) ha hAp hDp
    hA (tendsto_inv_atTop_zero.comp hD)
  have hinv' : Tendsto (fun j ↦ (S j (d / 2))⁻¹) atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨hinv, ?_⟩
    filter_upwards [hap, hAp, hDp] with j hj hjA hjD
    exact inv_pos.mpr (div_pos (mul_pos (mul_pos hjA hjD)
      (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hj (half_pos hd)))))
      (add_pos hjD (mul_pos hjA (exp_pos _))))
  have hs := (tendsto_inv_nhdsGT_zero.comp hinv').congr (fun j ↦ inv_inv (S j (d / 2)))
  exact GB2CCurvature.potential_infinite_rate hd
    (hap.mono fun j hj ↦ modal_loss_convex (v j) hj (hp j) (hq j))
    (fun t _ ↦ hap.mono fun j hj ↦ GB2CModal.modal_potential_deriv (v j) hj (hp j) (hq j) t) hs

private theorem modal_loss_attenuation (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) {t : ℝ} (ht : 0 ≤ t) (ht₁ : t ≤ 1) (z : ℝ) :
    modalLoss v a p q (t * z) ≤ modalLoss v a p q z := by
  have h := modal_loss_convex v ha hp hq
  have he := h.1.2 (mem_univ z) (mem_univ (0 : ℝ)) ht (sub_nonneg.mpr ht₁)
    (by ring : t + (1 - t) = 1)
  simp only [smul_eq_mul, mul_zero, add_zero, h.2.1] at he
  exact he.trans (mul_le_of_le_one_left (h.2.2 z) ht₁)

private theorem modal_losses_bounded {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (C : ℝ) :
    ∃ H, ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      C ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      ∀ i, modalLoss v a p q (y i - mode v a p q) ≤ H := by
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨B, _, hB⟩ := GBTGB2.log_sample_superlevel hn y hne C
  let H := (n : ℝ) * (log B - C)
  refine ⟨H, fun v a p q ha hp hq hlev i ↦ ?_⟩
  let m := mode v a p q
  let f := GBTGB2.logDensity v a p q
  let U := modalLoss v a p q
  have hb := hB v ha hp hq hlev
  have hlogB : f m ≤ log B := by
    have h := log_le_log (exp_pos (f m)) hb.2.1
    simpa only [log_exp] using h
  have hconv := modal_loss_convex v ha hp hq
  have hsum : (∑ l, U (y l - m)) ≤ H := by
    have he (l : Fin n) : U (y l - m) = f m - f (y l) := by
      change f m - f (m + (y l - m)) = _
      rw [show m + (y l - m) = y l by ring]
    simp only [he, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, H]
    have h := (le_div_iff₀ hnR).mp hlev
    nlinarith only [mul_le_mul_of_nonneg_left hlogB hnR.le, h]
  exact (Finset.single_le_sum (f := fun l ↦ U (y l - m))
    (fun l _ ↦ hconv.2.2 _) (Finset.mem_univ i)).trans hsum

private theorem nonconstant_log_excess {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j) :
    ∃ i j, log (x i - threshold) ≠ log (x j - threshold) := by
  obtain ⟨i, j, hij⟩ := hne
  exact ⟨i, j, fun h ↦ hij (sub_left_injective (log_injOn_pos (sub_pos.mpr (hx i))
    (sub_pos.mpr (hx j)) h))⟩

private theorem log_excess_superlevel {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (v a p q c : ℝ)
    (hc : c ≤ ShapeFacesFellerPareto.logLikelihood x threshold a (exp v) (p, q) / n) :
    c + (∑ i, log (x i - threshold)) / n ≤
      (∑ i, GBTGB2.logDensity v a p q (log (x i - threshold))) / n := by
  rw [← likelihood_chart hx v a p q, add_div]
  exact add_le_add_left hc _

/-- On a nonconstant fixed-threshold superlevel, a diverging power
cannot send both log-tail rates to infinity. -/
theorem min_no_two_infinite_rates {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j)
    (c : ℝ) {a p q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hA : Tendsto (fun j ↦ a j * p j) atTop atTop)
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop) :
    ¬ ∀ j, c ≤ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j) / n := by
  intro hlevel
  let y : Fin n → ℝ := fun i ↦ log (x i - threshold)
  let C := c + (∑ i, y i) / n
  have hlog : ∃ i j, y i ≠ y j := nonconstant_log_excess hx hne
  obtain ⟨H, hBound⟩ := modal_losses_bounded hn y hlog C
  obtain ⟨i, k, hik⟩ := hlog
  let Δ := |y i - y k| / 2
  have hΔ : 0 < Δ := half_pos (abs_pos.mpr (sub_ne_zero.mpr hik))
  let U (j : ℕ) := modalLoss (v j) (a j) (p j) (q j)
  have hplus : Tendsto (fun j ↦ U j Δ) atTop atTop :=
    modal_loss_positive_distance (v := v) hΔ ha hp hq (tendsto_inv_atTop_zero.comp hA) hD
  have hminus : Tendsto (fun j ↦ U j (-Δ)) atTop atTop :=
    (modal_loss_positive_distance (v := fun j ↦ -v j) hΔ ha hq hp
      (tendsto_inv_atTop_zero.comp hD) hA).congr
        (fun j ↦ modal_loss_reflect (v j) (a j) Δ (hp j) (hq j))
  obtain ⟨j, hj, hplus, hminus⟩ := ((ha.eventually (eventually_gt_atTop (0 : ℝ))).and
    ((hplus.eventually (eventually_gt_atTop H)).and
      (hminus.eventually (eventually_gt_atTop H)))).exists
  let m := mode (v j) (a j) (p j) (q j)
  have hU (l : Fin n) : U j (y l - m) ≤ H := hBound (v j) hj (hp j) (hq j)
    (log_excess_superlevel hx (v j) (a j) (p j) (q j) c (hlevel j)) l
  have hsumΔ : 2 * Δ ≤ |y i - m| + |y k - m| := by
    dsimp only [Δ]
    rw [show 2 * (|y i - y k| / 2) = |y i - y k| by ring, abs_sub_comm (y k) m]
    exact abs_sub_le _ _ _
  have hex : ∃ l, Δ ≤ |y l - m| := by
    by_cases h : Δ ≤ |y i - m|
    · exact ⟨i, h⟩
    · exact ⟨k, by linarith only [hsumΔ, lt_of_not_ge h]⟩
  obtain ⟨l, hl⟩ := hex
  let z := y l - m
  have hz : 0 < |z| := hΔ.trans_le hl
  let t := Δ / |z|
  have ht : 0 ≤ t := (div_pos hΔ hz).le
  have ht₁ : t ≤ 1 := (div_le_one₀ hz).mpr hl
  have hsmall : U j (t * z) ≤ U j z :=
    modal_loss_attenuation (v j) hj (hp j) (hq j) ht ht₁ z
  have hbound : U j (t * z) ≤ H := hsmall.trans (hU l)
  rcases le_or_gt 0 z with hz' | hz'
  · have hsign : t * z = Δ := by
      dsimp only [t]
      rw [abs_of_nonneg hz', div_mul_cancel₀]
      simpa only [abs_of_nonneg hz'] using hz.ne'
    rw [hsign] at hbound
    exact hplus.not_ge hbound
  · have hsign : t * z = -Δ := by
      dsimp only [t]
      rw [abs_of_neg hz', div_neg, neg_mul, div_mul_cancel₀ _ hz'.ne]
    rw [hsign] at hbound
    exact hminus.not_ge hbound

private theorem right_infinite_support {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (C : ℝ) {a p q v : ℕ → ℝ} {u m : ℝ}
    (ha : Tendsto a atTop atTop) (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) atTop (𝓝 u))
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop)
    (hm : Tendsto (fun j ↦ mode (v j) (a j) (p j) (q j)) atTop (𝓝 m))
    (hL : ∀ j, C ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)) / n) :
    ∀ i, y i ≤ m := by
  intro i
  by_contra! hi
  let d := (y i - m) / 2
  have hd : 0 < d := half_pos (sub_pos.mpr hi)
  have hδ : d < y i - m := half_lt_self (sub_pos.mpr hi)
  obtain ⟨H, hH⟩ := modal_losses_bounded hn y hne C
  have hU := modal_loss_positive_distance (v := v) hd ha hp hq hA hD
  obtain ⟨j, haj, hdz, hjU⟩ := ((ha.eventually (eventually_gt_atTop (0 : ℝ))).and
    (((hm.const_sub (y i)).eventually (Ioi_mem_nhds hδ)).and
      (hU.eventually (eventually_gt_atTop H)))).exists
  let z := y i - mode (v j) (a j) (p j) (q j)
  have hz : 0 < z := hd.trans hdz
  have ht : 0 ≤ d / z := (div_pos hd hz).le
  have ht₁ : d / z ≤ 1 := (div_le_one₀ hz).mpr hdz.le
  have hv := modal_loss_attenuation (v j) haj (hp j) (hq j) ht ht₁ z
  rw [div_mul_cancel₀ _ hz.ne'] at hv
  exact hjU.not_ge (hv.trans (hH (v j) haj (hp j) (hq j) (hL j) i))

/-- With one finite and one infinite log-tail rate, every observation
must be on the surviving side of the limiting cutoff. All repeated
cutoff contacts are permitted in this support condition. -/
theorem min_one_infinite_support {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j)
    (c : ℝ) {a p q v : ℕ → ℝ} {m : ℝ} (ha : Tendsto a atTop atTop)
    (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hm : Tendsto (fun j ↦ v j + log (p j / q j) / a j) atTop (𝓝 m))
    (hL : ∀ j, c ≤ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j) / n) :
    ((∃ A > 0, Tendsto (fun j ↦ a j * p j) atTop (𝓝 A)) →
        Tendsto (fun j ↦ a j * q j) atTop atTop → ∀ i, log (x i - threshold) ≤ m) ∧
    ((∃ D > 0, Tendsto (fun j ↦ a j * q j) atTop (𝓝 D)) →
        Tendsto (fun j ↦ a j * p j) atTop atTop → ∀ i, m ≤ log (x i - threshold)) := by
  let y := fun i ↦ log (x i - threshold)
  let C := c + (∑ i, y i) / n
  have hlog : ∃ i j, y i ≠ y j := nonconstant_log_excess hx hne
  have hlev (j : ℕ) : C ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)) / n :=
    log_excess_superlevel hx (v j) (a j) (p j) (q j) c (hL j)
  constructor
  · rintro ⟨A, hA, hlim⟩ hD
    exact right_infinite_support hn y hlog C ha hp hq (hlim.inv₀ hA.ne') hD hm hlev
  · rintro ⟨D, hD, hlim⟩ hA i
    have hne' : ∃ i j, -y i ≠ -y j := by
      obtain ⟨i, j, hij⟩ := hlog
      exact ⟨i, j, fun h ↦ hij (neg_inj.mp h)⟩
    have hm' : Tendsto (fun j ↦ mode (-v j) (a j) (q j) (p j)) atTop (𝓝 (-m)) :=
      hm.neg.congr (fun j ↦ (mode_reflect (v j) (a j) (hp j) (hq j)).symm)
    have hlev' (j : ℕ) : C ≤ (∑ i, GBTGB2.logDensity (-v j) (a j) (q j) (p j) (-y i)) / n := by
      simp only [density_reflect]
      exact hlev j
    exact neg_le_neg_iff.mp (right_infinite_support hn (fun i ↦ -y i) hne' C
      ha hq hp (hlim.inv₀ hD.ne') hA hm' hlev' i)

/-- At diverging power, two positive finite tail rates give the
two-sided exponential trace on logs. Mode convergence suffices and
all sample contacts carry the full limiting height. -/
theorem min_two_finite_rates_trace {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) {a p q v : ℕ → ℝ} {A D m : ℝ}
    (hA : 0 < A) (hD : 0 < D) (ha : Tendsto a atTop atTop)
    (hp : Tendsto (fun j ↦ a j * p j) atTop (𝓝 A))
    (hq : Tendsto (fun j ↦ a j * q j) atTop (𝓝 D))
    (hm : Tendsto (fun j ↦ v j + log (p j / q j) / a j) atTop (𝓝 m)) :
    let y := fun i ↦ log (x i - threshold)
    Tendsto (fun j ↦ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j)) atTop
      (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (m - y i) 0 -
        D * max (y i - m) 0 - y i))) := by
  intro y
  have hratio : Tendsto (fun j ↦ p j / q j) atTop (𝓝 (A / D)) := by
    apply (hp.div hq hD.ne').congr'
    filter_upwards [ha.eventually (eventually_gt_atTop (0 : ℝ))] with j hj
    exact mul_div_mul_left _ _ hj.ne'
  have hshift : Tendsto (fun j ↦ log (p j / q j) / a j) atTop (𝓝 0) :=
    (hratio.log (div_pos hA hD).ne').div_atTop ha
  have hv : Tendsto v atTop (𝓝 m) := by
    have h := hm.sub hshift
    rw [sub_zero] at h
    exact h.congr (fun _ ↦ add_sub_cancel_right _ _)
  have h := tendsto_finsetSum Finset.univ (fun i _ ↦
    (GB2CExponential.two_finite_rates (y := y i) hA hD ha hp hq hv).sub_const (y i))
  apply h.congr
  intro j
  rw [Finset.sum_sub_distrib, ← likelihood_chart hx (v j) (a j) (p j) (q j),
    add_sub_cancel_right]

end
end UnivariateML.GT3FellerPareto
end
