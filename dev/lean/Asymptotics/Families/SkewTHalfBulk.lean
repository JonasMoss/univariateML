module

public import Asymptotics.Families.HalfStudentFiniteHeldDrift

set_option linter.style.header false

/-! # Local change of the surviving Student log likelihood

The mean-value location lies between the two joins. Its empirical score
converges along any sequences of consistent scale and inverse degrees of
freedom. An integrable envelope controls changes in the nuisance parameters
even when the true inverse degrees of freedom vanish.

## Deviations

The deterministic expansion takes two row laws as input. The probability
argument for those laws is separate. The scale and inverse degrees of
freedom are held fixed across the two joins in each likelihood comparison.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfBulk
open HalfStudentFiniteTruth (H H_pos Q)
open HalfStudentFiniteHeldDrift (locScore H_derivative)

variable {n : ℕ} {b t r u : ℝ} {N : ℕ → ℕ} {y : ∀ k, Fin (N k) → ℝ}

noncomputable def gain (y : Fin n → ℝ) (r u m l : ℝ) :=
  ∑ i, (log (H r u (y i-l)) - log (H r u (y i-m)))

noncomputable def env (b t x : ℝ) :=
  |locScore b t x| * (1 + x^2 / (b^2+t*x^2))

noncomputable def avg (y : Fin n → ℝ) (f : ℝ → ℝ) :=
  (n : ℝ)⁻¹ * ∑ i, f (y i)

structure Good (b t : ℝ) {N : ℕ → ℕ} (y : ∀ k, Fin (N k) → ℝ) : Prop where
  score : Tendsto (fun k ↦ avg (y k) (locScore b t)) atTop (𝓝 (H b t 0))
  envelope : Tendsto (fun k ↦ avg (y k) (env b t)) atTop (𝓝 (∫ x, env b t x ∂Q b t))

theorem Good.subseq (h : Good b t y) {v : ℕ → ℕ} (hv : Tendsto v atTop atTop) :
    Good b t (N := N ∘ v) (fun j ↦ y (v j)) :=
  ⟨h.score.comp hv, h.envelope.comp hv⟩

private theorem shift (hr : 0 < r) (hu : 0 ≤ u) (x l : ℝ) :
    |locScore r u (x-l) - locScore r u x| ≤ (1+u)*|l| * (2/r^2) := by
  let A := r^2 + u*(x-l)^2
  let B := r^2 + u*x^2
  have hA : 0 < A := by unfold A; positivity
  have hB : 0 < B := by unfold B; positivity
  have hAB : |r^2 - u*(x-l)*x| ≤ A + B := by
    unfold A B
    rw [abs_le]
    constructor <;> nlinarith [mul_nonneg hu (sq_nonneg ((x-l)-x)),
      mul_nonneg hu (sq_nonneg ((x-l)+x)), mul_nonneg hu (sq_nonneg (x-l)),
      mul_nonneg hu (sq_nonneg x), sq_nonneg r]
  have hsum : (A+B)/(A*B) ≤ 2/r^2 := by
    have ha : r^2 ≤ A := le_add_of_nonneg_right (by positivity)
    have hb : r^2 ≤ B := le_add_of_nonneg_right (by positivity)
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left ha hB.le, mul_le_mul_of_nonneg_left hb hA.le]
  have he : locScore r u (x-l) - locScore r u x =
      (1+u) * (-l) * ((r^2 - u*(x-l)*x)/(A*B)) := by
    change (1+u)*(x-l)/A - (1+u)*x/B = _
    field_simp
    unfold A B
    ring
  rw [he, abs_mul, abs_mul, abs_neg, abs_of_pos (by positivity : 0 < 1+u),
    abs_div, abs_of_pos (mul_pos hA hB)]
  exact mul_le_mul_of_nonneg_left ((div_le_div_of_nonneg_right hAB (by positivity)).trans hsum)
    (by positivity)

private noncomputable def err (b t r u : ℝ) :=
  4 * |u-t| + 2/b^2 * |b^2-r^2|

private theorem nuisance (hb : 0 < b) (ht : 0 ≤ t)
    (hr : b ^ 2 / 2 ≤ r ^ 2) (hu : t / 2 ≤ u) (x : ℝ) :
    |locScore r u x - locScore b t x| ≤ err b t r u * env b t x := by
  let A := b^2+t*x^2
  let B := r^2+u*x^2
  have hA : 0 < A := by unfold A; positivity
  have hAB : A ≤ 2*B := by
    unfold A B
    nlinarith only [hr, mul_le_mul_of_nonneg_right hu (sq_nonneg x)]
  have hB : 0 < B := by linarith
  have hba : b^2 ≤ A := le_add_of_nonneg_right (by positivity)
  have h1 : 0 < 1+t := by positivity
  have hrat : A/((1+t)*B) ≤ 2 := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith
  have hrat' : 1/B ≤ 2/b^2 := by
    rw [div_le_div_iff₀ hB (by positivity)]
    linarith
  have hrat'' : x^2/B ≤ 2*(x^2/A) := by
    rw [← mul_div_assoc, div_le_div_iff₀ hB hA]
    nlinarith only [mul_le_mul_of_nonneg_left hAB (sq_nonneg x)]
  have he : locScore r u x - locScore b t x = locScore b t x *
      ((u-t)*(A/((1+t)*B)) + (b^2-r^2)*(1/B) + (t-u)*(x^2/B)) := by
    change (1+u)*x/B - (1+t)*x/A = (1+t)*x/A * _
    field_simp
    unfold A B
    ring
  rw [he, abs_mul]
  have h : |(u-t)*(A/((1+t)*B)) + (b^2-r^2)*(1/B) + (t-u)*(x^2/B)| ≤
      err b t r u * (1 + x^2/A) := by
    refine (abs_add_le _ _).trans ((add_le_add (abs_add_le _ _) le_rfl).trans ?_)
    rw [abs_mul, abs_mul, abs_mul, abs_of_pos (by positivity : 0 < A/((1+t)*B)),
      abs_of_pos (by positivity : 0 < 1/B), abs_of_nonneg (by positivity : 0 ≤ x^2/B),
      abs_sub_comm t u]
    refine (add_le_add (add_le_add (mul_le_mul_of_nonneg_left hrat (abs_nonneg _))
      (mul_le_mul_of_nonneg_left hrat' (abs_nonneg _)))
      (mul_le_mul_of_nonneg_left hrat'' (abs_nonneg _))).trans ?_
    unfold err
    linarith only [abs_nonneg (u-t), show 0 ≤ |u-t| * (x^2/A) by positivity,
      show 0 ≤ 2/b^2 * |b^2-r^2| * (x^2/A) by positivity]
  refine (mul_le_mul_of_nonneg_left h (abs_nonneg _)).trans_eq ?_
  unfold env A
  ring

private theorem avg_bound (hb : 0 < b) (ht : 0 ≤ t) (hn : 0 < n) {y : Fin n → ℝ}
    (hr : 0 < r) (hu : 0 ≤ u) (hr' : b ^ 2 / 2 ≤ r ^ 2) (hu' : t / 2 ≤ u) (l : ℝ) :
    |avg y (fun x ↦ locScore r u (x-l)) - avg y (locScore b t)| ≤
      (1+u)*|l| * (2/r^2) + err b t r u * avg y (env b t) := by
  have hN : 0 < (n : ℝ) := by positivity
  unfold avg
  rw [← mul_sub, abs_mul, abs_of_pos (inv_pos.mpr hN), ← Finset.sum_sub_distrib]
  apply (mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (inv_pos.mpr hN).le).trans
  have h (i : Fin n) :
      |locScore r u (y i-l) - locScore b t (y i)| ≤
        (1+u)*|l| * (2/r^2) + err b t r u * env b t (y i) :=
    (abs_sub_le _ (locScore r u (y i)) _).trans
      (add_le_add (shift hr hu (y i) l) (nuisance hb ht hr' hu' _))
  refine (mul_le_mul_of_nonneg_left (Finset.sum_le_sum (fun i _ ↦ h i))
    (inv_pos.mpr hN).le).trans_eq ?_
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.mul_sum, mul_add, inv_mul_cancel_left₀ hN.ne']
  ring

variable {R U L M : ℕ → ℝ}

theorem moving_score (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hN : Tendsto N atTop atTop) (hy : Good b t y) (hr : Tendsto R atTop (𝓝 b))
    (hu : Tendsto U atTop (𝓝 t)) (hu' : ∀ᶠ k in atTop, U k ∈ Icc (0 : ℝ) 1)
    (hl : Tendsto L atTop (𝓝 0)) :
    Tendsto (fun k ↦ avg (y k) (fun x ↦ locScore (R k) (U k) (x-L k))) atTop
      (𝓝 (H b t 0)) := by
  have h1 := ((hu.const_add 1).mul hl.abs).mul
    (tendsto_const_nhds (x := (2:ℝ)) |>.div (hr.pow 2) (by positivity))
  have h2 := (((hu.sub_const t).abs.const_mul 4).add
    (((hr.pow 2).const_sub (b^2)).abs.const_mul (2/b^2))).mul hy.envelope
  have hh := h1.add h2
  simp only [abs_zero, mul_zero, zero_mul, sub_self, add_zero] at hh
  have htu : ∀ᶠ k in atTop, t/2 ≤ U k := by
    rcases ht.1.eq_or_lt with ht0 | ht0
    · exact hu'.mono fun k hk ↦ by simpa [← ht0] using hk.1
    exact hu.eventually (le_mem_nhds (by linarith))
  have hB := ((hN.eventually (eventually_gt_atTop 0)).and (hr.eventually (lt_mem_nhds hb))).and
    (((hr.pow 2).eventually (le_mem_nhds (show b^2/2 < b^2 by nlinarith))).and (hu'.and htu))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using hy.score.sub hh) (by simpa using hy.score.add hh) ?_ ?_
  · filter_upwards [hB] with k hk
    have h := (abs_le.mp (avg_bound hb ht.1 hk.1.1
      (y := y k) hk.1.2 hk.2.2.1.1 hk.2.1 hk.2.2.2 (L k))).1
    unfold err at h
    linarith only [h]
  · filter_upwards [hB] with k hk
    have h := (abs_le.mp (avg_bound hb ht.1 hk.1.1
      (y := y k) hk.1.2 hk.2.2.1.1 hk.2.1 hk.2.2.2 (L k))).2
    unfold err at h
    linarith only [h]

theorem log_deriv (hr : 0 < r) (hu : u ∈ Icc (0 : ℝ) 1) (x l : ℝ) :
    HasDerivAt (fun v ↦ log (H r u (x-v))) (locScore r u (x-l)) l := by
  rcases hu.1.eq_or_lt with hz | hp
  · subst u
    have he : (fun v ↦ log (H r 0 (x-v))) =
        (fun v ↦ log (2/r) + (-log (2*π)/2 - ((x-v)/r)^2/2)) := by
      funext v
      rw [HalfStudentFiniteTruth.H, HalfStudentNormalConfine.kernel_normal,
        log_mul (by positivity) (exp_pos _).ne', log_exp]
    rw [he]
    convert ((((((hasDerivAt_id' l).const_sub x).div_const r).pow 2).div_const 2).const_sub
      (-log (2*π)/2)).const_add (log (2/r)) using 1
    simp [locScore]
    ring
  · have h := ((H_derivative hr hp hu.2 (x-l)).log (H_pos hr u (x-l)).ne').comp l
      ((hasDerivAt_id' l).const_sub x)
    have he : -H r u (x-l)*locScore r u (x-l) / H r u (x-l) * -(1 : ℝ) =
        locScore r u (x-l) := by
      have hpos := H_pos hr u (x-l)
      field_simp
    rw [← he]
    exact h

private theorem gain_mvt (y : Fin n → ℝ) (r u m l : ℝ) :
    ∃ z ∈ uIcc m l, 0 < r → u ∈ Icc (0 : ℝ) 1 →
      gain y r u m l = (∑ i, locScore r u (y i-z)) * (l-m) := by
  by_cases h : 0 < r ∧ u ∈ Icc (0 : ℝ) 1
  · let F (v : ℝ) := ∑ i, log (H r u (y i-v))
    let G (v : ℝ) := ∑ i, locScore r u (y i-v)
    have hd (v : ℝ) : HasDerivAt F (G v) v :=
      HasDerivAt.fun_sum fun i _ ↦ log_deriv h.1 h.2 (y i) v
    have hc : Continuous F := continuous_iff_continuousAt.mpr fun v ↦ (hd v).continuousAt
    have he : gain y r u m l = F l - F m := Finset.sum_sub_distrib _ _
    rcases lt_trichotomy m l with hml | hml | hml
    · obtain ⟨z,hz,heq⟩ := exists_hasDerivAt_eq_slope F G hml hc.continuousOn fun x _ ↦ hd x
      refine ⟨z, Icc_subset_uIcc (Ioo_subset_Icc_self hz), fun _ _ ↦ ?_⟩
      exact he.trans ((eq_div_iff (sub_ne_zero.mpr hml.ne')).mp heq).symm
    · exact ⟨m, left_mem_uIcc, fun _ _ ↦ by simp [gain,hml]⟩
    · obtain ⟨z,hz,heq⟩ := exists_hasDerivAt_eq_slope F G hml hc.continuousOn fun x _ ↦ hd x
      refine ⟨z, by rw [uIcc_comm]; exact Icc_subset_uIcc (Ioo_subset_Icc_self hz), fun _ _ ↦ ?_⟩
      change gain y r u m l = G z * (l-m)
      linarith only [he,(eq_div_iff (sub_ne_zero.mpr hml.ne')).mp heq]
  exact ⟨m, left_mem_uIcc, fun hr hu ↦ False.elim (h ⟨hr,hu⟩)⟩

/-- The gain is the displacement in edge units times a factor converging
to one. The displacement itself need not remain bounded. -/
theorem expansion (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hN : Tendsto N atTop atTop) (hy : Good b t y) (hr : Tendsto R atTop (𝓝 b))
    (hu : Tendsto U atTop (𝓝 t)) (hu' : ∀ᶠ k in atTop, U k ∈ Icc (0 : ℝ) 1)
    (hm : Tendsto M atTop (𝓝 0)) (hl : Tendsto L atTop (𝓝 0)) :
    ∃ a : ℕ → ℝ, Tendsto a atTop (𝓝 1) ∧ ∀ᶠ k in atTop,
      gain (y k) (R k) (U k) (M k) (L k) = a k * (N k * H b t 0 * (L k - M k)) := by
  choose z hz he using fun k ↦ gain_mvt (y k) (R k) (U k) (M k) (L k)
  have hZ : Tendsto z atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (by simpa using hm.min hl) (by simpa using hm.max hl)
      (Eventually.of_forall fun k ↦ (hz k).1) (Eventually.of_forall fun k ↦ (hz k).2)
  have hH := H_pos hb t 0
  refine ⟨fun k ↦ avg (y k) (fun x ↦ locScore (R k) (U k) (x-z k)) / H b t 0, ?_, ?_⟩
  · simpa [div_self hH.ne'] using
      (moving_score hb ht hN hy hr hu hu' hZ).div_const (H b t 0)
  filter_upwards [hN.eventually (eventually_gt_atTop 0), hr.eventually (lt_mem_nhds hb), hu']
    with k hn hr' hu''
  rw [he k hr' hu'', avg]
  have hn' : (0 : ℝ) < N k := by positivity
  field_simp

end Asymptotics.SkewTHalfBulk
