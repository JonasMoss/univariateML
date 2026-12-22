module

public import UnivariateML.Family.Fatigue

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-!
# Rational shape comparisons for the joint Birnbaum–Saunders maximum

A shape cut defines a quadratic in the unknown scale. Evaluate the scale
score at both roots and multiply the results to cancel the square root.
Positive multiples preserve all three comparisons, including exact ties.

## Deviations

The threshold is fixed. The rational test assumes exact positive nonconstant
excesses and a nonnegative cut. It does not implement binary64 cell search.
-/

@[expose] public section

open Set Real

namespace UnivariateML.Fatigue

variable {n : ℕ}

private theorem sum_pos (hn : 0 < n) {f : Fin n → ℝ} (h : ∀ i, 0 < f i) :
    0 < ∑ i, f i :=
  Finset.sum_pos (fun i _ ↦ h i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩

private theorem means_pos (hn : 0 < n) {t : Fin n → ℝ} (ht : ∀ i, 0 < t i) :
    0 < A t ∧ 0 < H t := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  exact ⟨div_pos (sum_pos hn ht) hn',
    inv_pos.mpr (div_pos (sum_pos hn (fun i ↦ inv_pos.mpr (add_pos_of_pos_of_nonneg (ht i)
      le_rfl))) hn')⟩

variable {t : Fin n → ℝ} {b a : ℝ}

/-- The scale score at any positive trial scale is a positive multiple of
the difference between the maximizing scale and the trial scale. -/
theorem joint_score_sign (hn : 0 < n) (ht : ∀ i, 0 < t i)
    (hne : ∃ i j, t i ≠ t j) (hp : (b, a) ∈ domain)
    (hmax : IsMaxOn (fun q ↦ logLik t q.2 q.1) domain (b, a)) :
    a = shape t b ∧ ∀ r > 0, ∃ k > (0 : ℝ), F t r = k * (b - r) := by
  have hb : 0 < b := hp.1
  have hs := fun (s : ℝ) (hs : 0 < s) ↦ heldScale_unique t (shapeSq_pos hn ht hne hs)
  have ha : a = shape t b := by
    by_contra h
    have hm := hmax (show (b, shape t b) ∈ domain from ⟨hb, (hs b hb).1⟩)
    exact ((hs b hb).2.2 a hp.2 h).not_ge hm
  subst a
  have hm : IsMaxOn (profile t) (Ioi 0) b := by
    intro s hs'
    have he := hmax (show (s, shape t s) ∈ domain from ⟨hs', (hs s hs').1⟩)
    exact he
  have hz := (hm.isLocalMax (Ioi_mem_nhds hb)).hasDerivAt_eq_zero
    (hasDerivAt_profile hn ht hne hb)
  have hf := (mul_eq_zero.mp hz).resolve_left (scale_score_factor_pos hn ht hne hb).ne'
  obtain ⟨s, _, _, hl, hr⟩ := scale_root_signs hn ht hne
  have he : b = s := by
    rcases lt_trichotomy b s with h | h | h
    · exact (hl b ⟨hb, h⟩).ne' hf |>.elim
    · exact h
    · exact (hr b h).ne hf |>.elim
  subst s
  refine ⟨rfl, fun r h ↦ ?_⟩
  rcases lt_trichotomy r b with h' | rfl | h'
  · exact ⟨_, div_pos (hl r ⟨h, h'⟩) (sub_pos.mpr h'),
      (div_mul_cancel₀ _ (sub_ne_zero.mpr h'.ne')).symm⟩
  · exact ⟨1, one_pos, by simp [hf]⟩
  · exact ⟨_, div_pos_of_neg_of_neg (hr r h') (sub_neg.mpr h'),
      (div_mul_cancel₀ _ (sub_ne_zero.mpr h'.ne)).symm⟩

private theorem conjugate_sum (ht : ∀ i, 0 < t i) {m w : ℝ} (hr : 0 < m + w)
    (hl : 0 < m - w) (hw : w ^ 2 = m ^ 2 - A t * H t) :
    (∑ i, (t i + (m + w))⁻¹) =
      (∑ i, (t i + m) / (t i ^ 2 + 2 * m * t i + A t * H t)) -
      w * ∑ i, 1 / (t i ^ 2 + 2 * m * t i + A t * H t) := by
  rw [Finset.mul_sum, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hd : t i ^ 2 + 2 * m * t i + A t * H t =
      (t i + (m + w)) * (t i + (m - w)) := by linear_combination hw
  rw [hd]
  have hp := add_pos (ht i) hr
  have hq := add_pos (ht i) hl
  field_simp
  ring

private theorem conjugate_score (hn : 0 < n) (ht : ∀ i, 0 < t i)
    (hs : ∀ r > 0, ∃ k > (0 : ℝ), F t r = k * (b - r))
    {c m w D P V : ℝ} (hm : m = H t * (2 + c ^ 2) / 2) (hD : D = m ^ 2 - A t * H t)
    (hP : P = ∑ i, (t i + m) / (t i ^ 2 + 2 * m * t i + A t * H t))
    (hV : V = ∑ i, 1 / (t i ^ 2 + 2 * m * t i + A t * H t))
    (hr : 0 < m + w) (hl : 0 < m - w) (hw : w ^ 2 = D) :
    ∃ k > (0 : ℝ), H t*c^2*(m*P-D*V) + n*(H t-m) + w*(H t*c^2*(P-m*V)-n) =
      k * (b - (m + w)) := by
  let S := ∑ i, (t i + (m + w))⁻¹
  have hS : 0 < S := sum_pos hn fun i ↦ inv_pos.mpr (add_pos (ht i) hr)
  have hSV : S = P - w * V := by
    rw [hP, hV]
    exact conjugate_sum ht hr hl (hw.trans hD)
  have hxi : xi t (m+w) * S = n := by
    change (S / (n : ℝ))⁻¹ * S = _
    rw [inv_div, div_mul_cancel₀ _ hS.ne']
  have hq : (m+w-H t)^2 + H t*(A t-H t) = H t*c^2*(m+w) := by
    linear_combination hw + hD + 2*(m+w)*hm
  obtain ⟨k, hk, he⟩ := hs (m+w) hr
  refine ⟨k*S, mul_pos hk hS, ?_⟩
  rw [mul_right_comm k, ← he, F, hq, sub_mul, mul_assoc (m+w-H t), hxi, hSV]
  linear_combination H t*c^2*V*hw

/-- A rational test value for a shape cut. The discriminant branch avoids
taking a square root, even for a double root. -/
def shapeCut {K : Type} [Field K] [LinearOrder K] (x : Fin n → K) (c : K) : K :=
  let A := (∑ i, x i) / n
  let H := ((∑ i, (x i)⁻¹) / n)⁻¹
  let m := H * (2 + c^2) / 2
  let D := m^2 - A*H
  if D < 0 then 1 else
    let P := ∑ i, (x i + m) / (x i ^ 2 + 2*m*x i + A*H)
    let V := ∑ i, 1 / (x i ^ 2 + 2*m*x i + A*H)
    let u := H*c^2*(m*P-D*V) + n*(H-m)
    let v := H*c^2*(P-m*V)-n
    u^2 - D*v^2

theorem joint_shape_cut (hn : 0 < n) (ht : ∀ i, 0 < t i)
    (hne : ∃ i j, t i ≠ t j) (hp : (b, a) ∈ domain)
    (hmax : IsMaxOn (fun q ↦ logLik t q.2 q.1) domain (b, a)) {c : ℝ} (hc : 0 ≤ c) :
    ∃ k > (0 : ℝ), shapeCut t c = k * (a - c) := by
  obtain ⟨ha, hs⟩ := joint_score_sign hn ht hne hp hmax
  obtain ⟨hA, hH⟩ := means_pos hn ht
  have hb : 0 < b := hp.1
  have ha' : 0 < a := hp.2
  have ha2 : a^2 = A t / b + b / H t - 2 := by
    rw [ha]
    exact (heldScale_unique t (shapeSq_pos hn ht hne hb)).2.1
  let m := H t * (2 + c^2) / 2
  let D := m^2 - A t * H t
  let P := ∑ i, (t i + m) / (t i ^ 2 + 2*m*t i + A t * H t)
  let V := ∑ i, 1 / (t i ^ 2 + 2*m*t i + A t * H t)
  let u := H t*c^2*(m*P-D*V) + n*(H t-m)
  let v := H t*c^2*(P-m*V)-n
  have hq : (b-m)^2 - D = (b * H t * (a+c)) * (a-c) := by
    rw [mul_assoc (b * H t), ← sq_sub_sq, ha2]
    dsimp [D, m]
    field_simp
    ring
  have hk : 0 < b * H t * (a+c) := by positivity
  unfold shapeCut
  simp only [show (∑ i, t i) / (n : ℝ) = A t from rfl,
    show ((∑ i, (t i)⁻¹) / (n : ℝ))⁻¹ = H t by simp [H, reciprocalMean, avg]]
  change ∃ k > (0 : ℝ), (if D < 0 then 1 else u^2 - D*v^2) = k * (a-c)
  split
  next hd =>
    have hpos : 0 < a-c := pos_of_mul_pos_right
      (hq ▸ sub_pos.mpr (hd.trans_le (sq_nonneg (b-m)))) hk.le
    exact ⟨_, inv_pos.mpr hpos, (inv_mul_cancel₀ hpos.ne').symm⟩
  next hd =>
    have hm : 0 < m := by unfold m; positivity
    have hw := Real.sq_sqrt (le_of_not_gt hd)
    have hr := add_pos_of_pos_of_nonneg hm (Real.sqrt_nonneg D)
    have hl : 0 < m - √D := sub_pos.mpr ((Real.sqrt_lt' hm).mpr
      (sub_lt_self _ (mul_pos hA hH)))
    have score := fun {w : ℝ} ↦ conjugate_score hn ht hs (c := c) (m := m) (D := D) (w := w)
      (P := P) (V := V) rfl rfl rfl rfl
    obtain ⟨k, hkp, hk'⟩ := score hr hl hw
    obtain ⟨l, hlp, hl'⟩ := score (w := -√D) (by simpa [sub_eq_add_neg] using hl)
      (by simpa using hr) (by rwa [neg_sq])
    refine ⟨k*l*(b * H t * (a+c)), by positivity, ?_⟩
    calc
      _ = (u+√D*v) * (u+(-√D)*v) := by linear_combination v^2 * hw
      _ = k*l*((b-m)^2 - D) := by
        unfold u v
        rw [hk', hl']
        linear_combination -(k*l)*hw
      _ = _ := by rw [hq, mul_assoc (k*l)]

/-- Casting the rational test preserves its value. -/
theorem shapeCut_cast (x : Fin n → ℚ) (c : ℚ) :
    ((shapeCut x c : ℚ) : ℝ) = shapeCut (fun i ↦ (x i : ℝ)) (c : ℝ) := by
  unfold shapeCut
  simp only [apply_ite Rat.cast, Rat.cast_sum, Rat.cast_div, Rat.cast_natCast, Rat.cast_inv,
    Rat.cast_pow, Rat.cast_ofNat, Rat.cast_add, Rat.cast_sub, Rat.cast_mul, Rat.cast_one]
  split_ifs with h h' h'
  · rfl
  · exact (h' (by exact_mod_cast h)).elim
  · exact (h (by exact_mod_cast h')).elim
  · rfl

/-- The sign of a single rational value decides all three comparisons with
the exact shape of the joint maximum, including a tie at a cell boundary. -/
theorem joint_shape_cut_rat (hn : 0 < n) {x : Fin n → ℚ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (hp : (b, a) ∈ domain)
    (hmax : IsMaxOn (fun q ↦ logLik (fun i ↦ (x i : ℝ)) q.2 q.1) domain (b, a))
    {c : ℚ} (hc : 0 ≤ c) :
    (shapeCut x c < 0 ↔ a < (c : ℝ)) ∧
    (shapeCut x c = 0 ↔ a = (c : ℝ)) ∧
    (0 < shapeCut x c ↔ (c : ℝ) < a) := by
  have ht : ∀ i, 0 < (x i : ℝ) := fun i ↦ by exact_mod_cast hx i
  obtain ⟨i, j, hij⟩ := hne
  obtain ⟨k, hk, he⟩ := joint_shape_cut hn ht ⟨i, j, by exact_mod_cast hij⟩ hp hmax
    (c := (c : ℝ)) (by exact_mod_cast hc)
  rw [← shapeCut_cast] at he
  have hreal : (((shapeCut x c : ℚ) : ℝ) < 0 ↔ a < (c : ℝ)) ∧
      (((shapeCut x c : ℚ) : ℝ) = 0 ↔ a = (c : ℝ)) ∧
      (0 < ((shapeCut x c : ℚ) : ℝ) ↔ (c : ℝ) < a) := by
    simp [he, mul_neg_iff, hk, not_lt_of_ge hk.le, hk.ne', sub_eq_zero]
  simpa using hreal

end UnivariateML.Fatigue
