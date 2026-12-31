module

public import UnivariateML.Family.GandhTailGraph

/-!
# Finite-sample Tukey g-and-h fits with free tail and fixed skew

At fixed positive scale the fit exists for every sample, whether the
median is held or free. For constant data with a free median every score
can be matched or improved at zero tail by moving the median to keep the
latent coordinate fixed. With free scale and a held median, one observation
at that median is necessary and sufficient for an unbounded likelihood.

## Deviations

These are statements about exact maximizers. They do not imply uniqueness
or convergence of a numerical fitting algorithm.
-/

@[expose] public section

namespace UnivariateML.GandhTail

open Real GQuantile Gandh Set

noncomputable section

variable {n : ℕ} {μ σ g t d c : ℝ} {x : Fin n → ℝ} {H : Set (ℝ × ℝ)}

theorem median_score (μ g : ℝ) (hs : 0 < σ) (hk : 0 ≤ t) {z : ℝ}
    (hz : forward (shape g) μ σ t z = μ) :
    score (shape g) σ t z = -log σ := by
  have h0 : z = 0 := (increasing g μ hs hk).injective (by
    rw [hz]
    simp [forward, (regular g).center])
  simp [score, h0, (regular g).at_zero]

/-- A sample at the held median has a likelihood constant in t. -/
theorem all_at_median (x : Fin n → ℝ) (μ g : ℝ) (hs : 0 < σ) (hx : ∀ i, x i = μ) :
    values shape x (fun m s a _ ↦ m = μ ∧ s = σ ∧ a = g) = {∑ _ : Fin n, -log σ} := by
  ext v
  constructor
  · rintro ⟨m, s, a, t, z, ⟨hm, hs', ha⟩, _, hk, hz, _, rfl⟩
    subst m s a
    exact Finset.sum_congr rfl (fun i _ ↦ median_score μ g hs hk ((hz i).trans (hx i)))
  · rintro (rfl : v = _)
    refine ⟨μ, σ, g, 0, fun _ ↦ 0, ⟨rfl, rfl, rfl⟩, hs, le_rfl, ?_,
      fun _ ↦ (regular g).positive hs le_rfl _, ?_⟩
    · intro i
      simp [forward, (regular g).center, hx]
    · simp [score, (regular g).at_zero]

/-- Tail as the only free coefficient. -/
theorem tail_only (x : Fin n → ℝ) (μ g : ℝ) (hs : 0 < σ) :
    ∃ v, IsGreatest (values shape x fun m s a _ ↦ m = μ ∧ s = σ ∧ a = g) v := by
  by_cases h : ∀ i, x i = μ
  · rw [all_at_median x μ g hs h]
    exact ⟨_, isGreatest_singleton⟩
  push Not at h
  obtain ⟨j, hj⟩ := h
  have hd : Separated x {(μ, σ)} |x j - μ| σ := by
    refine ⟨abs_pos.mpr (sub_ne_zero.mpr hj), hs, ?_, ?_⟩
    · rintro m s (he : (m, s) = (μ, σ))
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj he
      exact ⟨j, le_rfl⟩
    · rintro m s (he : (m, s) = (μ, σ))
      exact Or.inl (Prod.mk.inj he).2.ge
  simpa only [mem_singleton_iff, Prod.mk.injEq, and_assoc] using
    hd.exists_max isClosed_singleton g ⟨μ, σ, rfl, hs⟩

theorem zero_improves (g z : ℝ) (hs : 0 < σ) (hk : 0 ≤ t) :
    score (shape g) σ t z ≤ score (shape g) σ 0 z := by
  have hj : jac (shape g) σ 0 z ≤ jac (shape g) σ t z := by
    rw [jac, zero_mul, exp_zero, mul_one, zero_mul, add_zero, jac]
    exact mul_le_mul (le_mul_of_one_le_right hs.le (expansion g z hk))
      (le_add_of_nonneg_right (mul_nonneg hk ((regular g).monoP z)))
      ((regular g).monoD z).le (by positivity)
  exact sub_le_sub_left (log_le_log ((regular g).positive hs le_rfl z) hj) _

private theorem constant_location_tail (x : Fin n → ℝ) (j : Fin n) (g : ℝ)
    (hs : 0 < σ) (hx : ∀ i, x i = x j) :
    ∃ v, IsGreatest (values shape x fun _ s a _ ↦ s = σ ∧ a = g) v := by
  have hn := (Nat.zero_le j.val).trans_lt j.isLt
  obtain ⟨v, hv, hmax⟩ := GandhZero.median_only hn x g hs
  refine ⟨v, (values_mono shape x (H := fun _ s a b ↦ a = g ∧ b = 0 ∧ s = σ)
    (fun _ _ _ _ h ↦ ⟨h.2.2, h.1⟩)) hv, ?_⟩
  rintro _ ⟨μ, s, a, t, z, ⟨hs', ha⟩, _, hk, hz, _, rfl⟩
  subst s a
  have he (i : Fin n) : z i = z j :=
    (increasing g μ hs hk).injective (by rw [hz i, hz j, hx i])
  let m := x j - forward (shape g) 0 σ 0 (z j)
  have h0 (i : Fin n) : forward (shape g) m σ 0 (z i) = x i := by
    rw [he i, hx i]
    simp [m, forward]
  refine (Finset.sum_le_sum (fun i _ ↦ zero_improves g (z i) hs hk)).trans
    (hmax ⟨m, σ, g, 0, z, ⟨rfl, rfl, rfl⟩, hs, le_rfl, h0,
      fun _ ↦ (regular g).positive hs le_rfl _, rfl⟩)

/-- Both median and tail free with scale and skew fixed. -/
theorem location_tail (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) (hs : 0 < σ) :
    ∃ v, IsGreatest (values shape x fun _ s a _ ↦ s = σ ∧ a = g) v := by
  let j : Fin n := ⟨0, hn⟩
  by_cases h : ∀ i, x i = x j
  · exact constant_location_tail x j g hs h
  push Not at h
  obtain ⟨i, hi⟩ := h
  let H := {p : ℝ × ℝ | p.2 = σ}
  have hH : IsClosed H := isClosed_eq continuous_snd continuous_const
  have hd : Separated x H (|x i - x j| / 2) σ := by
    refine ⟨half_pos (abs_pos.mpr (sub_ne_zero.mpr hi)), hs, ?_, fun _ _ h ↦ Or.inl (le_of_eq
      (show _ = σ from h).symm)⟩
    intro μ s _
    have hh := abs_sub (x i - μ) (x j - μ)
    rw [sub_sub_sub_cancel_right] at hh
    by_cases h : |x i - x j| / 2 ≤ |x i - μ|
    · exact ⟨i, h⟩
    · exact ⟨j, by linarith⟩
  exact hd.exists_max hH g ⟨0, σ, rfl, hs⟩

/-- For fixed median and skew, free scale and tail have a maximizer
exactly when no observation equals the fixed median. -/
theorem scale_tail_iff (hn : 0 < n) (x : Fin n → ℝ) (μ g : ℝ) :
    (∃ v, IsGreatest (values shape x fun m _ a _ ↦ m = μ ∧ a = g) v) ↔
      ∀ i, x i ≠ μ := by
  constructor
  · rintro ⟨v, hv⟩ i hi
    subst μ
    exact held_median_skew x i g ⟨v, hv.2⟩
  · intro h
    obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i - μ|)
      ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    let H := {p : ℝ × ℝ | p.1 = μ}
    have hH : IsClosed H := isClosed_eq continuous_fst continuous_const
    have hd : Separated x H |x j - μ| 1 := by
      refine ⟨abs_pos.mpr (sub_ne_zero.mpr (h j)), one_pos, ?_, ?_⟩
      · rintro m _ (hm : m = μ)
        exact ⟨j, by rw [hm]⟩
      · rintro m _ (hm : m = μ)
        right
        intro i
        rw [hm]
        exact hj i (Finset.mem_univ _)
    exact hd.exists_max hH g ⟨μ, 1, rfl, one_pos⟩

end
end UnivariateML.GandhTail
end
