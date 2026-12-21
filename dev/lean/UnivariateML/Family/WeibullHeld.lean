module

public import UnivariateML.Family.Weibull
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional Weibull fits in log scale and shape

## Deviations
These statements use exact real observations and supplied endpoint signs.
The free shape problem excludes a sample entirely equal to the held scale.
-/

@[expose] public section

namespace UnivariateML.Weibull.Held

open Real Set

variable {n : ℕ} {x : Fin n → ℝ}

noncomputable def loc (y : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, (exp (k * (y i - c)) - 1)

noncomputable def spread (y : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, ((y i - c) * (exp (k * (y i - c)) - 1) - k⁻¹)

private theorem loc_anti (hn : 0 < n) (y : Fin n → ℝ) {k : ℝ} (hk : 0 < k) :
    StrictAnti (fun c ↦ loc y c k) := by
  intro a b hab
  exact Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩ fun _ _ ↦
    sub_lt_sub_right (exp_lt_exp.mpr (mul_lt_mul_of_pos_left (sub_lt_sub_left hab _) hk)) _

private theorem loc_zero (hn : 0 < n) (hx : ∀ i, 0 < x i) {k : ℝ} (hk : 0 < k) :
    loc (fun i ↦ log (x i)) (log (scale x k)) k = 0 := by
  obtain ⟨hs, he, _⟩ := heldShape hn hx hk
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have h (i : Fin n) : exp (k * (log (x i) - log (scale x k))) =
      x i ^ k / scale x k ^ k := by
    rw [rpow_def_of_pos (hx i), rpow_def_of_pos hs, mul_sub, exp_sub,
      mul_comm k, mul_comm k]
  unfold loc
  simp only [Finset.sum_sub_distrib, h, ← Finset.sum_div, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one, sub_eq_zero]
  apply (div_eq_iff (rpow_pos_of_pos hs _).ne').mpr
  rw [he, avg, mul_div_cancel₀ _ hN.ne']

private theorem spread_eq (y : Fin n → ℝ) (c k : ℝ) :
    spread y c k = -heldScore (fun i ↦ y i - c) k := by
  unfold spread heldScore
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, neg_add, ← Finset.sum_neg_distrib, ← mul_neg, neg_sub]
  ring


/-- At fixed shape the two scale signs bracket the log of the power mean. -/
theorem center {k l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (hk : 0 < k)
    (hl : 0 < loc (logSample x) l k) (hu : loc (logSample x) u k < 0) :
    ∃! a, (a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x k t) (Ioi 0) a) ∧
      log a ∈ Ioo l u := by
  obtain ⟨hs, _, best⟩ := heldShape hn hx hk
  have anti := (loc_anti hn (logSample x) hk).antitone
  have hz : loc (logSample x) (log (scale x k)) k = 0 := loc_zero hn hx hk
  refine ⟨scale x k, ⟨⟨hs, ?_⟩, ?_⟩, ?_⟩
  · intro a ha
    by_cases h : a = scale x k
    · exact le_of_eq (congrArg (logLik x k) h)
    · exact (best a ha h).le
  · exact ⟨lt_of_not_ge fun h ↦ hl.not_ge ((anti h).trans hz.le),
      lt_of_not_ge fun h ↦ hu.not_ge (hz.ge.trans (anti h))⟩
  · intro a h
    by_contra ne
    exact (best a h.1.1 ne).not_ge (h.1.2 hs)

/-- A positive upper spread score excludes the unbounded case. -/
theorem differs {a u : ℝ} (hn : 0 < n) (hu : 0 < u)
    (ht : 0 < spread (logSample x) (log a) u) : ∃ i, x i ≠ a := by
  by_contra! h
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have H : spread (logSample x) (log a) u = -(n * u⁻¹) := by
    simp [spread, logSample, h]
  rw [H] at ht
  exact (neg_neg_of_pos (mul_pos hN (inv_pos.mpr hu))).not_ge ht.le

/-- At fixed scale the two signs imply existence and bracket the unique maximizing shape. -/
theorem precision {a l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (ha : 0 < a)
    (hl : 0 < l) (hu : 0 < u) (hs : spread (logSample x) (log a) l < 0)
    (ht : 0 < spread (logSample x) (log a) u) :
    ∃! k, (k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x t a) (Ioi 0) k) ∧
      k ∈ Ioo l u := by
  obtain ⟨k, hk, unique⟩ := heldScale hn hx ha (differs hn hu ht)
  have hz := (hk.2.isLocalMax (Ioi_mem_nhds hk.1)).hasDerivAt_eq_zero
    (hasDerivAt_held x hx ha hk.1)
  have anti := (heldScore_strictAnti hn (fun i ↦ log (x i) - log a)).antitoneOn
  rw [spread_eq, neg_lt_zero] at hs
  rw [spread_eq, neg_pos] at ht
  refine ⟨k, ⟨hk, ?_⟩, fun t h ↦ unique t h.1⟩
  exact ⟨lt_of_not_ge fun h ↦ hs.not_ge ((anti hk.1 hl h).trans hz.le),
    lt_of_not_ge fun h ↦ ht.not_ge (hz.ge.trans (anti hu hk.1 h))⟩

end UnivariateML.Weibull.Held
