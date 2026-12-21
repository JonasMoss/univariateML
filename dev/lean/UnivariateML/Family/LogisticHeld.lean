module

public import UnivariateML.Family.LogisticRoot
public import UnivariateML.Family.HeldSweepLocScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional logistic score certificates

## Deviations
The working coordinates are location and precision. For a free positive
precision, some observation must differ from the held location. The caller
supplies real score signs. Bounds for their numerical evaluation are separate.
-/

@[expose] public section

namespace UnivariateML.Logistic.Held

open Set LocationScale LocScaleInstances HeldSweepLocScale

variable {n : ℕ} {x : Fin n → ℝ}

private theorem objective_inverse (x : Fin n → ℝ) (c k : ℝ) :
    objective x c k = inverseLogLik logisticLoss x (k, c * k) := by
  simp only [objective, inverseLogLik, mul_sub, mul_comm c k]

private theorem loc_anti (hn : 0 < n) {k : ℝ} (hk : 0 < k) :
    StrictAnti (fun c ↦ loc x c k) := by
  intro a b hab
  exact Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    fun i _ ↦ psi_strict (mul_lt_mul_of_pos_left (sub_lt_sub_left hab (x i)) hk)

private theorem spread_mono (hn : 0 < n) (c : ℝ) :
    StrictMonoOn (spread x c) (Ioi 0) := by
  intro a ha b hb hab
  apply Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  intro i _
  apply lt_of_le_of_lt _ (sub_lt_sub_left ((inv_lt_inv₀ hb ha).mpr hab) _)
  apply sub_le_sub _ le_rfl
  rcases le_total 0 (x i - c) with h | h
  · exact mul_le_mul_of_nonneg_left
      (psi_strict.monotone (mul_le_mul_of_nonneg_right hab.le h)) h
  · exact mul_le_mul_of_nonpos_left
      (psi_strict.monotone (mul_le_mul_of_nonpos_right hab.le h)) h

private theorem center_exists (hn : 0 < n) (x : Fin n → ℝ) {k : ℝ} (hk : 0 < k) :
    ∃ c, IsMaxOn (fun t ↦ objective x t k) univ c := by
  obtain ⟨a, ⟨_, ha⟩, _⟩ := logistic_held_scale hn x hk
  refine ⟨a / k, ?_⟩
  intro t _
  change objective x t k ≤ objective x (a / k) k
  rw [objective_inverse, objective_inverse, div_mul_cancel₀ _ hk.ne']
  exact ha (mem_univ (t * k))

private theorem center_score {c k : ℝ} (hk : 0 < k)
    (hm : IsMaxOn (fun t ↦ objective x t k) univ c) : loc x c k = 0 := by
  have h := (hm.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (loc_deriv x c k)
  exact (mul_eq_zero.mp h).resolve_left hk.ne'

/-- A vanishing score identifies the entire maximizing set, including exact ties. -/
theorem center_zero {c k : ℝ} (hn : 0 < n) (hk : 0 < k) (hz : loc x c k = 0) :
    ∀ t, IsMaxOn (fun t ↦ objective x t k) univ t ↔ t = c := by
  have h (t) (ht : IsMaxOn (fun t ↦ objective x t k) univ t) : t = c :=
    (loc_anti (x := x) hn hk).injective ((center_score hk ht).trans hz.symm)
  obtain ⟨u, hu⟩ := center_exists hn x hk
  exact fun t ↦ ⟨h t, fun he ↦ (he.trans (h u hu).symm).symm ▸ hu⟩

/-- A positive held precision gives a unique interior location between strict probes. -/
theorem center {k l u : ℝ} (hn : 0 < n) (hk : 0 < k)
    (hl : 0 < loc x l k) (hu : loc x u k < 0) :
    ∃! c, IsMaxOn (fun t ↦ objective x t k) univ c ∧ c ∈ Ioo l u := by
  obtain ⟨c, hc⟩ := center_exists hn x hk
  have hz := center_score hk hc
  have ha := loc_anti (x := x) hn hk
  refine ⟨c, ⟨hc, ?_⟩, fun t ht ↦ (center_zero hn hk hz t).mp ht.1⟩
  exact ⟨lt_of_not_ge fun h ↦ (hl.trans_le (ha.antitone h)).ne' hz,
    lt_of_not_ge fun h ↦ ((ha.antitone h).trans_lt hu).ne hz⟩

/-- A positive spread score rules out the unbounded case where all residuals vanish. -/
theorem precision {c l u : ℝ} (hn : 0 < n) (hl : 0 < l) (hu : 0 < u)
    (hs : spread x c l < 0) (ht : 0 < spread x c u) :
    ∃! k, (k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (objective x c) (Ioi 0) k) ∧ k ∈ Ioo l u := by
  have hne : ∃ i, x i ≠ c := by
    by_contra! he
    apply ht.not_ge
    apply Finset.sum_nonpos
    intro i _
    rw [he i, sub_self, zero_mul, zero_sub]
    exact neg_nonpos.mpr (inv_pos.mpr hu).le
  have hm := (logistic_held_location hn x c).mpr hne
  have eq : objective x c = fun k ↦ inverseLogLik logisticLoss x (k, c * k) :=
    funext (objective_inverse x c)
  rw [← eq] at hm
  obtain ⟨k, hk, uniq⟩ := hm
  have hz := neg_eq_zero.mp ((hk.2.isLocalMax (Ioi_mem_nhds hk.1)).hasDerivAt_eq_zero
    (precision_deriv x c hk.1))
  have ha := (spread_mono (x := x) hn c).monotoneOn
  refine ⟨k, ⟨hk, ?_⟩, fun t h ↦ uniq t h.1⟩
  exact ⟨lt_of_not_ge fun h ↦ ((ha hk.1 hl h).trans_lt hs).ne hz,
    lt_of_not_ge fun h ↦ (ht.trans_le (ha hu hk.1 h)).ne' hz⟩

end UnivariateML.Logistic.Held
