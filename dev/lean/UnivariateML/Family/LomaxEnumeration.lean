module

public import UnivariateML.Family.LomaxPeaks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Enumerating the global Lomax fits by a finite comparison

The stationary rates form a finite set. Compare their profiled heights
against each other and against the exponential limit. This is a rule on
exact reals and does not assert computability of the roots or comparisons.
-/

@[expose] public section

namespace UnivariateML.LomaxPeaks

open Set Topology Lomax LomaxTwoPoint

variable {n : ℕ}

/-- Positive rates solving the profile score equation. -/
def stationary (x : Fin n → ℝ) : Set ℝ := {r | 0 < r ∧ H x r = 0}

theorem stationary_finite (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (stationary x).Finite ∧ (stationary x).ncard + 2 ≤ 2 * (Finset.univ.image x).card := by
  have hf : (stationary x).Finite := by
    by_contra hi
    obtain ⟨s, hs, hc⟩ := Set.Infinite.exists_subset_card_eq hi (2 * (Finset.univ.image x).card)
    have := score_bound hn hx s (fun _ h ↦ hs h)
    omega
  have h := score_bound hn hx hf.toFinset (fun _ h ↦ (hf.mem_toFinset.mp h))
  rw [← Set.ncard_coe_finset, Set.Finite.coe_toFinset] at h
  exact ⟨hf, h⟩

private theorem winner_rate (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {p : ℝ × ℝ} (hp : p ∈ winners x) :
    p.1 = shape x p.2 ∧ p.2 ∈ stationary x ∧ 0 ≤ F x p.2 ∧ IsMaxOn (F x) (stationary x) p.2 := by
  have hr : 0 < p.2 := hp.1.2
  obtain ⟨he, hm⟩ := joint_to_profile hn hx hp.1 hp.2
  have hz := stationary_score hn hx hr (hm.isLocalMax (Ioi_mem_nhds hr)).deriv_eq_zero
  have hb : bestExp x ≤ logLik x p.1 p.2 := by
    apply bestExp_le_upperBound hn hx
    rintro _ ⟨q, hq, rfl⟩
    exact hp.2 hq
  rw [he, ← sub_nonneg, profile_gap hn hx hr, ← F_eq_gap hn hx] at hb
  exact ⟨he, ⟨hr, hz⟩, nonneg_of_mul_nonneg_right hb (by positivity : (0 : ℝ) < n),
    fun _ h ↦ hm h.1⟩

/-- Retain every highest stationary rate whose profile reaches the
exponential height. Pair each with its unique optimizing shape. -/
theorem enumerate (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    winners x = (fun r ↦ (shape x r, r)) ''
      {r ∈ stationary x | 0 ≤ F x r ∧ IsMaxOn (F x) (stationary x) r} := by
  refine Subset.antisymm ?_ ?_
  · intro p hp
    obtain ⟨he, h⟩ := winner_rate hn hx hp
    exact ⟨p.2, h, Prod.ext he.symm rfl⟩
  rintro _ ⟨r, ⟨hr, hF, hm⟩, rfl⟩
  have hp : (shape x r, r) ∈ domain := ⟨(shape_profile hn hx hr.1).1, hr.1⟩
  have hg := profile_gap hn hx hr.1
  rw [← F_eq_gap hn hx] at hg
  have hex : ∃ p, p ∈ winners x := by
    apply (exists_max_iff hn hx).mpr
    by_contra h
    have hlt := (exponential_sup_of_no_witness hn hx h).2 _ hp
    exact (sub_neg.mpr hlt).not_ge (hg.symm ▸ mul_nonneg (Nat.cast_nonneg _) hF)
  obtain ⟨q, hq⟩ := hex
  obtain ⟨he, hstat, _⟩ := winner_rate hn hx hq
  have hle := mul_le_mul_of_nonneg_left (hm hstat) (Nat.cast_nonneg n)
  rw [← hg, F_eq_gap hn hx, ← profile_gap hn hx hstat.1, ← he, sub_le_sub_iff_right] at hle
  exact ⟨hp, fun _ h ↦ (hq.2 h).trans hle⟩

end UnivariateML.LomaxPeaks
