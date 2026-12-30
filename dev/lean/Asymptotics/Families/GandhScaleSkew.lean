module

public import Asymptotics.Families.GandhScaleSkewSpike
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact attainment test for the Tukey scale and skew likelihood

Center the observations at the held median and test both orientations.
In each orientation h times the number of median ties must be no greater
than the number of negative observations. For every negative observed
value, its multiplicity must be no greater than the number of observations
strictly above it. Equivalently the two sums defining `Pass` must be
nonpositive in both orientations. Failure makes the likelihood unbounded,
and equality in either test is permitted.

## Deviations

These results assume a nonempty sample and positive held h. They apply
to the ordinary likelihood with scale strictly positive, and give no
uniqueness or numerical optimization guarantee.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

variable {x : Fin n → ℝ}

def ties (x : Fin n → ℝ) (u : ℝ) := (Finset.univ.filter fun i ↦ x i = u).card

def below (x : Fin n → ℝ) := (Finset.univ.filter fun i ↦ x i < 0).card

def above (x : Fin n → ℝ) (u : ℝ) := (Finset.univ.filter fun i ↦ u < x i).card

theorem central_sum (x : Fin n → ℝ) (h : ℝ) :
    (∑ i, central h (x i)) = h * ties x 0 - below x := by
  have he (y : ℝ) : central h y =
      h * (if y = 0 then 1 else 0) - (if y < 0 then 1 else 0) := by
    by_cases hy : y = 0
    · simp [hy, central]
    rw [central, ite_eq_right hy, ite_eq_right hy]
    split <;> norm_num
  simp only [he, Finset.sum_sub_distrib, ← Finset.mul_sum, ← Finset.sum_filter,
    Finset.sum_const, nsmul_eq_mul, mul_one, ties, below]

theorem edge_sum (x : Fin n → ℝ) (c : ℝ) :
    (∑ i, edge c (x i)) = (ties x (-c) : ℝ) - above x (-c) := by
  have he (y : ℝ) : edge c y =
      (if y = -c then 1 else 0) - (if -c < y then 1 else 0) := by
    by_cases hy : y = -c
    · simp [hy, edge]
    rw [edge, ite_eq_right hy, ite_eq_right hy]
    split <;> norm_num
  simp only [he, Finset.sum_sub_distrib, ← Finset.sum_filter,
    Finset.sum_const, nsmul_eq_mul, mul_one, ties, above]

/-- Only the observed negative levels need checking in each orientation. -/
theorem pass_iff :
    Pass h x ↔ h * ties x 0 ≤ below x ∧ ∀ i, x i < 0 → ties x (x i) ≤ above x (x i) := by
  constructor
  · intro hp
    have hm := hp.median
    rw [central_sum, sub_nonpos] at hm
    refine ⟨hm, fun i hi ↦ ?_⟩
    have he := hp.spike _ (neg_pos.mpr hi)
    rw [edge_sum, neg_neg, sub_nonpos] at he
    exact_mod_cast he
  rintro ⟨hm, he⟩
  refine ⟨by rw [central_sum, sub_nonpos]; exact hm, fun c hc ↦ ?_⟩
  by_cases hu : ∃ i, x i = -c
  · obtain ⟨i, hi⟩ := hu
    rw [edge_sum, sub_nonpos, ← hi]
    exact_mod_cast he i (hi.trans_lt (neg_neg_of_pos hc))
  apply Finset.sum_nonpos
  intro i _
  rw [edge, ite_eq_right (show x i ≠ -c from fun h ↦ hu ⟨i, h⟩)]
  split <;> norm_num

theorem divergence_of_failure (hn : 0 < n) (hh : 0 < h) (hf : ¬ Pass h x) :
    Diverges h x := by
  by_cases he : ∑ i, central h (x i) ≤ 0
  · have ht : ¬ ∀ c : ℝ, 0 < c → ∑ i, edge c (x i) ≤ 0 :=
      fun ht ↦ hf ⟨he, ht⟩
    push Not at ht
    obtain ⟨c, hc, hu⟩ := ht
    exact spike hn hh hc hu
  exact collapse hn hh (lt_of_not_ge he)

theorem divergence_iff (hn : 0 < n) (hh : 0 < h) : Diverges h x ↔ ¬ Safe h x := by
  constructor
  · intro hd hp
    obtain ⟨v, σ, hs, hm⟩ := hp.best hn hh
    obtain ⟨w, t, ht, hw⟩ := hd (total h x v σ)
    exact hw.not_ge (hm w t ht)
  intro hf
  by_cases hp : Pass h x
  · have hd := divergence_of_failure (x := -x) hn hh (fun he ↦ hf ⟨hp, he⟩)
    intro b
    obtain ⟨v, σ, hs, hm⟩ := hd b
    refine ⟨-v, σ, hs, ?_⟩
    simpa only [neg_neg] using hm.trans_eq (total_flip hh hs v (-x)).symm
  exact divergence_of_failure hn hh hp

theorem best_iff (hn : 0 < n) (hh : 0 < h) : Best h x ↔ Safe h x := by
  refine ⟨fun hp ↦ ?_, fun hs ↦ hs.best hn hh⟩
  by_contra hf
  obtain ⟨v, σ, hs, hm⟩ := hp
  obtain ⟨w, t, ht, hw⟩ := (divergence_iff hn hh).mpr hf (total h x v σ)
  exact hw.not_ge (hm w t ht)

def centered (x : Fin n → ℝ) (m : ℝ) := fun i ↦ x i - m

def Fits (x : Fin n → ℝ) (m h v σ : ℝ) :=
  0 < σ ∧ ∀ w t : ℝ, 0 < t →
    GandhSkew.likelihood n x (((m, t), h), w) ≤ GandhSkew.likelihood n x (((m, σ), h), v)

theorem attained_iff (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) (hh : 0 < h) :
    (∃ v σ, Fits x m h v σ) ↔ Safe h (centered x m) := by
  rw [← best_iff hn hh]
  constructor
  · rintro ⟨v, σ, hs, hm⟩
    refine ⟨v, σ, hs, fun w t ht ↦ ?_⟩
    have he := hm w t ht
    rw [log_product hh ht, log_product hh hs, exp_le_exp] at he
    exact he
  rintro ⟨v, σ, hs, hm⟩
  refine ⟨v, σ, hs, fun w t ht ↦ ?_⟩
  rw [log_product hh ht, log_product hh hs, exp_le_exp]
  exact hm w t ht

theorem unbounded (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) (hh : 0 < h)
    (hf : ¬ Safe h (centered x m)) (b : ℝ) :
    ∃ v σ : ℝ, 0 < σ ∧ b < GandhSkew.likelihood n x (((m, σ), h), v) := by
  obtain ⟨v, σ, hs, hm⟩ := (divergence_iff hn hh).mpr hf b
  refine ⟨v, σ, hs, ?_⟩
  rw [log_product hh hs]
  exact hm.trans_le (le_trans (le_add_of_nonneg_right zero_le_one) (add_one_le_exp _))

theorem graph_eq (x : Fin n → ℝ) (m : ℝ) (hh : 0 < h) :
    values shape x (fun a _ _ b ↦ a = m ∧ b = h) =
      {l | ∃ v σ : ℝ, 0 < σ ∧ total h (centered x m) v σ = l} := by
  ext l
  constructor
  · rintro ⟨a, σ, v, k, z, ⟨ha, hk⟩, hs, _, hz, _, rfl⟩
    subst a
    subst k
    refine ⟨v, σ, hs, Finset.sum_congr rfl fun i _ ↦ ?_⟩
    have he : F h v σ (z i) = x i - m := by
      rw [← hz i, F, forward, forward]
      ring
    rw [L, centered, inject hh hs he]
  rintro ⟨v, σ, hs, rfl⟩
  let z := fun i ↦ Z h (x i - m) v σ
  refine ⟨m, σ, v, h, z, ⟨rfl, rfl⟩, hs, hh.le, ?_, fun i ↦ jpos hh hs v (z i), rfl⟩
  intro i
  have he := evaluate hh hs v (x i-m)
  change F h v σ (z i) = x i-m at he
  unfold F forward at he
  unfold forward
  linarith

theorem graph_attained_iff (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) (hh : 0 < h) :
    (∃ l, IsGreatest (values shape x (fun a _ _ b ↦ a = m ∧ b = h)) l) ↔
      Safe h (centered x m) := by
  rw [graph_eq x m hh, ← best_iff hn hh]
  constructor
  · rintro ⟨_, ⟨v, σ, hs, rfl⟩, hu⟩
    exact ⟨v, σ, hs, fun w t ht ↦ hu ⟨w, t, ht, rfl⟩⟩
  rintro ⟨v, σ, hs, hm⟩
  refine ⟨_, ⟨v, σ, hs, rfl⟩, ?_⟩
  rintro _ ⟨w, t, ht, rfl⟩
  exact hm w t ht

theorem graph_bounded_iff (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) (hh : 0 < h) :
    BddAbove (values shape x (fun a _ _ b ↦ a = m ∧ b = h)) ↔
      Safe h (centered x m) := by
  constructor
  · rw [graph_eq x m hh]
    rintro ⟨b, hb⟩
    by_contra hf
    obtain ⟨v, σ, hs, he⟩ := (divergence_iff hn hh).mpr hf b
    exact he.not_ge (hb ⟨v, σ, hs, rfl⟩)
  intro hp
  obtain ⟨l, hl⟩ := (graph_attained_iff hn x m hh).mpr hp
  exact ⟨l, hl.2⟩

end
end Asymptotics.GandhScaleSkew
end
