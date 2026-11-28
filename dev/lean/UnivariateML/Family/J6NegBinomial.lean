module

public import UnivariateML.Family.NegBinomial

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Real

namespace UnivariateML.NegBinomial

open Classical in
/-- Atlas nbinom / all free / criterion and uniqueness. With a positive
count, finite attainment is equivalent to strict overdispersion and the
maximizer is unique. With all zeros, both point-mass faces attain. -/
theorem j6_joint {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioc 0 1
    let L (q : ℝ × ℝ) :=
      if ∀ i, x i = 0 then zeroLikelihood n q.1 q.2
      else if q ∈ domain then exp (logLik x q.1 q.2) else 0
    (0 < mean x →
      ((∃ q ∈ D, IsMaxOn L D q) ↔ mean x < variance x) ∧
      ((∃! q, q ∈ D ∧ IsMaxOn L D q) ↔ mean x < variance x)) ∧
    ((∀ i, x i = 0) ↔ ¬ 0 < mean x) ∧
    ((∀ i, x i = 0) →
      IsMaxOn L D (0, 1) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0 ∨ q.2 = 1) := by
  intro D L
  have hz : (∀ i, x i = 0) ↔ ¬ 0 < mean x := by
    rw [mean_pos_iff hn x, not_exists]
    exact forall_congr' fun i ↦ by omega
  refine ⟨?_, hz, ?_⟩
  · intro hm
    have hzero := mt hz.mp (not_not_intro hm)
    have hd : domain ⊆ D := fun _ h ↦ ⟨h.1.le, h.2.1, h.2.2.le⟩
    have hL (q : ℝ × ℝ) (hq : q ∈ domain) : L q = exp (logLik x q.1 q.2) :=
      by simp [L, hzero, hq]
    have hmax (q : ℝ × ℝ) :
        (q ∈ D ∧ IsMaxOn L D q) ↔ q ∈ domain ∧
          IsMaxOn (fun t : ℝ × ℝ ↦ logLik x t.1 t.2) domain q := by
      constructor
      · rintro ⟨_, hq⟩
        have htest : (1, (1 / 2 : ℝ)) ∈ domain := by norm_num [domain]
        have hqD : q ∈ domain := by
          by_contra hneg
          have hb := hq (hd htest)
          change L (1, 1 / 2) ≤ L q at hb
          rw [hL _ htest, show L q = 0 by simp [L, hzero, hneg]] at hb
          exact (exp_pos _).not_ge hb
        refine ⟨hqD, fun t ht ↦ exp_le_exp.mp ?_⟩
        rw [← hL t ht, ← hL q hqD]
        exact hq (hd ht)
      · rintro ⟨hq, hqm⟩
        refine ⟨hd hq, fun t _ ↦ ?_⟩
        change L t ≤ L q
        rw [hL q hq]
        by_cases ht : t ∈ domain
        · rw [hL t ht]
          exact exp_le_exp.mpr (hqm ht)
        · rw [show L t = 0 by simp [L, hzero, ht]]
          exact (exp_pos _).le
    have hu := (existsUnique_congr hmax).trans (jointMLE_iff hn hm)
    refine ⟨⟨?_, fun h ↦ (hu.mpr h).exists⟩, hu⟩
    rintro ⟨q, hq, hqm⟩
    by_contra! h
    have h' := (hmax q).mp ⟨hq, hqm⟩
    have H := poisson_supremum hn hm h
    let f := fun t : ℝ × ℝ ↦ logLik x t.1 t.2
    have hs : sSup (f '' domain) ≤ f q :=
      csSup_le ⟨f q, q, h'.1, rfl⟩ (by rintro _ ⟨t, ht, rfl⟩; exact h'.2 ht)
    exact (H.1 q h'.1).not_ge (H.2 ▸ hs)
  · intro h
    have hL (q : ℝ × ℝ) : L q = zeroLikelihood n q.1 q.2 := by simp [L, h]
    have bound (q : ℝ × ℝ) (hq : q ∈ D) :=
      zeroLikelihood_eq_one_iff hn hq.1 hq.2.1 hq.2.2
    have hw : (0, 1) ∈ D := by norm_num [D]
    have he : L (0, 1) = 1 := by rw [hL]; simp [zeroLikelihood]
    refine ⟨fun t ht ↦ ?_, fun q hq ↦ ⟨?_, ?_⟩⟩
    · change L t ≤ L (0, 1)
      rw [hL, he]
      exact (bound t ht).1
    · intro hm
      have hb := hm hw
      change L (0, 1) ≤ L q at hb
      rw [he, hL] at hb
      exact (bound q hq).2.mp (le_antisymm (bound q hq).1 hb)
    · intro hf t ht
      change L t ≤ L q
      rw [hL t, hL q, (bound q hq).2.mpr hf]
      exact (bound t ht).1

end UnivariateML.NegBinomial

end
