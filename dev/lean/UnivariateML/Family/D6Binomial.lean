module

public import UnivariateML.Family.Base7bBinomial
public import Mathlib.Data.Nat.Factorization.Basic

import Mathlib.Tactic.Ring
import Mathlib.Tactic.Push
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# Binomial maximizing size sets

The held-probability theorem compares the ordinary product likelihood on
the positive-likelihood domain. For the all-free fit, the integer
adjacent comparison and the profile graph are unconditional. The
neighbor characterization still takes the strict middle comparison as
a hypothesis, which is false for some samples
(`BP1BinomialPeaks.peaks_177`). `MC2Binomial.all_free_finite_comparison`
covers the general case. The arithmetic exclusion here covers positive integer
means below the lower size.
-/

@[expose] public section

open Set Real

namespace UnivariateML.D6Binomial

open Discrete.Binomial BinomialSize

/-- The complete positive-likelihood maximizing set at a held probability. -/
theorem held_probability {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {p : ℝ} (hp : p ∈ Icc 0 1) :
    let D := {m : ℕ | compatible x m p}
    let W := {m ∈ D | IsMaxOn (fun j ↦ sampleLikelihood x j p) D m}
    (W.Nonempty ↔ D.Nonempty) ∧
    (p ∈ Ioo 0 1 →
      ∃ r ∈ D, W = {m | m = r ∨ m = r + 1 ∧ sizeIncrement x p r = 0}) ∧
    (p = 0 → W = {_m : ℕ | ∀ i, x i = 0}) ∧
    (p = 1 → W = {m | ∀ i, x i = m}) := by
  classical
  dsimp only
  let D := {m : ℕ | compatible x m p}
  let W := {m ∈ D | IsMaxOn (fun j ↦ sampleLikelihood x j p) D m}
  change (W.Nonempty ↔ D.Nonempty) ∧ _ ∧ _ ∧ _
  have interior (hi : p ∈ Ioo 0 1) :
      ∃ r ∈ D, W = {m | m = r ∨ m = r + 1 ∧ sizeIncrement x p r = 0} := by
    let b := Finset.univ.sup x
    have hb (m : ℕ) : b ≤ m ↔ ∀ i, x i ≤ m := by
      simp [b, Finset.sup_le_iff]
    have hD : D = Ici b := by
      ext m
      simp [D, compatible, hi.1.ne', hi.2.ne, hb]
    have hlog {m : ℕ} (hm : b ≤ m) :
        sizeLogLik x p m = Real.log (sampleLikelihood x m p) :=
      sizeLogLik_eq_log x hi ((hb m).mp hm)
    have hpos {m : ℕ} (hm : b ≤ m) : 0 < sampleLikelihood x m p :=
      (sample_likelihood_pos_iff x hp).mpr (show m ∈ D from hD.symm ▸ hm)
    obtain ⟨r, hr, hwin⟩ := held_interior_size_mle x hn hi hb
    refine ⟨r, by rw [hD]; exact hr, ?_⟩
    ext m
    change (m ∈ D ∧ IsMaxOn _ D m) ↔ _
    rw [hD]
    by_cases hm : b ≤ m
    · have he : IsMaxOn (fun j ↦ sampleLikelihood x j p) (Ici b) m ↔
          IsMaxOn (sizeLogLik x p) (Ici b) m := by
        constructor <;> intro h j hj
        · change sizeLogLik x p j ≤ sizeLogLik x p m
          rw [hlog hj, hlog hm]
          exact Real.strictMonoOn_log.monotoneOn (hpos hj) (hpos hm) (h hj)
        · have hh : Real.log (sampleLikelihood x j p) ≤ Real.log (sampleLikelihood x m p) := by
            rw [← hlog hj, ← hlog hm]
            exact h hj
          exact (Real.strictMonoOn_log.le_iff_le (hpos hj) (hpos hm)).mp hh
      exact (and_iff_right hm).trans (he.trans (hwin m hm))
    · constructor
      · exact fun h ↦ (hm h.1).elim
      · intro h
        change m = r ∨ m = r + 1 ∧ sizeIncrement x p r = 0 at h
        rcases h with rfl | ⟨rfl, _⟩
        · exact (hm hr).elim
        · exact (hm (hr.trans (Nat.le_succ _))).elim
  have endpoint (he : p = 0 ∨ p = 1) : W = D := by
    ext m
    change (m ∈ D ∧ IsMaxOn _ D m) ↔ m ∈ D
    refine ⟨And.left, fun hm ↦ ⟨hm, fun j hj ↦ ?_⟩⟩
    change sampleLikelihood x j p ≤ sampleLikelihood x m p
    rw [endpoint_sample_likelihood x he hj, endpoint_sample_likelihood x he hm]
  refine ⟨⟨fun ⟨m, hm⟩ ↦ ⟨m, hm.1⟩, ?_⟩, interior, ?_, ?_⟩
  · intro hd
    by_cases hi : p ∈ Ioo 0 1
    · obtain ⟨r, _, hw⟩ := interior hi
      exact ⟨r, by rw [hw]; exact Or.inl rfl⟩
    · have he : p = 0 ∨ p = 1 := by
        by_cases h₀ : p = 0
        · exact Or.inl h₀
        · exact Or.inr (hp.2.antisymm (le_of_not_gt fun h₁ ↦
            hi ⟨lt_of_le_of_ne hp.1 (Ne.symm h₀), h₁⟩))
      rwa [endpoint he]
  · intro he
    change W = _
    rw [endpoint (Or.inl he)]
    ext m
    change compatible x m p ↔ _
    rw [he]
    exact zero_prob_compatible_iff x m
  · intro he
    change W = _
    rw [endpoint (Or.inr he)]
    ext m
    change compatible x m p ↔ _
    rw [he]
    exact one_prob_compatible_iff x m

private theorem exp_profile_integer_form {n N : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hmean : 0 < mean x) (hN : N ∈ feasible x) :
    let S : ℕ := ∑ i, x i
    let F := n * N - S
    exp (profile x N) =
      (∏ i, (N.choose (x i) : ℝ)) *
        ((S : ℝ) ^ S * (F : ℝ) ^ F) / ((n : ℝ) * N) ^ (n * N) := by
  intro S F
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hN' : (N : ℝ) ≠ 0 := (hmean.trans_le (Discrete.avg_le x hN)).ne'
  have hF : ∑ i, (N - x i) = F := by
    have H := Finset.sum_add_distrib (s := Finset.univ) (f := fun i ↦ x i)
      (g := fun i ↦ N - x i)
    have he : ∀ i, x i + (N - x i) = N := fun i ↦ Nat.add_sub_of_le (hN i)
    simp only [he, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at H
    change _ = n * N - (∑ i, x i)
    have H' : n * N = (∑ i, x i) + ∑ i, (N - x i) := by simpa using H
    omega
  have hSf : S ≤ n * N := by
    dsimp [S]
    simpa using Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hN i)
  have hS : mean x / (N : ℝ) = (S : ℝ) / ((n : ℝ) * N) := by
    simp [mean, S, Nat.cast_sum, div_div]
  have hfail : 1 - mean x / (N : ℝ) = (F : ℝ) / ((n : ℝ) * N) := by
    rw [hS]
    dsimp [F]
    rw [Nat.cast_sub hSf, Nat.cast_mul, sub_div, div_self (mul_ne_zero hn' hN')]
  have hsum : S + F = n * N := Nat.add_sub_of_le hSf
  rw [exp_profile_eq_sampleLikelihood x hn hmean hN]
  unfold Discrete.Binomial.sampleLikelihood
  simp_rw [mul_assoc, Finset.prod_mul_distrib, Finset.prod_pow_eq_pow_sum]
  change (∏ i, (N.choose (x i) : ℝ)) *
    ((mean x / N) ^ S * (1 - mean x / N) ^ (∑ i, (N - x i))) = _
  rw [hF, hfail, hS, div_pow, div_pow, div_mul_div_comm, ← pow_add, hsum]
  ring

/-- Exact adjacent tie comparison, including the positive-constant endpoint. -/
private theorem adjacent_profile_eq_iff {n N : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hmean : 0 < mean x) (hN : N ∈ feasible x) :
    let S : ℕ := ∑ i, x i
    let F := n * N - S
    let G := F + n
    profile x (N + 1) = profile x N ↔
      N ^ (n * N) * G ^ G =
        (N + 1) ^ (n * N) * n ^ n * F ^ F * ∏ i, (N + 1 - x i) := by
  intro S F G
  have hN1 : N + 1 ∈ feasible x := fun i ↦ (hN i).trans (Nat.le_succ _)
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hNr : 0 < (N : ℝ) := hmean.trans_le (Discrete.avg_le x hN)
  have hSf : S ≤ n * N := by
    dsimp [S]
    simpa [nsmul_eq_mul] using Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hN i)
  have hSp : 0 < (S : ℝ) := by
    rw [Nat.cast_sum]
    exact (div_pos_iff_of_pos_right hn').mp hmean
  have hG : n * (N + 1) - S = G := by dsimp [G, F]; rw [Nat.mul_add, Nat.mul_one]; omega
  let C : ℝ := ∏ i, (N.choose (x i) : ℝ)
  let C' : ℝ := ∏ i, ((N + 1).choose (x i) : ℝ)
  let D : ℝ := ∏ i, ((N + 1 - x i : ℕ) : ℝ)
  have hc : 0 < C := Finset.prod_pos fun i _ ↦ by exact_mod_cast Nat.choose_pos (hN i)
  have hd : 0 < D := Finset.prod_pos fun i _ ↦ by
    exact_mod_cast (show 0 < N + 1 - x i by have := hN i; omega)
  have hchoose : C' * D = C * ((N : ℝ) + 1) ^ n := by
    unfold C' C D
    rw [show ((N : ℝ) + 1) ^ n = ∏ _ : Fin n, ((N : ℝ) + 1) by simp,
      ← Finset.prod_mul_distrib, ← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro i _
    exact_mod_cast (Nat.choose_mul_succ_eq N (x i)).symm
  have hC' : C' = C * ((N : ℝ) + 1) ^ n / D := (eq_div_iff hd.ne').mpr hchoose
  rw [← exp_eq_exp, exp_profile_integer_form hn x hmean hN1,
    exp_profile_integer_form hn x hmean hN, hG, Nat.cast_succ]
  change C' * ((S : ℝ) ^ S * (G : ℝ) ^ G) / ((n : ℝ) * (N + 1)) ^ (n * (N + 1)) =
      C * ((S : ℝ) ^ S * (F : ℝ) ^ F) / ((n : ℝ) * N) ^ (n * N) ↔ _
  rw [hC']
  have hA : 0 < ((n : ℝ) * (N + 1)) ^ (n * (N + 1)) := by positivity
  have hB : 0 < ((n : ℝ) * N) ^ (n * N) := by positivity
  rw [div_eq_div_iff hA.ne' hB.ne']
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, div_eq_iff hd.ne']
  have hT : n * (N + 1) = n * N + n := by ring
  rw [hT, pow_add ((n : ℝ) * (N + 1)) (n * N) n, mul_pow (n : ℝ) (N + 1), mul_pow (n : ℝ) (N : ℝ),
    mul_pow (n : ℝ) (N + 1)]
  let K : ℝ := C * (S : ℝ) ^ S * (n : ℝ) ^ (n * N) * (N + 1 : ℝ) ^ n
  have hK : 0 < K := by dsimp [K]; positivity
  have H₁ : C * ((N : ℝ) + 1) ^ n * ((S : ℝ) ^ S * (G : ℝ) ^ G) *
      ((n : ℝ) ^ (n * N) * (N : ℝ) ^ (n * N)) =
      K * ((N : ℝ) ^ (n * N) * (G : ℝ) ^ G) := by dsimp [K]; ring
  have H₂ : (C * ((S : ℝ) ^ S * (F : ℝ) ^ F) *
      (((n : ℝ) ^ (n * N) * (N + 1 : ℝ) ^ (n * N)) *
        ((n : ℝ) ^ n * (N + 1 : ℝ) ^ n))) * D =
      K * ((N + 1 : ℝ) ^ (n * N) * (n : ℝ) ^ n * (F : ℝ) ^ F * D) := by
    dsimp [K]; ring
  rw [H₁, H₂, mul_right_inj' hK.ne']
  dsimp [D]
  exact_mod_cast (Iff.rfl :
    N ^ (n * N) * G ^ G = (N + 1) ^ (n * N) * n ^ n * F ^ F * ∏ i, (N + 1 - x i) ↔ _)

/-- An adjacent tie is impossible at a positive integer mean strictly below
the lower size. The comparison uses the valuation at every prime of the
successor size. -/
private theorem no_adjacent_tie_at_integer_mean {n N c : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hc : 0 < c) (hcN : c < N) (hmean : mean x = c) (hN : N ∈ feasible x) :
    profile x (N + 1) ≠ profile x N := by
  let S : ℕ := ∑ i, x i
  let t := N + 1
  let u := N - c
  let v := t - c
  let P : ℕ := ∏ i, (t - x i)
  have hμ : 0 < mean x := hmean.symm ▸ Nat.cast_pos.mpr hc
  have hs : S = n*c := by
    have hhn : (0 : ℝ) < n := by exact_mod_cast hn
    have H := (div_eq_iff hhn.ne').mp hmean
    have he : (S : ℝ) = (n : ℝ) * c := by
      rw [Nat.cast_sum, mul_comm]
      exact H
    exact_mod_cast he
  have hu : u ≠ 0 := (Nat.sub_pos_of_lt hcN).ne'
  have hv : v ≠ 0 := (Nat.sub_pos_of_lt (show c < t by dsimp [t]; omega)).ne'
  have hN' : N ≠ 0 := (hc.trans hcN).ne'
  have ht : t ≠ 0 := Nat.succ_ne_zero _
  have hP : P ≠ 0 := by
    apply Finset.prod_ne_zero_iff.mpr
    intro i _
    dsimp [t]
    have := hN i
    omega
  have hF : n*N-S = n*u := by rw [hs, ← Nat.mul_sub_left_distrib]
  have hG : n*N-S+n = n*v := by
    rw [hF, ← Nat.mul_succ]
    congr 1
    dsimp [t,u,v]
    omega
  intro htie
  have H := (adjacent_profile_eq_iff hn x hμ hN).mp htie
  change N^(n*N) * (n*N-S+n)^(n*N-S+n) =
    t^(n*N) * n^n * (n*N-S)^(n*N-S) * P at H
  rw [hG, hF] at H
  have hdiv : t ∣ v := by
    apply (Nat.factorization_le_iff_dvd ht hv).mp
    intro q
    by_cases heq : q = 1
    · subst q; simp
    by_cases hqt : q ∣ t
    · have hqN : ¬ q ∣ N := by
        intro hqN
        have h1 : q ∣ t - N := Nat.dvd_sub hqt hqN
        have he : t - N = 1 := by dsimp [t]; omega
        rw [he] at h1
        exact heq (Nat.dvd_one.mp h1)
      have hval := congrArg (fun z : ℕ ↦ z.factorization q) H
      simp only [Nat.factorization_mul (pow_ne_zero _ hN')
          (pow_ne_zero _ (mul_ne_zero hn.ne' hv)),
        Nat.factorization_mul (pow_ne_zero _ ht) (pow_ne_zero _ hn.ne'),
        Nat.factorization_mul (mul_ne_zero (pow_ne_zero _ ht) (pow_ne_zero _ hn.ne'))
          (pow_ne_zero _ (mul_ne_zero hn.ne' hu)),
        Nat.factorization_mul (mul_ne_zero
          (mul_ne_zero (pow_ne_zero _ ht) (pow_ne_zero _ hn.ne'))
          (pow_ne_zero _ (mul_ne_zero hn.ne' hu))) hP,
        Nat.factorization_pow, Nat.factorization_mul hn.ne' hu,
        Nat.factorization_mul hn.ne' hv, Finsupp.add_apply, Finsupp.smul_apply,
        nsmul_eq_mul, Nat.factorization_eq_zero_of_not_dvd hqN, mul_zero, zero_add] at hval
      change (n*v) * (n.factorization q + v.factorization q) =
        (n*N) * t.factorization q + n * n.factorization q +
          (n*u) * (n.factorization q + u.factorization q) + P.factorization q at hval
      have huv : v = u+1 := by dsimp [u,v,t]; omega
      have hvN : v ≤ N := by dsimp [v,t]; omega
      have hcanc : (n*N) * t.factorization q ≤ (n*v) * v.factorization q := by
        have hnvu : n*v = n*u+n := by rw [huv, Nat.mul_succ]
        have hsplit : (n*v) * (n.factorization q + v.factorization q) =
            (n*u) * n.factorization q + n * n.factorization q +
              (n*v)*v.factorization q := by rw [Nat.mul_add, hnvu, Nat.add_mul]
        rw [hsplit, Nat.mul_add] at hval
        omega
      have hmul := hcanc.trans (Nat.mul_le_mul_right (v.factorization q)
        (Nat.mul_le_mul_left n hvN))
      exact Nat.le_of_mul_le_mul_left (by simpa [Nat.mul_assoc] using hmul)
        (Nat.mul_pos hn (Nat.pos_of_ne_zero hN'))
    · simp [Nat.factorization_eq_zero_of_not_dvd hqt]
  have := Nat.le_of_dvd (Nat.pos_of_ne_zero hv) hdiv
  dsimp [v,t] at this
  omega

/-- The all-free profile reduction, with the integer outgoing comparison
and the conditional neighbor characterization. The strict middle
comparison is a hypothesis and fails for some samples
(`BP1BinomialPeaks.peaks_177`). The arithmetic tie exclusion is not proved
here. -/
theorem all_free_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let L := fun p : ℕ × ℝ ↦ sampleLikelihood x p.1 p.2
    let W := {p ∈ parameterDomain | IsMaxOn L parameterDomain p}
    let S : ℕ := ∑ i, x i
    ((∀ i, x i = 0) → W = {p ∈ parameterDomain | p.1 = 0 ∨ p.2 = 0}) ∧
    (∀ c : ℕ, 0 < c → (∀ i, x i = c) → W = {(c, 1)}) ∧
    (0 < mean x →
      (W.Nonempty ↔ variance x < mean x) ∧
      W = (fun N : ℕ ↦ (N, mean x / N)) ''
        {N ∈ feasible x | IsMaxOn (profile x) (feasible x) N} ∧
      (∀ N ∈ feasible x,
        let F := n * N - S
        let G := F + n
        let A := N ^ (n * N) * G ^ G
        let B := (N + 1) ^ (n * N) * n ^ n * F ^ F * ∏ i, (N + 1 - x i)
        (profile x (N + 1) ≤ profile x N ↔ A ≤ B) ∧
        (profile x (N + 1) = profile x N ↔ A = B)) ∧
      (∀ N ∈ feasible x, ∀ c : ℕ, 0 < c → c < N → mean x = c →
        profile x (N + 1) ≠ profile x N) ∧
      ((∀ a b c : ℕ, a ∈ feasible x → a < b → b < c →
          min (profile x a) (profile x c) < profile x b) →
        W = (fun N : ℕ ↦ (N, mean x / N)) ''
          {N ∈ feasible x | profile x (N + 1) ≤ profile x N ∧
            ∀ M ∈ feasible x, M + 1 = N → profile x M ≤ profile x N} ∧
        ∀ a b : ℕ, (a, mean x / a) ∈ W → (b, mean x / b) ∈ W →
          a < b → b = a + 1)) := by
  intro L W S
  obtain ⟨hz, hc, hp⟩ := Base7Binomial.all_free_maximizer_branches hn x
  refine ⟨hz, hc, fun hμ ↦ ?_⟩
  obtain ⟨hgraph, hex, _⟩ := hp hμ
  change W = _ at hgraph
  refine ⟨hex, hgraph, fun N hN ↦ ⟨Base7bBinomial.adjacent_profile_le_iff hn x hμ hN,
    adjacent_profile_eq_iff hn x hμ hN⟩, ?_, ?_⟩
  · exact fun N hN c hc hcN hmc ↦ no_adjacent_tie_at_integer_mean hn x hc hcN hmc hN
  · intro hmid
    obtain ⟨hnbr, hadj⟩ := Base7bBinomial.neighbor_test_of_strict_middle x hmid
    constructor
    · rw [hgraph]
      congr 1
      ext N
      exact and_congr_right (hnbr N)
    · rw [hgraph]
      rintro a b ⟨a',ha,ea⟩ ⟨b',hb,eb⟩ hab
      have ha' : a' = a := congrArg Prod.fst ea
      have hb' : b' = b := congrArg Prod.fst eb
      subst a'
      subst b'
      exact hadj a ha.1 b hb.1 hab ha.2 hb.2

end UnivariateML.D6Binomial

end
