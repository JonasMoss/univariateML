module

public import UnivariateML.Family.JoinsBinomialSize

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Real Filter
open scoped Topology

namespace UnivariateML.Discrete.Binomial

private theorem j5_binomial_power (s f : ℕ) {p : ℝ} (hp : p ∈ Icc 0 1) :
    p ^ s * (1 - p) ^ f = likelihood s f p := by
  by_cases hzero : p = 0
  · subst p
    cases s <;> simp [likelihood, Nat.cast_add_one_ne_zero]
  by_cases hone : p = 1
  · subst p
    cases f <;> simp [likelihood, Nat.cast_add_one_ne_zero]
  have hp₀ : 0 < p := lt_of_le_of_ne hp.1 (Ne.symm hzero)
  have hp₁ : 0 < 1 - p := sub_pos.mpr (lt_of_le_of_ne hp.2 hone)
  rw [likelihood, ite_eq_right (by simp [hzero, hone]), exp_add,
    ← log_pow, ← log_pow, exp_log (pow_pos hp₀ _), exp_log (pow_pos hp₁ _)]

private theorem j5_binomial_reduce {n m : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m)
    {p : ℝ} (hp : p ∈ Icc 0 1) :
    sampleLikelihood x m p =
      (∏ i, (m.choose (x i) : ℝ)) * likelihood (∑ i, (x i : ℝ))
        ((n : ℝ) * m - ∑ i, (x i : ℝ)) p := by
  unfold sampleLikelihood
  simp_rw [mul_assoc, Finset.prod_mul_distrib, Finset.prod_pow_eq_pow_sum]
  rw [j5_binomial_power _ _ hp, Nat.cast_sum, Nat.cast_sum]
  have hc (i : Fin n) : ((m - x i : ℕ) : ℝ) = (m : ℝ) - x i := Nat.cast_sub (hx i)
  simp_rw [hc]
  simp [Finset.sum_sub_distrib, nsmul_eq_mul]

/-- Atlas binomial, size, criterion and uniqueness. For compatible counts a
fit always exists. At size zero every probability maximizes, and at
positive size only the empirical proportion maximizes. -/
theorem j5_heldSize_classification {n m : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := sampleLikelihood x m
    (∃ p ∈ Icc (0 : ℝ) 1, IsMaxOn L (Icc 0 1) p) ∧
    ∀ p ∈ Icc (0 : ℝ) 1, IsMaxOn L (Icc 0 1) p ↔ m = 0 ∨ p = avg x / m := by
  intro L
  rcases Nat.eq_zero_or_pos m with rfl | hm
  · have hx' (i : Fin n) := Nat.eq_zero_of_le_zero (hx i)
    have hmax (p : ℝ) : IsMaxOn L (Icc 0 1) p := by
      intro q hq
      change sampleLikelihood x 0 q ≤ sampleLikelihood x 0 p
      simp [sampleLikelihood, hx']
    exact ⟨⟨0, ⟨le_rfl, zero_le_one⟩, hmax 0⟩, fun p _ ↦
      ⟨fun _ ↦ .inl rfl, fun _ ↦ hmax p⟩⟩
  · let S : ℝ := ∑ i, (x i : ℝ)
    let F : ℝ := (n : ℝ) * m - S
    have hs : 0 ≤ S := by dsimp [S]; positivity
    have hf : 0 ≤ F := by
      apply sub_nonneg.mpr
      exact (Finset.sum_le_sum fun i (_ : i ∈ Finset.univ) ↦
        Nat.cast_le.mpr (hx i) : S ≤ ∑ _ : Fin n, (m : ℝ)).trans_eq (by simp [nsmul_eq_mul])
    have ht : S + F = (n : ℝ) * m := by dsimp [F]; ring
    have hp : 0 < S + F := by rw [ht]; positivity
    have hq : S / (S + F) = avg x / m := by
      rw [ht, avg, div_div]
    have hmem : avg x / m ∈ Icc (0 : ℝ) 1 := by
      rw [← hq]
      exact ⟨div_nonneg hs hp.le, (div_le_one hp).mpr (le_add_of_nonneg_right hf)⟩
    have hc : 0 < ∏ i, (m.choose (x i) : ℝ) := Finset.prod_pos fun i _ ↦
      Nat.cast_pos.mpr (Nat.choose_pos (hx i))
    have hbest (p : ℝ) (hp' : p ∈ Icc (0 : ℝ) 1) :
        IsMaxOn L (Icc 0 1) p ↔ p = avg x / m := by
      rw [← hq, ← fixed_size_mle hs hf hp p hp']
      simp only [isMaxOn_iff]
      constructor <;> intro h q hq'
      · have hle := h q hq'
        dsimp only [L] at hle
        rw [j5_binomial_reduce x hx hq', j5_binomial_reduce x hx hp'] at hle
        exact le_of_mul_le_mul_left hle hc
      · dsimp only [L]
        rw [j5_binomial_reduce x hx hq', j5_binomial_reduce x hx hp']
        exact mul_le_mul_of_nonneg_left (h q hq') hc.le
    exact ⟨⟨_, hmem, (hbest _ hmem).mpr rfl⟩,
      fun p hp' ↦ by simpa only [hm.ne', false_or] using hbest p hp'⟩

/-- Atlas binomial, prob, criterion, failure and uniqueness. Interior
probability gives one or two adjacent maximizing sizes. At probability
zero all sizes maximize zero counts, and at probability one only the
common count is compatible and maximizing. -/
theorem j5_heldProbability_classification {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (p : ℝ) :
    (p ∈ Ioo 0 1 → ∃ r, compatible x r p ∧
      ∀ m, compatible x m p →
        (IsMaxOn (fun k ↦ sampleLikelihood x k p) {k | compatible x k p} m ↔
          m = r ∨ (m = r + 1 ∧ sizeIncrement x p r = 0))) ∧
    ((∀ i, x i = 0) ↔ ∃ m, compatible x m 0) ∧
    (∀ m, (∀ i, x i = 0) → compatible x m 0 ∧
      IsMaxOn (fun k ↦ sampleLikelihood x k 0) {k | compatible x k 0} m) ∧
    ((∃ c, ∀ i, x i = c) ↔ ∃ m, compatible x m 1) ∧
    (∀ c, (∀ i, x i = c) → ∀ m,
      (compatible x m 1 ∧
        IsMaxOn (fun k ↦ sampleLikelihood x k 1) {k | compatible x k 1} m) ↔ m = c) := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro hp
    let b := Finset.univ.sup x
    have hb (m : ℕ) : b ≤ m ↔ ∀ i, x i ≤ m := by
      simp [b, Finset.sup_le_iff]
    have hc (m : ℕ) : compatible x m p ↔ b ≤ m := by
      exact ⟨fun h ↦ (hb m).mpr h.1, fun h ↦ ⟨(hb m).mp h,
        fun he ↦ (hp.1.ne' he).elim, fun he ↦ (hp.2.ne he).elim⟩⟩
    obtain ⟨r, hr, hm⟩ := held_interior_size_mle x hn hp hb
    refine ⟨r, (hc r).mpr hr, fun m hcm ↦ ?_⟩
    rw [← hm m ((hc m).mp hcm)]
    constructor
    · intro h k hk
      have hck := (hc k).mpr hk
      have hp' : p ∈ Icc (0 : ℝ) 1 := ⟨hp.1.le, hp.2.le⟩
      have hposk := (sample_likelihood_pos_iff x hp').mpr hck
      have hposm := (sample_likelihood_pos_iff x hp').mpr hcm
      change sizeLogLik x p k ≤ sizeLogLik x p m
      rw [sizeLogLik_eq_log x hp hck.1, sizeLogLik_eq_log x hp hcm.1]
      exact Real.log_le_log hposk (h hck)
    · intro h k hk
      have hck : compatible x k p := hk
      have hp' : p ∈ Icc (0 : ℝ) 1 := ⟨hp.1.le, hp.2.le⟩
      have hposk := (sample_likelihood_pos_iff x hp').mpr hck
      have hposm := (sample_likelihood_pos_iff x hp').mpr hcm
      have hlog : sizeLogLik x p k ≤ sizeLogLik x p m := h ((hc k).mp hck)
      rw [sizeLogLik_eq_log x hp hck.1, sizeLogLik_eq_log x hp hcm.1] at hlog
      exact (Real.log_le_log_iff hposk hposm).mp hlog
  · exact ⟨fun h ↦ ⟨0, (zero_prob_compatible_iff x 0).mpr h⟩,
      fun ⟨m, h⟩ ↦ (zero_prob_compatible_iff x m).mp h⟩
  · intro m h
    have hm := (zero_prob_compatible_iff x m).mpr h
    refine ⟨hm, ?_⟩
    intro k hk
    change sampleLikelihood x k 0 ≤ sampleLikelihood x m 0
    rw [endpoint_sample_likelihood x (.inl rfl) hk,
      endpoint_sample_likelihood x (.inl rfl) hm]
  · exact ⟨fun ⟨c, h⟩ ↦ ⟨c, (one_prob_compatible_iff x c).mpr h⟩,
      fun ⟨m, h⟩ ↦ ⟨m, (one_prob_compatible_iff x m).mp h⟩⟩
  · intro c h m
    constructor
    · rintro ⟨hm, _⟩
      let i : Fin n := ⟨0, hn⟩
      exact ((one_prob_compatible_iff x m).mp hm i).symm.trans (h i)
    · rintro rfl
      have hm := (one_prob_compatible_iff x m).mpr h
      refine ⟨hm, ?_⟩
      intro k hk
      change sampleLikelihood x k 1 ≤ sampleLikelihood x m 1
      rw [endpoint_sample_likelihood x (.inr rfl) hk,
        endpoint_sample_likelihood x (.inr rfl) hm]

end UnivariateML.Discrete.Binomial


namespace UnivariateML.BinomialSize

/-- Atlas binomial, all free, criterion. All zeros attain on both
parameter axes. At positive mean, attainment is equivalent to strict
underdispersion. -/
theorem j5_joint_exists_iff {m : ℕ} (x : Fin m → ℕ) (hm : 0 < m) :
    let L := fun q : ℕ × ℝ ↦ Discrete.Binomial.sampleLikelihood x q.1 q.2
    ({q ∈ parameterDomain | IsMaxOn L parameterDomain q}.Nonempty ↔
      (∀ i, x i = 0) ∨ variance x < mean x) ∧
    ((∀ i, x i = 0) → ∀ q ∈ parameterDomain,
      IsMaxOn L parameterDomain q ↔ q.1 = 0 ∨ q.2 = 0) :=
  JoinsBinomialSize.all_free_criterion x hm

/-- Atlas binomial, all free, failure. At positive mean with variance at
least the mean, the Poisson likelihood is the unattained joint supremum.
The fitted-at-size likelihood tends to it as size grows. -/
theorem j5_joint_poisson_failure {m : ℕ} (x : Fin m → ℕ) (hm : 0 < m)
    (hmean : 0 < mean x) (hv : mean x ≤ variance x) :
    let L := fun q : ℕ × ℝ ↦ Discrete.Binomial.sampleLikelihood x q.1 q.2
    Tendsto (fun N : ℕ ↦ L (N, mean x / N)) atTop (𝓝 (exp (poissonLogLik x))) ∧
    IsLUB (L '' parameterDomain) (exp (poissonLogLik x)) ∧
    ∀ q ∈ parameterDomain, L q < exp (poissonLogLik x) := by
  intro L
  have hf (N : ℕ) (hN : N ∈ feasible x) : mean x / N ∈ Icc (0 : ℝ) 1 := by
    have hle : mean x ≤ N := Discrete.avg_le x hN
    exact ⟨div_nonneg hmean.le (hmean.trans_le hle).le, (div_le_one (hmean.trans_le hle)).mpr hle⟩
  let b := Finset.univ.sup x
  have hfeas : ∀ᶠ N in atTop, N ∈ feasible x :=
    (eventually_ge_atTop b).mono fun N hN i ↦
      (Finset.le_sup (f := x) (Finset.mem_univ i)).trans hN
  have ht : Tendsto (fun N : ℕ ↦ L (N, mean x / N)) atTop (𝓝 (exp (poissonLogLik x))) :=
    ((continuous_exp.continuousAt.tendsto.comp (profile_tendsto_poisson x hm))).congr'
      (hfeas.mono fun _ hN ↦ exp_profile_eq_sampleLikelihood x hm hmean hN)
  have hlt (q : ℕ × ℝ) (hq : q ∈ parameterDomain) : L q < exp (poissonLogLik x) := by
    by_cases hN : q.1 ∈ feasible x
    · have hmax := ((Discrete.Binomial.j5_heldSize_classification hm x hN).2 _
        (hf q.1 hN)).mpr (.inr rfl)
      calc
        L q ≤ L (q.1, mean x / q.1) := hmax hq.2
        _ = exp (profile x q.1) := (exp_profile_eq_sampleLikelihood x hm hmean hN).symm
        _ < exp (poissonLogLik x) := exp_lt_exp.mpr
          (profile_lt_poisson_of_overdispersion x hm hmean hv hN)
    · have hz : L q = 0 := by
        obtain ⟨i, hi⟩ := not_forall.mp hN
        apply Finset.prod_eq_zero (Finset.mem_univ i)
        simp [Nat.choose_eq_zero_of_lt (lt_of_not_ge hi)]
      rw [hz]
      exact exp_pos _
  refine ⟨ht, ⟨?_, ?_⟩, hlt⟩
  · rintro _ ⟨q, hq, rfl⟩
    exact (hlt q hq).le
  · intro y hy
    apply le_of_tendsto ht
    exact hfeas.mono fun N hN ↦ hy (mem_image_of_mem L
      (show (N, mean x / N) ∈ parameterDomain from ⟨mem_univ _, hf N hN⟩))

end UnivariateML.BinomialSize

end
