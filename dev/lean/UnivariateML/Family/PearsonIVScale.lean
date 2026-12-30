module

public import UnivariateML.Family.PearsonIV
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV with held shapes and free scale

For each candidate location, use the closest observed value as a center.
For data away from that center, half their distance from the center is a
uniform lower bound on their distance from the candidate. This controls
small scales even when location and scale move together.

## Deviations

The strict multiplicity condition suffices for attainment for arbitrary
fixed skew and power greater than one half. The critical equality and
optimization over the shape parameters are separate questions.
-/

@[expose] public section

open Real Set

namespace UnivariateML.PearsonIV

noncomputable section

variable {n : ℕ} {μ σ m ν : ℝ}

def margin (x : Fin n → ℝ) (a m : ℝ) :=
  2 * m * (Finset.univ.filter fun i ↦ x i ≠ a).card - n

def ceilingTerm (m ν : ℝ) := π / 2 * |ν| - log (normalizer m ν)

def cost (m ν a y : ℝ) :=
  ceilingTerm m ν - if y ≠ a then m * log (((y - a) / 2) ^ 2) else 0

theorem density_upper (y μ ν m σ : ℝ) :
    logDensity μ σ m ν y ≤ ceilingTerm m ν - log σ -
      m * log (1 + ((y - μ) / σ) ^ 2) := by
  have ht := (neg_le_abs _).trans (arctan_mul_bound ((y - μ) / σ) ν)
  unfold logDensity tilt ceilingTerm
  linarith

theorem near_upper (x : Fin n → ℝ) (a μ ν : ℝ) {m σ : ℝ} (hm : 1 / 2 < m) (hs : 0 < σ)
    (ha : ∀ i, |x i - a| ≤ 2 * |x i - μ|) :
    logLik x μ σ m ν ≤ (∑ i, cost m ν a (x i)) + margin x a m * log σ := by
  have h (i : Fin n) : logDensity μ σ m ν (x i) ≤ cost m ν a (x i) +
      (if x i ≠ a then (1 : ℝ) else 0) * (2 * m * log σ) - log σ := by
    apply (density_upper (x i) μ ν m σ).trans
    unfold cost
    by_cases he : x i = a
    · rw [ite_eq_right (not_not.mpr he), ite_eq_right (not_not.mpr he), zero_mul, sub_zero,
        add_zero]
      exact sub_le_self _ (mul_nonneg (by linarith) (log_nonneg
        (le_add_of_nonneg_right (sq_nonneg _))))
    · rw [ite_eq_left he, ite_eq_left he, one_mul]
      have hsq : ((x i - a) / 2) ^ 2 ≤ (x i - μ) ^ 2 := by
        have h := pow_le_pow_left₀ (abs_nonneg _) (ha i) 2
        rw [sq_abs, mul_pow, sq_abs] at h
        linarith
      have hp : 0 < ((x i - a) / 2) ^ 2 :=
        sq_pos_of_ne_zero (div_ne_zero (sub_ne_zero.mpr he) (by norm_num))
      have hlog := log_le_log (div_pos hp (sq_pos_of_pos hs))
        (show ((x i - a) / 2) ^ 2 / σ ^ 2 ≤ 1 + ((x i - μ) / σ) ^ 2 by
          rw [div_pow (x i - μ)]
          exact (div_le_div_of_nonneg_right hsq (sq_nonneg σ)).trans
            (le_add_of_nonneg_left zero_le_one))
      rw [log_div hp.ne' (by positivity), log_pow σ, Nat.cast_ofNat] at hlog
      linarith only [mul_le_mul_of_nonneg_left hlog (show 0 ≤ m by linarith)]
  have hh := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i)
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul,
    Finset.sum_boole, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hh
  unfold logLik margin
  exact hh.trans_eq (by ring)

theorem one_upper (x : Fin n → ℝ) (μ ν : ℝ) {m σ : ℝ} (hm : 1 / 2 < m) (j : Fin n) :
    logLik x μ σ m ν ≤ n * (ceilingTerm m ν - log σ) -
      m * log (1 + ((x j - μ) / σ) ^ 2) := by
  have h := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ density_upper (x i) μ ν m σ)
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at h
  apply h.trans
  exact sub_le_sub_left (Finset.single_le_sum (f := fun i ↦
    m * log (1 + ((x i - μ) / σ) ^ 2)) (fun _ _ ↦ mul_nonneg (by linarith)
      (log_nonneg (le_add_of_nonneg_right (sq_nonneg _)))) (Finset.mem_univ j)) _

theorem upper_set_bounds (hn : 0 < n) (x a : Fin n → ℝ) (ν B : ℝ)
    (hm : 1 / 2 < m) (hmargin : ∀ j, 0 < margin x (a j) m) :
    ∃ l u M : ℝ, 0 < l ∧ ∀ μ σ : ℝ, 0 < σ →
      (∃ j, ∀ i, |x i - a j| ≤ 2 * |x i - μ|) →
      B ≤ logLik x μ σ m ν → |μ| ≤ M ∧ σ ∈ Icc l u := by
  let j : Fin n := ⟨0,hn⟩
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hm' : 0 < m := by linarith
  let bound (k : Fin n) :=
    (B - ∑ i, cost m ν (a k) (x i)) / margin x (a k) m
  obtain ⟨l,hl⟩ := (finite_range bound).bddBelow
  let u := ceilingTerm m ν - B / n
  let w := (n * (ceilingTerm m ν - l) - B) / m
  refine ⟨exp l, exp u, |x j| + exp w * exp u, exp_pos _, ?_⟩
  rintro μ σ hs ⟨k,hk⟩ hB
  have hsmall := hB.trans (near_upper x _ _ _ hm hs hk)
  have hlo : l ≤ log σ := by
    apply (show l ≤ bound k from hl (mem_range_self k)).trans
    exact (div_le_iff₀ (hmargin k)).mpr (by linarith only [hsmall])
  have hlarge := hB.trans (one_upper x _ _ hm j)
  have hup : log σ ≤ u := by
    have hpos := mul_nonneg hm'.le (log_nonneg
      (le_add_of_nonneg_right (sq_nonneg ((x j - μ) / σ))))
    unfold u
    rw [le_sub_comm, div_le_iff₀ hn']
    linarith only [hpos, hlarge]
  have hσ := (log_le_iff_le_exp hs).mp hup
  refine ⟨?_, (le_log_iff_exp_le hs).mp hlo, hσ⟩
  have hlog : log (1 + ((x j - μ) / σ)^2) ≤ w := by
    apply (le_div_iff₀ hm').mpr
    linarith only [hlarge, mul_le_mul_of_nonneg_left hlo hn'.le]
  have hw : |(x j - μ) / σ| ≤ exp w := by
    apply le_trans _ ((log_le_iff_le_exp (by positivity)).mp hlog)
    exact abs_le.mpr ⟨by nlinarith [sq_nonneg ((x j - μ) / σ + 1)],
      by nlinarith [sq_nonneg ((x j - μ) / σ - 1)]⟩
  rw [abs_div, abs_of_pos hs] at hw
  have hdist := ((div_le_iff₀ hs).mp hw).trans
    (mul_le_mul_of_nonneg_left hσ (exp_pos w).le)
  calc
    |μ| = |x j - (x j - μ)| := by ring_nf
    _ ≤ |x j| + |x j - μ| := abs_sub _ _
    _ ≤ _ := add_le_add_right hdist _

/-- The same compact set argument works for known or free location. -/
theorem attained_on (hn : 0 < n) (x a : Fin n → ℝ) (ν : ℝ)
    (hm : 1 / 2 < m) (hmargin : ∀ j, 0 < margin x (a j) m)
    {C : Set ℝ} (hc : IsClosed C) (hne : C.Nonempty)
    (ha : ∀ μ ∈ C, ∃ j, ∀ i, |x i - a j| ≤ 2 * |x i - μ|) :
    ∃ μ ∈ C, ∃ σ : ℝ, 0 < σ ∧ ∀ b ∈ C, ∀ t : ℝ, 0 < t →
      logLik x b t m ν ≤ logLik x μ σ m ν := by
  obtain ⟨z,hz⟩ := hne
  let B := logLik x z 1 m ν
  obtain ⟨l,u,M,hl,hbound⟩ := upper_set_bounds hn x a ν B hm hmargin
  let K := (Icc (-M) M ∩ C) ×ˢ Icc l u
  have hk : IsCompact K := (isCompact_Icc.inter_right hc).prod isCompact_Icc
  have hmem {b t : ℝ} (hb : b ∈ C) (ht : 0 < t) (h : B ≤ logLik x b t m ν) :
      (b,t) ∈ K := by
    obtain ⟨hμ,hσ⟩ := hbound b t ht (ha b hb) h
    exact ⟨⟨abs_le.mp hμ,hb⟩,hσ⟩
  have hp := hmem hz zero_lt_one le_rfl
  have hcont : ContinuousOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2 m ν) K := by
    apply continuousOn_finsetSum
    intro i _ p h
    have hs : 0 < p.2 := hl.trans_le h.2.1
    apply ContinuousAt.continuousWithinAt
    unfold logDensity tilt
    fun_prop (disch := positivity)
  obtain ⟨p,hp',hmax⟩ := hk.exists_isMaxOn ⟨_,hp⟩ hcont
  have htop (q : ℝ × ℝ) (hq : q ∈ K) :
      logLik x q.1 q.2 m ν ≤ logLik x p.1 p.2 m ν := @hmax q hq
  refine ⟨p.1,hp'.1.2,p.2,hl.trans_le hp'.2.1,fun b hb t ht ↦ ?_⟩
  rcases le_total B (logLik x b t m ν) with h | h
  · exact htop (b,t) (hmem (b := b) (t := t) hb ht h)
  · exact h.trans (htop (z,1) hp)

theorem loc_scale_attained (hn : 0 < n) (x : Fin n → ℝ) (ν : ℝ)
    (hm : 1 / 2 < m) (hmargin : ∀ j, 0 < margin x (x j) m) :
    ∃ μ σ : ℝ, 0 < σ ∧ ∀ b t : ℝ, 0 < t → logLik x b t m ν ≤ logLik x μ σ m ν := by
  have ha (μ : ℝ) (_ : μ ∈ (univ : Set ℝ)) :
      ∃ j, ∀ i, |x i - x j| ≤ 2 * |x i - μ| := by
    obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i - μ|)
      ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    refine ⟨j, fun i ↦ ?_⟩
    have h := abs_sub (x i - μ) (x j - μ)
    rw [sub_sub_sub_cancel_right] at h
    linarith [hj i (Finset.mem_univ i)]
  obtain ⟨b,_,t,ht,h⟩ := attained_on hn x x ν hm hmargin isClosed_univ univ_nonempty ha
  exact ⟨b,t,ht,fun a ↦ h a (mem_univ _)⟩

theorem scale_attained (hn : 0 < n) (x : Fin n → ℝ) (μ ν : ℝ)
    (hm : 1 / 2 < m) (hmargin : 0 < margin x μ m) :
    ∃ σ : ℝ, 0 < σ ∧ IsMaxOn (fun t ↦ logLik x μ t m ν) (Ioi 0) σ := by
  have ha (b : ℝ) (hb : b ∈ ({μ} : Set ℝ)) :
      ∃ j : Fin n, ∀ i, |x i - μ| ≤ 2 * |x i - b| := by
    rw [mem_singleton_iff] at hb
    subst b
    exact ⟨⟨0,hn⟩,fun i ↦ by linarith [abs_nonneg (x i - μ)]⟩
  obtain ⟨b,hb,t,ht,h⟩ := attained_on hn x (fun _ ↦ μ) ν hm (fun _ ↦ hmargin)
    isClosed_singleton (singleton_nonempty _) ha
  rw [mem_singleton_iff] at hb
  subst b
  exact ⟨t,ht,fun u hu ↦ h μ rfl u hu⟩

private theorem shrink_symmetric (y μ : ℝ) {σ m : ℝ} (hs : 0 < σ) (hm : 1 / 2 < m) :
    logDensity μ σ m 0 y + (log 2 -
        (if y ≠ μ then (1 : ℝ) else 0) * (2 * m * log 2)) ≤
      logDensity μ (σ / 2) m 0 y ∧
    (y ≠ μ → logDensity μ σ m 0 y + (log 2 -
        (if y ≠ μ then (1 : ℝ) else 0) * (2 * m * log 2)) <
      logDensity μ (σ / 2) m 0 y) := by
  unfold logDensity tilt
  rw [log_div hs.ne' (by norm_num : (2:ℝ) ≠ 0)]
  by_cases he : y = μ
  · simp [he]
    linarith
  have hl := log_lt_log (show 0 < 1 + ((y - μ) / (σ / 2)) ^ 2 by positivity)
    (show 1 + ((y - μ) / (σ / 2)) ^ 2 < 2 ^ 2 * (1 + ((y - μ) / σ) ^ 2) by
      rw [show (y - μ) / (σ / 2) = 2 * ((y - μ) / σ) by field_simp]
      nlinarith)
  rw [log_mul (by norm_num) (by positivity), log_pow, Nat.cast_ofNat] at hl
  have h := mul_lt_mul_of_pos_left hl (show 0 < m by linarith)
  simp only [ite_eq_left he, one_mul, mul_zero]
  constructor
  · linarith only [h]
  · intro _
    linarith only [h]

/-- At zero skew, equality in the collapse threshold is unattained when
the location is held. Thus positivity of the margin is necessary too. -/
theorem symmetric_scale_iff (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) (hm : 1 / 2 < m) :
    (∃ σ : ℝ, 0 < σ ∧ IsMaxOn (fun t ↦ logLik x μ t m 0) (Ioi 0) σ) ↔
      0 < margin x μ m := by
  refine ⟨?_,scale_attained hn x μ 0 hm⟩
  rintro ⟨σ,hs,hmax⟩
  apply sub_pos.mpr
  by_contra! hbad
  rcases hbad.eq_or_lt with he | h
  · have hd : 0 < (Finset.univ.filter fun i ↦ x i ≠ μ).card := by
      by_contra! h
      rw [Nat.eq_zero_of_le_zero h, Nat.cast_zero, mul_zero] at he
      exact (show (0 : ℝ) < n by exact_mod_cast hn).ne he
    obtain ⟨i,hi⟩ := Finset.card_pos.mp hd
    have hsum := Finset.sum_lt_sum (s := Finset.univ)
      (fun j _ ↦ (shrink_symmetric (x j) μ hs hm).1)
      ⟨i,Finset.mem_univ i,(shrink_symmetric (x i) μ hs hm).2 (Finset.mem_filter.mp hi).2⟩
    rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.sum_mul,
      Finset.sum_boole, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul] at hsum
    have heq := congrArg (fun z : ℝ ↦ z * log 2) he
    have hle : logLik x μ (σ / 2) m 0 ≤ logLik x μ σ m 0 :=
      hmax (show σ / 2 ∈ Ioi (0 : ℝ) from half_pos hs)
    unfold logLik at hle
    linarith only [hsum,hle,heq]
  · obtain ⟨t,ht,hgt⟩ := scale_unbounded x μ 0 hm h (logLik x μ σ m 0)
    exact hgt.not_ge (hmax ht)

end
end UnivariateML.PearsonIV
end
