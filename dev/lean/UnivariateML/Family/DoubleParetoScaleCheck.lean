module

public import UnivariateML.Family.DoublePareto
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact scale maximizers for double Pareto with both rates held

The two strict count inequalities rule out scales outside the reported
interval. The two weak inequalities establish optimality throughout it.

## Deviations

The result covers positive finite data and rates only. Endpoints are
exact binary64 values, including when they coincide.
-/

@[expose] public section
namespace UnivariateML.DoublePareto.ScaleCheck

open Real Set Generic.Binary64
open Weibull.Check (rational cast_rational)

variable {n a b lo hi : ℕ} {xs : Fin n → ℕ}

def below (xs : Fin n → ℕ) (s : ℕ) :=
  (Finset.univ.filter fun i ↦ rational (xs i) < rational s).card

def through (xs : Fin n → ℕ) (s : ℕ) :=
  (Finset.univ.filter fun i ↦ rational (xs i) ≤ rational s).card

def Valid (w : ℕ) := finite w ∧ 0 < rational w

def Accept (xs : Fin n → ℕ) (a b lo hi : ℕ) :=
  0 < n ∧ Valid a ∧ Valid b ∧ Valid lo ∧ Valid hi ∧ (∀ i, Valid (xs i)) ∧
  rational lo ≤ rational hi ∧
  (rational a + rational b) * below xs lo < rational b * n ∧
  rational b * n ≤ (rational a + rational b) * through xs lo ∧
  (rational a + rational b) * below xs hi ≤ rational b * n ∧
  rational b * n < (rational a + rational b) * through xs hi

instance (xs : Fin n → ℕ) (a b lo hi : ℕ) : Decidable (Accept xs a b lo hi) := by
  unfold Accept Valid finite
  infer_instance

private theorem Valid.pos {w : ℕ} (h : Valid w) : 0 < decode w := by
  rw [← cast_rational]
  exact Rat.cast_pos.mpr h.2

private theorem interval (z : Fin n → ℝ) (hn : 0 < n) {u v l r : ℝ}
    (hu : 0 < u) (hv : 0 < v)
    (hl : (u + v) * countBelow z l < v * n) (hl' : v * n ≤ (u + v) * countAtOrBelow z l)
    (hr : (u + v) * countBelow z r ≤ v * n) (hr' : v * n < (u + v) * countAtOrBelow z r)
    (s : ℝ) : IsMaxOn (fun c ↦ logLik z c u v) univ s ↔ s ∈ Icc l r := by
  rw [held_rates_maximizers z hn hu hv]
  have step {c d : ℝ} (h : c < d) :
      (u + v) * countAtOrBelow z c ≤ (u + v) * countBelow z d := by
    apply mul_le_mul_of_nonneg_left _ (add_pos hu hv).le
    rw [Nat.cast_le]
    exact Finset.card_le_card (Finset.monotone_filter_right _ fun i _ hi ↦ hi.trans_lt h)
  constructor
  · rintro ⟨h1, h2⟩
    exact ⟨le_of_not_gt fun h ↦ hl.not_ge (h2.trans (step h)),
      le_of_not_gt fun h ↦ hr'.not_ge ((step h).trans h1)⟩
  · rintro ⟨h1, h2⟩
    constructor
    · refine le_trans ?_ hr
      apply mul_le_mul_of_nonneg_left _ (add_pos hu hv).le
      rw [Nat.cast_le]
      exact Finset.card_le_card (Finset.monotone_filter_right _ fun i _ hi ↦ hi.trans_le h2)
    · refine le_trans hl' ?_
      apply mul_le_mul_of_nonneg_left _ (add_pos hu hv).le
      rw [Nat.cast_le]
      exact Finset.card_le_card (Finset.monotone_filter_right _ fun i _ hi ↦ hi.trans h1)

private theorem log_counts (hx : ∀ i, Valid (xs i)) {s : ℕ} (hs : Valid s) :
    countBelow (fun i ↦ log (decode (xs i))) (log (decode s)) = below xs s ∧
    countAtOrBelow (fun i ↦ log (decode (xs i))) (log (decode s)) = through xs s := by
  constructor
  · unfold countBelow below
    congr 1
    apply Finset.filter_congr
    intro i _
    rw [log_lt_log_iff (hx i).pos hs.pos, ← cast_rational, ← cast_rational, Rat.cast_lt]
  · unfold countAtOrBelow through
    congr 1
    apply Finset.filter_congr
    intro i _
    rw [log_le_log_iff (hx i).pos hs.pos, ← cast_rational, ← cast_rational, Rat.cast_le]

theorem Accept.correct (h : Accept xs a b lo hi) :
    0 < decode lo ∧ decode lo ≤ decode hi ∧ ∀ s : ℝ,
    (0 < s ∧ IsMaxOn (fun t ↦ mean (fun i ↦ logDensity (decode (xs i)) t (decode a) (decode b)))
      (Ioi 0) s) ↔ s ∈ Icc (decode lo) (decode hi) := by
  obtain ⟨hn, ha, hb, hl, hr, hx, hle, h1, h2, h3, h4⟩ := h
  have le : decode lo ≤ decode hi := by
    rw [← cast_rational, ← cast_rational]
    exact Rat.cast_le.mpr hle
  refine ⟨hl.pos, le, fun s ↦ ?_⟩
  by_cases hs : 0 < s
  · let z := fun i ↦ log (decode (xs i))
    have e := interval z hn ha.pos hb.pos (l := log (decode lo)) (r := log (decode hi))
    obtain ⟨l1, l2⟩ := log_counts hx hl
    obtain ⟨r1, r2⟩ := log_counts hx hr
    unfold z at e
    rw [l1, l2, r1, r2, ← cast_rational a, ← cast_rational b] at e
    specialize e (by exact_mod_cast h1) (by exact_mod_cast h2)
      (by exact_mod_cast h3) (by exact_mod_cast h4) (log s)
    rw [cast_rational, cast_rational, mem_Icc, log_le_log_iff hl.pos hs,
      log_le_log_iff hs hr.pos] at e
    rw [and_iff_right hs, mem_Icc, ← e]
    have eq (t : ℝ) (ht : 0 < t) :=
      mean_logDensity_eq (x := fun i ↦ decode (xs i)) hn (fun i ↦ (hx i).pos)
        ht (decode a) (decode b)
    constructor
    · intro hm d _
      have hd := hm (show exp d ∈ Ioi (0 : ℝ) from exp_pos d)
      simp only [mem_ofPred_eq] at hd
      rw [eq _ (exp_pos d), eq _ hs, sub_le_sub_iff_right, log_exp] at hd
      exact hd
    · intro hm t ht
      simp only [mem_ofPred_eq]
      rw [eq _ ht, eq _ hs, sub_le_sub_iff_right]
      exact hm (mem_univ (log t))
  · exact iff_of_false (fun h ↦ hs h.1) (fun h ↦ hs (hl.pos.trans_le h.1))

end UnivariateML.DoublePareto.ScaleCheck
