module

public import UnivariateML.Family.HeldSweepNegBinomial
public import UnivariateML.Family.CountFit
import Mathlib.Tactic

set_option linter.style.header false
set_option exponentiation.threshold 2200

/-!
# Negative-binomial probability fit at held binary64 size

The input size word can denote a fraction or either signed zero. A positive
count rules out zero size. The probability domain includes one, including
when the real interior estimate rounds up to this endpoint.

## Deviations
The executable model computes sums and products in mathematical integers,
with the native signed count and unsigned sample length ranges. It does not
verify compiled C++ execution, representation or environment checks.
-/

@[expose] public section

namespace UnivariateML.NegBinomial.WordFit

open Set Generic.Binary64 Generic.ScalarFit
open CountFit (counts)

variable {n : ℕ}

def Valid (x : Fin n → ℤ) (size : ℕ) : Prop :=
  CountFit.Valid .poisson x ∧ finite size ∧ 0 ≤ coord size ∧
    (coord size = 0 → ∀ i, x i = 0)

instance (x : Fin n → ℤ) (size : ℕ) : Decidable (Valid x size) := by
  unfold Valid finite
  infer_instance

def mass (n size : ℕ) : ℕ := (coord size).toNat * n

def denominator (x : Fin n → ℤ) (size : ℕ) : ℕ :=
  mass n size + CountFit.total x * 2 ^ 1074

def fit (x : Fin n → ℤ) (size : ℕ) : Result :=
  if Valid x size then
    if coord size = 0 then .multiple
    else ratio (mass n size * 2 ^ 1075) (denominator x size) false
  else .invalid

/-- On admissible samples this includes the likelihood at the closed endpoint. -/
noncomputable def likelihood (y : Fin n → ℕ) (r p : ℝ) : ℝ :=
  if mean y = 0 then zeroLikelihood n r p
  else if p = 1 then 0 else Real.exp (logLik y r p)

private theorem optimum {r : ℝ} (hn : 0 < n) (hr : 0 < r) (y : Fin n → ℕ) :
    ∀ p, p ∈ Ioc (0 : ℝ) 1 ∧ IsMaxOn (likelihood y r) (Ioc 0 1) p ↔ p = prob y r := by
  have hm : 0 ≤ mean y := by unfold mean total; positivity
  intro p
  rcases hm.eq_or_lt with hz | h
  · have eq : prob y r = 1 := by rw [prob, ← hz, add_zero, div_self hr.ne']
    have ll : likelihood y r = zeroLikelihood n r := by
      funext t
      rw [likelihood, ite_eq_left hz.symm]
    rw [eq, ll]
    constructor
    · rintro ⟨hp, hmax⟩
      exact ((HeldSweepNegBinomial.held_size_zero_data hn hr.le hp).mp hmax).resolve_left hr.ne'
    · rintro rfl
      have hp : (1 : ℝ) ∈ Ioc (0 : ℝ) 1 := ⟨zero_lt_one, le_rfl⟩
      exact ⟨hp, (HeldSweepNegBinomial.held_size_zero_data hn hr.le hp).mpr (.inr rfl)⟩
  · obtain ⟨hp, best⟩ := heldSize hn h hr
    have strict (q : ℝ) (hq : q ∈ Ioc (0 : ℝ) 1) (hne : q ≠ prob y r) :
        likelihood y r q < likelihood y r (prob y r) := by
      rw [likelihood, likelihood, ite_eq_right h.ne', ite_eq_right h.ne', ite_eq_right hp.2.ne]
      rcases hq.2.eq_or_lt with he | he
      · rw [ite_eq_left he]
        exact Real.exp_pos _
      · rw [ite_eq_right he.ne]
        exact Real.exp_lt_exp.mpr (best q ⟨hq.1, he⟩ hne)
    constructor
    · rintro ⟨hq, hmax⟩
      by_contra hne
      exact (strict p hq hne).not_ge (hmax ⟨hp.1, hp.2.le⟩)
    · rintro rfl
      refine ⟨⟨hp.1, hp.2.le⟩, ?_⟩
      intro q hq
      by_cases he : q = prob y r
      · exact le_of_eq (congrArg (likelihood y r) he)
      · exact (strict q hq he).le

private theorem decoded_grid (size : ℕ) :
    decode size * 2 ^ 1074 = (coord size : ℝ) := by
  rw [decode, mul_assoc, mul_comm 2 unit, mul_assoc unit, ← pow_succ', unit,
    inv_mul_cancel₀ (by positivity), mul_one]

private theorem scaled_probability {x : Fin n → ℤ} {size : ℕ} (hn : 0 < n)
    (hs : 0 < coord size) (hr : 0 < decode size) :
    prob (counts x) (decode size) * denominator x size = (mass n size : ℝ) := by
  have hmass : (mass n size : ℝ) = decode size * 2 ^ 1074 * n := by
    rw [decoded_grid, mass, Nat.cast_mul, ← Int.cast_natCast, Int.toNat_of_nonneg hs.le]
  have ht : (CountFit.total x : ℝ) = mean (counts x) * n := by
    rw [mean, div_mul_cancel₀ _ (by positivity : (n : ℝ) ≠ 0), CountFit.total, Nat.cast_sum]
    rfl
  have hm : 0 ≤ mean (counts x) := by unfold mean total; positivity
  rw [prob, denominator, Nat.cast_add, Nat.cast_mul, Nat.cast_pow, Nat.cast_ofNat, ht,
    hmass, div_mul_eq_mul_div, div_eq_iff (by positivity)]
  ring

def Correct (x : Fin n → ℤ) (size : ℕ) (out : Result) : Prop :=
  if Valid x size then
    let r := decode size
    let y := counts x
    if r = 0 then
      (∀ i, x i = 0) ∧ out = .multiple ∧
        ∀ p ∈ Ioc (0 : ℝ) 1, IsMaxOn (likelihood y r) (Ioc 0 1) p
    else CountFit.Unique (likelihood y r) (Ioc 0 1) (prob y r) false out
  else out = .invalid

theorem fit_correct (x : Fin n → ℤ) (size : ℕ) : Correct x size (fit x size) := by
  unfold Correct fit
  by_cases h : Valid x size
  · rw [ite_eq_left h, ite_eq_left h]
    have hn := h.1.1
    rcases h.2.2.1.eq_or_lt with hz | hs
    · have hr : decode size = 0 := by rw [decode, ← hz, Int.cast_zero, zero_mul]
      have hzero := h.2.2.2 hz.symm
      have hm : mean (counts x) = 0 := by simp [mean, total, counts, hzero]
      simp only [hr, ite_true, ite_eq_left hz.symm]
      refine ⟨hzero, trivial, fun p hp ↦ ?_⟩
      have ll : likelihood (counts x) 0 = zeroLikelihood n 0 := by
        funext t
        rw [likelihood, ite_eq_left hm]
      rw [ll]
      exact (HeldSweepNegBinomial.held_size_zero_data hn le_rfl hp).mpr (.inl rfl)
    · have hr : 0 < decode size := by
        have := unit_pos
        unfold decode
        positivity
      have hd : 0 < denominator x size :=
        Nat.add_pos_left (Nat.mul_pos (Int.pos_iff_toNat_pos.mp hs) hn) _
      have best := optimum hn hr (counts x)
      have hp := ((best _).mpr rfl).1
      simp only [ite_eq_right hr.ne', ite_eq_right hs.ne']
      exact ⟨best, CountFit.round_ratio false hd hp.1.le (scaled_probability hn hs hr)
        (hp.2.trans (by norm_num))⟩
  · rw [ite_eq_right h, ite_eq_right h]

theorem domain_flag {x : Fin n → ℤ} {size w : ℕ} {ok : Bool}
    (h : fit x size = .certified w ok) : ok = true ↔ decode w ∈ Ioc (0 : ℝ) 1 := by
  have hc := fit_correct x size
  rw [h] at hc
  unfold Correct at hc
  split at hc
  · dsimp only at hc
    split at hc
    · exact nomatch hc.2.1
    · have hv := ((hc.1 _).mpr rfl).1
      obtain ⟨hr, ho⟩ := hc.2.1
      have hb := CountFit.rounded_le_one hv.1.le hv.2 hr
      exact ⟨fun he ↦ ⟨(ho.mp he).resolve_left Bool.false_ne_true, hb⟩,
        fun hm ↦ ho.mpr (.inr hm.1)⟩
  · exact nomatch hc

end UnivariateML.NegBinomial.WordFit
