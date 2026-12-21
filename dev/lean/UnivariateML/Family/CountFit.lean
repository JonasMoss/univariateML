module

public import UnivariateML.Generic.ScalarFit
public import UnivariateML.Family.Discrete
import Mathlib.Tactic

set_option linter.style.header false
set_option exponentiation.threshold 2200

/-!
# Binary64 fits from signed integer counts

Poisson rate, geometric success probability and binomial success probability
at held integer size. The likelihood functions are the per-observation
reduced objectives in `Discrete`, including their boundary conventions.

## Deviations
The model takes mathematical integers, checking the nonnegative int64
range and nonempty uint64 sample size. Sums and products are unbounded
naturals. The proof concerns this executable model, without a refinement
claim for C++ representation, machine arithmetic or environment checks.
-/

@[expose] public section

namespace UnivariateML.CountFit

open Set Discrete Generic.ScalarFit Generic.Binary64

variable {n : ℕ}

inductive Family where
  | poisson
  | geometric
  | binomial (size : ℤ)
  deriving DecidableEq, Repr

def Valid (f : Family) (x : Fin n → ℤ) : Prop :=
  0 < n ∧ n < 2 ^ 64 ∧ (∀ i, 0 ≤ x i ∧ x i < 2 ^ 63) ∧
    match f with
    | .binomial m => 0 ≤ m ∧ m < 2 ^ 63 ∧ ∀ i, x i ≤ m
    | _ => True

instance (f : Family) (x : Fin n → ℤ) : Decidable (Valid f x) := by
  cases f <;> unfold Valid <;> dsimp only <;> infer_instance

def counts (x : Fin n → ℤ) (i : Fin n) : ℕ := (x i).toNat

def total (x : Fin n → ℤ) : ℕ := ∑ i, counts x i

def fit (f : Family) (x : Fin n → ℤ) : Result :=
  if Valid f x then
    match f with
    | .poisson => ratio (total x * 2 ^ 1075) n true
    | .geometric => ratio (n * 2 ^ 1075) (n + total x) false
    | .binomial m =>
      if m = 0 then .multiple else ratio (total x * 2 ^ 1075) (n * m.toNat) true
  else .invalid

def Unique (ll : ℝ → ℝ) (domain : Set ℝ) (v : ℝ) (allowZero : Bool) (r : Result) : Prop :=
  (∀ p, p ∈ domain ∧ IsMaxOn ll domain p ↔ p = v) ∧
    Rounded v allowZero r ∧ r ≠ .overflow

def Correct (f : Family) (x : Fin n → ℤ) (r : Result) : Prop :=
  if Valid f x then
    let a := avg (counts x)
    match f with
    | .poisson => Unique (Poisson.likelihood a) (Ici 0) a true r
    | .geometric => Unique (Geometric.likelihood a) (Ioc 0 1) (1 / (1+a)) false r
    | .binomial m =>
      let ll := Binomial.likelihood a (m.toNat - a)
      if m = 0 then r = .multiple ∧ ∀ p ∈ Icc (0 : ℝ) 1, IsMaxOn ll (Icc 0 1) p
      else Unique ll (Icc 0 1) (a / m.toNat) true r
  else r = .invalid

theorem unique_of_mem {ll : ℝ → ℝ} {s : Set ℝ} {v : ℝ} (hv : v ∈ s)
    (h : ∀ p ∈ s, IsMaxOn ll s p ↔ p = v) :
    ∀ p, p ∈ s ∧ IsMaxOn ll s p ↔ p = v := by
  intro p
  exact ⟨fun hp ↦ (h p hp.1).mp hp.2, by rintro rfl; exact ⟨hv, (h _ hv).mpr rfl⟩⟩

theorem below_overflow : (2 : ℝ) ^ 63 < (cut (stop - 1) : ℝ) * unit := by
  rw [unit, ← div_eq_mul_inv, lt_div_iff₀ (by positivity), ← pow_add]
  exact_mod_cast (show 2 ^ (63+1075) < cut (stop - 1) by decide)

theorem round_ratio {a d : ℕ} {v : ℝ} (ok : Bool)
    (hd : 0 < d) (hv : 0 ≤ v) (he : v * d = a)
    (hb : v ≤ 2 ^ 63) :
    Rounded v ok (ratio (a * 2 ^ 1075) d ok) ∧ ratio (a * 2 ^ 1075) d ok ≠ .overflow := by
  have e : v * d = ((a * 2 ^ 1075 : ℕ) : ℝ) * unit := by
    rw [he, Nat.cast_mul, Nat.cast_pow, Nat.cast_ofNat, unit, mul_assoc,
      mul_inv_cancel₀ (by positivity), mul_one]
  have h := ratio_correct hd hv e ok
  refine ⟨h, fun ho ↦ ?_⟩
  rw [ho] at h
  exact (hb.trans_lt below_overflow).not_ge (by simpa only [Rounded, abs_of_nonneg hv] using h)

/-- Complete input classification, global maximizers and public rounding. -/
theorem fit_correct (f : Family) (x : Fin n → ℤ) : Correct f x (fit f x) := by
  unfold Correct fit
  by_cases h : Valid f x
  · rw [ite_eq_left h, ite_eq_left h]
    have hn : (0 : ℝ) < n := by exact_mod_cast h.1
    have ha : 0 ≤ avg (counts x) := by unfold avg; positivity
    have hs : avg (counts x) * n = total x := by
      unfold avg total
      rw [div_mul_cancel₀ _ hn.ne', Nat.cast_sum]
    cases f with
    | poisson =>
      have bound : ∀ i, counts x i ≤ 2 ^ 63 := by
        intro i
        apply Int.toNat_le.mpr
        simpa only [Nat.cast_pow, Nat.cast_ofNat] using (h.2.2.1 i).2.le
      have hb : avg (counts x) ≤ (2 : ℝ) ^ 63 := by
        simpa only [Nat.cast_pow, Nat.cast_ofNat] using avg_le _ bound
      exact ⟨unique_of_mem ha (Poisson.unique_mle ha), round_ratio true h.1 ha hs hb⟩
    | geometric =>
      have he : 0 < 1 + avg (counts x) := by positivity
      have hv : 1 / (1 + avg (counts x)) ∈ Ioc (0 : ℝ) 1 :=
        ⟨by positivity, (div_le_one he).mpr (by linarith)⟩
      refine ⟨unique_of_mem hv (Geometric.unique_mle ha),
        round_ratio false (Nat.add_pos_left h.1 _) hv.1.le ?_ (hv.2.trans (by norm_num))⟩
      rw [Nat.cast_add, ← hs, div_mul_eq_mul_div, div_eq_iff he.ne']
      ring
    | binomial m =>
      obtain ⟨hm, _, hx⟩ := h.2.2.2
      have hle : ∀ i, counts x i ≤ m.toNat := fun i ↦ Int.toNat_le_toNat (hx i)
      by_cases hz : m = 0
      · subst m
        have hzero : avg (counts x) = 0 := (avg_eq_zero_iff _).mpr fun i ↦
          Nat.eq_zero_of_le_zero (hle i)
        simp only [ite_true, hzero, Int.toNat_zero, Nat.cast_zero, sub_zero]
        exact ⟨trivial, fun p _ ↦ Binomial.zero_size_mle p⟩
      · have hp : 0 < m.toNat := by omega
        have hm' : (0 : ℝ) < m.toNat := by positivity
        have hv : avg (counts x) / m.toNat ∈ Icc (0 : ℝ) 1 :=
          ⟨by positivity, (div_le_one hm').mpr (avg_le _ hle)⟩
        simp only [ite_eq_right hz]
        refine ⟨unique_of_mem hv (Binomial.sample_fixed_size_mle _ hp hle),
          round_ratio true (Nat.mul_pos h.1 hp) hv.1 ?_ (hv.2.trans (by norm_num))⟩
        rw [Nat.cast_mul, mul_comm (n : ℝ), ← mul_assoc, div_mul_cancel₀ _ hm'.ne', hs]
  · rw [ite_eq_right h, ite_eq_right h]


theorem rounded_nonneg {w : ℕ} {v : ℝ} (hv : 0 ≤ v) (hr : rounds v w) :
    0 ≤ decode w := by
  rw [decode, coord, ite_eq_left (hr.2.1.mpr hv), Int.cast_natCast]
  have := unit_pos
  positivity

theorem one_point : point unit (1023 * 2 ^ 52) = 1 := by
  rw [point, show grid (1023 * 2 ^ 52) = 2 ^ 1074 by decide, Nat.cast_pow, Nat.cast_ofNat,
    unit, ← mul_assoc, ← pow_succ, mul_inv_cancel₀ (by positivity)]

/-- For nonnegative targets, the open probability domain has a word test. -/
theorem open_unit_iff {v : ℝ} {w : ℕ} (hv : 0 ≤ v) (hr : rounds v w) :
    (0 < w ∧ w < 1023 * 2 ^ 52) ↔ decode w ∈ Ioo (0 : ℝ) 1 := by
  have hs := hr.2.1.mpr hv
  have he : decode w = point unit w := by
    rw [decode, coord, ite_eq_left hs, Int.cast_natCast, mag, Nat.mod_eq_of_lt hs, point]
  change _ ↔ 0 < decode w ∧ decode w < 1
  rw [← positive_word hv hr, Nat.pos_iff_ne_zero, he, ← one_point]
  exact and_congr_right fun _ ↦ (point_strict unit_pos).lt_iff_lt.symm

theorem rounded_le_one {w : ℕ} {v : ℝ} (hv : 0 ≤ v) (hb : v ≤ 1)
    (hr : rounds v w) : decode w ≤ 1 := by
  have hw : decode w = point unit (mag w) := by
    rw [decode, coord, ite_eq_left (hr.2.1.mpr hv), Int.cast_natCast, point]
  by_contra! h
  have ne : 1023 * 2 ^ 52 ≠ mag w := by
    intro he
    rw [hw, ← he, one_point] at h
    exact lt_irrefl _ h
  have hc := hr.2.2 _ (by decide) ne
  rw [one_point, ← hw, abs_of_nonneg hv] at hc
  have lt : (v - 1) ^ 2 < (v - decode w) ^ 2 := by
    rw [← neg_sq (v - 1), ← neg_sq (v - decode w), neg_sub, neg_sub]
    exact (sq_lt_sq₀ (sub_nonneg.mpr hb) (sub_nonneg.mpr (hb.trans h.le))).mpr
      (sub_lt_sub_right h v)
  exact hc.elim lt.asymm (fun he ↦ lt.ne he.1.symm)

def domain : Family → Set ℝ
  | .poisson => Ici 0
  | .geometric => Ioc 0 1
  | .binomial _ => Icc 0 1

/-- The returned flag tests membership of the decoded word in the full public domain. -/
theorem domain_flag {f : Family} {x : Fin n → ℤ} {w : ℕ} {ok : Bool}
    (h : fit f x = .certified w ok) : ok = true ↔ decode w ∈ domain f := by
  have hc := fit_correct f x
  rw [h] at hc
  unfold Correct at hc
  split at hc
  · cases f with
    | poisson =>
      have hv := (hc.1 _).mpr rfl
      obtain ⟨hr, ho⟩ := hc.2.1
      exact iff_of_true (ho.mpr (.inl rfl)) (rounded_nonneg hv.1 hr)
    | geometric =>
      have hv := (hc.1 _).mpr rfl
      obtain ⟨hr, ho⟩ := hc.2.1
      have hb := rounded_le_one hv.1.1.le hv.1.2 hr
      exact ⟨fun he ↦ ⟨(ho.mp he).resolve_left Bool.false_ne_true, hb⟩,
        fun hm ↦ ho.mpr (.inr hm.1)⟩
    | binomial m =>
      by_cases hz : m = 0
      · simp only [ite_eq_left hz] at hc
        exact nomatch hc.1
      · simp only [ite_eq_right hz] at hc
        have hv := (hc.1 _).mpr rfl
        obtain ⟨hr, ho⟩ := hc.2.1
        exact iff_of_true (ho.mpr (.inl rfl))
          ⟨rounded_nonneg hv.1.1 hr, rounded_le_one hv.1.1 hv.1.2 hr⟩
  · exact nomatch hc

end UnivariateML.CountFit
