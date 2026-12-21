module

public import UnivariateML.Family.CountFit
public import UnivariateML.Family.Discrete2
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Discrete Laplace scale at a fixed integer location

## Deviations
The comparator uses exact natural products and an integer sum of absolute
differences. The model checks the signed input ranges but does not verify
the C++ unsigned subtraction, limb arithmetic or execution environment.
-/

@[expose] public section

namespace UnivariateML.DiscreteLaplace.WordFit

open Generic.Binary64 Set

variable {n : ℕ}

/-- A cut is k/e. Cuts at least one exceed every interior fitted scale. -/
def cmp (n D e k : ℕ) : Ordering :=
  if e ≤ k then .lt else compare (D * e ^ 2) (k * (D * k + 2 * n * e))

private theorem comparison {D e : ℕ} {p d : ℝ}
    (hn : 0 < n) (he : 0 < e) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hdist : (D : ℝ) = d * n) (root : d * (1 - p ^ 2) = 2 * p) (k : ℕ) :
    (cmp n D e k = .gt ↔ (k : ℝ) / e < p) ∧
    (cmp n D e k = .eq ↔ (k : ℝ) / e = p) := by
  have he' : (0 : ℝ) < e := by exact_mod_cast he
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hp' := hp.1
  unfold cmp
  split
  · rename_i h
    have hlt : p < k / (e : ℝ) := hp.2.trans_le ((one_le_div he').mpr (by exact_mod_cast h))
    exact ⟨iff_of_false (by decide) hlt.not_gt, iff_of_false (by decide) hlt.ne'⟩
  let f := fun t : ℝ ↦ t * (D * t + 2 * n * e)
  have mono : StrictMonoOn f (Ici 0) := by
    intro a ha b hb hab
    have hb' : 0 ≤ b := hb
    have ha' : 0 ≤ a := ha
    exact mul_lt_mul_of_lt_of_le_of_nonneg_of_pos hab
      (add_le_add_left (mul_le_mul_of_nonneg_left hab.le (Nat.cast_nonneg D)) _)
      ha' (by positivity)
  have hroot : f (p * e) = D * (e : ℝ) ^ 2 := by
    unfold f
    rw [hdist]
    linear_combination -(n : ℝ) * (e : ℝ) ^ 2 * root
  have hk : (k : ℝ) ∈ Ici (0 : ℝ) := Nat.cast_nonneg k
  have hm : p * e ∈ Ici (0 : ℝ) := mul_nonneg hp'.le he'.le
  rw [Nat.compare_eq_gt, compare_eq_iff_eq, eq_comm (a := D * e ^ 2),
    div_lt_iff₀ he', div_eq_iff he'.ne', ← mono.lt_iff_lt hk hm, ← mono.eq_iff_eq hk hm,
    hroot]
  unfold f
  exact_mod_cast And.intro Iff.rfl Iff.rfl

inductive Result where
  | invalid
  | unattained
  | overflow
  | certified (word : ℕ) (inDomain : Bool)
  deriving Repr, DecidableEq

def int64 (z : ℤ) : Prop := -(2 ^ 63) ≤ z ∧ z < 2 ^ 63

def Valid (x : Fin n → ℤ) (location : ℤ) : Prop :=
  0 < n ∧ n < 2 ^ 64 ∧ int64 location ∧ ∀ i, int64 (x i)

instance (x : Fin n → ℤ) (c : ℤ) : Decidable (Valid x c) := by
  unfold Valid int64
  infer_instance

def distance (x : Fin n → ℤ) (c : ℤ) := ∑ i, (x i - c).natAbs

private theorem zero_iff (x : Fin n → ℤ) (c : ℤ) :
    distance x c = 0 ↔ ∀ i, x i = c := by
  rw [distance, Finset.sum_eq_zero_iff_of_nonneg (fun _ _ ↦ Nat.zero_le _)]
  simp [sub_eq_zero]

private theorem deviation_eq (x : Fin n → ℤ) (c : ℤ) :
    deviation x c = (distance x c : ℝ) / n := by
  simp only [deviation, Laplace.meanAbsDev, distance, Nat.cast_sum, Nat.cast_natAbs,
    Int.cast_abs, Int.cast_sub]

attribute [local irreducible] cmp Search.result

theorem exact_cmp (hn : 0 < n) (x : Fin n → ℤ) (c : ℤ) (hd : 0 < deviation x c) :
    Search.ExactCmp (cmp n (distance x c) (2 ^ 1075)) (scale (deviation x c)) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have he : (distance x c : ℝ) = deviation x c * n := by
    rw [deviation_eq, div_mul_cancel₀ _ hn'.ne']
  obtain ⟨hp, hroot⟩ := scale_spec hd
  rw [numerator, sub_eq_zero] at hroot
  intro w _
  have hc := comparison hn (show 0 < (2 : ℕ) ^ 1075 by positivity) hp he hroot (cut w)
  rw [Nat.cast_pow, Nat.cast_ofNat] at hc
  rw [abs_of_nonneg hp.1.le, unit, ← div_eq_mul_inv]
  exact hc

def solve (t : ℕ → Ordering) : Result :=
  match Search.result t false with
  | none => .overflow
  | some w => .certified w (decide (0 < w ∧ w < 1023 * 2 ^ 52))

def fit (x : Fin n → ℤ) (location : ℤ) : Result :=
  if Valid x location then
    let D := distance x location
    if D = 0 then .unattained else solve (cmp n D (2 ^ 1075))
  else .invalid

def Correct (x : Fin n → ℤ) (c : ℤ) (r : Result) : Prop :=
  let d := deviation x c
  let A := Ioo (0 : ℝ) 1
  match r with
  | .invalid => ¬ Valid x c
  | .overflow => False
  | .unattained => Valid x c ∧ (∀ i, x i = c) ∧ sSup (logLik d '' A) = 0 ∧
      ¬ ∃ p ∈ A, IsMaxOn (logLik d) A p
  | .certified w ok => Valid x c ∧ scale d ∈ A ∧
      (∀ p, p ∈ A ∧ IsMaxOn (logLik d) A p ↔ p = scale d) ∧
      rounds (scale d) w ∧ (ok = true ↔ decode w ∈ A)

attribute [local irreducible] solve

private theorem solve_correct {x : Fin n → ℤ} {c : ℤ} (valid : Valid x c)
    (hd : 0 < deviation x c) {t : ℕ → Ordering} (hc : Search.ExactCmp t (scale (deviation x c))) :
    Correct x c (solve t) := by
  obtain ⟨hp, hm⟩ := scale_mle hd
  unfold solve
  cases hr : Search.result t false with
  | none =>
    have h := (Search.overflow_iff hc false).mp hr
    rw [abs_of_nonneg hp.1.le] at h
    exact (hp.2.trans_le (show (1 : ℝ) ≤ 2 ^ 63 by norm_num)).not_ge
      (CountFit.below_overflow.le.trans h)
  | some w =>
    have hw := Search.result_rounds hc (iff_of_false Bool.false_ne_true hp.1.le.not_gt) hr
    exact ⟨valid, hp, CountFit.unique_of_mem hp hm, hw,
      decide_eq_true_iff.trans (CountFit.open_unit_iff hp.1.le hw)⟩

/-- Every valid input either escapes to the excluded zero scale or has
a unique interior fit. Rounding the latter can leave the open interval. -/
theorem fit_correct (x : Fin n → ℤ) (location : ℤ) :
    Correct x location (fit x location) := by
  unfold fit
  split
  · rename_i valid
    dsimp only
    split
    · rename_i hz
      have eq := (zero_iff x location).mp hz
      exact ⟨valid, eq, (heldLocation_boundary valid.1 eq).2⟩
    · rename_i ne
      have hd : 0 < deviation x location := by
        rw [deviation_eq]
        exact div_pos (Nat.cast_pos.mpr (Nat.pos_of_ne_zero ne)) (Nat.cast_pos.mpr valid.1)
      exact solve_correct valid hd (exact_cmp valid.1 x location hd)
  · rename_i bad
    exact bad

end UnivariateML.DiscreteLaplace.WordFit
