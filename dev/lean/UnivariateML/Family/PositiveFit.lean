module

public import UnivariateML.Family.ClosedForm
public import UnivariateML.Generic.ScalarFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exponential and Rayleigh estimates from binary64 words

## Deviations
Nonnegative observations include signs of zero. The continuous density
at zero is valid for the exponential and vanishes at all positive scales
for the Rayleigh model. The comparisons use mathematical integers and
do not verify the native implementation.
-/

@[expose] public section

namespace UnivariateML.PositiveFit

open Generic.Binary64 Generic.ExactAccumulator Generic.ScalarFit

variable {n : ℕ}

private theorem nonneg_iff (w : ℕ) : 0 ≤ coord w ↔ 0 ≤ decode w := by
  have h : 0 < 2 * unit := mul_pos (by norm_num) unit_pos
  rw [decode, mul_nonneg_iff_of_pos_right h]
  norm_cast

private theorem zero_iff (w : ℕ) : coord w = 0 ↔ decode w = 0 := by
  have h : 0 < 2 * unit := mul_pos (by norm_num) unit_pos
  rw [decode, mul_eq_zero, or_iff_left h.ne', Int.cast_eq_zero]

set_option exponentiation.threshold 5000 in
private theorem grid_shift : (2 * unit) * ((2 : ℝ) ^ 2149 * unit) = 1 := by
  calc
    _ = ((2 : ℝ) ^ 2149 * 2) * unit ^ 2 := by ring
    _ = ((2 : ℝ) ^ 1075) ^ 2 * unit ^ 2 := by rw [← pow_succ, ← pow_mul]
    _ = 1 := by rw [← mul_pow, unit, mul_inv_cancel₀ (by positivity), one_pow]

set_option exponentiation.threshold 5000 in
private theorem rate_eq (d : Fin n → ℕ) (hn : n < 2 ^ 64) (hf : ∀ i, finite (d i))
    (hx : ∀ i, 0 ≤ coord (d i)) (hp : ∃ i, coord (d i) ≠ 0) :
    let s := (signed (coord ∘ d)).toNat
    0 < s ∧ Exponential.rate (decode ∘ d) * (s : ℝ) =
      ((n * 2 ^ 2149 : ℕ) : ℝ) * unit := by
  intro s
  have hs := (moments hn (coord ∘ d) (fun i ↦ coord_bound (hf i))).1
  have pos : 0 < signed (coord ∘ d) := by
    rw [hs]
    obtain ⟨i, hi⟩ := hp
    exact ((hx i).lt_of_ne hi.symm).trans_le
      (Finset.single_le_sum (f := coord ∘ d) (fun j _ ↦ hx j) (Finset.mem_univ i))
  have ps : 0 < s := by unfold s; omega
  have sum : ∑ i, (decode ∘ d) i = (s : ℝ) * (2 * unit) := by
    unfold s
    rw [← Int.cast_natCast, Int.toNat_of_nonneg pos.le, hs, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun _ _ ↦ rfl
  have h := unit_pos
  refine ⟨ps, ?_⟩
  rw [Exponential.rate, sum, div_mul_eq_mul_div, div_eq_iff (by positivity)]
  push_cast
  calc
    _ = (n : ℝ) * s * ((2 * unit) * (2 ^ 2149 * unit)) := by rw [grid_shift, mul_one]
    _ = _ := by ring

private theorem scale_eq (d : Fin n → ℕ) (hn : 0 < n) (hb : n < 2 ^ 64)
    (hf : ∀ i, finite (d i)) :
    let q := (squares (coord ∘ d)).toNat
    Rayleigh.scale (decode ∘ d) ^ 2 * (n : ℝ) = ((2 * q : ℕ) : ℝ) * unit ^ 2 := by
  intro q
  have hq := (moments hb (coord ∘ d) (fun i ↦ coord_bound (hf i))).2
  have hq' : 0 ≤ squares (coord ∘ d) := by unfold squares; positivity
  have sum : ∑ i, (decode ∘ d) i ^ 2 = (q : ℝ) * (2 * unit) ^ 2 := by
    unfold q
    rw [← Int.cast_natCast, Int.toNat_of_nonneg hq', hq, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun i _ ↦ by
      change ((coord (d i) : ℝ) * (2 * unit)) ^ 2 = _
      rw [mul_pow, Int.cast_pow, Function.comp_apply]
  rw [Rayleigh.scale_formula, sum, Real.sq_sqrt (by positivity)]
  push_cast
  field_simp

/-- Both signs of zero satisfy the support check. -/
def ValidInput (d : Fin n → ℕ) : Prop :=
  0 < n ∧ n < 2 ^ 64 ∧ (∀ i, finite (d i)) ∧ ∀ i, 0 ≤ coord (d i)

instance (d : Fin n → ℕ) : Decidable (ValidInput d) := by
  unfold ValidInput finite
  infer_instance

theorem valid_iff (d : Fin n → ℕ) :
    ValidInput d ↔ 0 < n ∧ n < 2 ^ 64 ∧ (∀ i, finite (d i)) ∧ ∀ i, 0 ≤ decode (d i) := by
  simp only [ValidInput, nonneg_iff]

private theorem below_cut {w : ℕ} (hw : finite w) :
    |decode w| < (cut (stop - 1) : ℝ) * unit := by
  have hp := unit_pos
  have hpoint : |decode w| = point unit (mag w) := by
    rw [decode, abs_mul, abs_of_pos (by positivity : 0 < 2 * unit)]
    unfold coord point
    split <;> simp
  rw [hpoint, cut_value]
  have le := (point_strict hp).monotone (Nat.le_sub_one_of_lt hw.2)
  have lt := point_strict hp (show stop - 1 < stop - 1 + 1 from Nat.lt_succ_self _)
  rw [lt_div_iff₀ (by norm_num : (0 : ℝ) < 2), mul_two]
  exact add_lt_add_of_le_of_lt le (le.trans_lt lt)

private theorem scale_bound {d : Fin n → ℕ} (hv : ValidInput d) :
    |Rayleigh.scale (decode ∘ d)| < (cut (stop - 1) : ℝ) * unit := by
  let b := (cut (stop - 1) : ℝ) * unit
  have hp : 0 < b := (abs_nonneg _).trans_lt (below_cut (hv.2.2.1 ⟨0, hv.1⟩))
  have hn : 0 < (n : ℝ) := by exact_mod_cast hv.1
  have hs : ∑ i, (decode ∘ d) i ^ 2 ≤ n * b ^ 2 := by
    calc
      _ ≤ ∑ _ : Fin n, b ^ 2 := by
        apply Finset.sum_le_sum
        intro i _
        rw [← sq_abs]
        exact (sq_le_sq₀ (abs_nonneg _) hp.le).mpr (below_cut (hv.2.2.1 i)).le
      _ = _ := by simp
  have hq : 0 ≤ ∑ i, (decode ∘ d) i ^ 2 := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  rw [Rayleigh.scale_formula, ← sq_lt_sq₀ (abs_nonneg _) hp.le, sq_abs,
    Real.sq_sqrt (by positivity), div_lt_iff₀ (by positivity)]
  exact hs.trans_lt (by nlinarith [show 0 < (n : ℝ) * b ^ 2 by positivity])

/-- Exponential rate using the exact sum on the least-subnormal grid. -/
def exponential (d : Fin n → ℕ) : Result :=
  if ValidInput d then
    if ∀ i, coord (d i) = 0 then .unbounded
    else ratio (n * 2 ^ 2149) (signed (coord ∘ d)).toNat
  else .invalid

/-- Rayleigh scale using the exact second moment. -/
def rayleigh (d : Fin n → ℕ) : Result :=
  if ValidInput d then
    if ∃ i, coord (d i) = 0 then .multiple
    else root (2 * (squares (coord ∘ d)).toNat) n
  else .invalid

open Set

def ExponentialCorrect (d : Fin n → ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let ll := Exponential.logLik x
  match r with
  | .invalid => ¬ ValidInput d
  | .unbounded => ValidInput d ∧ (∀ i, x i = 0) ∧ ¬ BddAbove (ll '' Ioi 0)
  | _ => ValidInput d ∧ (∃ i, 0 < x i) ∧
    (∀ t, t ∈ Ioi 0 ∧ IsMaxOn ll (Ioi 0) t ↔ t = Exponential.rate x) ∧
    Rounded (Exponential.rate x) false r

def RayleighCorrect (d : Fin n → ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let ll := Rayleigh.likelihood x
  match r with
  | .invalid => ¬ ValidInput d
  | .multiple => ValidInput d ∧ (∃ i, x i = 0) ∧
    (∀ t, t ∈ Ioi 0 ∧ IsMaxOn ll (Ioi 0) t ↔ t ∈ Ioi 0)
  | _ => ValidInput d ∧ (∀ i, 0 < x i) ∧
    (∀ t, t ∈ Ioi 0 ∧ IsMaxOn ll (Ioi 0) t ↔ t = Rayleigh.scale x) ∧
    Rounded (Rayleigh.scale x) false r

attribute [local irreducible] Generic.ScalarFit.search ratio root

theorem exponential_correct (d : Fin n → ℕ) : ExponentialCorrect d (exponential d) := by
  unfold exponential
  split
  · rename_i hv
    split
    · rename_i hz
      have eq : ∀ i, (decode ∘ d) i = 0 := fun i ↦ (zero_iff _).mp (hz i)
      exact ⟨hv, eq, Exponential.allZero_unbounded hv.1 eq⟩
    · rename_i hp
      push Not at hp
      obtain ⟨hs, e⟩ := rate_eq d hv.2.1 hv.2.2.1 hv.2.2.2 hp
      have hx : ∀ i, 0 ≤ (decode ∘ d) i := ((valid_iff d).mp hv).2.2.2
      have pos : ∃ i, 0 < (decode ∘ d) i := by
        obtain ⟨i, hi⟩ := hp
        exact ⟨i, (hx i).lt_of_ne (Ne.symm (mt (zero_iff _).mpr hi))⟩
      have mle := Exponential.mle hv.1 hx pos
      have hr : 0 < Exponential.rate (decode ∘ d) := ((mle _).mpr rfl).1
      have h := ratio_correct (a := n * 2 ^ 2149) hs hr.le e false
      generalize ratio _ _ false = r at h ⊢
      cases r <;> first | exact ⟨hv, pos, mle, h⟩ | exact False.elim h
  · rename_i h
    exact h

theorem rayleigh_correct (d : Fin n → ℕ) : RayleighCorrect d (rayleigh d) := by
  unfold rayleigh
  split
  · rename_i hv
    split
    · rename_i hz
      obtain ⟨i, hi⟩ := hz
      have eq : ∃ i, (decode ∘ d) i = 0 := ⟨i, (zero_iff _).mp hi⟩
      exact ⟨hv, eq, Rayleigh.zero_ties eq⟩
    · rename_i hp
      push Not at hp
      have hx : ∀ i, 0 ≤ (decode ∘ d) i := ((valid_iff d).mp hv).2.2.2
      have pos : ∀ i, 0 < (decode ∘ d) i :=
        fun i ↦ (hx i).lt_of_ne (Ne.symm (mt (zero_iff _).mpr (hp i)))
      have mle := Rayleigh.mle hv.1 pos
      have hr : 0 < Rayleigh.scale (decode ∘ d) := ((mle _).mpr rfl).1
      have h := root_correct (a := 2 * (squares (coord ∘ d)).toNat) hv.1 hr.le
        (scale_eq d hv.1 hv.2.1 hv.2.2.1)
      generalize root _ _ = r at h ⊢
      cases r <;> first | exact ⟨hv, pos, mle, h⟩ | exact False.elim h
  · rename_i h
    exact h

theorem rayleigh_no_overflow (d : Fin n → ℕ) : rayleigh d ≠ .overflow := by
  intro h
  have hc := rayleigh_correct d
  rw [h] at hc
  exact (scale_bound hc.1).not_ge hc.2.2.2

end UnivariateML.PositiveFit
