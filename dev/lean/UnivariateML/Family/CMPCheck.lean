module

public import UnivariateML.Family.Discrete3CMP
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# CMP held-dispersion certificates

Positive integer dispersions permit exact rational summands at the
two rate cuts. Once the ratio of successive weights is at most a quarter,
the mass and first moment tails are at most twice the first omitted term.

## Deviations

The interior checker requires positive integer dispersion, positive
cuts and strict signs. It need not settle a midpoint equality.
-/

@[expose] public section
namespace UnivariateML.CMP.Check
open Real Set Generic.Binary64 Discrete3CMP
open Weibull.Check (lowerCut upperCut)

variable {n N ν w : ℕ} {xs : Fin n → ℕ} {c : ℚ}

def mass (ν : ℕ) (c : ℚ) (k : ℕ) : ℚ := c ^ k / (k.factorial : ℚ) ^ ν

def first (ν : ℕ) (c : ℚ) (k : ℕ) : ℚ := k * mass ν c k

def prefixSum (N : ℕ) (f : ℕ → ℚ) := ∑ k ∈ Finset.range N, f k

def major (N : ℕ) (f : ℕ → ℚ) := prefixSum N f + 2 * f N

private theorem tail (f : ℕ → ℚ) (hf : ∀ k, 0 ≤ f k)
    (hstep : ∀ k, N ≤ k → 2 * f (k + 1) ≤ f k) :
    (∑' k, (f k : ℝ)) ∈ Icc (prefixSum N f : ℝ) (major N f : ℝ) := by
  let g := fun k : ℕ ↦ 2 * (f (k + N) : ℝ)
  have pos (k : ℕ) : 0 ≤ (f k : ℝ) := Rat.cast_nonneg.mpr (hf k)
  have b (r : ℕ) : ∑ k ∈ Finset.range r, (f (k + N) : ℝ) ≤ 2 * (f N : ℝ) := calc
    _ ≤ ∑ k ∈ Finset.range r, (g k - g (k + 1)) := by
      apply Finset.sum_le_sum
      intro k _
      unfold g
      rw [Nat.add_right_comm k 1 N]
      have h : 2 * (f (k + N + 1) : ℝ) ≤ (f (k + N) : ℝ) := by
        exact_mod_cast hstep (k + N) (by omega)
      linarith
    _ = g 0 - g r := Finset.sum_range_sub' g r
    _ ≤ _ := (sub_le_self _ (mul_nonneg (by norm_num) (pos _))).trans (by simp [g])
  have ht := summable_of_sum_range_le (fun k ↦ pos (k + N)) b
  have ht' : Summable (fun k ↦ (f k : ℝ)) := (summable_nat_add_iff N).mp ht
  rw [← ht'.sum_add_tsum_nat_add N]
  unfold major prefixSum
  push_cast
  exact ⟨le_add_of_nonneg_right (tsum_nonneg (fun k ↦ pos (k + N))),
    add_le_add_right (ht.tsum_le_of_sum_range_le b) _⟩

private theorem mass_nonneg (hc : 0 < c) (ν k : ℕ) : 0 ≤ mass ν c k := by
  unfold mass
  positivity

private theorem mass_step (hc : 0 < c) (hq : 4 * c ≤ ((N : ℚ) + 1) ^ ν)
    (k : ℕ) (hk : N ≤ k) : 4 * mass ν c (k + 1) ≤ mass ν c k := by
  have h : 4 * c ≤ ((k : ℚ) + 1) ^ ν := hq.trans
    (pow_le_pow_left₀ (by positivity) (by gcongr) _)
  have he : mass ν c (k+1) = mass ν c k * c / ((k : ℚ) + 1) ^ ν := by
    unfold mass
    rw [Nat.factorial_succ, pow_succ c, Nat.cast_mul, Nat.cast_add, Nat.cast_one, mul_pow]
    ring
  rw [he, ← mul_div_assoc, div_le_iff₀ (by positivity)]
  nlinarith only [mul_le_mul_of_nonneg_left h (mass_nonneg hc ν k)]

private theorem cast_mass (hc : 0 < c) (ν k : ℕ) :
    (mass ν c k : ℝ) = weight (log c) ν k := by
  rw [mass, weight, logFactorial, exp_sub, mul_comm (log _), exp_nat_mul, exp_nat_mul,
    exp_log (Rat.cast_pos.mpr hc), exp_log (by positivity)]
  push_cast
  rfl

private theorem bounds (hc : 0 < c) (hN : 0 < N) (hq : 4 * c ≤ ((N : ℚ) + 1) ^ ν) :
    let Z := ∑' k : ℕ, weight (log c) ν k
    let M := ∑' k : ℕ, (k : ℝ) * weight (log c) ν k
    Z ∈ Icc (prefixSum N (mass ν c) : ℝ) (major N (mass ν c) : ℝ) ∧
    M ∈ Icc (prefixSum N (first ν c) : ℝ) (major N (first ν c) : ℝ) := by
  have h := mass_step hc hq
  constructor
  · have H := tail (N := N) (mass ν c) (mass_nonneg hc ν) (by
      intro k hk
      linarith only [h k hk, mass_nonneg hc ν (k + 1)])
    simpa only [cast_mass hc] using H
  · have H := tail (N := N) (first ν c)
      (fun k ↦ mul_nonneg (Nat.cast_nonneg _) (mass_nonneg hc ν _)) (by
        intro k hk
        have he : (k : ℚ) + 1 ≤ 2 * k := by
          have hk' : (1 : ℚ) ≤ k := by exact_mod_cast (show 1 ≤ k by omega)
          linarith
        unfold first
        rw [Nat.cast_add, Nat.cast_one]
        linarith only [mul_le_mul_of_nonneg_left (h k hk) (Nat.cast_nonneg (α := ℚ) k),
          mul_le_mul_of_nonneg_right he (mass_nonneg hc ν (k+1))])
    simpa only [first, Rat.cast_mul, Rat.cast_natCast, cast_mass hc] using H

def average (xs : Fin n → ℕ) : ℚ := (∑ i, (xs i : ℚ)) / n

def Valid (ν N : ℕ) (c : ℚ) :=
  0 < c ∧ 4 * c ≤ ((N : ℚ) + 1) ^ ν ∧ 0 < prefixSum N (mass ν c)

instance (ν N : ℕ) (c : ℚ) : Decidable (Valid ν N c) := by
  unfold Valid
  infer_instance

def Accept (xs : Fin n → ℕ) (ν N w : ℕ) :=
  0 < n ∧ 0 < ν ∧ 0 < N ∧ 0 < average xs ∧ finite w ∧
  Valid ν N (lowerCut w) ∧ Valid ν N (upperCut w) ∧
  major N (first ν (lowerCut w)) < average xs * prefixSum N (mass ν (lowerCut w)) ∧
  average xs * major N (mass ν (upperCut w)) < prefixSum N (first ν (upperCut w))

instance (xs : Fin n → ℕ) (ν N w : ℕ) : Decidable (Accept xs ν N w) := by
  unfold Accept finite
  infer_instance

theorem Accept.correct (h : Accept xs ν N w) :
    ∃ t, rounds t w ∧ ∀ a, a ∈ Ici (0 : ℝ) ∧
      IsMaxOn (fun r ↦ likelihood xs r ν) (Ici 0) a ↔ a = t := by
  obtain ⟨hn, hv, hN, hp, fw, l, r, lo, hi⟩ := h
  have av : (average xs : ℝ) = Discrete.avg xs := by simp [average, Discrete.avg]
  have pos : 0 < Discrete.avg xs := av ▸ Rat.cast_pos.mpr hp
  have hν : 0 < (ν : ℝ) := by exact_mod_cast hv
  obtain ⟨⟨t, ⟨ht, best⟩, uniq⟩, char⟩ := held_positive_dispersion hn xs hν
  obtain ⟨pt, eq⟩ := ((char _ ht).mp best).resolve_left
    (fun z ↦ pos.ne' ((Discrete.avg_eq_zero_iff xs).mpr z.2))
  have lt : modelMean ν (log (lowerCut w)) < Discrete.avg xs := by
    obtain ⟨z, m⟩ := bounds l.1 hN l.2.1
    rw [modelMean_eq, div_lt_iff₀ ((Rat.cast_pos.mpr l.2.2).trans_le z.1)]
    apply lt_of_le_of_lt m.2
    apply lt_of_lt_of_le _ (mul_le_mul_of_nonneg_left z.1 pos.le)
    rw [← av, ← Rat.cast_mul]
    exact Rat.cast_lt.mpr lo
  have gt : Discrete.avg xs < modelMean ν (log (upperCut w)) := by
    obtain ⟨z, m⟩ := bounds r.1 hN r.2.1
    rw [modelMean_eq, lt_div_iff₀ ((Rat.cast_pos.mpr r.2.2).trans_le z.1)]
    apply lt_of_lt_of_le _ m.1
    apply lt_of_le_of_lt (mul_le_mul_of_nonneg_left z.2 pos.le)
    rw [← av, ← Rat.cast_mul]
    exact Rat.cast_lt.mpr hi
  refine ⟨t, signed_cell fw ?_, fun a ↦ ⟨fun ha ↦ uniq a ha, by rintro rfl; exact ⟨ht,best⟩⟩⟩
  have anti := modelMean_strictMono hν
  have tl := (log_lt_log_iff (Rat.cast_pos.mpr l.1) pt).mp
    (anti.lt_iff_lt.mp (lt.trans_eq eq.symm))
  have tr := (log_lt_log_iff pt (Rat.cast_pos.mpr r.1)).mp
    (anti.lt_iff_lt.mp (eq.trans_lt gt))
  simp only [lowerCut, upperCut, Rat.cast_mul, Rat.cast_inv, Rat.cast_pow,
    Rat.cast_ofNat, Rat.cast_intCast] at tl tr
  exact ⟨Or.inl tl, Or.inl tr⟩

def Zero (xs : Fin n → ℕ) (ν w : ℕ) :=
  0 < n ∧ 0 < ν ∧ (∀ i, xs i = 0) ∧ w = 0

instance (xs : Fin n → ℕ) (ν w : ℕ) : Decidable (Zero xs ν w) := by
  unfold Zero
  infer_instance

theorem Zero.correct (h : Zero xs ν w) :
    ∃ t, rounds t w ∧ ∀ a, a ∈ Ici (0 : ℝ) ∧
      IsMaxOn (fun r ↦ likelihood xs r ν) (Ici 0) a ↔ a = t := by
  obtain ⟨hn, hv, hx, rfl⟩ := h
  obtain ⟨unique, opt⟩ := held_positive_dispersion hn xs (Nat.cast_pos (α := ℝ) |>.mpr hv)
  have best := (opt 0 le_rfl).mpr (Or.inl ⟨rfl,hx⟩)
  refine ⟨0, ?_, fun a ↦ ⟨fun ha ↦ unique.unique ha ⟨le_rfl, best⟩,
    by rintro rfl; exact ⟨le_rfl, best⟩⟩⟩
  apply signed_cell (by unfold finite; decide)
  have hl : left 0 = 0 := by decide
  have hr : right 0 = 1 := by decide
  rw [hl, hr]
  exact ⟨Or.inr ⟨by simp, by decide⟩, Or.inl (by simpa using unit_pos)⟩

def geometricRate (xs : Fin n → ℕ) : ℚ :=
  (∑ i, (xs i : ℚ)) / (n + ∑ i, (xs i : ℚ))

def Geometric (xs : Fin n → ℕ) (w : ℕ) :=
  0 < n ∧ finite w ∧
  (lowerCut w < geometricRate xs ∨ lowerCut w = geometricRate xs ∧ mag w % 2 = 0) ∧
  (geometricRate xs < upperCut w ∨ geometricRate xs = upperCut w ∧ ownsRight w)

instance (xs : Fin n → ℕ) (w : ℕ) : Decidable (Geometric xs w) := by
  unfold Geometric finite ownsRight
  infer_instance

theorem Geometric.correct (h : Geometric xs w) :
    ∃ t, rounds t w ∧ ∀ a, a ∈ Ico (0 : ℝ) 1 ∧
      IsMaxOn (fun r ↦ likelihood xs r 0) (Ico 0 1) a ↔ a = t := by
  obtain ⟨hn, fw, l, r⟩ := h
  let S : ℝ := ∑ i, (xs i : ℝ)
  have hs : 0 ≤ S := Finset.sum_nonneg (fun _ _ ↦ Nat.cast_nonneg _)
  have hp : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hd : 0 < n + S := by positivity
  have ht : (geometricRate xs : ℝ) ∈ Ico (0 : ℝ) 1 := by
    have eq : (geometricRate xs : ℝ) = S / (n + S) := by simp [S, geometricRate]
    rw [eq]
    exact ⟨div_nonneg hs hd.le,(div_lt_one hd).mpr (by linarith)⟩
  refine ⟨geometricRate xs, signed_cell fw ?_, fun a ↦ ?_⟩
  · have hl : left w * unit = (lowerCut w : ℝ) := by simp [lowerCut, unit]
    have hr : right w * unit = (upperCut w : ℝ) := by simp [upperCut, unit]
    rw [hl, hr]
    constructor
    · exact l.imp Rat.cast_lt.mpr (fun h ↦ ⟨congrArg Rat.cast h.1, h.2⟩)
    · exact r.imp Rat.cast_lt.mpr (fun h ↦ ⟨congrArg Rat.cast h.1, h.2⟩)
  · have eq : (geometricRate xs : ℝ) = S / (n + S) := by simp [S, geometricRate]
    constructor
    · exact fun ha ↦ ((held_zero_dispersion hn xs ha.1).mp ha.2).trans eq.symm
    · rintro rfl
      exact ⟨ht, (held_zero_dispersion hn xs ht).mpr eq⟩

end UnivariateML.CMP.Check
