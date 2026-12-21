module

public import UnivariateML.Family.NormalCapacity
public import UnivariateML.Family.DiscreteLaplaceFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Capacity of the remaining exact binary64 comparisons

## Deviations
The operands are mathematical integers. This extends the joint normal capacity
bounds, without verifying the C++ control flow, limb operations or casts.
For split sign accumulators the bounds apply to any bucket dominated by
the sum of the absolute contributions before cancellation.
-/

@[expose] public section

namespace UnivariateML.ExactCapacity

open Generic.Binary64 Generic.ExactAccumulator Normal.Capacity
open DiscreteLaplace.WordFit (int64 distance)

variable {n w : ℕ}

private theorem fits {x i : ℕ} (hx : x ≤ 2 ^ i) (hi : i < 64 * 72) : Fits x := by
  unfold Fits
  rw [← pow_mul]
  exact hx.trans_lt (pow_lt_pow_right₀ (by decide) hi)

private theorem widen {x i j : ℕ} (hx : x ≤ 2 ^ i) (h : i ≤ j) : x ≤ 2 ^ j :=
  hx.trans (Nat.pow_le_pow_right (by decide) h)

private theorem mul {x y i j : ℕ} (hx : x ≤ 2 ^ i) (hy : y ≤ 2 ^ j) :
    x * y ≤ 2 ^ (i + j) := by
  rw [pow_add]
  exact Nat.mul_le_mul hx hy

private theorem add {x y i : ℕ} (hx : x ≤ 2 ^ i) (hy : y ≤ 2 ^ i) :
    x + y ≤ 2 ^ (i + 1) := by
  rw [pow_succ, mul_two]
  exact Nat.add_le_add hx hy

private theorem square {x i : ℕ} (hx : x ≤ 2 ^ i) : x ^ 2 ≤ 2 ^ (i + i) := by
  rw [sq]
  exact mul hx hx

private theorem sum_bound {b : ℕ} (hn : n < 2 ^ 64) {f : Fin n → ℕ}
    (hf : ∀ i, f i ≤ 2 ^ b) : ∑ i, f i ≤ 2 ^ (64 + b) := by
  apply le_trans _ (mul hn.le (le_refl (2 ^ b)))
  simpa using Finset.sum_le_card_nsmul Finset.univ f (2 ^ b) (fun i _ ↦ hf i)

/-- Any exact nonnegative sum within capacity can be accumulated without loss. -/
theorem bucket_exact (f : Fin n → ℕ) (hf : Fits (∑ i, f i)) : total f = ∑ i, f i := by
  have h : (List.ofFn f).sum < (2 ^ 64) ^ 72 := by rw [List.sum_ofFn]; exact hf
  exact (accumulate_exact (by decide) _ _ h).2.trans List.sum_ofFn

/-- Linear comparison, with the left shift supplied by the caller. -/
def RatioFits (a d shiftBits w : ℕ) : Prop :=
  Fits a ∧ Fits d ∧ Fits (cut w) ∧ Fits (a * 2 ^ shiftBits) ∧ Fits (d * cut w)

set_option exponentiation.threshold 5000 in
theorem ratio_bounds {a d t : ℕ} (ha : a ≤ 2 ^ 2163) (hd : d ≤ 2 ^ 2163)
    (ht : t ≤ 1075) (hw : w < stop) : RatioFits a d t w := by
  have hk := cut_bound hw
  exact ⟨fits ha (by decide), fits hd (by decide), fits hk (by decide),
    fits (mul ha (Nat.pow_le_pow_right (by decide : 0 < 2) ht)) (by decide),
    fits (mul hd hk) (by decide)⟩

private theorem count_total {x : Fin n → ℤ} (hn : n < 2 ^ 64)
    (hx : ∀ i, x i < 2 ^ 63) : CountFit.total x ≤ 2 ^ 127 := by
  have h (i) : CountFit.counts x i ≤ 2 ^ 63 := by
    unfold CountFit.counts
    have := hx i
    omega
  exact sum_bound hn h

/-- Poisson, geometric and binomial. For the first two, size can be zero. -/
theorem count_bounds (hn : n < 2 ^ 64) {x : Fin n → ℤ} (hx : ∀ i, x i < 2 ^ 63)
    {size : ℤ} (hs : size < 2 ^ 63) (hw : w < stop) :
    let s := CountFit.total x
    RatioFits s n 1075 w ∧ RatioFits n (n + s) 1075 w ∧
      RatioFits s (n * size.toNat) 1075 w := by
  have h := count_total hn hx
  have hm : size.toNat ≤ 2 ^ 63 := by omega
  have hs' : CountFit.total x ≤ 2 ^ 2163 := widen h (by decide)
  have hn' : n ≤ 2 ^ 2163 := widen hn.le (by decide)
  exact ⟨ratio_bounds hs' hn' le_rfl hw,
    ratio_bounds hn' (widen (add (widen hn.le (by decide : 64 ≤ 127)) h) (by decide)) le_rfl hw,
    ratio_bounds hs' (widen (mul hn.le hm) (by decide)) le_rfl hw⟩

set_option exponentiation.threshold 5000 in
theorem negative_binomial_bounds (hn : n < 2 ^ 64) {x : Fin n → ℤ}
    (hx : ∀ i, x i < 2 ^ 63) {size : ℕ} (hs : finite size) (hw : w < stop) :
    let mass := (coord size).natAbs * n
    let s := CountFit.total x * 2 ^ 1074
    Fits s ∧ RatioFits mass (mass + s) 1075 w := by
  have hm := mul (coord_bound hs).le hn.le
  have ht := mul (count_total hn hx) (le_refl (2 ^ 1074))
  exact ⟨fits ht (by decide), ratio_bounds (widen hm (by decide))
    (add hm (widen ht (by decide))) le_rfl hw⟩

theorem int64_distance {x c : ℤ} (hx : int64 x) (hc : int64 c) :
    (x - c).natAbs < 2 ^ 64 := by
  unfold int64 at *
  omega

/-- The quadratic comparison is executed only below the cut for one. -/
theorem discrete_laplace_bounds {x : Fin n → ℤ} {c : ℤ}
    (h : DiscreteLaplace.WordFit.Valid x c) (hw : w < stop) :
    let d := distance x c
    let k := cut w
    Fits d ∧ Fits k ∧ Fits (2 ^ 1075) ∧ Fits (d * 2 ^ 2150) ∧ Fits (n * 2 ^ 1076) ∧
      (k < 2 ^ 1075 → Fits (d * k) ∧ Fits (d * k + n * 2 ^ 1076) ∧
        Fits (k * (d * k + n * 2 ^ 1076))) := by
  obtain ⟨_, hn, hc, hx⟩ := h
  have hd : distance x c ≤ 2 ^ 128 :=
    sum_bound hn (f := fun i ↦ (x i - c).natAbs) (fun i ↦ (int64_distance (hx i) hc).le)
  have ht := mul hn.le (le_refl (2 ^ 1076))
  refine ⟨fits hd (by decide), fits (cut_bound hw) (by decide),
    fits (le_refl (2 ^ 1075)) (by decide), fits (mul hd (le_refl (2 ^ 2150))) (by decide),
    fits ht (by decide), ?_⟩
  intro hk
  have hp := mul hd hk.le
  have hs := add hp (widen ht (by decide))
  exact ⟨fits hp (by decide), fits hs (by decide), fits (mul hk.le hs) (by decide)⟩

/-- Square-root comparison on the squared observation grid. -/
def SpreadFits (a d w : ℕ) : Prop :=
  Fits a ∧ Fits d ∧ Fits (cut w) ∧ Fits (cut w ^ 2) ∧ Fits (a * 4) ∧ Fits (d * cut w ^ 2)

theorem spread_bounds {a d : ℕ} (ha : a ≤ 2 ^ 4262) (hd : d ≤ 2 ^ 65)
    (hw : w < stop) : SpreadFits a d w := by
  have hk := cut_bound hw
  exact ⟨fits ha (by decide), fits hd (by decide), fits hk (by decide),
    fits (square hk) (by decide), fits (mul ha (by decide : 4 ≤ 2 ^ 2)) (by decide),
    fits (mul hd (square hk)) (by decide)⟩

variable {data : Fin n → ℕ}

set_option exponentiation.threshold 5000 in
/-- Mean, exponential and Rayleigh. On the nonnegative support, the positive
bucket contains all the nonzero observations. -/
theorem uncentered_bounds (hn : n < 2 ^ 64) (hf : ∀ i, finite (data i)) (hw : w < stop) :
    let z := coord ∘ data
    RatioFits (signed z).natAbs n 1 w ∧
    RatioFits (n * 2 ^ 1074) (total fun i ↦ (z i).toNat) 1075 w ∧
    SpreadFits (squares z).toNat (2 * n) w := by
  intro z
  have hz (i) : (z i).natAbs ≤ 2 ^ 2098 := (coord_bound (hf i)).le
  have part (f : Fin n → ℕ) (h : ∀ i, f i ≤ (z i).natAbs) : total f ≤ 2 ^ 2162 := by
    have b := sum_bound hn (fun i ↦ (h i).trans (hz i))
    rw [bucket_exact f (fits b (by decide))]
    exact b
  have hp := part (fun i ↦ (z i).toNat) (by intro i; omega)
  have hm := part (fun i ↦ (-z i).toNat) (by intro i; omega)
  have hs : (signed z).natAbs ≤ 2 ^ 2162 := by unfold signed; omega
  have hq : (squares z).toNat ≤ 2 ^ 4260 := by
    change total (fun i ↦ (z i).natAbs ^ 2) ≤ _
    have b := sum_bound hn (f := fun i ↦ (z i).natAbs ^ 2) (fun i ↦ square (hz i))
    rw [bucket_exact _ (fits b (by decide))]
    exact b
  exact ⟨ratio_bounds (widen hs (by decide)) (widen hn.le (by decide)) (by decide) hw,
    ratio_bounds (widen (mul hn.le (le_refl (2 ^ 1074))) (by decide))
      (widen hp (by decide)) le_rfl hw,
    spread_bounds (widen hq (by decide)) (mul (by decide : 2 ≤ 2 ^ 1) hn.le) hw⟩

/-- The full absolute expansion is an envelope for either sign bucket
of the held-center sum, including both copies of the cross term. -/
def expansion (x c : ℤ) : ℕ :=
  x.natAbs ^ 2 + c.natAbs ^ 2 + x.natAbs * c.natAbs + x.natAbs * c.natAbs

theorem expansion_eq (x c : ℤ) : expansion x c = (x.natAbs + c.natAbs) ^ 2 := by
  unfold expansion
  ring

set_option exponentiation.threshold 5000 in
/-- Covers arbitrary subsets of the absolute contributions, hence also
partial accumulations. The center may itself be the sample minimum. -/
theorem centered_bucket_bounds (hn : n < 2 ^ 64) (hf : ∀ i, finite (data i))
    {c : ℕ} (hc : finite c) (hw : w < stop) :
    (∀ f : Fin n → ℕ, (∀ i, f i ≤ (coord (data i)).natAbs + (coord c).natAbs) →
      total f = ∑ i, f i ∧ RatioFits (∑ i, f i) n 1 w) ∧
    (∀ f : Fin n → ℕ, (∀ i, f i ≤ expansion (coord (data i)) (coord c)) →
      total f = ∑ i, f i ∧ SpreadFits (∑ i, f i) n w) := by
  have h (i) := add (coord_bound (hf i)).le (coord_bound hc).le
  constructor
  · intro f hsub
    have hb := sum_bound hn (fun i ↦ (hsub i).trans (h i))
    exact ⟨bucket_exact f (fits hb (by decide)),
      ratio_bounds hb (widen hn.le (by decide)) (by decide) hw⟩
  · intro f hsub
    simp only [expansion_eq] at hsub
    have hb := sum_bound hn (fun i ↦ (hsub i).trans (square (h i)))
    exact ⟨bucket_exact f (fits hb (by decide)), spread_bounds hb (widen hn.le (by decide)) hw⟩

/-- Laplace and normal/half-normal spreads after cancellation. -/
theorem centered_bounds (hn : n < 2 ^ 64) (hf : ∀ i, finite (data i))
    {c : ℕ} (hc : finite c) (hw : w < stop) :
    let r := fun i ↦ (coord (data i) - coord c).natAbs
    RatioFits (total r) n 1 w ∧ SpreadFits (total fun i ↦ r i ^ 2) n w := by
  intro r
  obtain ⟨linear, quadratic⟩ := centered_bucket_bounds hn hf hc hw
  have h (i) : r i ≤ (coord (data i)).natAbs + (coord c).natAbs := Int.natAbs_sub_le _ _
  obtain ⟨he, hl⟩ := linear r h
  obtain ⟨he', hq⟩ := quadratic (fun i ↦ r i ^ 2) (fun i ↦ by
    rw [expansion_eq]
    exact Nat.pow_le_pow_left (h i) 2)
  rw [he, he']
  exact ⟨hl, hq⟩

end UnivariateML.ExactCapacity
