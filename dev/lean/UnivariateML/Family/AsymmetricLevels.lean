module

public import UnivariateML.Family.AsymmetricGeneralPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two log levels with arbitrary multiplicities

Rescale each response by twice its empirical mass. This reduces the
two scores to the same reciprocal responses as for a single pair,
with different shape multipliers at the two levels.

## Deviations
The checker requires separated log boxes and a nonsingular
inverse response at the selected endpoint. It is a sufficient test.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair.Levels

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open Weibull.Check (rational cast_rational)

variable {n : ℕ}

def count (xs : Fin n → ℕ) (x : ℕ) : ℚ :=
  ∑ i, if rational (xs i) = rational x then 1 else 0

def weight (xs : Fin n → ℕ) (x : ℕ) := 2 * count xs x / n

private theorem splitSum {xs : Fin n → ℕ} {x y : ℕ} {z : Fin n → ℝ} {u v : ℝ}
    (levels : ∀ i, rational (xs i) = rational x ∨ rational (xs i) = rational y)
    (ne : rational x ≠ rational y)
    (hx : ∀ i, rational (xs i) = rational x → z i = u)
    (hy : ∀ i, rational (xs i) = rational y → z i = v) (g : ℝ → ℝ) :
    ∑ i, g (z i) = count xs x * g u + count xs y * g v := by
  unfold count
  push_cast
  rw [Finset.sum_mul, Finset.sum_mul, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rcases levels i with h | h
  · simp [hx i h, h, ne]
  · simp [hy i h, h, ne.symm]

theorem scores {xs : Fin n → ℕ} {x y : ℕ} {z : Fin n → ℝ} {u v A B c k : ℝ}
    (levels : ∀ i, rational (xs i) = rational x ∨ rational (xs i) = rational y)
    (ne : rational x ≠ rational y)
    (hx : ∀ i, rational (xs i) = rational x → z i = u)
    (hy : ∀ i, rational (xs i) = rational y → z i = v)
    (hn : 0 < n) (hk : 0 < k) (hu : u < v)
    (loc : LocationScale.Score.loc (psi A B) z c k = 0)
    (spread : LocationScale.Score.spread (psi A B) z c k = 0) :
    let h := k * ((v - u) / 2)
    let P : ℝ := weight xs y
    let Q : ℝ := weight xs x
    psi (P * A) (P * B) (k * (v - c)) = h⁻¹ ∧ psi (Q * A) (Q * B) (k * (u - c)) = -h⁻¹ := by
  have sum := splitSum levels ne hx hy
  unfold LocationScale.Score.loc at loc
  unfold LocationScale.Score.spread at spread
  rw [sum (fun t ↦ psi A B (k * (t - c)))] at loc
  rw [sum (fun t ↦ (t - c) * psi A B (k * (t - c)) - k⁻¹)] at spread
  have total := sum (fun _ ↦ 1)
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    mul_one] at total
  have scale (w t : ℝ) : psi (w * A) (w * B) t = w * psi A B t := by unfold psi; ring
  dsimp only
  rw [scale, scale]
  unfold weight
  push_cast
  have gap := sub_pos.mpr hu
  have mul := mul_inv_cancel₀ hk.ne'
  constructor
  · field_simp
    linear_combination k * spread + k * (c - u) * loc - k * k⁻¹ * total + (n : ℝ) * mul
  · field_simp
    linear_combination -k * spread + k * (v - c) * loc + k * k⁻¹ * total - (n : ℝ) * mul


def Endpoint (A B C D : ℚ) (H t : Box) :=
  if A ≤ B then
    Ratio (diff (pointBox B) (inverse H)) (diff (pointBox C) (negBox (inverse H))) t
  else Ratio (diff (pointBox D) (negBox (inverse H))) (diff (pointBox A) (inverse H)) t

instance (A B C D : ℚ) (H t : Box) : Decidable (Endpoint A B C D H t) := by
  unfold Endpoint
  split <;> infer_instance

def location (A B : ℚ) (K t l r : Box) :=
  diff (if A ≤ B then l else r) (product t (inverse K))

private theorem recover {A B C D : ℚ} {u v k c h : ℝ} {H t l r K : Box}
    (ha : 0 < A) (hb : 0 < B) (hc : 0 < C) (hd : 0 < D)
    (pk : 0 < K.lo) (ph : 0 < H.lo) (bk : K.Has k) (bh : H.Has h)
    (bl : l.Has u) (br : r.Has v)
    (plus : psi A D (k * (v - c)) = h⁻¹) (minus : psi C B (k * (u - c)) = -h⁻¹)
    (ep : Endpoint A B C D H t) : (location A B K t l r).Has c := by
  have hi := inverse_has ph bh
  have hn := neg_has hi
  have ik := inverse_has pk bk
  have kn := ((Rat.cast_pos.mpr pk).trans_le bk.1).ne'
  have cancel (w : ℝ) : w - k * (w - c) * k⁻¹ = c := by field_simp; ring
  unfold Endpoint at ep
  unfold location
  split_ifs at ep ⊢
  · have ht := ratio_has ep (diff_has (pt B) hi) (diff_has (pt C) hn)
    have eq := (psi_log_odds (Rat.cast_pos.mpr hc) (Rat.cast_pos.mpr hb) minus).2.2
    rw [← sub_eq_add_neg] at eq
    rw [eq] at ht
    simpa only [cancel] using diff_has bl (product_has ht ik)
  · have ht := ratio_has ep (diff_has (pt D) hn) (diff_has (pt A) hi)
    rw [sub_neg_eq_add, (psi_log_odds (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hd) plus).2.2] at ht
    simpa only [cancel] using diff_has br (product_has ht ik)

inductive Scale where
  | word (s : Box) (e : ℤ) (b : ℕ)
  | limit (high : Bool)

def Scale.Check (c : Box) : Scale → Prop
  | .word s e b => PowerCheck 2 48 1 (reduced c e) s ∧ finite b ∧ Fits (restore s e) b
  | .limit high => if high then 1024 * logTwoBox.hi ≤ c.lo else c.hi ≤ -1075 * logTwoBox.hi

instance (c : Box) (out : Scale) : Decidable (Scale.Check c out) := by
  cases out <;> simp only [Scale.Check, finite] <;> infer_instance

def Scale.Result (s : ℝ) : Scale → Prop
  | .word _ _ b => rounds s b
  | .limit high => if high then (cut (stop - 1) : ℝ) * unit < s else rounds s 0

def Accept (f : Model) (xs : Fin n → ℕ) (x y : ℕ) (H t l r : Box) (a : ℕ) (out : Scale) :=
  let A := weight xs y * f.upper
  let B := weight xs x * f.lower
  let C := weight xs x * f.upper
  let D := weight xs y * f.lower
  let K := power H l r
  (∀ i, finite (xs i)) ∧ (∃ i, xs i = x) ∧ (∃ i, xs i = y) ∧
  (∀ i, rational (xs i) = rational x ∨ rational (xs i) = rational y) ∧
  Ordered (rational x - f.threshold) (rational y - f.threshold) l r ∧
  0 < f.upper ∧ 0 < f.lower ∧ 0 < A ∧ 0 < B ∧ 0 < C ∧ 0 < D ∧
  0 < H.lo ∧ WeightedCheck A B C D H ∧ DirectLog 6 48 2 logTwoBox ∧
  0 < (half (diff r l)).lo ∧ 0 < K.lo ∧ Endpoint A B C D H t ∧
  finite a ∧ Fits K a ∧ Scale.Check (location A B K t l r) out

instance (f : Model) (xs : Fin n → ℕ) (x y : ℕ) (H t l r : Box) (a : ℕ) (out : Scale) :
    Decidable (Accept f xs x y H t l r a out) := by
  unfold Accept finite
  infer_instance


theorem certified {f : Model} {xs : Fin n → ℕ} {x y : ℕ} {H t l r : Box} {a : ℕ} {out : Scale}
    (h : Accept f xs x y H t l r a out) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ Scale.Result p.2 out := by
  obtain ⟨fin, ⟨i, xi⟩, ⟨j, yj⟩, levels, ⟨pos, lt, ll, rr⟩, pa, pb, ha, hb, hc, hd,
    ph, chk, log2, pd, pk, ep, fa, fp, result⟩ := h
  have ne : rational x ≠ rational y := fun eq ↦ lt.ne (congrArg (· - f.threshold) eq)
  have hx (m : Fin n) : (f.threshold : ℝ) < (decode ∘ xs) m := by
    rw [Function.comp_apply, ← cast_rational]
    apply Rat.cast_lt.mpr
    rcases levels m with eq | eq
    · rw [eq]; exact sub_pos.mp pos
    · rw [eq]; exact sub_pos.mp (pos.trans lt)
  have diffx : (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    simp only [Function.comp_apply, xi, yj, ← cast_rational, ne_eq, Rat.cast_inj]
    exact ne
  let z := logs f (decode ∘ xs)
  let val := fun w ↦ log ((rational w - f.threshold : ℚ) : ℝ)
  have value (w : ℕ) (m : Fin n) (eq : rational (xs m) = rational w) : z m = val w := by
    simp only [z, logs, Function.comp_apply, ← cast_rational, eq, val, Rat.cast_sub]
  have gap : val x < val y := log_lt_log (Rat.cast_pos.mpr pos) (Rat.cast_lt.mpr lt)
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx ⟨i, j, diffx⟩ pa pb
  obtain ⟨loc, spread⟩ := LocationScale.Score.scores (loss_deriv _ _) ht
  simp only [transform, inv_inv] at loc spread
  have resp := scores levels ne (value x) (value y) (Nat.zero_lt_of_lt i.isLt)
    (show 0 < p.1 from hp.1) gap loc spread
  dsimp only at resp
  rw [← Rat.cast_mul, ← Rat.cast_mul, ← Rat.cast_mul, ← Rat.cast_mul] at resp
  have hh := mul_pos (show 0 < p.1 from hp.1) (half_pos (sub_pos.mpr gap))
  have bh := weighted_checked ha hb hc hd hh resp.1 resp.2 (by ring) chk
  have lo : l.Has (val x) := log_correct pos ll
  have hi : r.Has (val y) := log_correct (pos.trans lt) rr
  have bk : (power H l r).Has p.1 := by
    have d := half_has (diff_has hi lo)
    have m := product_has bh (inverse_has pd d)
    rwa [mul_inv_cancel_right₀ (half_pos (sub_pos.mpr gap)).ne'] at m
  have bc := recover ha hb hc hd pk ph bk bh lo hi resp.1 resp.2 ep
  refine ⟨fin, p, hp, hm, hu, fits_correct fa fp bk, ?_⟩
  cases out with
  | word s e b =>
    obtain ⟨hs, fb, fs⟩ := result
    exact fits_correct fb fs (restored hp.2 bc log2 hs)
  | limit high => exact scale_limit (high := high) hp.2 bc log2 result

end UnivariateML.AsymmetricLogistic.Pair.Levels
