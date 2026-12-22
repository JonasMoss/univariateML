module

public import UnivariateML.Family.HuberActive
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Replay fixed-cutoff Huber splits on binary64 words

A split assigns a piece to each observation in the original order. Exact
rational sums determine the affine location and the scale quadratic.
The all-tail singleton uses the lower endpoint of the eroded median gap.

## Deviations
This is a sufficient test. Finding a split and proving a search complete
are separate. The multiple case classifies an interval without selecting
or rounding a particular member.
-/

@[expose] public section

namespace UnivariateML.Huber.Check

open Generic.Binary64 Active
open Weibull.Check (rational cast_rational)

variable {n : ℕ}

def rank (x : Fin n → ℚ) (k : ℕ) : ℚ :=
  (((List.ofFn x).mergeSort (· ≤ ·))[k]?).getD 0

private theorem rank_eq (x : Fin n → ℚ) (k : ℕ) (hk : k < n) :
    (rank x k : ℝ) = Laplace.orderStat (fun i ↦ x i) ⟨k, hk⟩ := by
  let y := fun i ↦ (x i : ℝ)
  let l := (List.ofFn x).mergeSort (· ≤ ·)
  have hp : (l.map (fun q : ℚ ↦ (q : ℝ))).Perm (List.ofFn y) := by
    simpa only [List.map_ofFn, Function.comp_def, y] using
      (List.mergeSort_perm (List.ofFn x) (· ≤ ·)).map (fun q : ℚ ↦ (q : ℝ))
  have hm : (l.map (fun q : ℚ ↦ (q : ℝ))).Pairwise (· ≤ ·) := by
    rw [List.pairwise_map]
    simpa only [Rat.cast_le] using (List.sortedLE_mergeSort (l := List.ofFn x)).pairwise
  have eq := (hp.trans ((Tuple.sort y).ofFn_comp_perm y).symm).eq_of_pairwise'
    hm (Tuple.monotone_sort y).sortedLE_ofFn.pairwise
  have ht := congrArg (fun z : List ℝ ↦ z[k]?) eq
  have hk' : k < l.length := by simp [l, hk]
  simp only [List.getElem?_map, List.getElem?_eq_getElem hk', Option.map_some,
    List.getElem?_ofFn, dite_eq_left hk, Option.some.injEq] at ht
  change (((l[k]?).getD 0 : ℚ) : ℝ) = _
  rw [List.getElem?_eq_getElem hk']
  exact ht

def lo (x : Fin n → ℚ) := rank x ((n - 1) / 2)
def hi (x : Fin n → ℚ) := rank x (n / 2)

private theorem lo_eq (x : Fin n → ℚ) (hn : 0 < n) :
    (lo x : ℝ) = Laplace.lowerMedian (fun i ↦ x i) hn := rank_eq x _ (by omega)

private theorem hi_eq (x : Fin n → ℚ) (hn : 0 < n) :
    (hi x : ℝ) = Laplace.upperMedian (fun i ↦ x i) hn := rank_eq x _ (by omega)

def tailScale (x : Fin n → ℚ) (e : ℚ) := e * ((∑ i, |x i - lo x|) / n)

def Valid (xs : Fin n → ℕ) (cutoff : ℕ) :=
  0 < n ∧ finite cutoff ∧ 0 < rational cutoff ∧ ∀ i, finite (xs i)

instance (xs : Fin n → ℕ) (cutoff : ℕ) : Decidable (Valid xs cutoff) := by
  unfold Valid finite
  infer_instance

def Multiple (xs : Fin n → ℕ) (cutoff : ℕ) :=
  let x := rational ∘ xs
  let e := rational cutoff
  let s := tailScale x e
  Valid xs cutoff ∧ 0 < s ∧ lo x + e * s < hi x - e * s

def Unbounded (xs : Fin n → ℕ) (cutoff : ℕ) :=
  Valid xs cutoff ∧ ∃ j, ∀ i, rational (xs i) = rational (xs j)

instance (xs : Fin n → ℕ) (cutoff : ℕ) : Decidable (Multiple xs cutoff) := by
  unfold Multiple
  infer_instance

instance (xs : Fin n → ℕ) (cutoff : ℕ) : Decidable (Unbounded xs cutoff) := by
  unfold Unbounded
  infer_instance

theorem unbounded {xs : Fin n → ℕ} {cutoff : ℕ} (h : Unbounded xs cutoff) :
    ¬ BddAbove (logLik (decode cutoff) (decode ∘ xs) '' LocationScale.domain) := by
  obtain ⟨hv, j, hj⟩ := h
  have hx : decode ∘ xs = fun _ ↦ decode (xs j) := by
    funext i
    simp only [Function.comp_apply, ← cast_rational, hj i]
  rw [hx]
  exact joint_constant_unbounded hv.1 _

theorem multiple {xs : Fin n → ℕ} {cutoff : ℕ} (h : Multiple xs cutoff) :
    ∃ l u s : ℝ, l < u ∧ 0 < s ∧ jointMaximizers (decode cutoff) (decode ∘ xs) =
      Set.Icc l u ×ˢ {s} := by
  obtain ⟨hv, hs, hg⟩ := h
  let x := rational ∘ xs
  have hx : decode ∘ xs = fun i ↦ (x i : ℝ) := by simp [Function.comp_def, x, cast_rational]
  rw [hx, ← cast_rational]
  have ht := Rat.cast_lt (K := ℝ) |>.mpr hg
  rw [Rat.cast_add, Rat.cast_sub, Rat.cast_mul, lo_eq x hv.1, hi_eq x hv.1] at ht
  exact ⟨_, _, _, ht, Rat.cast_pos.mpr hs, joint_all_tail hv.1 (Rat.cast_pos.mpr hv.2.2.1)
    (Rat.cast_pos.mpr hs) (by simp only [tailScale, Rat.cast_mul, Rat.cast_div,
      Rat.cast_sum, Rat.cast_abs, Rat.cast_sub, lo_eq _ hv.1, Rat.cast_natCast,
      Laplace.meanAbsDev, x]) ht.le⟩

def weight (tag : ℕ) : ℚ := if tag = 0 then 1 else 0
def sign (tag : ℕ) : ℚ := if tag = 1 then -1 else if tag = 2 then 1 else 0

/-- Exact affine comparisons throughout the closed pieces, including the knots. -/
def Region (L C e a b y : ℚ) (tag : ℕ) :=
  (tag = 0 ∧ 0 ≤ test L C (y-a) (e-b) ∧ 0 ≤ test L C (a-y) (e+b)) ∨
  (tag = 1 ∧ 0 ≤ test L C (a-y) (b-e)) ∨
  (tag = 2 ∧ 0 ≤ test L C (y-a) (-e-b))

instance (L C e a b y : ℚ) (tag : ℕ) : Decidable (Region L C e a b y tag) := by
  unfold Region
  infer_instance

variable {L C e a b : ℚ} {s : ℝ}

private theorem test_nonneg (hs : 0 < s) (hc : 0 ≤ C) (hq : s ^ 2 = L * s + C)
    {p q : ℚ} (h : 0 ≤ test L C p q) : 0 ≤ (p : ℝ) + q * s := by
  obtain ⟨k, hk, he⟩ := test_correct hs hc hq p q
  have ht := Rat.cast_nonneg (K := ℝ) |>.mpr h
  rw [he] at ht
  exact nonneg_of_mul_nonneg_right ht hk

private theorem region_correct (hs : 0 < s) (hc : 0 ≤ C) (hq : s ^ 2 = L * s + C)
    {y : ℚ} {tag : ℕ} (h : Region L C e a b y tag) :
    piece e s (a + b * s) y (weight tag) (sign tag) := by
  rcases h with ⟨rfl, hl, hu⟩ | ⟨rfl, hl⟩ | ⟨rfl, hu⟩
  · have h₁ := test_nonneg hs hc hq hl
    have h₂ := test_nonneg hs hc hq hu
    push_cast at h₁ h₂
    exact Or.inl ⟨by simp [weight], by simp [sign], by linarith, by linarith⟩
  · have h₁ := test_nonneg hs hc hq hl
    push_cast at h₁
    exact Or.inr (Or.inl ⟨by simp [weight], by simp [sign], by linarith⟩)
  · have h₁ := test_nonneg hs hc hq hu
    push_cast at h₁
    exact Or.inr (Or.inr ⟨by simp [weight], by simp [sign], by linarith⟩)

private theorem exists_scale (hc : 0 ≤ C) (hp : 0 < C ∨ 0 < L) :
    ∃ s : ℝ, 0 < s ∧ s ^ 2 = L * s + C := by
  have hc' : 0 ≤ (C : ℝ) := Rat.cast_nonneg.mpr hc
  have he := Real.sq_sqrt (show 0 ≤ (L : ℝ)^2 + 4 * C by positivity)
  refine ⟨(L + Real.sqrt ((L : ℝ)^2 + 4 * C))/2, ?_, by linarith⟩
  rcases hp with hp | hp
  · have hp' := Rat.cast_pos (K := ℝ) |>.mpr hp
    have hl : -(L : ℝ) < Real.sqrt ((L : ℝ)^2 + 4 * C) :=
      lt_of_pow_lt_pow_left₀ 2 (Real.sqrt_nonneg _) (by nlinarith)
    linarith
  · have hp' := Rat.cast_pos (K := ℝ) |>.mpr hp
    positivity

def Pass (x : Fin n → ℚ) (e : ℚ) (tags : Fin n → ℕ) (a b L C : ℚ) (u v : ℕ) :=
  let w := weight ∘ tags
  let d := sign ∘ tags
  0 ≤ C ∧ (0 < C ∨ 0 < L) ∧
  (∑ i, w i * (x i - a)) = 0 ∧ b * ∑ i, w i = e * ∑ i, d i ∧
  (n : ℚ) * C = ∑ i, w i * (x i - a)^2 ∧
  (n : ℚ) * L = e * ∑ i, d i * (x i - a) ∧
  (∀ i, Region L C e a b (x i) (tags i)) ∧
  0 ≤ test L C (lo x - hi x) (2 * e) ∧
  word L C a b = some u ∧ word L C 0 1 = some v

instance (x : Fin n → ℚ) (e : ℚ) (tags : Fin n → ℕ) (a b L C : ℚ) (u v : ℕ) :
    Decidable (Pass x e tags a b L C u v) := by
  unfold Pass
  infer_instance

def Accept (xs : Fin n → ℕ) (cutoff : ℕ) (tags : Fin n → ℕ) (u v : ℕ) :=
  let x := rational ∘ xs
  let e := rational cutoff
  let w := weight ∘ tags
  let d := sign ∘ tags
  let m := ∑ i, w i
  let a := if m = 0 then lo x + e * tailScale x e else (∑ i, w i * x i) / m
  let b := if m = 0 then 0 else e * (∑ i, d i) / m
  let C := (∑ i, w i * (x i - a)^2) / n
  let L := e * (∑ i, d i * (x i - a)) / n
  Valid xs cutoff ∧ Pass x e tags a b L C u v

instance (xs : Fin n → ℕ) (cutoff : ℕ) (tags : Fin n → ℕ) (u v : ℕ) :
    Decidable (Accept xs cutoff tags u v) := by
  unfold Accept
  infer_instance

private theorem pass_correct {x : Fin n → ℚ} {tags : Fin n → ℕ} {u v : ℕ}
    (hn : 0 < n) (he : 0 < e) (h : Pass x e tags a b L C u v) :
    ∃ m s : ℝ, jointMaximizers e (fun i ↦ x i) = {(m, s)} ∧ rounds m u ∧ rounds s v := by
  obtain ⟨hc, hp, hm, hb, hC, hL, hreg, hgap, hu, hv⟩ := h
  obtain ⟨s, hs, hq⟩ := exists_scale hc hp
  refine ⟨a + b * s, s, ?_, (word_correct hs hc hq a b).1 u hu, ?_⟩
  · apply joint_active_singleton hn (Rat.cast_pos.mpr he) hs
      (fun i ↦ weight (tags i)) (fun i ↦ sign (tags i))
    · exact fun i ↦ region_correct hs hc hq (hreg i)
    · exact_mod_cast hm
    · exact_mod_cast hb
    · have h₁ := congrArg (fun q : ℚ ↦ (q : ℝ)) hC
      have h₂ := congrArg (fun q : ℚ ↦ (q : ℝ)) hL
      simp only [Rat.cast_mul, Rat.cast_natCast, Rat.cast_sum, Rat.cast_pow, Rat.cast_sub,
        Function.comp_apply] at h₁ h₂
      rw [hq]
      linear_combination h₁ + s * h₂
    · have ht := test_nonneg hs hc hq hgap
      rw [Rat.cast_sub, lo_eq x hn, hi_eq x hn, Rat.cast_mul, Rat.cast_ofNat] at ht
      linarith
  · simpa using (word_correct hs hc hq 0 1).1 v hv

/-- Both words round the same unique global maximizer for the decoded sample. -/
theorem certified {xs : Fin n → ℕ} {cutoff : ℕ} {tags : Fin n → ℕ} {u v : ℕ}
    (h : Accept xs cutoff tags u v) :
    ∃ m s : ℝ, jointMaximizers (decode cutoff) (decode ∘ xs) = {(m, s)} ∧
      rounds m u ∧ rounds s v := by
  simpa only [Function.comp_def, cast_rational] using pass_correct h.1.1 h.1.2.2.1 h.2

end UnivariateML.Huber.Check
