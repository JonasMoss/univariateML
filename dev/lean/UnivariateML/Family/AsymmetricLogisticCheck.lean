module

public import UnivariateML.Family.AsymmetricLogisticBracket
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational rectangle witnesses for asymmetric logistic likelihoods

## Deviations
The shapes are positive rationals. The caller supplies boxes enclosing
the transformed observations. Conclusions concern the transformed likelihood.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Check

open Generic.RationalExp Logistic.Bounds Logistic.Check LocationScale LocationScale.Score

variable {n m d : ℕ} {A B : ℚ}

def resp (A B : ℚ) (w : Box) : Box :=
  ⟨A - (A+B) / (1+w.lo), A - (A+B) / (1+w.hi)⟩

theorem resp_has (ha : 0 < A) (hb : 0 < B) {w : Box} {t : ℝ}
    (hp : 0 < w.lo) (h : w.Has (Real.exp t)) :
    (resp A B w).Has (psi A B t) := by
  unfold Box.Has resp psi
  push_cast
  have hl : 0 < (w.lo : ℝ) := Rat.cast_pos.mpr hp
  have hn := add_pos (Rat.cast_pos (K := ℝ) |>.mpr ha) (Rat.cast_pos.mpr hb)
  constructor
  · exact sub_le_sub_left (div_le_div_of_nonneg_left hn.le
      (by positivity) (add_le_add_right h.1 _)) _
  · exact sub_le_sub_left (div_le_div_of_nonneg_left hn.le
      (by positivity) (add_le_add_right h.2 _)) _

def center (A B : ℚ) (e : Fin n → Box) := total fun i ↦ resp A B (e i)

def width (A B : ℚ) (x : Fin n → Box) (c k : Box) (e : Fin n → Box) :=
  total fun i ↦ diff (product (diff (x i) c) (resp A B (e i))) (inverse k)

theorem bounds (ha : 0 < A) (hb : 0 < B) {x e : Fin n → Box}
    {c k : Box} {y : Fin n → ℝ} {t s : ℝ}
    (h : Logistic.Bounds.Valid m d x c k e)
    (hx : ∀ i, (x i).Has (y i)) (hc : c.Has t) (hk : k.Has s) :
    (center A B e).Has (loc (psi A B) y t s) ∧
    (width A B x c k e).Has (spread (psi A B) y t s) := by
  have hw (i : Fin n) : (resp A B (e i)).Has (psi A B (s * (y i - t))) := by
    apply resp_has ha hb (h.2 i).1
    have he := power_correct (by norm_num : (0 : ℚ) < 1)
      (product_has hk (diff_has (hx i) hc)) (h.2 i).2
    simpa only [Rat.cast_one, one_mul] using he
  exact ⟨total_has hw, total_has fun i ↦
    diff_has (product_has (diff_has (hx i) hc) (hw i)) (inverse_has h.1 hk)⟩

/-- Pair the smallest log box with the largest, and so on. Only the
permutation property of sorting is needed for soundness. -/
def order (z : Fin n → Box) :=
  (List.finRange n).mergeSort fun i j ↦ decide ((z i).lo ≤ (z j).lo)

def paired (z : Fin n → Box) (c : Box) : Bool :=
  let l := order z
  (l.zip l.reverse).all fun (i, j) ↦ decide
    (2 * c.lo ≤ (z i).lo + (z j).lo ∧ (z i).hi + (z j).hi ≤ 2 * c.hi)

private theorem sum_pairs {α : Type} (f : α → ℝ) (l r : List α)
    (he : l.length = r.length) (h : ∀ p ∈ l.zip r, 0 ≤ f p.1 + f p.2) :
    0 ≤ (l.map f).sum + (r.map f).sum := by
  induction l generalizing r with
  | nil => cases r <;> simp_all
  | cons i l ih =>
    cases r with
    | nil => simp at he
    | cons j r =>
      simp only [List.length_cons, Nat.succ.injEq] at he
      simp only [List.zip_cons_cons, List.mem_cons, forall_eq_or_imp] at h
      simp only [List.map_cons, List.sum_cons]
      linarith [h.1, ih r he h.2]

theorem paired_signs {z : Fin n → Box} {x : Fin n → ℝ} {c : Box} {k : ℝ}
    (ha : 0 < A) (hx : ∀ i, (z i).Has (x i)) (hk : 0 < k) (h : paired z c) :
    0 ≤ loc (psi A A) x c.lo k ∧ loc (psi A A) x c.hi k ≤ 0 := by
  have hp : (order z).Perm (List.finRange n) := List.mergeSort_perm _ _
  have twice (f : Fin n → ℝ)
      (hf : ∀ p ∈ (order z).zip (order z).reverse, 0 ≤ f p.1 + f p.2) :
      0 ≤ ∑ i, f i := by
    have s := sum_pairs f _ _ (List.length_reverse.symm) hf
    rw [((List.reverse_perm _).map f).sum_eq, (hp.map f).sum_eq,
      ← List.ofFn_eq_map, List.sum_ofFn] at s
    linarith
  have pos : 0 < (A : ℝ) := Rat.cast_pos.mpr ha
  have mono := (psi_strict pos pos).monotone
  have odd (t : ℝ) : psi A A (-t) = -psi A A t := by
    have ht := Real.exp_pos t
    rw [psi, psi, Real.exp_neg]
    field_simp
    ring
  have ends (i j : Fin n) (hm : (i,j) ∈ (order z).zip (order z).reverse) :
      2 * (c.lo : ℝ) ≤ x i + x j ∧ x i + x j ≤ 2 * (c.hi : ℝ) := by
    have hh := of_decide_eq_true (List.all_eq_true.mp h (i,j) hm)
    obtain ⟨hl, hu⟩ := hh
    constructor
    · exact le_trans (by exact_mod_cast hl) (add_le_add (hx i).1 (hx j).1)
    · exact le_trans (add_le_add (hx i).2 (hx j).2) (by exact_mod_cast hu)
  unfold loc
  constructor
  · apply twice
    rintro ⟨i,j⟩ hm
    have t := mono (mul_le_mul_of_nonneg_left
      (show -(x i - c.lo) ≤ x j - c.lo by linarith [(ends i j hm).1]) hk.le)
    rw [mul_neg, odd] at t
    simpa only [add_comm] using neg_le_iff_add_nonneg.mp t
  · rw [← neg_nonneg, ← Finset.sum_neg_distrib]
    apply twice
    rintro ⟨i,j⟩ hm
    have t := mono (mul_le_mul_of_nonneg_left
      (show x j - c.hi ≤ -(x i - c.hi) by linarith [(ends i j hm).2]) hk.le)
    rw [mul_neg, odd] at t
    exact sub_nonneg.mpr t |>.trans_eq (sub_eq_add_neg _ _)

/-- Tighten a full-face exponential witness on a subinterval of its argument.
The supporting line to exp at zero gives both improvements, with no new
Taylor evaluation or transmitted boxes. -/
def tighten (full part e : Box) : Box :=
  ⟨e.lo * (max 0 (part.lo - full.lo) + 1), e.hi / (max 0 (full.hi - part.hi) + 1)⟩

private theorem tighten_has {full part e : Box} {t : ℝ}
    (he : PowerCheck m d 1 full e) (hf : full.Has t) (hs : part.Has t) :
    (tighten full part e).Has (Real.exp t) := by
  have h := hf.1.trans hf.2
  have ends {u : ℝ} (hu : full.Has u) : e.Has (Real.exp u) := by
    simpa only [Rat.cast_one, one_mul] using
      power_correct (by norm_num : (0 : ℚ) < 1) hu he
  have hl := (ends (u := full.lo) ⟨le_rfl, h⟩).1
  have hr := (ends (u := full.hi) ⟨h, le_rfl⟩).2
  unfold Box.Has tighten
  push_cast
  constructor
  · have hδ := max_le (sub_nonneg.mpr hf.1) (sub_le_sub_right hs.1 (full.lo : ℝ))
    calc
      _ ≤ Real.exp (full.lo : ℝ) * Real.exp (t - full.lo) := by
        apply mul_le_mul hl _ (by positivity) (Real.exp_pos _).le
        exact (add_le_add_left hδ _).trans (Real.add_one_le_exp _)
      _ = _ := by rw [← Real.exp_add]; ring_nf
  · apply (le_div_iff₀ (by positivity)).mpr
    calc
      _ ≤ Real.exp t * Real.exp ((full.hi : ℝ) - t) := by
        apply mul_le_mul_of_nonneg_left _ (Real.exp_pos _).le
        have hδ := max_le (sub_nonneg.mpr hf.2) (sub_le_sub_left hs.2 (full.hi : ℝ))
        exact (add_le_add_left hδ _).trans (Real.add_one_le_exp _)
      _ ≤ _ := by rw [← Real.exp_add, add_sub_cancel]; exact hr

def subface (z : Fin n → Box) (c k part : Box) (e : Fin n → Box) (i : Fin n) : Box :=
  let y := diff (z i) c
  tighten (product k y) (product part y) (e i)

private theorem subface_has (ha : 0 < A) (hb : 0 < B) {z e : Fin n → Box}
    {c k part : Box} {x : Fin n → ℝ} {t s : ℝ}
    (h : Logistic.Bounds.Valid m d z c k e) (hx : ∀ i, (z i).Has (x i))
    (hc : c.Has t) (hk : k.Has s) (hp : part.Has s) :
    (center A B (subface z c k part e)).Has (loc (psi A B) x t s) := by
  apply total_has
  intro i
  have hi := (h.2 i).1
  apply resp_has ha hb
  · unfold subface tighten
    dsimp
    positivity
  · exact tighten_has (h.2 i).2 (product_has hk (diff_has (hx i) hc))
      (product_has hp (diff_has (hx i) hc))

def HalfSigns (A B : ℚ) (z : Fin n → Box) (w : Witness n) (part : Box) :=
  0 ≤ (center A B (subface z (pointBox w.c.lo) w.k part w.left)).lo ∧
  (center A B (subface z (pointBox w.c.hi) w.k part w.right)).hi ≤ 0

def midpoint (k : Box) := (k.lo + k.hi) / 2

def Split (A B : ℚ) (z : Fin n → Box) (w : Witness n) :=
  HalfSigns A B z w ⟨w.k.lo, midpoint w.k⟩ ∧
  HalfSigns A B z w ⟨midpoint w.k, w.k.hi⟩

/-- Cover a closed interval with at most 2^depth subintervals, stopping
as soon as the supplied sign test succeeds. -/
def cover (test : Box → Bool) : ℕ → Box → Bool
  | 0, c => test c
  | d+1, c => test c ||
      (cover test d ⟨c.lo, midpoint c⟩ && cover test d ⟨midpoint c, c.hi⟩)

private theorem cover_has {test : Box → Bool} {depth : ℕ} {c : Box} {t : ℝ}
    (h : cover test depth c) (ht : c.Has t) : ∃ part, test part ∧ part.Has t := by
  induction depth generalizing c with
  | zero => exact ⟨c, by simpa [cover] using h, ht⟩
  | succ d ih =>
    rw [cover, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨l, r⟩
    · exact ⟨c, h, ht⟩
    rcases le_total t (midpoint c : ℝ) with hl | hr
    · exact ih l ⟨ht.1, hl⟩
    · exact ih r ⟨hr, ht.2⟩

/-- Reuse the full-face exponentials on a smaller location interval. -/
def partWidth (A B : ℚ) (z : Fin n → Box) (c k : Box) (e : Fin n → Box) (part : Box) :=
  width A B z part k fun i ↦
    tighten (product k (diff (z i) c)) (product k (diff (z i) part)) (e i)

private theorem partWidth_has (ha : 0 < A) (hb : 0 < B) {z e : Fin n → Box}
    {c k part : Box} {x : Fin n → ℝ} {t s : ℝ}
    (h : Logistic.Bounds.Valid m d z c k e) (hx : ∀ i, (z i).Has (x i))
    (hc : c.Has t) (hk : k.Has s) (hp : part.Has t) :
    (partWidth A B z c k e part).Has (spread (psi A B) x t s) := by
  apply total_has
  intro i
  refine diff_has (product_has (diff_has (hx i) hp) ?_) (inverse_has h.1 hk)
  have hi := (h.2 i).1
  apply resp_has ha hb
  · unfold tighten
    dsimp
    positivity
  · exact tighten_has (h.2 i).2 (product_has hk (diff_has (hx i) hc))
      (product_has hk (diff_has (hx i) hp))

def Accept (m d : ℕ) (A B : ℚ) (z : Fin n → Box) (w : Witness n) :=
  0 < A ∧ 0 < B ∧ w.c.lo ≤ w.c.hi ∧ 0 < w.k.lo ∧ w.k.lo ≤ w.k.hi ∧
  Logistic.Bounds.Valid m d z (pointBox w.c.lo) w.k w.left ∧
  Logistic.Bounds.Valid m d z (pointBox w.c.hi) w.k w.right ∧
  Logistic.Bounds.Valid m d z w.c (pointBox w.k.lo) w.bottom ∧
  Logistic.Bounds.Valid m d z w.c (pointBox w.k.hi) w.top ∧
  ((0 ≤ (center A B w.left).lo ∧ (center A B w.right).hi ≤ 0) ∨
    (A = B ∧ paired z w.c) ∨ Split A B z w) ∧
  cover (fun p ↦ decide ((partWidth A B z w.c (pointBox w.k.lo) w.bottom p).hi ≤ 0)) 6 w.c ∧
  cover (fun p ↦ decide (0 ≤ (partWidth A B z w.c (pointBox w.k.hi) w.top p).lo)) 6 w.c

instance (m d : ℕ) (A B : ℚ) (z : Fin n → Box) (w : Witness n) :
    Decidable (Accept m d A B z w) := by
  unfold Accept Split HalfSigns
  infer_instance

theorem correct {z : Fin n → Box} {w : Witness n} {x : Fin n → ℝ}
    (h : Accept m d A B z w) (hx : ∀ i, (z i).Has (x i)) (hne : Nonconstant x)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p) :
    w.c.Has p.1 ∧ w.k.Has p.2⁻¹ := by
  obtain ⟨ha, hb, hc, hk, hu, l, r, b, t, signs, hbot, htop⟩ := h
  have pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩
  have hs (s : ℝ) (f : w.k.Has s) :
      0 ≤ loc (psi A B) x w.c.lo s ∧ loc (psi A B) x w.c.hi s ≤ 0 := by
    rcases signs with ⟨hl, hr⟩ | ⟨rfl, h⟩ | ⟨low, high⟩
    · exact ⟨(Rat.cast_nonneg.mpr hl).trans (bounds ha hb l hx (pt _) f).1.1,
        (bounds ha hb r hx (pt _) f).1.2.trans (Rat.cast_nonpos.mpr hr)⟩
    · exact paired_signs ha hx ((Rat.cast_pos.mpr hk).trans_le f.1) h
    · have sub (part : Box) (h : HalfSigns A B z w part) (hf : part.Has s) :
          0 ≤ loc (psi A B) x w.c.lo s ∧ loc (psi A B) x w.c.hi s ≤ 0 :=
        ⟨(Rat.cast_nonneg.mpr h.1).trans (subface_has ha hb l hx (pt _) f hf).1,
          (subface_has ha hb r hx (pt _) f hf).2.trans (Rat.cast_nonpos.mpr h.2)⟩
      rcases le_total s (midpoint w.k : ℝ) with h | h
      · exact sub _ low ⟨f.1, h⟩
      · exact sub _ high ⟨h, f.2⟩
  exact bracket (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) hne
    (Rat.cast_le.mpr hc) (Rat.cast_pos.mpr hk) (Rat.cast_le.mpr hu)
    (fun s f ↦ (hs s f).1) (fun s f ↦ (hs s f).2)
    (fun _ f ↦ by
      obtain ⟨part, sign, hpart⟩ := cover_has hbot f
      exact (partWidth_has ha hb b hx f (pt _) hpart).2.trans
        (Rat.cast_nonpos.mpr (of_decide_eq_true sign)))
    (fun _ f ↦ by
      obtain ⟨part, sign, hpart⟩ := cover_has htop f
      exact (Rat.cast_nonneg.mpr (of_decide_eq_true sign)).trans
        (partWidth_has ha hb t hx f (pt _) hpart).1) hp

open Generic.Binary64

/-- For a log-scale location and reciprocal shape spread, check both
coordinates after transforming back. -/
theorem words {z : Fin n → Box} {w : Witness n} {x : Fin n → ℝ}
    (h : Accept m d A B z w) (hx : ∀ i, (z i).Has (x i)) (hne : Nonconstant x)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p)
    {s : Box} {u v : ℕ} (hs : PowerCheck m d 1 w.c s)
    (hu : finite u) (hv : finite v) (fu : Fits s u) (fv : Fits w.k v) :
    rounds (Real.exp p.1) u ∧ rounds p.2⁻¹ v := by
  obtain ⟨hc, hk⟩ := correct h hx hne hp
  have he := power_correct (by norm_num : (0 : ℚ) < 1) hc hs
  rw [Rat.cast_one, one_mul] at he
  exact ⟨fits_correct hu fu he, fits_correct hv fv hk⟩

end UnivariateML.AsymmetricLogistic.Check
