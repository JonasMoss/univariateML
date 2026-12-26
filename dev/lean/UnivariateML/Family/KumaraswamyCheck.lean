module

public import UnivariateML.Family.Kumaraswamy
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Kumaraswamy rounding

A positive score at the left endpoint and a negative score at the right
bracket the first shape. Transport both endpoints through the increasing
conditional optimum to enclose the second shape.

## Deviations

Joint checks require nonconstant binary64 samples. Both single holds
also support constant samples. Only finite words are checked. Failed
checks are inconclusive. There is no assumption excluding midpoint ties.
-/

@[expose] public section
namespace UnivariateML.Kumaraswamy.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational)
variable {n m d : ℕ}

theorem shape_mono (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo 0 1) :
    MonotoneOn (shape x) (Ioi 0) := by
  intro a ha b hb ab
  apply div_le_div_of_nonneg_left (Nat.cast_nonneg _) (G_pos hn hx hb)
  apply Finset.sum_le_sum
  intro i _
  apply neg_le_neg
  exact Real.log_le_log (sub_pos.mpr (q_lt_one ha (t_pos hx i)))
    (sub_le_sub_left (exp_le_exp.mpr (neg_le_neg
      (mul_le_mul_of_nonneg_right ab (t_pos hx i).le))) _)

private theorem locate {f g : ℝ → ℝ} {p l r : ℝ}
    (conc : StrictConcaveOn ℝ (Ioi 0) f) (hd : ∀ {a}, 0 < a → HasDerivAt f (g a) a)
    (hp : 0 < p) (mx : IsMaxOn f (Ioi 0) p) (hl : 0 < l) (hr : 0 < r)
    (sl : 0 < g l) (sr : g r < 0) : p ∈ Icc l r := by
  have zero := (mx.isLocalMax (isOpen_Ioi.mem_nhds hp)).hasDerivAt_eq_zero
    (hd hp)
  have anti := conc.strictAntiOn_deriv
    (fun _ h ↦ (hd h).differentiableAt)
  have left : l ≤ p := by
    by_contra! bad
    have h := anti hp hl bad
    rw [(hd hl).deriv, (hd hp).deriv, zero] at h
    exact sl.not_ge h.le
  have right : p ≤ r := by
    by_contra! bad
    have h := anti hr hp bad
    rw [(hd hr).deriv, (hd hp).deriv, zero] at h
    exact sr.not_ge h.le
  exact ⟨left,right⟩

theorem at_maximum (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo 0 1)
    {p : ℝ × ℝ} (hp : p ∈ domain)
    (best : IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p)
    : p.2 = shape x p.1 ∧ IsMaxOn (profile x) (Ioi 0) p.1 := by
  obtain ⟨pos, strict⟩ := held_a hn hx hp.1
  have eq : p.2 = shape x p.1 := by
    by_contra ne
    exact (strict p.2 hp.2 ne).not_ge
      (best (show (p.1, shape x p.1) ∈ domain from ⟨hp.1,pos⟩))
  have mx : IsMaxOn (profile x) (Ioi 0) p.1 := by
    intro a ha
    have h := best (show (a, shape x a) ∈ domain from ⟨ha, (held_a hn hx ha).1⟩)
    change profile x a ≤ logLik x p.1 p.2 at h
    rwa [eq] at h
  exact ⟨eq, mx⟩

theorem bracket (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo 0 1)
    {p : ℝ × ℝ} (hp : p ∈ domain)
    (best : IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p)
    {l r : ℝ} (hl : 0 < l) (hr : 0 < r)
    (sl : 0 < score x l) (sr : score x r < 0) :
    p.1 ∈ Icc l r ∧ p.2 ∈ Icc (shape x l) (shape x r) := by
  obtain ⟨eq, mx⟩ := at_maximum hn hx hp best
  obtain ⟨left, right⟩ := locate (profile_strictConcave hn hx)
    (g := score x) (fun ha ↦ profile_deriv hn hx ha) hp.1 mx hl hr sl sr
  rw [eq]
  exact ⟨⟨left,right⟩, shape_mono hn hx hl hp.1 left, shape_mono hn hx hp.1 hr right⟩

structure Probe (n : ℕ) where
  a : ℚ
  q : Fin n → Box
  y : Fin n → Box

def one := pointBox 1

lemma point (a : ℚ) : (pointBox a).Has a := ⟨le_rfl, le_rfl⟩
lemma one_has : one.Has 1 := by simpa [one] using point 1

def Probe.g (p : Probe n) := diff (pointBox 0) (total p.y)
def Probe.b (p : Probe n) := product (pointBox n) (inverse p.g)
def Probe.eval (p : Probe n) (z : Fin n → Box) (b : Box) :=
  let slope := total fun i ↦ product (product (z i) (p.q i)) (inverse (diff one (p.q i)))
  diff (diff (pointBox (n / p.a)) (product (diff b one) slope)) (diff (pointBox 0) (total z))

def Probe.s (p : Probe n) (z : Fin n → Box) := p.eval z p.b

def Probe.Valid (p : Probe n) (m d : ℕ) (z : Fin n → Box) :=
  0 < p.a ∧ 0 < p.g.lo ∧ ∀ i,
    PowerCheck m d p.a (z i) (p.q i) ∧ 0 < (diff one (p.q i)).lo ∧
    Covers m d (p.y i).lo ∧ Covers m d (p.y i).hi ∧
    (bounds m d (p.y i).lo).hi ≤ (diff one (p.q i)).lo ∧
    (diff one (p.q i)).hi ≤ (bounds m d (p.y i).hi).lo

instance (p : Probe n) (m d : ℕ) (z : Fin n → Box) : Decidable (p.Valid m d z) := by
  unfold Probe.Valid
  infer_instance

theorem Probe.enclose_of_bounds {p : Probe n} {z : Fin n → Box} {x : Fin n → ℝ}
    (hgpos : 0 < p.g.lo) (hcpos : ∀ i, 0 < (diff one (p.q i)).lo)
    (hz : ∀ i, (z i).Has (log (x i)))
    (hq : ∀ i, (p.q i).Has (exp (-(p.a * t x i))))
    (hy : ∀ i, (p.y i).Has (log (1 - exp (-(p.a * t x i))))) :
    p.b.Has (shape x p.a) ∧
      ∀ {b : Box} {u : ℝ}, b.Has u → (p.eval z b).Has (fixedScore x u p.a) := by
  have hc (i : Fin n) := diff_has one_has (hq i)
  have hg : p.g.Has (G x p.a) := by
    simpa only [Probe.g, G, Rat.cast_zero, zero_sub, Finset.sum_neg_distrib]
      using diff_has (point 0) (total_has hy)
  have hb : p.b.Has (shape x p.a) := by
    simpa only [Probe.b, shape, div_eq_mul_inv, Rat.cast_natCast] using
      product_has (point (n : ℚ)) (inverse_has hgpos hg)
  have slope (i : Fin n) :
      (product (product (z i) (p.q i)) (inverse (diff one (p.q i)))).Has (g₁ (t x i) p.a) := by
    simpa only [g₁, div_eq_mul_inv, show -t x i = log (x i) by simp [t]] using
      product_has (product_has (hz i) (hq i)) (inverse_has (hcpos i) (hc i))
  refine ⟨hb, ?_⟩
  have ht : (diff (pointBox 0) (total z)).Has (∑ i, t x i) := by
    simpa only [t, Finset.sum_neg_distrib, Rat.cast_zero, zero_sub] using
      diff_has (point 0) (total_has hz)
  intro b u hu
  have r := diff_has (diff_has (point (n / p.a))
    (product_has (diff_has hu one_has) (total_has slope))) ht
  convert r using 1
  · rfl
  unfold fixedScore G₁
  push_cast
  ring

theorem Probe.enclose {p : Probe n} {z : Fin n → Box} {x : Fin n → ℝ}
    (h : p.Valid m d z) (hz : ∀ i, (z i).Has (log (x i))) :
    p.b.Has (shape x p.a) ∧
      ∀ {b : Box} {u : ℝ}, b.Has u → (p.eval z b).Has (fixedScore x u p.a) := by
  let q := fun i ↦ exp (-(p.a * t x i))
  have hq (i : Fin n) : (p.q i).Has (q i) := by
    simpa only [q, t, mul_neg, neg_neg] using power_correct h.1 (hz i) (h.2.2 i).1
  have hc (i : Fin n) := diff_has one_has (hq i)
  have hy (i : Fin n) : (p.y i).Has (log (1-q i)) := by
    obtain ⟨_, pos, lo, hi, left, right⟩ := h.2.2 i
    have hp := (Rat.cast_pos.mpr pos).trans_le (hc i).1
    exact ⟨(le_log_iff_exp_le hp).mpr
        ((bounds_correct lo).2.trans ((Rat.cast_le.mpr left).trans (hc i).1)),
      (log_le_iff_le_exp hp).mpr
        ((hc i).2.trans ((Rat.cast_le.mpr right).trans (bounds_correct hi).1))⟩
  exact Probe.enclose_of_bounds h.2.1 (fun i ↦ (h.2.2 i).2.1) hz hq hy

theorem Probe.correct {p : Probe n} {z : Fin n → Box} {x : Fin n → ℝ}
    (h : p.Valid m d z) (hz : ∀ i, (z i).Has (log (x i))) :
    p.b.Has (shape x p.a) ∧ (p.s z).Has (score x p.a) := by
  obtain ⟨hb, hs⟩ := Probe.enclose h hz
  refine ⟨hb, ?_⟩
  rw [show score x p.a = fixedScore x (shape x p.a) p.a by
    unfold score fixedScore shape
    ring]
  exact hs hb

theorem inputs {xs : Fin n → ℕ} {z : Fin n → Box}
    (inp : ∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) < 1 ∧
      LogCheck m d (rational (xs i)) (z i)) :
    (∀ k, (decode ∘ xs) k ∈ Ioo (0 : ℝ) 1) ∧
      ∀ k, (z k).Has (log ((decode ∘ xs) k)) := by
  let x := decode ∘ xs
  have hx (k : Fin n) : x k ∈ Ioo (0 : ℝ) 1 := by
    rw [show x k = (rational (xs k) : ℝ) from (cast_rational _).symm]
    exact ⟨Rat.cast_pos.mpr (inp k).2.1, by exact_mod_cast (inp k).2.2.1⟩
  have hz (k : Fin n) : (z k).Has (log (x k)) := by
    rw [show x k = (rational (xs k) : ℝ) from (cast_rational _).symm]
    exact log_correct (inp k).2.1 (inp k).2.2.2
  exact ⟨hx, hz⟩

def Accept (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Probe n) (a b : ℕ) :=
  (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) < 1 ∧
    LogCheck m d (rational (xs i)) (z i)) ∧
  (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  finite a ∧ finite b ∧ Fits ⟨l.a, r.a⟩ a ∧ Fits ⟨l.b.lo, r.b.hi⟩ b ∧
  l.Valid m d z ∧ r.Valid m d z ∧ 0 < (l.s z).lo ∧ (r.s z).hi < 0

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Probe n) (a b : ℕ) :
    Decidable (Accept m d xs z l r a b) := by
  unfold Accept finite
  infer_instance

theorem certified {xs : Fin n → ℕ} {z : Fin n → Box} {l r : Probe n} {a b : ℕ}
    (h : Accept m d xs z l r a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ domain, IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p ∧
      (∀ q ∈ domain, IsMaxOn (fun s ↦ logLik (decode ∘ xs) s.1 s.2) domain q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨inp, ⟨i,j,ne⟩, fa, fb, ca, cb, vl, vr, sl, sr⟩ := h
  obtain ⟨hx, hz⟩ := inputs (m := m) (d := d) (xs := xs) (z := z) inp
  have hn := Nat.zero_lt_of_lt i.isLt
  have hij : (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    simp only [Function.comp_apply, ← cast_rational]
    exact_mod_cast ne
  obtain ⟨p, ⟨hp, hm⟩, uniq⟩ := existsUnique_joint hn hx ⟨i,j,hij⟩
  obtain ⟨bl, dl⟩ := Probe.correct (p := l) vl hz
  obtain ⟨br, dr⟩ := Probe.correct (p := r) vr hz
  obtain ⟨ah,bh⟩ := bracket hn hx hp hm (Rat.cast_pos.mpr vl.1) (Rat.cast_pos.mpr vr.1)
    ((Rat.cast_pos.mpr sl).trans_le dl.1) (dr.2.trans_lt (by exact_mod_cast sr))
  exact ⟨fun k ↦ (inp k).1, p, hp, hm, fun q hq hmax ↦ uniq q ⟨hq,hmax⟩,
    fits_correct fa ca ah, fits_correct fb cb ⟨bl.1.trans bh.1, bh.2.trans br.2⟩⟩


/-- With the first shape held at a positive binary64 word, only one probe is needed.
This case also covers constant data. -/
def HeldA (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (p : Probe n) (a b : ℕ) :=
  0 < n ∧ (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) < 1 ∧
    LogCheck m d (rational (xs i)) (z i)) ∧
  finite a ∧ p.a = rational a ∧ finite b ∧ Fits p.b b ∧ p.Valid m d z

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (p : Probe n) (a b : ℕ) :
    Decidable (HeldA m d xs z p a b) := by
  unfold HeldA finite
  infer_instance

theorem held_a_certified {xs : Fin n → ℕ} {z : Fin n → Box} {p : Probe n} {a b : ℕ}
    (h : HeldA m d xs z p a b) :
    (∀ i, finite (xs i)) ∧ finite a ∧ 0 < decode a ∧
    ∃ v > 0, (∀ w > 0, w ≠ v →
      logLik (decode ∘ xs) (decode a) w < logLik (decode ∘ xs) (decode a) v) ∧ rounds v b := by
  obtain ⟨hn, inp, fa, eq, fb, fit, valid⟩ := h
  obtain ⟨hx, hz⟩ := inputs (m := m) (d := d) (xs := xs) (z := z) inp
  rw [← cast_rational, ← eq]
  have pos : 0 < (p.a : ℝ) := Rat.cast_pos.mpr valid.1
  obtain ⟨hp, strict⟩ := held_a hn hx pos
  exact ⟨fun k ↦ (inp k).1, fa, pos, _, hp, strict,
    fits_correct fb fit (Probe.correct (p := p) valid hz).1⟩

/-- With b held, bracket the unique first shape by fixed-b score signs. -/
def HeldB (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Probe n) (a b : ℕ) :=
  0 < n ∧ (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) < 1 ∧
    LogCheck m d (rational (xs i)) (z i)) ∧
  finite a ∧ finite b ∧ 0 < rational b ∧ Fits ⟨l.a, r.a⟩ a ∧
  l.Valid m d z ∧ r.Valid m d z ∧
  0 < (l.eval z (pointBox (rational b))).lo ∧ (r.eval z (pointBox (rational b))).hi < 0

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Probe n) (a b : ℕ) :
    Decidable (HeldB m d xs z l r a b) := by
  unfold HeldB finite
  infer_instance

theorem held_b_certified {xs : Fin n → ℕ} {z : Fin n → Box} {l r : Probe n} {a b : ℕ}
    (h : HeldB m d xs z l r a b) :
    (∀ i, finite (xs i)) ∧ finite b ∧ 0 < decode b ∧
    ∃ v ∈ Ioi 0, IsMaxOn (fun u ↦ logLik (decode ∘ xs) u (decode b)) (Ioi 0) v ∧
      (∀ w ∈ Ioi 0, IsMaxOn (fun u ↦ logLik (decode ∘ xs) u (decode b)) (Ioi 0) w → w = v) ∧
      rounds v a := by
  obtain ⟨hn, inp, fa, fb, pos, fit, vl, vr, sl, sr⟩ := h
  obtain ⟨hx, hz⟩ := inputs (m := m) (d := d) (xs := xs) (z := z) inp
  rw [← cast_rational]
  have hb : 0 < (rational b : ℝ) := Rat.cast_pos.mpr pos
  obtain ⟨v, ⟨hv,best⟩, uniq⟩ := held_b hn hx hb
  have dl := (Probe.enclose (p := l) vl hz).2 (point (rational b))
  have dr := (Probe.enclose (p := r) vr hz).2 (point (rational b))
  have box := locate (g := fixedScore (decode ∘ xs) (rational b))
    (held_b_strictConcave hn hx hb) (fun ha ↦ fixed_deriv hx _ ha) hv best
    (Rat.cast_pos.mpr vl.1) (Rat.cast_pos.mpr vr.1)
    ((Rat.cast_pos.mpr sl).trans_le dl.1) (dr.2.trans_lt (by exact_mod_cast sr))
  exact ⟨fun i ↦ (inp i).1, fb, hb, v, hv, best, fun w hw hm ↦ uniq w ⟨hw,hm⟩,
    fits_correct fa fit box⟩

end UnivariateML.Kumaraswamy.Check
