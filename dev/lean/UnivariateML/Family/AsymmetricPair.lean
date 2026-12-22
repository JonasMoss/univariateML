module

public import UnivariateML.Family.AsymmetricPairScore
public import UnivariateML.Family.AsymmetricPairBracket
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scalar certificates for the asymmetric logistic pair

## Deviations
The excesses must be exactly 1 / 2 and 2, in that order.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open Weibull.Check (rational cast_rational)

def powerBox (H : Box) := product H (inverse logTwoBox)
def negBox (x : Box) := diff (pointBox 0) x

def Ratio (a b t : Box) :=
  let q := product a (inverse b)
  0 < b.lo ∧ 0 < q.lo ∧ 0 < q.hi ∧ LogCheck 16 48 q.lo t ∧ LogCheck 16 48 q.hi t

instance (a b t : Box) : Decidable (Ratio a b t) := by
  unfold Ratio
  infer_instance

private theorem ratio_has {a b t : Box} {x y : ℝ} (h : Ratio a b t)
    (ha : a.Has x) (hb : b.Has y) : t.Has (log (x / y)) := by
  obtain ⟨hd, hl, hu, l, u⟩ := h
  have hq := product_has ha (inverse_has hd hb)
  rw [← div_eq_mul_inv] at hq
  have hpos := Rat.cast_pos (K := ℝ) |>.mpr hl
  exact ⟨(log_correct hl l).1.trans (log_le_log hpos hq.1),
    (log_le_log (hpos.trans_le hq.1) hq.2).trans (log_correct hu u).2⟩

def Odds (A B : ℚ) (H t : Box) :=
  if A = B then t.lo ≤ 0 ∧ 0 ≤ t.hi
  else if A < B then
    Ratio (diff (pointBox B) (inverse H)) (diff (pointBox A) (negBox (inverse H))) t
  else Ratio (diff (pointBox B) (negBox (inverse H))) (diff (pointBox A) (inverse H)) t

instance (A B : ℚ) (H t : Box) : Decidable (Odds A B H t) := by
  unfold Odds
  split_ifs <;> infer_instance

def location (A B : ℚ) (H t : Box) :=
  if A = B then pointBox 0
  else diff (if A < B then negBox logTwoBox else logTwoBox) (product t (inverse (powerBox H)))

private theorem pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

private theorem neg_has {x : Box} {r : ℝ} (h : x.Has r) : (negBox x).Has (-r) := by
  simpa [negBox] using diff_has (pt 0) h

private theorem loc_has {A B : ℚ} {H t : Box} {h k c : ℝ}
    (hh : H.Has h) (hk : (powerBox H).Has k) (hl : logTwoBox.Has (log 2))
    (ph : 0 < H.lo) (pk : 0 < (powerBox H).lo) (ho : Odds A B H t)
    (hc : if (A : ℝ) = B then c = 0 else if (A : ℝ) < B then
      c = -log 2 - log ((B - 1 / h) / (A + 1 / h)) / k
      else c = log 2 - log ((B + 1 / h) / (A - 1 / h)) / k) :
    (location A B H t).Has c := by
  simp only [Rat.cast_inj, Rat.cast_lt] at hc
  unfold Odds at ho
  unfold location
  have hi := inverse_has ph hh
  have hn := neg_has hi
  have hinv := inverse_has pk hk
  split_ifs at ho hc ⊢
  · rw [hc]
    simpa using pt 0
  · have ht := ratio_has ho (diff_has (pt B) hi) (diff_has (pt A) hn)
    rw [hc]
    simpa only [sub_neg_eq_add, one_div, div_eq_mul_inv, one_mul] using
      diff_has (neg_has hl) (product_has ht hinv)
  · have ht := ratio_has ho (diff_has (pt B) hn) (diff_has (pt A) hi)
    rw [hc]
    simpa only [sub_neg_eq_add, one_div, div_eq_mul_inv, one_mul] using
      diff_has hl (product_has ht hinv)


def Accept (f : Model) (xs : Fin 2 → ℕ) (H t s : Box) (e : ℤ) (power scale : ℕ) :=
  (∀ i, finite (xs i)) ∧ rational (xs 0) - f.threshold = 1 / 2 ∧
  rational (xs 1) - f.threshold = 2 ∧ 0 < f.upper ∧ 0 < f.lower ∧
  0 < H.lo ∧ Check f.upper f.lower H ∧ DirectLog 6 48 2 logTwoBox ∧
  0 < (powerBox H).lo ∧ Odds f.upper f.lower H t ∧
  PowerCheck 2 48 1 (reduced (location f.upper f.lower H t) e) s ∧
  finite power ∧ Fits (powerBox H) power ∧ finite scale ∧ Fits (restore s e) scale

instance (f : Model) (xs : Fin 2 → ℕ) (H t s : Box) (e : ℤ) (power scale : ℕ) :
    Decidable (Accept f xs H t s e power scale) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin 2 → ℕ} {H t s : Box} {e : ℤ} {power scale : ℕ}
    (h : Accept f xs H t s e power scale) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 power ∧ rounds p.2 scale := by
  obtain ⟨fin, x0, x1, ha, hb, ph, chk, log2, pk, odds, hs, fa, fp, fb, fs⟩ := h
  have y0 : (decode ∘ xs) 0 - (f.threshold : ℝ) = 1 / 2 := by
    rw [Function.comp_apply, ← cast_rational]
    rw [← Rat.cast_sub, x0]
    norm_num
  have y1 : (decode ∘ xs) 1 - (f.threshold : ℝ) = 2 := by
    rw [Function.comp_apply, ← cast_rational]
    exact_mod_cast x1
  have hx (i : Fin 2) : (f.threshold : ℝ) < (decode ∘ xs) i := by
    apply sub_pos.mp
    fin_cases i
    · change 0 < (decode ∘ xs) 0 - (f.threshold : ℝ)
      rw [y0]; norm_num
    · change 0 < (decode ∘ xs) 1 - (f.threshold : ℝ)
      rw [y1]; norm_num
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨0, 1, ?_⟩
    intro he
    rw [he, y1] at y0
    norm_num at y0
  have logs_eq : logs f (decode ∘ xs) = ![-log 2, log 2] := by
    funext i
    fin_cases i
    · change log ((decode ∘ xs) 0 - (f.threshold : ℝ)) = -log 2
      rw [y0, one_div, log_inv]
    · change log ((decode ∘ xs) 1 - (f.threshold : ℝ)) = log 2
      rw [y1]
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx hne ha hb
  unfold objective at ht
  rw [logs_eq] at ht
  have scores := pair_scores ht
  simp only [transform, inv_inv] at scores
  obtain ⟨hh, plus, minus⟩ := scores
  have hc := pair_location (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)
    (show 0 < p.1 from hp.1) rfl plus minus
  rw [one_div] at plus minus
  have bh := checked ha hb hh plus minus (by ring) chk
  have hl : logTwoBox.Has (log 2) := by
    simpa using direct_correct (by norm_num : (0 : ℚ) < 2) log2
  have bk : (powerBox H).Has p.1 := by
    have m := product_has bh (inverse_has (by norm_num [logTwoBox] : 0 < logTwoBox.lo) hl)
    rwa [mul_inv_cancel_right₀ (log_pos (by norm_num : (1 : ℝ) < 2)).ne'] at m
  have bc := loc_has bh bk hl ph pk odds hc
  have bs := restored (show 0 < p.2 from hp.2) bc log2 hs
  exact ⟨fin, p, hp, hm, hu, fits_correct fa fp bk, fits_correct fb fs bs⟩

end UnivariateML.AsymmetricLogistic.Pair
