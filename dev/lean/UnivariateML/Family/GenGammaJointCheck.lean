module

public import UnivariateML.Family.GenGammaProfile
public import UnivariateML.Family.LogisticInterval
public import UnivariateML.Family.GenGammaLocationCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Prentice fit at nonzero held shape

## Deviations

The checker uses strict signs and a positive rational scale bracket.
It assumes exact input conversion and checks finite coefficient words.
-/

@[expose] public section
namespace UnivariateML.GenGammaJointCheck
open Generic.RationalExp Generic.ArbReplay Generic.Binary64 Real
open Logistic.Bounds (product product_has total total_has diff diff_has inverse inverse_has)
open GenGammaLocationCheck (data endpoint)

variable {n : ℕ}

abbrev Pair := ExpBall × ExpBall

def point (v : ℚ) : Box := ⟨v,v⟩

private theorem pt (v : ℚ) : (point v).Has v := ⟨le_rfl,le_rfl⟩

def Check (e : Pair) (b : Box) := e.1.Valid b.lo ∧ e.2.Valid b.hi
instance {e : Pair} {b : Box} : Decidable (Check e b) := by unfold Check; infer_instance

def rangeExp (e : Pair) : Box := ⟨e.1.value.lo,e.2.value.hi⟩

private theorem exp_has {e : Pair} {b : Box} {v : ℝ} (ok : Check e b) (h : b.Has v) :
    (rangeExp e).Has (exp v) :=
  ⟨(ExpBall.sound ok.1).1.trans (exp_le_exp.mpr h.1),
    (exp_le_exp.mpr h.2).trans (ExpBall.sound ok.2).2⟩

def Weights (l : Fin n → LogBall) (t : Box) (e : Fin n → Pair) :=
  ∀ i, Check (e i) (product t (l i).value)

instance {l : Fin n → LogBall} {t : Box} {e : Fin n → Pair} :
    Decidable (Weights l t e) := by unfold Weights; infer_instance

def scoreBox (l : Fin n → LogBall) (Q s : ℚ) (e : Fin n → Pair) :=
  let y i := (l i).value
  total fun i ↦ product
    (diff (product (point (Q / s)) (diff (product (point n) (y i)) (total y)))
      (point (n * Q^2))) (rangeExp (e i))

variable {x : Fin n → ℚ} {Q s : ℚ} {l : Fin n → LogBall} {e : Fin n → Pair}

private theorem score_has (hl : ∀ i, (l i).Valid (x i))
    (he : Weights l (point (Q / s)) e) :
    (scoreBox l Q s e).Has (∑ i, ((↑Q / (s : ℝ)) *
      (n * log (data x i) - ∑ j, log (data x j)) - n * (Q : ℝ)^2) *
        exp (↑Q / (s : ℝ) * log (data x i))) := by
  have hy (i) := LogBall.sound (hl i)
  have ht := pt (Q/s)
  have hn := pt (n : ℚ)
  have hc := pt (n * Q^2)
  rw [Rat.cast_div] at ht
  rw [Rat.cast_natCast] at hn
  rw [Rat.cast_mul,Rat.cast_natCast,Rat.cast_pow] at hc
  exact total_has fun i ↦ product_has
    (diff_has (product_has ht (diff_has (product_has hn (hy i)) (total_has hy))) hc)
    (exp_has (he i) (product_has ht (hy i)))

def gap (t : Box) (e : Fin n → Pair) (a : Pair) :=
  product t (diff (total fun i ↦ rangeExp (e i)) (product (point n) (rangeExp a)))

private theorem gap_has {t : Box} {r m : ℝ} {z : ℤ} {a : Pair}
    (hl : ∀ i, (l i).Valid (x i)) (ht : t.Has r) (he : Weights l t e)
    (ha : Check a (product t (point (endpoint z))))
    (hm : exp (r * m) * n = ∑ i, exp (r * log (data x i))) :
    (gap t e a).Has (r * (exp (r*m)*n - n * exp (r * (z * unit)))) := by
  rw [hm]
  have hn := pt (n : ℚ)
  rw [Rat.cast_natCast] at hn
  have hz := pt (endpoint z)
  rw [show (endpoint z : ℝ) = z * unit by simp [endpoint,unit]] at hz
  exact product_has ht (diff_has (total_has fun i ↦
    exp_has (he i) (product_has ht (LogBall.sound (hl i))))
    (product_has hn (exp_has ha (product_has ht hz))))

private theorem nonpos {u v r : ℝ} (h : u ≤ v) :
    r * (exp (r*u)*n - n * exp (r*v)) ≤ 0 := by
  rw [mul_comm (exp _)]
  rcases le_total 0 r with pos|neg
  · exact mul_nonpos_of_nonneg_of_nonpos pos (sub_nonpos.mpr
      (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_left h pos))
        (Nat.cast_nonneg n)))
  · exact mul_nonpos_of_nonpos_of_nonneg neg (sub_nonneg.mpr
      (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonpos_left h neg))
        (Nat.cast_nonneg n)))

structure Witness (n : ℕ) where
  scale : Box
  logs : Fin n → LogBall
  low : Fin n → Pair
  high : Fin n → Pair
  middle : Fin n → Pair
  lower : Pair
  upper : Pair

def ratio (Q : ℚ) (b : Box) := product (point Q) (inverse b)

def Accept (x : Fin n → ℚ) (Q : ℚ) (m w : ℕ) (c : Witness n) :=
  let b := c.scale
  let t := ratio Q b
  0 < n ∧ Q ≠ 0 ∧ finite m ∧ finite w ∧ (∃ i j, x i ≠ x j) ∧
    0 < b.lo ∧ endpoint (left w) ≤ b.lo ∧ b.hi ≤ endpoint (right w) ∧ b.lo < b.hi ∧
    (∀ i, (c.logs i).Valid (x i)) ∧
    Weights c.logs (point (Q/b.lo)) c.low ∧ Weights c.logs (point (Q/b.hi)) c.high ∧
    0 < (scoreBox c.logs Q b.lo c.low).lo ∧ (scoreBox c.logs Q b.hi c.high).hi < 0 ∧
    Weights c.logs t c.middle ∧
    Check c.lower (product t (point (endpoint (left m)))) ∧
    Check c.upper (product t (point (endpoint (right m)))) ∧
    0 < (gap t c.middle c.lower).lo ∧ (gap t c.middle c.upper).hi < 0

instance {m w : ℕ} {c : Witness n} : Decidable (Accept x Q m w c) := by
  unfold Accept finite
  infer_instance


open Filter GenGammaTwoPoint
open scoped Topology

def Escape (x : Fin n → ℚ) (Q : ℚ) :=
  Q ≠ 0 ∧ ∃ hn : 0 < n, (∀ i, 0 < x i) ∧ ∀ i, x i = x ⟨0,hn⟩

instance : Decidable (Escape x Q) := by unfold Escape; infer_instance

theorem Escape.correct (ok : Escape x Q) :
    ∃ μ, Tendsto (fun σ ↦ sampleLogLik (data x) (μ, σ, Q)) (𝓝[>] 0) atTop := by
  obtain ⟨_,hn,pos,eq⟩ := ok
  exact (Shape2GenGamma.held_Q_mle hn
    (fun i ↦ show 0 < data x i from Rat.cast_pos.mpr (pos i)) Q).2
    (fun i j ↦ by simp only [data,eq i,eq j])

private theorem location_word {m : ℕ} {r u : ℝ} {t : Box} {a b : Pair}
    (hw : finite m) (hl : ∀ i, (l i).Valid (x i)) (ht : t.Has r)
    (he : Weights l t e)
    (ha : Check a (product t (point (endpoint (left m)))))
    (hb : Check b (product t (point (endpoint (right m)))))
    (pos : 0 < (gap t e a).lo) (neg : (gap t e b).hi < 0)
    (hm : exp (r * u) * n = ∑ i, exp (r * log (data x i))) : rounds u m := by
  have low := (Rat.cast_pos.mpr pos).trans_le (gap_has hl ht he ha hm).1
  have high := (gap_has hl ht he hb hm).2.trans_lt (Rat.cast_lt_zero.mpr neg)
  refine signed_cell hw ⟨Or.inl (lt_of_not_ge fun h ↦ low.not_ge (nonpos h)),Or.inl ?_⟩
  apply lt_of_not_ge
  intro h
  have rev := nonpos (n := n) (r := r) h
  linarith

theorem Accept.correct {m w : ℕ} {c : Witness n} (ok : Accept x Q m w c) :
    ∃ p : ℝ × ℝ, p ∈ Normal.domain ∧
      IsMaxOn (fun s ↦ sampleLogLik (data x) (s.1,s.2,Q)) Normal.domain p ∧
      (∀ q ∈ Normal.domain,
        IsMaxOn (fun s ↦ sampleLogLik (data x) (s.1,s.2,Q)) Normal.domain q → q = p) ∧
      rounds p.1 m ∧ rounds p.2 w := by
  obtain ⟨hn,hq,hm,hw,⟨i,j,ne⟩,pos,leftCut,rightCut,lt,logs,low,high,hl,hh,mid,a,b,pa,pb⟩ := ok
  have hx (k) : 0 < data x k := Rat.cast_pos.mpr (logs k).1
  obtain ⟨p,hp,best,uniq,eq,sign⟩ := GenGammaProfile.profile hn hx
    ⟨i,j,by simpa [data] using ne⟩ (Rat.cast_ne_zero.mpr hq)
  have h₁ := (sign c.scale.lo (Rat.cast_pos.mpr pos)).1
    ((Rat.cast_pos.mpr hl).trans_le (score_has logs low).1)
  have h₂ := (sign c.scale.hi (Rat.cast_pos.mpr (pos.trans lt))).2
    ((score_has logs high).2.trans_lt (Rat.cast_lt_zero.mpr hh))
  have ht : (ratio Q c.scale).Has ((Q : ℝ)/p.2) := by
    rw [div_eq_mul_inv]
    exact product_has (pt Q) (inverse_has pos ⟨h₁.le,h₂.le⟩)
  refine ⟨p,hp,best,uniq,location_word hm logs ht mid a b pa pb eq,
    signed_cell hw ⟨Or.inl ?_,Or.inl ?_⟩⟩
  · simpa [endpoint,unit] using lt_of_le_of_lt (Rat.cast_le.mpr leftCut) h₁
  · simpa [endpoint,unit] using h₂.trans_le (Rat.cast_le.mpr rightCut)

end UnivariateML.GenGammaJointCheck
