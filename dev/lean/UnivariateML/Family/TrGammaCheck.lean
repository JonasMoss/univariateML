module

public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape rounding for transformed and inverse transformed gamma

With scale and power fixed, the derivative vanishes when digamma equals
the signed power times the mean log ratio. We bound each log ratio from
the exact input words, without first rounding the ratio to a double.

## Deviations

Only the first shape is free. A successful overflow check rules out every
finite rounding. Witness generation and completeness are external.
-/

@[expose] public section
namespace UnivariateML.TrGamma.Check
open Real Set Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Weibull.Check (rational cast_rational)
open Logistic.Check (pointBox)
open Gamma.Check (Probe average average_has WordCheck WordResult)

variable {n m d p a b : ℕ} {xs : Fin n → ℕ} {inv : Bool}

structure Witness (n : ℕ) where
  logs : Fin n → Box
  left : Probe
  right : Probe

def target (inv : Bool) (p : ℕ) (w : Witness n) :=
  product (pointBox (if inv then -rational p else rational p)) (average w.logs)

def Accept (inv : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p a : ℕ) (w : Witness n) (b : ℕ) :=
  0 < n ∧ finite p ∧ 0 < rational p ∧ finite a ∧ 0 < rational a ∧
  (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧
    LogCheck m d (rational (xs i) / rational a) (w.logs i)) ∧
  Probe.Valid m d w.left ∧ Probe.Valid m d w.right ∧
  w.left.psi.hi < (target inv p w).lo ∧ (target inv p w).hi < w.right.psi.lo ∧
  WordCheck ⟨w.left.t, w.right.t⟩ b

instance (inv : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p a : ℕ) (w : Witness n) (b : ℕ) :
    Decidable (Accept inv m d xs p a w b) := by
  unfold Accept finite
  infer_instance

noncomputable def logLik (inv : Bool) (x : Fin n → ℝ) (p a k : ℝ) :=
  if inv then InverseTransformedGamma.logLik x k p a
  else TransformedGamma.logLik x k p a

noncomputable def statistic (inv : Bool) (x : Fin n → ℝ) (p a : ℝ) :=
  (if inv then -p else p) * Gamma.avg (fun i ↦ log (x i) - log a)

private theorem score {k : ℝ} (hk : 0 < k) (inv : Bool) (x : Fin n → ℝ) (p a : ℝ) :
    HasDerivAt (logLik inv x p a) (statistic inv x p a - Gamma.digamma k) k := by
  let t := fun i ↦ (if inv then -p else p) * (log (x i) - log a)
  let c := log p - Gamma.avgLog x - Gamma.avg (fun i ↦ exp (t i))
  have he : logLik inv x p a =
      fun s ↦ c + s * statistic inv x p a - (log ∘ Real.Gamma) s := by
    funext s
    have neg (i : Fin n) : p * (log a - log (x i)) = -p * (log (x i) - log a) := by ring
    cases inv <;>
      simp only [logLik, Bool.false_eq_true, ite_false, ite_true, InverseTransformedGamma.logLik,
        TransformedGamma.logLik, TransformedGamma.loss, statistic, c, t, Gamma.avg, neg,
        Function.comp_apply, Finset.sum_sub_distrib, ← Finset.mul_sum] <;> ring
  rw [he]
  have h :=
    (((hasDerivAt_id' k).mul_const (statistic inv x p a)).const_add c).sub
      (Gamma.hasDerivAt_logGamma hk)
  rw [one_mul] at h
  exact h

variable {w : Witness n}

theorem Accept.correct (h : Accept inv m d xs p a w b) :
    0 < decode p ∧ 0 < decode a ∧ (∀ i, 0 < decode (xs i)) ∧
    ∃ k, WordResult k b ∧ ∀ t, t ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (logLik inv (decode ∘ xs) (decode p) (decode a)) (Ioi 0) t ↔ t = k := by
  obtain ⟨hn, _, hp, _, ha, data, L, H, lo, hi, words⟩ := h
  have hp' : 0 < decode p := by rw [← cast_rational]; exact Rat.cast_pos.mpr hp
  have ha' : 0 < decode a := by rw [← cast_rational]; exact Rat.cast_pos.mpr ha
  have hx (i : Fin n) : 0 < decode (xs i) := by
    rw [← cast_rational]
    exact Rat.cast_pos.mpr (data i).2.1
  refine ⟨hp', ha', hx, ?_⟩
  let x := decode ∘ xs
  have hex : ∃! t, t ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (logLik inv x (decode p) (decode a)) (Ioi 0) t := by
    cases inv
    · exact TransformedGamma.heldScalePower hn (x := x) hx ha' hp'
    · exact InverseTransformedGamma.heldScalePower hn (x := x) hx ha' hp'
  obtain ⟨k, ⟨hk, hm⟩, hu⟩ := hex
  refine ⟨k, ?_, fun t ↦ ⟨hu t, by rintro rfl; exact ⟨hk, hm⟩⟩⟩
  have hz := (hm.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero
    (score hk inv x (decode p) (decode a))
  have ht : (target inv p w).Has (Gamma.digamma k) := by
    rw [← sub_eq_zero.mp hz]
    unfold statistic target
    apply product_has
    · cases inv <;> simp [pointBox, Box.Has, cast_rational]
    · apply average_has
      intro i
      have e := log_correct (div_pos (data i).2.1 ha) (data i).2.2
      rw [Rat.cast_div, cast_rational, cast_rational, log_div (hx i).ne' ha'.ne'] at e
      exact e
  have l : w.left.psi.Has (Gamma.digamma w.left.t) :=
    Gamma.Bounds.enclosure_correct L.1 L.2
  have r : w.right.psi.Has (Gamma.digamma w.right.t) :=
    Gamma.Bounds.enclosure_correct H.1 H.2
  apply words.correct
  exact ⟨((Gamma.digamma_strictMono.lt_iff_lt (Rat.cast_pos.mpr L.1) hk).mp
    (l.2.trans_lt ((Rat.cast_lt.mpr lo).trans_le ht.1))).le,
    ((Gamma.digamma_strictMono.lt_iff_lt hk (Rat.cast_pos.mpr H.1)).mp
      (ht.2.trans_lt ((Rat.cast_lt.mpr hi).trans_le r.1))).le⟩

end UnivariateML.TrGamma.Check
