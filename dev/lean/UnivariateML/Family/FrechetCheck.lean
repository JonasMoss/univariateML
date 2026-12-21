module

public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-threshold Fréchet certification from binary64 sample words

For strictly positive excesses, pass their exact reciprocals to the
Weibull bracket. Compare against reciprocals of the public scale cuts
in reverse order, avoiding any intermediate rounding of the scale.

## Deviations
This checker treats the threshold as fixed. Only strict interior
certificates are accepted. Rejection is inconclusive and gives no
classification of boundary cases or free-threshold fits.
-/

@[expose] public section

namespace UnivariateML.Frechet.Check

open Set Generic.Binary64 Generic.RationalExp Weibull.Check

variable {n m d : ℕ}

def excess (xs : Fin n → ℕ) (mu : ℕ) (i : Fin n) : ℚ := rational (xs i) - rational mu

private theorem excess_eq (xs : Fin n → ℕ) (mu : ℕ) (i : Fin n) :
    (excess xs mu i : ℝ) = decode (xs i) - decode mu := by
  rw [excess, Rat.cast_sub, cast_rational, cast_rational]

private theorem transfer {y : Fin n → ℝ} (hy : ∀ i, 0 < y i) {p : ℝ × ℝ}
    (hp : p ∈ Weibull.domain ∧ IsMaxOn
      (fun q ↦ Weibull.logLik (Weibull.Inverse.reciprocal y) q.1 q.2) Weibull.domain p) :
    (p.1, p.2⁻¹) ∈ Weibull.domain ∧
      IsMaxOn (fun q ↦ Weibull.Inverse.logLik y q.1 q.2) Weibull.domain (p.1, p.2⁻¹) := by
  refine ⟨⟨hp.1.1, inv_pos.mpr hp.1.2⟩, ?_⟩
  intro q hq
  change Weibull.Inverse.logLik y q.1 q.2 ≤ Weibull.Inverse.logLik y p.1 p.2⁻¹
  rw [Weibull.Inverse.logLik_reciprocal hy q.1 hq.2,
    Weibull.Inverse.logLik_reciprocal hy p.1 (inv_pos.mpr hp.1.2), inv_inv]
  exact sub_le_sub_right (hp.2 (show (q.1, q.2⁻¹) ∈ Weibull.domain from
    ⟨hq.1, inv_pos.mpr hq.2⟩)) _


private theorem invert_cuts {l u : ℚ} (hl : 0 < l) (hu : 0 < u) {t : ℝ} (ht : 0 < t)
    (h : Real.log t ∈ Ioo (Real.log (↑(u⁻¹) : ℝ)) (Real.log (↑(l⁻¹) : ℝ))) :
    t⁻¹ ∈ Ioo (l : ℝ) (u : ℝ) := by
  have hl' : 0 < (l : ℝ) := Rat.cast_pos.mpr hl
  have hu' : 0 < (u : ℝ) := Rat.cast_pos.mpr hu
  rw [Rat.cast_inv, Rat.cast_inv] at h
  have h₁ := (Real.log_lt_log_iff (inv_pos.mpr hu') ht).mp h.1
  have h₂ := (Real.log_lt_log_iff ht (inv_pos.mpr hl')).mp h.2
  exact ⟨by simpa only [inv_inv] using (inv_lt_inv₀ (inv_pos.mpr hl') ht).mpr h₂,
    by simpa only [inv_inv] using (inv_lt_inv₀ ht (inv_pos.mpr hu')).mpr h₁⟩

def Accept (m d : ℕ) (xs : Fin n → ℕ) (mu : ℕ) (z : Fin n → Box)
    (a b : Probe n) (w v : ℕ) :=
  0 < n ∧ finite mu ∧ (∀ i, finite (xs i) ∧ 0 < excess xs mu i) ∧
  (∃ i j, excess xs mu i ≠ excess xs mu j) ∧
  finite w ∧ finite v ∧ lowerCut w < a.k ∧ b.k < upperCut w ∧
  0 < lowerCut v ∧ 0 < upperCut v ∧
  (∀ i, LogCheck m d (excess xs mu i)⁻¹ (z i)) ∧
  LogCheck m d (upperCut v)⁻¹ a.cutLog ∧ LogCheck m d (lowerCut v)⁻¹ b.cutLog ∧
  Bracket m d z a b

instance (m d : ℕ) (xs : Fin n → ℕ) (mu : ℕ) (z : Fin n → Box)
    (a b : Probe n) (w v : ℕ) : Decidable (Accept m d xs mu z a b w v) := by
  unfold Accept finite
  infer_instance

def check (m d : ℕ) (xs : Fin n → ℕ) (mu : ℕ) (z : Fin n → Box)
    (a b : Probe n) (w v : ℕ) : Bool :=
  decide (Accept m d xs mu z a b w v)

/-- The held threshold and original data are finite and every excess is positive.
Both words round the same global maximizer on the full positive quadrant. -/
theorem check_correct {xs : Fin n → ℕ} {mu : ℕ} {z : Fin n → Box}
    {a b : Probe n} {w v : ℕ} (h : check m d xs mu z a b w v = true) :
    finite mu ∧ (∀ i, finite (xs i) ∧ decode mu < decode (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ Weibull.domain ∧ IsMaxOn
      (fun q ↦ Weibull.Inverse.logLik (fun i ↦ decode (xs i) - decode mu) q.1 q.2)
        Weibull.domain p) ∧ rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hn, hmu, hx, ⟨i, j, hij⟩, hw, hv, hka, hkb, hl, hu, hz, ha, hb, hbr⟩ :=
    of_decide_eq_true h
  let y := fun i ↦ decode (xs i) - decode mu
  have hy (t) : 0 < y t := by
    unfold y
    rw [← excess_eq]
    exact Rat.cast_pos.mpr (hx t).2
  have ne : y i ≠ y j := by
    unfold y
    rw [← excess_eq, ← excess_eq]
    exact_mod_cast hij
  have hrec (t) : 0 < Weibull.Inverse.reciprocal y t := inv_pos.mpr (hy t)
  have hlog (t) : (z t).Has (Weibull.logSample (Weibull.Inverse.reciprocal y) t) := by
    have he := log_correct (inv_pos.mpr (hx t).2) (hz t)
    rw [Rat.cast_inv, excess_eq] at he
    exact he
  have hne : Weibull.Inverse.reciprocal y i ≠ Weibull.Inverse.reciprocal y j := by
    simpa only [Weibull.Inverse.reciprocal, ne_eq, inv_inj] using ne
  obtain ⟨p, ⟨hp, hk, hs⟩, _⟩ := bracket_correct hn hrec ⟨i, j, hne⟩ hlog
    (log_correct (inv_pos.mpr hu) ha) (log_correct (inv_pos.mpr hl) hb) hbr
  have hs' := invert_cuts hl hu hp.1.2 hs
  have hmax := transfer hy hp
  obtain ⟨r, _, uniq⟩ := Weibull.Inverse.jointMLE hn hy ⟨i, j, ne⟩
  refine ⟨hmu, fun t ↦ ⟨(hx t).1, sub_pos.mp (hy t)⟩, (p.1, p.2⁻¹),
    ⟨hmax, signed_cell hw ?_, signed_cell hv (interior hs'.1 hs'.2)⟩, ?_⟩
  · exact interior ((Rat.cast_lt.mpr hka).trans_le hk.1) (hk.2.trans_lt (Rat.cast_lt.mpr hkb))
  · intro q hq
    exact (uniq q hq.1).trans (uniq _ hmax).symm

end UnivariateML.Frechet.Check
