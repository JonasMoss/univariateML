module

public import UnivariateML.Family.NegBinomial
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Free negative-binomial size and probability rounding

On strictly overdispersed counts the profile score changes sign exactly
once. Probe the two size cuts and the inverse images of probability cuts
with rational reciprocal sums and certified logarithm enclosures.

## Deviations

A sufficient check for finite binary64 words with positive lower cuts.
The likelihood theorem concerns the interior domain. Log boxes are inputs
to the rational exponential checker. The native arithmetic and search
implementation are separate from this proof. Rejection is inconclusive.
-/

@[expose] public section

namespace UnivariateML.NegBinomial.Cut

open Real Set Generic.Binary64 Generic.RationalExp
open Weibull.Check (lowerCut upperCut)

variable {n : ℕ} {x : Fin n → ℕ}

def avg (x : Fin n → ℕ) : ℚ := (∑ i, (x i : ℚ)) / n

def varQ (x : Fin n → ℕ) : ℚ := (∑ i, ((x i : ℚ) - avg x) ^ 2) / n

def harmonic (x : Fin n → ℕ) (r : ℚ) : ℚ :=
  ∑ i, ∑ j ∈ Finset.range (x i), (r + (j : ℚ))⁻¹

theorem cast_avg (x : Fin n → ℕ) : (avg x : ℝ) = mean x := by
  simp [avg, mean, total]

theorem cast_var (x : Fin n → ℕ) : (varQ x : ℝ) = variance x := by
  simp [varQ, variance, cast_avg]

theorem cast_harmonic (x : Fin n → ℕ) (r : ℚ) :
    (harmonic x r : ℝ) = reciprocalSum x r := by
  simp [harmonic, reciprocalSum]

/-- The global joint maximizer gives the unique score crossing. -/
theorem score_order (hn : 0 < n) (hm : 0 < mean x) (hv : mean x < variance x)
    {q : ℝ × ℝ} (hq : q ∈ domain)
    (best : IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain q) :
    q.2 = prob x q.1 ∧ ∀ t > 0,
      (0 < score x t ↔ t < q.1) ∧ (score x t < 0 ↔ q.1 < t) := by
  have bound (r : ℝ) (hr : 0 < r) : profile x r ≤ logLik x q.1 q.2 :=
    @best (r, prob x r) ⟨hr, (heldSize hn hm hr).1⟩
  have hp : q.2 = prob x q.1 := by
    by_contra h
    exact ((heldSize hn hm hq.1).2 q.2 hq.2 h).not_ge (bound q.1 hq.1)
  have hprof : IsMaxOn (profile x) (Ioi 0) q.1 := by
    intro r hr
    change profile x r ≤ profile x q.1
    simpa only [hp, profile] using bound r hr
  have hz := (hprof.isLocalMax (Ioi_mem_nhds hq.1)).hasDerivAt_eq_zero
    (profile_hasDerivAt hn hm hq.1)
  obtain ⟨r, hr, left, right⟩ := score_root hn hm hv
  have er : r = q.1 := by
    rcases lt_trichotomy r q.1 with h|h|h
    · exact False.elim ((right _ h).ne hz)
    · exact h
    · exact False.elim ((left _ ⟨hq.1,h⟩).ne' hz)
  subst r
  refine ⟨hp, fun t ht ↦ ?_⟩
  rcases lt_trichotomy t q.1 with h|h|h
  · exact ⟨iff_of_true (left _ ⟨ht,h⟩) h, iff_of_false (left _ ⟨ht,h⟩).not_gt h.not_gt⟩
  · simp [h, hz]
  · exact ⟨iff_of_false (right _ h).not_gt h.not_gt, iff_of_true (right _ h) h⟩

def Probe (x : Fin n → ℕ) (m k : ℕ) (r : ℚ) (z : Box) (lo : Bool) :=
  0 < r ∧ LogCheck m k (1 + avg x / r) z ∧
    if lo then n * z.hi < harmonic x r else harmonic x r < n * z.lo

instance (x : Fin n → ℕ) (m k : ℕ) (r : ℚ) (z : Box) (lo : Bool) :
    Decidable (Probe x m k r z lo) := by
  unfold Probe
  infer_instance

theorem probe_correct (hm : 0 < avg x) {m k : ℕ} {r : ℚ} {z : Box} {lo : Bool}
    (h : Probe x m k r z lo) :
    if lo then 0 < score x r else score x r < 0 := by
  obtain ⟨hr, logTest, sign⟩ := h
  have box := log_correct (by positivity : 0 < 1 + avg x / r) logTest
  simp only [Box.Has, mem_Icc, Rat.cast_add, Rat.cast_one, Rat.cast_div, cast_avg] at box
  unfold score
  split_ifs at sign ⊢
  · apply sub_pos.mpr
    apply lt_of_le_of_lt (mul_le_mul_of_nonneg_left box.2 (Nat.cast_nonneg n))
    simpa only [Rat.cast_mul, Rat.cast_natCast, cast_harmonic] using
      (Rat.cast_lt (K := ℝ)).mpr sign
  · apply sub_neg.mpr
    apply lt_of_lt_of_le _ (mul_le_mul_of_nonneg_left box.1 (Nat.cast_nonneg n))
    simpa only [Rat.cast_mul, Rat.cast_natCast, cast_harmonic] using
      (Rat.cast_lt (K := ℝ)).mpr sign

/-- Invert the public probability map before making a size comparison. -/
def fromProb (x : Fin n → ℕ) (p : ℚ) := avg x * p / (1-p)

theorem probability_cut {r : ℝ} (hr : 0 < r) (hm : 0 < mean x) {p : ℚ} (hp : p < 1) :
    ((p : ℝ) < prob x r ↔ (fromProb x p : ℝ) < r) ∧
    (prob x r < (p : ℝ) ↔ r < (fromProb x p : ℝ)) := by
  have h : 0 < 1 - (p : ℝ) := sub_pos.mpr (by exact_mod_cast hp)
  have d : 0 < r + mean x := add_pos hr hm
  simp only [fromProb, Rat.cast_div, Rat.cast_mul, Rat.cast_sub, Rat.cast_one, cast_avg, prob,
    lt_div_iff₀ d, div_lt_iff₀ d, lt_div_iff₀ h, div_lt_iff₀ h]
  constructor <;> constructor <;> intro <;> linarith

def Accept (x : Fin n → ℕ) (m k a b : ℕ) (sl sh pl ph : Box) :=
  0 < n ∧ 0 < avg x ∧ avg x < varQ x ∧ finite a ∧ finite b ∧
  Probe x m k (lowerCut a) sl true ∧ Probe x m k (upperCut a) sh false ∧
  lowerCut b < 1 ∧ Probe x m k (fromProb x (lowerCut b)) pl true ∧
  (1 ≤ upperCut b ∨ (upperCut b < 1 ∧ Probe x m k (fromProb x (upperCut b)) ph false))

instance (x : Fin n → ℕ) (m k a b : ℕ) (sl sh pl ph : Box) :
    Decidable (Accept x m k a b sl sh pl ph) := by
  unfold Accept finite
  infer_instance

private theorem between {w : ℕ} {t : ℝ} (hw : finite w) (lo : (lowerCut w : ℝ) < t)
    (hi : t < (upperCut w : ℝ)) : rounds t w := by
  apply signed_cell hw
  unfold lowerCut at lo
  unfold upperCut at hi
  push_cast at lo hi
  exact ⟨Or.inl lo, Or.inl hi⟩

/-- Both returned words round the same unique joint maximum. -/
theorem certified {m k a b : ℕ} {sl sh pl ph : Box} (h : Accept x m k a b sl sh pl ph) :
    ∃ q ∈ domain, IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain q ∧
      (∀ t ∈ domain, IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain t → t = q) ∧
      rounds q.1 a ∧ rounds q.2 b := by
  obtain ⟨hn, ha, hv, fa, fb, l, u, hl, j, g⟩ := h
  have hm : 0 < mean x := by rw [← cast_avg]; exact Rat.cast_pos.mpr ha
  have disp : mean x < variance x := by rw [← cast_avg, ← cast_var]; exact Rat.cast_lt.mpr hv
  obtain ⟨q, ⟨hq, best⟩, unique⟩ := (jointMLE_iff hn hm).mpr disp
  obtain ⟨eq, signs⟩ := score_order hn hm disp hq best
  have lower {r : ℚ} {z : Box} (h : Probe x m k r z true) : (r : ℝ) < q.1 :=
    (signs _ (Rat.cast_pos.mpr h.1)).1.mp (probe_correct ha h)
  have upper {r : ℚ} {z : Box} (h : Probe x m k r z false) : q.1 < (r : ℝ) :=
    (signs _ (Rat.cast_pos.mpr h.1)).2.mp (probe_correct ha h)
  refine ⟨q, hq, best, fun t ht hb ↦ unique t ⟨ht, hb⟩, between fa (lower l) (upper u),
    between fb ?_ ?_⟩
  · rw [eq]
    exact (probability_cut hq.1 hm hl).1.mpr (lower j)
  · rcases g with h | ⟨hu, h⟩
    · exact hq.2.2.trans_le (by exact_mod_cast h)
    · rw [eq]
      exact (probability_cut hq.1 hm hu).2.mpr (upper h)

end UnivariateML.NegBinomial.Cut
