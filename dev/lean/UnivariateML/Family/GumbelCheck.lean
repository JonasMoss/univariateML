module

public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Gumbel likelihood and binary64 certificate

The maximum convention uses real location and positive scale. Sending each
observation to exp(-x) identifies a Weibull problem. Its log sample is
exactly -x, so the verifier need never round a transformed observation.

## Deviations
Only positive checks on nonconstant finite samples certify the pair.
Strict cut comparisons can defer, even for correct proposed words.
The checker does not verify native execution or witness generation.
-/

@[expose] public section

namespace UnivariateML.Gumbel

open Real Set

variable {n : ℕ}

noncomputable section

def logDensity (μ σ x : ℝ) : ℝ := -log σ - (x - μ) / σ - exp (-(x - μ) / σ)

def logLik (x : Fin n → ℝ) (μ σ : ℝ) : ℝ := ∑ i, logDensity μ σ (x i)

def domain : Set (ℝ × ℝ) := univ ×ˢ Ioi 0

def transform (x : Fin n → ℝ) := fun i ↦ exp (-x i)

def params (p : ℝ × ℝ) : ℝ × ℝ := (-log p.2, p.1⁻¹)

/-- The log Jacobian contributes a parameter-independent term. -/
theorem logLik_weibull (x : Fin n → ℝ) (μ σ : ℝ) :
    logLik x μ σ = Weibull.logLik (transform x) σ⁻¹ (exp (-μ)) - ∑ i, x i := by
  unfold logLik Weibull.logLik
  rw [← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [logDensity, Weibull.logDensity, transform, log_inv,
    rpow_def_of_pos (div_pos (exp_pos _) (exp_pos _)),
    log_div (exp_pos _).ne' (exp_pos _).ne', log_exp, log_exp,
    show -(x i - μ) / σ = (-x i - -μ) * σ⁻¹ by ring]
  ring

private theorem transformed_distinct {x : Fin n → ℝ} (hne : ∃ i j, x i ≠ x j) :
    ∃ i j, transform x i ≠ transform x j := by
  obtain ⟨i, j, h⟩ := hne
  exact ⟨i, j, fun eq ↦ h (neg_injective (exp_injective eq))⟩

private theorem transfer {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : p ∈ Weibull.domain ∧
      IsMaxOn (fun q ↦ Weibull.logLik (transform x) q.1 q.2) Weibull.domain p)
    (hu : ∀ q : ℝ × ℝ, q ∈ Weibull.domain ∧
      IsMaxOn (fun r ↦ Weibull.logLik (transform x) r.1 r.2) Weibull.domain q → q = p) :
    (params p ∈ domain ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) domain (params p)) ∧
      ∀ q : ℝ × ℝ, q ∈ domain ∧ IsMaxOn (fun r ↦ logLik x r.1 r.2) domain q → q = params p := by
  have hd : params p ∈ domain := ⟨mem_univ _, inv_pos.mpr hp.1.1⟩
  have he : logLik x (params p).1 (params p).2 =
      Weibull.logLik (transform x) p.1 p.2 - ∑ i, x i := by
    simp only [params, logLik_weibull, inv_inv, neg_neg, exp_log hp.1.2]
  have hm (q : ℝ × ℝ) (hq : q ∈ domain) :
      (q.2⁻¹, exp (-q.1)) ∈ Weibull.domain := ⟨inv_pos.mpr hq.2, exp_pos _⟩
  constructor
  · refine ⟨hd, ?_⟩
    intro q hq
    change logLik x q.1 q.2 ≤ logLik x (params p).1 (params p).2
    rw [he, logLik_weibull]
    exact sub_le_sub_right (hp.2 (hm q hq)) _
  · rintro q ⟨hq, best⟩
    have h : logLik x (params p).1 (params p).2 ≤ logLik x q.1 q.2 := best hd
    rw [he, logLik_weibull, sub_le_sub_iff_right] at h
    have eq := hu _ ⟨hm q hq, fun r hr ↦ le_trans (hp.2 hr) h⟩
    rw [← eq]
    simp [params]

theorem jointMLE (hn : 0 < n) {x : Fin n → ℝ} (hne : ∃ i j, x i ≠ x j) :
    ∃! p : ℝ × ℝ, p ∈ domain ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p := by
  obtain ⟨p, hp, hu⟩ :=
    Weibull.jointMLE hn (fun i ↦ exp_pos _) (transformed_distinct hne)
  exact ⟨params p, transfer hp hu⟩

end

namespace Check

open Generic.RationalExp Generic.Binary64 Weibull.Check

def logs (xs : Fin n → ℕ) : Fin n → Box := fun i ↦
  ⟨-rational (xs i), -rational (xs i)⟩

/-- The location word w is signed. The positive spread word v is tested
against the reciprocals of the shape probes in reverse order. -/
def Accept (m d : ℕ) (xs : Fin n → ℕ) (a b : Probe n) (w v : ℕ) : Prop :=
  0 < n ∧ (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  finite w ∧ finite v ∧ lowerCut v < b.k⁻¹ ∧ a.k⁻¹ < upperCut v ∧
  -upperCut w ∈ Icc a.cutLog.lo a.cutLog.hi ∧ -lowerCut w ∈ Icc b.cutLog.lo b.cutLog.hi ∧
  Bracket m d (logs xs) a b

instance (m d : ℕ) (xs : Fin n → ℕ) (a b : Probe n) (w v : ℕ) :
    Decidable (Accept m d xs a b w v) := by
  unfold Accept finite
  infer_instance

def check (m d : ℕ) (xs : Fin n → ℕ) (a b : Probe n) (w v : ℕ) : Bool :=
  decide (Accept m d xs a b w v)

private theorem cut_has {z : Box} {q : ℚ} (h : -q ∈ Icc z.lo z.hi) :
    z.Has (-(q : ℝ)) :=
  ⟨by exact_mod_cast h.1, by exact_mod_cast h.2⟩

/-- Acceptance certifies location and scale at the same unique global
Gumbel maximum, without rounding a transformed Weibull estimate. -/
theorem check_correct {m d : ℕ} {xs : Fin n → ℕ} {a b : Probe n} {w v : ℕ}
    (h : check m d xs a b w v = true) :
    (∀ i, finite (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hn, hf, ⟨i, j, hij⟩, hw, hv, hvl, hvu, hl, hu, hb⟩ := of_decide_eq_true h
  refine ⟨hf, ?_⟩
  rw [← data_rational xs]
  let x := data (rational ∘ xs)
  have ne : ∃ i j, x i ≠ x j := ⟨i, j, by
    simp only [x, data, Function.comp_apply]
    exact_mod_cast hij⟩
  have hy : ∀ i, 0 < transform x i := fun _ ↦ exp_pos _
  have hz : ∀ i, (logs xs i).Has (Weibull.logSample (transform x) i) := by
    intro i
    simp [Box.Has, logs, Weibull.logSample, transform, x, data]
  have hne := transformed_distinct ne
  obtain ⟨p, ⟨hp, hk, hs⟩, _⟩ := bracket_correct hn hy hne hz (cut_has hl) (cut_has hu) hb
  obtain ⟨r, _, hr⟩ := Weibull.jointMLE hn hy hne
  obtain ⟨best, uniq⟩ := transfer hp (fun q hq ↦ (hr q hq).trans (hr p hp).symm)
  refine ⟨params p, ⟨best, signed_cell hw (interior ?_ ?_), signed_cell hv (interior ?_ ?_)⟩,
    fun q hq ↦ uniq q hq.1⟩
  · exact lt_neg.mpr hs.2
  · exact neg_lt.mpr hs.1
  · have hlt : (lowerCut v : ℝ) < (b.k : ℝ)⁻¹ := by exact_mod_cast hvl
    exact hlt.trans_le (inv_anti₀ hp.1.1 hk.2)
  · have hlt : (a.k : ℝ)⁻¹ < (upperCut v : ℝ) := by exact_mod_cast hvu
    exact (inv_anti₀ (Rat.cast_pos.mpr hb.1) hk.1).trans_lt hlt

end Check

end UnivariateML.Gumbel
