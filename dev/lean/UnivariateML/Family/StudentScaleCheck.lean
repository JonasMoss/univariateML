module

public import UnivariateML.Generic.Binary64Search
public import UnivariateML.Family.TDist
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact Student scale comparisons

Use the ordinary scale for Cauchy and location-scale Student, including
one-sided models after reducing to the threshold. Standardized Student
compares the public standard deviation directly, with B = ν - 2.

## Deviations
Inputs are exact rationals. Callers supply a nonempty sample, legal shape
and a fixed location, including the sample minimum after endpoint profiling.
Support, endpoint profiling, binary input decoding and compiled code are
outside the arithmetic proof.
-/

@[expose] public section

namespace UnivariateML.TDist.Check

open Set Generic.Binary64 Generic.Binary64.Search

variable {n : ℕ}

def score (x : Fin n → ℚ) (μ ν B s : ℚ) : ℚ :=
  (∑ i, (ν + 1) * (x i - μ)^2 / (B * s^2 + (x i - μ)^2)) - n

def cmp (x : Fin n → ℚ) (μ ν B : ℚ) (k : ℕ) : Ordering :=
  let v := score x μ ν B (k * (2 ^ 1075 : ℚ)⁻¹)
  if 0 < v then .gt else if v = 0 then .eq else .lt

def boundary (x : Fin n → ℚ) (μ ν : ℚ) : ℚ :=
  let k := (Finset.univ.filter fun i ↦ x i = μ).card
  ν * ((n : ℚ) - k) - k

inductive Outcome where
  | unbounded
  | unattained
  | rounded (word : Option ℕ)
  deriving Repr, DecidableEq

/-- The overflow sentinel is represented by `rounded none`. -/
def fit (x : Fin n → ℚ) (μ ν B : ℚ) : Outcome :=
  let e := boundary x μ ν
  if e < 0 then .unbounded else if e = 0 then .unattained
  else .rounded (result (cmp x μ ν B) false)

def Correct (o : Outcome) (s : ℝ) : Prop :=
  (∃ r, o = .rounded r) ∧
  (∀ w, o = .rounded (some w) → rounds s w) ∧
    (o = .rounded none ↔ (cut (stop - 1) : ℝ) * unit ≤ s)

variable {x : Fin n → ℚ} {μ ν B : ℚ}

private theorem exact {S : ℝ → ℝ} {s : ℝ} (hs : 0 < s) (hz : S s = 0)
    (ha : StrictAntiOn S (Ioi 0))
    (hc : ∀ t : ℚ, (score x μ ν B t : ℝ) = S t) : ExactCmp (cmp x μ ν B) s := by
  intro w _
  let t := (cut w : ℚ) * (2 ^ 1075 : ℚ)⁻¹
  have ht : (t : ℝ) = (cut w : ℝ) * unit := by simp [t, unit]
  have hp : (0 : ℝ) < t := by rw [ht]; exact mul_pos (by unfold cut; positivity) unit_pos
  rw [abs_of_pos hs, ← ht]
  have hg : 0 < score x μ ν B t ↔ (t : ℝ) < s := by
    rw [← Rat.cast_pos (K := ℝ), hc, ← hz]
    exact ha.lt_iff_gt hs hp
  have he : score x μ ν B t = 0 ↔ (t : ℝ) = s := by
    rw [← Rat.cast_eq_zero (α := ℝ), hc, ← hz]
    exact ha.injOn.eq_iff hp hs
  rw [← hg, ← he]
  unfold cmp
  change ((if 0 < score x μ ν B t then Ordering.gt else
    if score x μ ν B t = 0 then .eq else .lt) = _ ↔ _) ∧ _
  by_cases h : 0 < score x μ ν B t
  · simp [t] at h
    simp [t, h, h.ne']
  · simp [t] at h
    simp [t, h.not_gt]
    split <;> decide

private theorem correct {s : ℝ} (hs : 0 < s) (he : 0 < boundary x μ ν)
    (hc : ExactCmp (cmp x μ ν B) s) : Correct (fit x μ ν B) s := by
  simp only [Correct, fit, he.not_gt, he.ne', ↓reduceIte, Outcome.rounded.injEq]
  exact ⟨⟨_, rfl⟩, fun _ r ↦ result_rounds hc (by simp [hs.not_gt]) r,
    by rw [overflow_iff hc, abs_of_pos hs]⟩

def data (x : Fin n → ℚ) := fun i ↦ (x i : ℝ)

theorem boundary_cast : (boundary x μ ν : ℝ) = exponent (data x) μ ν := by
  simp [boundary, exponent, multiplicity, data]

theorem boundary_cases :
    (fit x μ ν B = .unbounded ↔ exponent (data x) μ ν < 0) ∧
    (fit x μ ν B = .unattained ↔ exponent (data x) μ ν = 0) := by
  rw [← boundary_cast, Rat.cast_lt_zero, Rat.cast_eq_zero]
  rcases lt_trichotomy (boundary x μ ν) 0 with h | h | h
  · simp [fit, h, h.ne]
  · simp [fit, h]
  · simp [fit, h.ne', h.not_gt]

private theorem witness (he : 0 < boundary x μ ν) : ∃ i, data x i ≠ μ := by
  rw [← Rat.cast_pos (K := ℝ), boundary_cast] at he
  by_contra! H
  rw [exponent_all_tied _ _ _ H] at he
  exact (neg_nonpos.mpr (Nat.cast_nonneg _)).not_gt he

def Solves (o : Outcome) (L : ℝ → ℝ) : Prop :=
  ∃ s, 0 < s ∧ IsMaxOn L (Ioi 0) s ∧ (∀ t > 0, IsMaxOn L (Ioi 0) t → t = s) ∧
    Correct o s

/-- Ordinary scale, including ν = 1. -/
theorem ordinary (hv : 0 < ν) (he : 0 < boundary x μ ν) :
    Solves (fit x μ ν ν) (logLik (data x) μ ν) := by
  have hν : 0 < (ν : ℝ) := by exact_mod_cast hv
  have hx := witness he
  have hE := (Rat.cast_pos (K := ℝ)).mpr he
  rw [boundary_cast] at hE
  obtain ⟨⟨s, ⟨hs, hz⟩, hu⟩, hm⟩ := (heldLocation_maximum _ _ hν hx).2 hE
  refine ⟨s, hs, (hm s hs).mpr hz, fun t ht m ↦ hu t ⟨ht, (hm t ht).mp m⟩,
    correct hs he (exact hs hz (scaleScore_strictAntiOn _ _ hν hx) ?_)⟩
  intro t
  simp [score, scaleScore, data]

/-- Public standard deviation. The square of the conversion factor cancels
before the comparison, so no approximation of the square root is needed. -/
theorem standardized (hv : 2 < ν) (he : 0 < boundary x μ ν) :
    Solves (fit x μ ν (ν - 2)) (stdLogLik (data x) μ ν) := by
  have hν : 2 < (ν : ℝ) := by exact_mod_cast hv
  have hp : 0 < (ν : ℝ) := by linarith
  have hx := witness he
  have hE := (Rat.cast_pos (K := ℝ)).mpr he
  rw [boundary_cast] at hE
  obtain ⟨s, ⟨hs, hm⟩, hu⟩ := (std_heldLocation _ _ hν hx).1.mpr hE
  have hr := (std_reparametrization _ _ hν).2 s hs |>.mp hm
  have hc := div_pos (sub_pos.mpr hν) hp
  have ha : 0 < ordinaryScale ν s := mul_pos hs (Real.sqrt_pos.mpr hc)
  have hz := ((heldLocation_maximum _ _ hp hx).2 hE).2 _ ha |>.mp hr
  refine ⟨s, hs, hm, fun t ht m ↦ hu t ⟨ht, m⟩,
    correct hs he (exact hs (S := scaleScore (data x) μ ν ∘ ordinaryScale ν) hz
      (std_scaleScore _ _ hν hx).2.1 ?_)⟩
  intro t
  have eq : (ν : ℝ) * ordinaryScale ν t ^ 2 = ((ν : ℝ) - 2) * (t : ℝ)^2 := by
    rw [ordinaryScale, mul_pow, Real.sq_sqrt hc.le]
    field_simp
  simp [score, scaleScore, data, eq]

end UnivariateML.TDist.Check
