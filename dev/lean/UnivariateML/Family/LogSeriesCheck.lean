module

public import UnivariateML.Family.Discrete2
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Logarithmic series binary64 certificates

For positive counts with mean above one, compare the fitted parameter with
each rounding cut using a rational enclosure for the log reciprocal tail.

## Deviations

Replay accepts strict comparisons only. The real fit is interior even when
its binary64 word equals one. An all-ones sample has a separate boundary check.
-/

@[expose] public section
namespace UnivariateML.LogSeries.Check
open Set Real Generic.Binary64 Generic.RationalExp
open Weibull.Check (lowerCut upperCut interior)

variable {n m d w : ℕ} {xs : Fin n → ℕ} {l r : Box}

def avg (xs : Fin n → ℕ) : ℚ := (∑ i, (xs i : ℚ)) / n

def Probe (m d : ℕ) (c : ℚ) (z : Box) :=
  0 < c ∧ c < 1 ∧ LogCheck m d (1 - c)⁻¹ z

instance (m d : ℕ) (c : ℚ) (z : Box) : Decidable (Probe m d c z) := by
  unfold Probe
  infer_instance

def Accept (m d : ℕ) (xs : Fin n → ℕ) (w : ℕ) (l r : Box) :=
  (∀ i, 0 < xs i) ∧ 1 < avg xs ∧ finite w ∧
  Probe m d (lowerCut w) l ∧ (1 - lowerCut w)⁻¹ - 1 < avg xs * l.lo ∧
  (1 ≤ upperCut w ∨ Probe m d (upperCut w) r ∧ avg xs * r.hi < (1 - upperCut w)⁻¹ - 1)

instance (m d : ℕ) (xs : Fin n → ℕ) (w : ℕ) (l r : Box) :
    Decidable (Accept m d xs w l r) := by
  unfold Accept finite
  infer_instance

private theorem cast_avg (xs : Fin n → ℕ) : (avg xs : ℝ) = empiricalMean xs := by
  unfold avg empiricalMean
  push_cast
  rfl

private theorem coord_pos {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) : 0 < coordinate t :=
  neg_pos.mpr (log_neg (sub_pos.mpr ht.2) (sub_lt_self _ ht.1))

private theorem increasing : StrictMonoOn (modelMean ∘ coordinate) (Ioo (0 : ℝ) 1) := by
  intro a ha b hb h
  exact modelMean_spec.1 (coord_pos ha) (coord_pos hb)
    (neg_lt_neg (log_lt_log (sub_pos.mpr hb.2) (sub_lt_sub_left h 1)))

private theorem Probe.correct {c : ℚ} {z : Box} (h : Probe m d c z) :
    (c : ℝ) ∈ Ioo (0 : ℝ) 1 ∧ z.Has (coordinate c) ∧
    exp (coordinate c) = (1 - (c : ℝ))⁻¹ := by
  have hz := log_correct (inv_pos.mpr (sub_pos.mpr h.2.1)) h.2.2
  have hc : (c : ℝ) < 1 := by exact_mod_cast h.2.1
  refine ⟨⟨Rat.cast_pos.mpr h.1, hc⟩, ?_, ?_⟩
  · simpa only [Rat.cast_inv, Rat.cast_sub, Rat.cast_one, log_inv, coordinate] using hz
  · rw [coordinate, exp_neg, exp_log (sub_pos.mpr hc)]

theorem Accept.certified (h : Accept m d xs w l r) :
    (∀ i, 0 < xs i) ∧ ∃ t ∈ Ioo (0 : ℝ) 1, IsMaxOn (logLik xs) (Ioo 0 1) t ∧
      rounds t w ∧ ∀ u ∈ Ioo (0 : ℝ) 1, IsMaxOn (logLik xs) (Ioo 0 1) u → u = t := by
  obtain ⟨hx, ha, fw, hl, left, right⟩ := h
  have hm : 1 < empiricalMean xs := by rw [← cast_avg]; exact_mod_cast ha
  have pos := (zero_lt_one.trans hm).le
  obtain ⟨⟨t, ⟨ht, eq⟩, uniq⟩, opt⟩ := mle hm
  refine ⟨hx, t, ht, (opt t ht).mpr eq, signed_cell fw (interior ?_ ?_),
    fun u hu hmax ↦ uniq u ⟨hu, (opt u hu).mp hmax⟩⟩
  · obtain ⟨hc, hz, he⟩ := hl.correct
    apply (increasing.lt_iff_lt hc ht).mp
    rw [Function.comp_apply, Function.comp_apply, eq, modelMean, he, div_lt_iff₀ (coord_pos hc)]
    have lt := Rat.cast_lt (K := ℝ) |>.mpr left
    push_cast at lt
    rw [cast_avg] at lt
    exact lt.trans_le (mul_le_mul_of_nonneg_left hz.1 pos)
  · rcases right with ge | ⟨hr, right⟩
    · exact ht.2.trans_le (by exact_mod_cast ge)
    obtain ⟨hc, hz, he⟩ := hr.correct
    apply (increasing.lt_iff_lt ht hc).mp
    rw [Function.comp_apply, Function.comp_apply, eq, modelMean, he, lt_div_iff₀ (coord_pos hc)]
    have lt := Rat.cast_lt (K := ℝ) |>.mpr right
    push_cast at lt
    rw [cast_avg] at lt
    exact lt_of_le_of_lt (mul_le_mul_of_nonneg_left hz.2 pos) lt

abbrev Boundary (xs : Fin n → ℕ) := 0 < n ∧ ∀ i, xs i = 1

theorem Boundary.unattained (h : Boundary xs) :
    sSup (logLik xs '' Ioo 0 1) = 0 ∧
    ¬ ∃ t ∈ Ioo (0 : ℝ) 1, IsMaxOn (logLik xs) (Ioo 0 1) t :=
  (allOnes_boundary h.1 h.2).2

end UnivariateML.LogSeries.Check
