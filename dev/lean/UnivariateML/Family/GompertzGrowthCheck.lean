module

public import UnivariateML.Family.GompertzCheck
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Growth certificates with Gompertz initial hazard held

The initial score uses exact sums. For positive probes multiply the
score by the squared growth to eliminate the denominator. Strict
signs allow using both exact binary64 cuts even for an odd candidate.

## Deviations

The direct Taylor bound requires a budget covering the probe products.
The checker does not claim a successful search on all inputs.
-/

@[expose] public section
namespace UnivariateML.Gompertz.GrowthCheck
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox)
open Weibull.Check (rational cast_rational lowerCut upperCut)
open Gamma.Check (WordCheck WordResult)
open scoped Topology

variable {n m d a b : ℕ} {xs : Fin n → ℕ} {l u : ℚ}

def Data (xs : Fin n → ℕ) (a : ℕ) :=
  0 < n ∧ finite a ∧ 0 < rational a ∧ ∀ i, finite (xs i) ∧ 0 ≤ rational (xs i)

instance (xs : Fin n → ℕ) (a : ℕ) : Decidable (Data xs a) := by
  unfold Data finite
  infer_instance

def Flat (xs : Fin n → ℕ) (a : ℕ) :=
  Data xs a ∧ ∀ i, rational (xs i) = 0

def Face (xs : Fin n → ℕ) (a : ℕ) :=
  Data xs a ∧ 0 < ∑ i, rational (xs i) ∧
  (∑ i, rational (xs i)) ≤ rational a * (∑ i, rational (xs i) ^ 2) / 2

instance (xs : Fin n → ℕ) (a : ℕ) : Decidable (Flat xs a) := by
  unfold Flat
  infer_instance

instance (xs : Fin n → ℕ) (a : ℕ) : Decidable (Face xs a) := by
  unfold Face
  infer_instance

private theorem Data.correct (h : Data xs a) :
    0 < decode a ∧ ∀ i, 0 ≤ (decode ∘ xs) i := by
  rw [← cast_rational]
  refine ⟨Rat.cast_pos.mpr h.2.2.1, fun i ↦ ?_⟩
  rw [Function.comp_apply, ← cast_rational]
  exact Rat.cast_nonneg.mpr (h.2.2.2 i).2

private theorem sum_pos (h : 0 < ∑ i, rational (xs i)) :
    0 < sampleSum (decode ∘ xs) := by
  simpa [sampleSum, cast_rational] using Rat.cast_pos (K := ℝ) |>.mpr h

theorem Flat.correct (h : Flat xs a) :
    0 < decode a ∧ ∀ b > 0, IsMaxOn (logLik (decode ∘ xs) (decode a)) (Ioi 0) b := by
  refine ⟨h.1.correct.1, fun b _ ↦ heldHazard_zero _ (fun i ↦ ?_) _ b⟩
  simp [← cast_rational, h.2 i]

theorem Face.correct (h : Face xs a) :
    let f := logLik (decode ∘ xs) (decode a)
    0 < decode a ∧ Filter.Tendsto f (𝓝[>] 0) (𝓝 (f 0)) ∧
      (∀ b > 0, f b < f 0) ∧ sSup (f '' Ioi 0) = f 0 := by
  obtain ⟨ha, hx⟩ := h.1.correct
  refine ⟨ha, heldHazard_face _ hx (sum_pos h.2.1) ha ?_⟩
  simpa [sampleSum, squareSum, cast_rational] using Rat.cast_le (K := ℝ) |>.mpr h.2.2

def score (m d : ℕ) (xs : Fin n → ℕ) (a : ℕ) (t : ℚ) :=
  let x := rational ∘ xs
  let e := Check.terms m d x t
  let v := total fun i ↦ product (e i) (pointBox (x i))
  diff (pointBox (t ^ 2 * ∑ i, x i))
    (product (pointBox (rational a)) (diff (product (pointBox t) v) (Check.den e)))

private theorem pt (r : ℚ) : (pointBox r).Has r := ⟨le_rfl, le_rfl⟩

private theorem score_eq (x : Fin n → ℝ) (a t : ℝ) :
    t ^ 2 * sampleSum x -
      a * (t * (∑ i, exp (t * x i) * x i) - Check.denom x t) =
    t ^ 2 * heldScore x a t := by
  have hd : HasDerivAt (Check.denom x) (∑ i, exp (t * x i) * x i) t := by
    unfold Check.denom
    apply HasDerivAt.fun_sum
    intro i _
    simpa using (((hasDerivAt_id' t).mul_const (x i)).exp.sub_const 1)
  have hd' : HasDerivAt (Check.denom x) (1 * integrated x t + t * moment x 1 t) t := by
    rw [show Check.denom x = fun u ↦ u * integrated x u from funext (Check.denom_eq x)]
    exact (hasDerivAt_id' t).mul (moment_deriv x 0 t)
  rw [hd.unique hd', Check.denom_eq, heldScore]
  ring

private theorem score_has {t : ℚ} (h : ∀ i, Covers m d (t * rational (xs i))) :
    (score m d xs a t).Has ((t : ℝ) ^ 2 * heldScore (decode ∘ xs) (decode a) t) := by
  have he (i : Fin n) :
      (Check.terms m d (rational ∘ xs) t i).Has (exp (t * (decode ∘ xs) i)) := by
    simpa [Check.terms, cast_rational] using bounds_correct (h i)
  rw [← score_eq]
  apply diff_has
  · have hpt := pt (t ^ 2 * ∑ i, rational (xs i))
    rw [Rat.cast_mul, Rat.cast_pow, Rat.cast_sum] at hpt
    simpa [sampleSum, cast_rational] using hpt
  · apply product_has (by simpa [cast_rational] using pt (rational a))
    apply diff_has
    · apply product_has (pt t)
      apply total_has
      intro i
      exact product_has (he i) (by simpa [cast_rational] using pt (rational (xs i)))
    · exact total_has fun i ↦ diff_has (he i) (by simpa using pt 1)

def Accept (m d : ℕ) (xs : Fin n → ℕ) (a : ℕ) (l u : ℚ) (b : ℕ) :=
  Data xs a ∧ 0 < ∑ i, rational (xs i) ∧
  0 < l ∧ 0 < u ∧
  (∀ i, Covers m d (l * rational (xs i))) ∧
  (∀ i, Covers m d (u * rational (xs i))) ∧
  0 < (score m d xs a l).lo ∧ (score m d xs a u).hi < 0 ∧
  (WordCheck ⟨l, u⟩ b ∨ (finite b ∧ lowerCut b ≤ l ∧ u ≤ upperCut b))

instance (m d : ℕ) (xs : Fin n → ℕ) (a : ℕ) (l u : ℚ) (b : ℕ) :
    Decidable (Accept m d xs a l u b) := by
  unfold Accept finite
  infer_instance

private theorem rounded {t : ℝ} (ht : t ∈ Ioo (l : ℝ) u)
    (h : WordCheck ⟨l, u⟩ b ∨ (finite b ∧ lowerCut b ≤ l ∧ u ≤ upperCut b)) :
    WordResult t b := by
  rcases h with h | ⟨hb, hl, hu⟩
  · exact h.correct ⟨ht.1.le, ht.2.le⟩
  have hn : b ≠ stop := by
    rintro rfl
    exact (by unfold finite; decide : ¬ finite stop) hb
  rw [WordResult, ite_eq_right hn]
  apply signed_cell hb
  have el : (lowerCut b : ℝ) = left b * unit := by
    unfold lowerCut unit
    push_cast
    rfl
  have eu : (upperCut b : ℝ) = right b * unit := by
    unfold upperCut unit
    push_cast
    rfl
  rw [← el, ← eu]
  exact ⟨Or.inl ((Rat.cast_le.mpr hl).trans_lt ht.1),
    Or.inl (ht.2.trans_le (Rat.cast_le.mpr hu))⟩

theorem Accept.correct (h : Accept m d xs a l u b) :
    0 < decode a ∧ ∃ t, WordResult t b ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (logLik (decode ∘ xs) (decode a)) (Ioi 0) z ↔ z = t := by
  obtain ⟨data, sum, hl, hu, cl, cu, sl, su, word⟩ := h
  obtain ⟨ha, hx⟩ := data.correct
  have hs := sum_pos sum
  let x := decode ∘ xs
  have lo : 0 < heldScore x (decode a) l :=
    pos_of_mul_pos_right ((Rat.cast_pos.mpr sl).trans_le (score_has cl).1) (sq_nonneg _)
  have hi : heldScore x (decode a) u < 0 :=
    neg_of_mul_neg_right ((score_has cu).2.trans_lt (Rat.cast_lt_zero.mpr su)) (sq_nonneg _)
  have anti := heldScore_strictAnti x hx hs ha
  have init := lo.trans (anti (Rat.cast_pos.mpr hl))
  rw [(scores_zero x (decode a)).1, sub_pos, ← mul_div_assoc] at init
  obtain ⟨t, ⟨ht, hm⟩, unique⟩ := (heldHazard_iff x hx hs ha).mpr init
  have hd : HasDerivAt (logLik x (decode a)) (heldScore x (decode a) t) t := by
    unfold logLik heldScore integrated
    simpa only [Pi.sub_def, id_eq, Nat.zero_add, one_mul] using
      (((hasDerivAt_id t).mul_const (sampleSum x)).const_add ((n : ℝ) * log (decode a))).sub
        ((moment_deriv x 0 t).const_mul (decode a))
  have hz := (hm.isLocalMax (Ioi_mem_nhds ht)).hasDerivAt_eq_zero hd
  have it : t ∈ Ioo (l : ℝ) u :=
    ⟨anti.lt_iff_gt.mp (hz.trans_lt lo), anti.lt_iff_gt.mp (hi.trans_eq hz.symm)⟩
  exact ⟨ha, t, rounded it word, fun z ↦ ⟨unique z, by rintro rfl; exact ⟨ht, hm⟩⟩⟩

end UnivariateML.Gompertz.GrowthCheck
