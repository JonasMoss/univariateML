module

public import UnivariateML.Family.AsymmetricLogisticCheck
public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Held-shape GB2 and Burr family certificates in public coordinates

A model carries all held parameters. The free pair is (shape2, scale).
The inverse Burr density uses the reciprocal ratio, which reverses the
two held shapes in the transformed objective.

## Deviations
The checker uses binary64 observations and rational holds. Every observation
must strictly exceed the fixed threshold for an estimate. InvalidExcess
checks violations of this fitting contract. Decoding binary64 holds and
generation of witnesses are separate.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Public

open Set Real Generic.RationalExp Generic.Binary64 Logistic.Check

inductive Model where
  | gb2 (shape1 shape3 : ℚ)
  | fpareto (shape1 shape3 minimum : ℚ)
  | burr (shape1 : ℚ)
  | pareto4 (shape1 minimum : ℚ)
  | invburr (shape1 : ℚ)

def Model.threshold : Model → ℚ
  | .fpareto _ _ μ | .pareto4 _ μ => μ
  | _ => 0

def Model.upper : Model → ℚ
  | .gb2 a _ | .fpareto a _ _ | .burr a | .pareto4 a _ => a
  | .invburr _ => 1

def Model.lower : Model → ℚ
  | .gb2 _ b | .fpareto _ b _ | .invburr b => b
  | _ => 1

variable {n m d : ℕ}

noncomputable section

/-- Log density for an excess y, power k and scale s. -/
def densityLog (f : Model) (y k s : ℝ) : ℝ :=
  match f with
  | .gb2 a b | .fpareto a b _ =>
    log k - log y - log (Gamma b) - log (Gamma a) + log (Gamma ((b : ℝ) + a)) +
      b * k * log (y / s) - ((b : ℝ) + a) * log (1 + (y / s) ^ k)
  | .burr a | .pareto4 a _ =>
    log a + log k - log y - k * log (s / y) - ((a : ℝ) + 1) * log (1 + (y / s) ^ k)
  | .invburr b =>
    log b + log k - log y + k * log (s / y) - ((b : ℝ) + 1) * log (1 + (s / y) ^ k)

def normalizer : Model → ℝ
  | .gb2 a b | .fpareto a b _ =>
    -log (Gamma b) - log (Gamma a) + log (Gamma ((b : ℝ) + a))
  | .burr a | .pareto4 a _ | .invburr a => log a

theorem density_eq (f : Model) {y k s : ℝ} (hy : 0 < y) (hs : 0 < s) :
    densityLog f y k s =
      log k - loss f.upper f.lower (k * (log y - log s)) + (normalizer f - log y) := by
  let t := k * (log y - log s)
  have h : (y / s) ^ k = exp t := by
    rw [rpow_def_of_pos (div_pos hy hs), log_div hy.ne' hs.ne', mul_comm]
  have h' : log (1 + (s / y) ^ k) = log (1 + exp t) - t := by
    have hr : (s / y) ^ k = exp (-t) := by
      rw [rpow_def_of_pos (div_pos hs hy), log_div hs.ne' hy.ne']
      unfold t
      ring_nf
    rw [hr, show 1 + exp (-t) = (1 + exp t) / exp t by
      rw [exp_neg, add_div, div_self (exp_pos t).ne', one_div, add_comm]]
    rw [log_div (by positivity) (exp_pos _).ne', log_exp]
  cases f <;>
    simp only [densityLog, normalizer, Model.upper, Model.lower, loss, h', h,
      log_div hy.ne' hs.ne', log_div hs.ne' hy.ne', Rat.cast_one, t] <;> ring

def positive : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0

def likelihood (f : Model) (x : Fin n → ℝ) (p : ℝ × ℝ) :=
  ∑ i, densityLog f (x i - f.threshold) p.1 p.2

def logs (f : Model) (x : Fin n → ℝ) := fun i ↦ log (x i - f.threshold)

def transform (p : ℝ × ℝ) := (log p.2, p.1⁻¹)

def objective (f : Model) (x : Fin n → ℝ) :=
  LocationScale.logLik (loss f.upper f.lower) (logs f x)

theorem likelihood_eq {f : Model} {x : Fin n → ℝ} (hx : ∀ i, f.threshold < x i)
    {p : ℝ × ℝ} (hp : p ∈ positive) :
    likelihood f x p = objective f x (transform p) +
      ∑ i, (normalizer f - log (x i - f.threshold)) := by
  unfold likelihood objective LocationScale.logLik
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [density_eq f (sub_pos.mpr (hx i)) hp.2]
  simp only [transform, logs, log_inv, neg_neg, div_inv_eq_mul, mul_comm p.1]

theorem logs_vary {f : Model} {x : Fin n → ℝ} (hx : ∀ i, f.threshold < x i)
    (hne : LocationScale.Nonconstant x) : LocationScale.Nonconstant (logs f x) := by
  obtain ⟨i, j, hij⟩ := hne
  exact ⟨i, j, fun he ↦ hij (sub_left_inj.mp
    (log_injOn_pos (sub_pos.mpr (hx i)) (sub_pos.mpr (hx j)) he))⟩

theorem maximum {f : Model} {x : Fin n → ℝ} (hx : ∀ i, f.threshold < x i)
    (hne : LocationScale.Nonconstant x) (ha : 0 < f.upper) (hb : 0 < f.lower) :
    ∃ p ∈ positive, IsMaxOn (likelihood f x) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f x) positive q → q = p) ∧
      transform p ∈ LocationScale.domain ∧
      IsMaxOn (objective f x) LocationScale.domain (transform p) := by
  obtain ⟨r, ⟨hr, hm⟩, hu⟩ :=
    existsUnique_mle (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) (logs_vary hx hne)
  let p := (r.2⁻¹, exp r.1)
  have hp : p ∈ positive := ⟨inv_pos.mpr hr.2, exp_pos _⟩
  have ht : transform p = r := Prod.ext (log_exp _) (inv_inv _)
  have maps {q : ℝ × ℝ} (hq : q ∈ positive) : transform q ∈ LocationScale.domain :=
    ⟨mem_univ _, inv_pos.mpr hq.1⟩
  have win : IsMaxOn (likelihood f x) positive p := by
    intro q hq
    change likelihood f x q ≤ likelihood f x p
    rw [likelihood_eq hx hq, likelihood_eq hx hp, ht]
    exact add_le_add_left (hm (maps hq)) _
  refine ⟨p, hp, win, ?_, maps hp, ht.symm ▸ hm⟩
  intro q hq hmax
  have he : likelihood f x p ≤ likelihood f x q := hmax hp
  rw [likelihood_eq hx hp, likelihood_eq hx hq, ht, add_le_add_iff_right] at he
  have hqr : transform q = r := hu _ ⟨maps hq, fun _ h ↦ (hm h).trans he⟩
  have heq := hqr.trans ht.symm
  exact Prod.ext (inv_injective (congrArg Prod.snd heq))
    (log_injOn_pos hq.2 hp.2 (congrArg Prod.fst heq))

end

open Weibull.Check (rational cast_rational)

/-- The fitting domain requires strictly positive excesses even for
models with a closed distributional support. -/
def InvalidExcess (f : Model) (xs : Fin n → ℕ) :=
  0 < f.upper ∧ 0 < f.lower ∧ (∀ i, finite (xs i)) ∧ ∃ i, rational (xs i) ≤ f.threshold

instance (f : Model) (xs : Fin n → ℕ) : Decidable (InvalidExcess f xs) := by
  unfold InvalidExcess finite
  infer_instance

theorem invalid_excess {f : Model} {xs : Fin n → ℕ} (h : InvalidExcess f xs) :
    ¬ ∀ i, (f.threshold : ℝ) < decode (xs i) := by
  obtain ⟨_, _, _, i, hi⟩ := h
  intro hx
  have ht := hx i
  rw [← cast_rational] at ht
  exact (not_lt_of_ge (Rat.cast_le.mpr hi)) ht

/-- A common positive excess is an exact scale at which the power
can diverge while every standardized log excess remains zero. -/
def Constant (f : Model) (xs : Fin n → ℕ) :=
  0 < f.upper ∧ 0 < f.lower ∧ (∀ i, finite (xs i)) ∧
  ∃ j, f.threshold < rational (xs j) ∧ ∀ i, rational (xs i) = rational (xs j)

instance (f : Model) (xs : Fin n → ℕ) : Decidable (Constant f xs) := by
  unfold Constant finite
  infer_instance

theorem unbounded {f : Model} {xs : Fin n → ℕ} (h : Constant f xs) :
    ¬ BddAbove (likelihood f (decode ∘ xs) '' positive) := by
  obtain ⟨_, _, _, j, hj, he⟩ := h
  let y := decode (xs j) - (f.threshold : ℝ)
  have hy : 0 < y := by
    unfold y
    rw [← cast_rational]
    exact sub_pos.mpr (Rat.cast_lt.mpr hj)
  have hx (i : Fin n) : decode (xs i) - (f.threshold : ℝ) = y := by
    simp only [y, ← cast_rational, he i]
  rintro ⟨M, hM⟩
  have hn : (n : ℝ) ≠ 0 := by exact_mod_cast (Nat.zero_lt_of_lt j.isLt).ne'
  let t := (M+1)/n + loss f.upper f.lower 0 - (normalizer f - log y)
  have hk : (exp t, y) ∈ positive := ⟨exp_pos _, hy⟩
  have hv : likelihood f (decode ∘ xs) (exp t, y) = M+1 := by
    simp only [likelihood, Function.comp_apply, hx, density_eq f hy hy,
      sub_self, mul_zero, log_exp, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul]
    unfold t
    field_simp
    ring
  exact (not_le_of_gt (lt_add_one M)) (hv ▸ hM ⟨_, hk, rfl⟩)

/-- Witnesses refer to the logs of the exact excesses. Public output order is
shape2, scale, the reverse of the order in the transformed rectangle. -/
def Accept (m d : ℕ) (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (w : Witness n) (s : Box) (power scale : ℕ) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck m d (rational (xs i) - f.threshold) (z i)) ∧
  Check.Accept m d f.upper f.lower z w ∧ PowerCheck m d 1 w.c s ∧
  finite power ∧ finite scale ∧ Fits w.k power ∧ Fits s scale

instance (m d : ℕ) (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (w : Witness n) (s : Box) (power scale : ℕ) :
    Decidable (Accept m d f xs z w s power scale) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {z : Fin n → Box}
    {w : Witness n} {s : Box} {power scale : ℕ} (h : Accept m d f xs z w s power scale) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 power ∧ rounds p.2 scale := by
  obtain ⟨hfin, ⟨i, j, hij⟩, hz, hw, hs, ha, hb, fa, fb⟩ := h
  have hx (i : Fin n) : f.threshold < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_lt.mpr (sub_pos.mp (hz i).1)
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨i, j, ?_⟩
    rw [Function.comp_apply, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast hij
  have hy (i : Fin n) : (z i).Has (logs f (decode ∘ xs) i) := by
    unfold logs
    simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using
      log_correct (hz i).1 (hz i).2
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx hne hw.1 hw.2.1
  have hr := Check.words hw hy (logs_vary hx hne) ht hs hb ha fb fa
  have hscale : 0 < p.2 := hp.2
  simp only [transform, exp_log hscale, inv_inv] at hr
  exact ⟨hfin, p, hp, hm, hu, hr.2, hr.1⟩

end UnivariateML.AsymmetricLogistic.Public
