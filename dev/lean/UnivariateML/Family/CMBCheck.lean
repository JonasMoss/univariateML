module

public import UnivariateML.Family.Discrete4CMB
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# CMB probability rounding at fixed size and integer dispersion

The mean of the fixed design increases strictly with the log odds. At a
rational probability cut and any signed integer dispersion its weights
are rational, so both comparisons include an exact equality test.

## Deviations

The interior checker requires a nonempty sample at positive size and a real
maximizer in the open unit interval. Its rounded word may be zero or one.
It covers integer dispersions supplied exactly, independently of the
size or precision budgets of a numerical producer. The endpoint checker
allows arbitrary fixed real dispersion.
-/

@[expose] public section
namespace UnivariateML.CMB.Check
open Real Set Generic.Binary64 Discrete3CMB
open Weibull.Check (lowerCut upperCut)

variable {N n w : ℕ} {xs : Fin n → Fin (N + 1)} {ν : ℤ}

def empirical (xs : Fin n → Fin (N + 1)) : ℚ :=
  (∑ i, ((xs i).val : ℚ)) / n

def qWeight (N : ℕ) (ν : ℤ) (p : ℚ) (k : Fin (N + 1)) : ℚ :=
  (p / (1-p)) ^ k.val * (N.choose k.val : ℚ) ^ ν

def mean (N : ℕ) (ν : ℤ) (p : ℚ) : ℚ :=
  (∑ k : Fin (N + 1), (k.val : ℚ) * qWeight N ν p k) /
    ∑ k : Fin (N + 1), qWeight N ν p k

def Accept (N : ℕ) (ν : ℤ) (xs : Fin n → Fin (N + 1)) (w : ℕ) :=
  0 < n ∧ 0 < N ∧ (¬ ∀ i, xs i = 0) ∧ (¬ ∀ i, xs i = Fin.last N) ∧ finite w ∧
  lowerCut w < 1 ∧ 0 < upperCut w ∧
  (lowerCut w ≤ 0 ∨ mean N ν (lowerCut w) < empirical xs ∨
    mean N ν (lowerCut w) = empirical xs ∧ mag w % 2 = 0) ∧
  (1 ≤ upperCut w ∨ empirical xs < mean N ν (upperCut w) ∨
    mean N ν (upperCut w) = empirical xs ∧ ownsRight w)

instance (N : ℕ) (ν : ℤ) (xs : Fin n → Fin (N + 1)) (w : ℕ) :
    Decidable (Accept N ν xs w) := by
  unfold Accept finite ownsRight
  infer_instance

private noncomputable def chart (p : ℝ) := log (p / (1-p))

private theorem chart_mono : StrictMonoOn chart (Ioo 0 1) := by
  intro a ha b hb hab
  have ua := sub_pos.mpr ha.2
  have ub := sub_pos.mpr hb.2
  exact log_lt_log (div_pos ha.1 ua) ((div_lt_div_iff₀ ua ub).mpr (by linarith))

private theorem cast_mean {c : ℚ} (hc : 0 < c ∧ c < 1) :
    (mean N ν c : ℝ) = modelMean N ν (chart c) := by
  have hp : 0 < (c : ℝ) := Rat.cast_pos.mpr hc.1
  have hq : (c : ℝ) < 1 := by exact_mod_cast hc.2
  have he (j : Fin (N + 1)) : (qWeight N ν c j : ℝ) = weight N (chart c) ν j := by
    have hbin : 0 < (N.choose j.val : ℝ) :=
      Nat.cast_pos.mpr (Nat.choose_pos (Nat.le_of_lt_succ j.isLt))
    unfold qWeight weight chart height
    rw [exp_add, mul_comm (log _), exp_nat_mul, ← log_zpow,
      exp_log (zpow_pos hbin ν), exp_log (div_pos hp (sub_pos.mpr hq))]
    push_cast
    rfl
  simp only [mean, modelMean_eq, Rat.cast_div, Rat.cast_sum, Rat.cast_mul,
    Rat.cast_natCast, he]

private theorem total_pos (N : ℕ) (t v : ℝ) : 0 < ∑ k, weight N t v k :=
  Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty

private theorem positive (xs : Fin n → Fin (N + 1)) (t v : ℝ) : 0 < likelihood xs t v :=
  Finset.prod_pos fun _ _ ↦ div_pos (exp_pos _) (total_pos N t v)

private theorem stationary (hn : 0 < n) {p : ℝ} (hp : p ∈ Ioo 0 1)
    (best : IsMaxOn (fun q ↦ closedLikelihood xs q ν) (Icc 0 1) p) :
    (empirical xs : ℝ) = modelMean N ν (chart p) := by
  let Z := fun t ↦ ∑ j, weight N t ν j
  have hmax : IsMaxOn (fun t ↦ log (likelihood xs t ν)) univ (chart p) := by
    intro t _
    have ht : exp t / (1+exp t) ∈ Ioo (0 : ℝ) 1 :=
      ⟨by positivity, (div_lt_one (by positivity)).mpr (by linarith)⟩
    have h := best (show exp t / (1+exp t) ∈ Icc (0 : ℝ) 1 from ⟨ht.1.le, ht.2.le⟩)
    change closedLikelihood xs (exp t/(1+exp t)) ν ≤ closedLikelihood xs p ν at h
    have hden : 0 < 1+exp t := by positivity
    have e : exp t/(1+exp t)/(1-exp t/(1+exp t)) = exp t := by
      field_simp [hden.ne']
      ring
    simp only [closedLikelihood, ite_eq_right ht.1.ne', ite_eq_right ht.2.ne,
      ite_eq_right hp.1.ne', ite_eq_right hp.2.ne, e, log_exp] at h
    exact log_le_log (positive xs t ν) h
  have hd : HasDerivAt Z (∑ j : Fin (N + 1), (j.val : ℝ)*weight N (chart p) ν j)
      (chart p) := by
    apply HasDerivAt.fun_sum
    intro j _
    have h := (((hasDerivAt_id (chart p)).mul_const (j.val : ℝ)).add_const
      ((ν : ℝ)*height N j)).exp
    simpa only [weight, id_eq, one_mul, mul_one, mul_comm] using h
  have hlog : HasDerivAt (fun t ↦ log (Z t)) (modelMean N ν (chart p)) (chart p) := by
    rw [modelMean_eq]
    exact hd.log (total_pos _ _ _).ne'
  have eq (t : ℝ) : log (likelihood xs t ν) =
      ∑ i, (t * (xs i).val + ν * height N (xs i) - log (Z t)) := by
    unfold likelihood
    rw [log_prod (fun i _ ↦ div_ne_zero
      (show weight N t ν (xs i) ≠ 0 from (exp_pos _).ne') (total_pos N t ν).ne')]
    apply Finset.sum_congr rfl
    intro i _
    rw [log_div (show weight N t ν (xs i) ≠ 0 from (exp_pos _).ne')
      (total_pos N t ν).ne', weight, log_exp]
  have hD : HasDerivAt (fun t ↦ log (likelihood xs t ν))
      (∑ i, (((xs i).val : ℝ) - modelMean N ν (chart p))) (chart p) := by
    simp only [eq]
    apply HasDerivAt.fun_sum
    intro i _
    simpa only [one_mul, id_eq] using (((hasDerivAt_id (chart p)).mul_const
      ((xs i).val : ℝ)).add_const ((ν : ℝ)*height N (xs i))).fun_sub hlog
  have hz := (hmax.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero hD
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at hz
  unfold empirical
  push_cast
  rw [div_eq_iff (Nat.cast_pos (α := ℝ) |>.mpr hn).ne', mul_comm]
  exact sub_eq_zero.mp hz

theorem Accept.correct (h : Accept N ν xs w) :
    ∃ p, rounds p w ∧ ∀ q, q ∈ Icc (0 : ℝ) 1 ∧
      IsMaxOn (fun a ↦ closedLikelihood xs a ν) (Icc 0 1) q ↔ q = p := by
  obtain ⟨hn, hN, h0, h1, fw, hl, hr, lo, hi⟩ := h
  obtain ⟨p, ⟨hp,best⟩, uniq⟩ := (Discrete4CMB.held_dispersion_size hn xs ν).2 hN
  refine ⟨p, signed_cell fw ?_, fun q ↦ ⟨uniq q, by rintro rfl; exact ⟨hp,best⟩⟩⟩
  have hpos : 0 < closedLikelihood xs p ν := by
    have le := best (show (1/2 : ℝ) ∈ Icc 0 1 by norm_num)
    change closedLikelihood xs (1/2) ν ≤ closedLikelihood xs p ν at le
    apply lt_of_lt_of_le _ le
    rw [closedLikelihood, ite_eq_right (by norm_num : (1/2 : ℝ) ≠ 0),
      ite_eq_right (by norm_num : (1/2 : ℝ) ≠ 1)]
    exact positive _ _ _
  have hint : p ∈ Ioo (0 : ℝ) 1 := by
    refine ⟨lt_of_le_of_ne hp.1 ?_, lt_of_le_of_ne hp.2 ?_⟩
    · rintro rfl
      simp [closedLikelihood,h0] at hpos
    · rintro rfl
      simp [closedLikelihood,h1] at hpos
  have he := stationary hn hint best
  have mono : StrictMonoOn (fun t ↦ modelMean N ν (chart t)) (Ioo 0 1) :=
    fun _ hx _ hy hxy ↦ modelMean_strictMono hN ν (chart_mono hx hy hxy)
  have crossing (c : ℚ) (hc : 0 < c ∧ c < 1) :
      (mean N ν c < empirical xs ↔ (c : ℝ) < p) ∧
      (mean N ν c = empirical xs ↔ (c : ℝ) = p) ∧
      (empirical xs < mean N ν c ↔ p < (c : ℝ)) := by
    have hc' : (c : ℝ) ∈ Ioo 0 1 := ⟨Rat.cast_pos.mpr hc.1, by exact_mod_cast hc.2⟩
    rw [← Rat.cast_lt (K := ℝ), ← Rat.cast_inj (α := ℝ), ← Rat.cast_lt (K := ℝ),
      cast_mean hc, he]
    exact ⟨mono.lt_iff_lt hc' hint, mono.injOn.eq_iff hc' hint, mono.lt_iff_lt hint hc'⟩
  have left_eq : left w * unit = (lowerCut w : ℝ) := by simp [lowerCut, unit]
  have right_eq : right w * unit = (upperCut w : ℝ) := by simp [upperCut, unit]
  rw [left_eq, right_eq]
  constructor
  · by_cases h : lowerCut w ≤ 0
    · exact Or.inl ((Rat.cast_nonpos.mpr h).trans_lt hint.1)
    obtain ⟨lt, eq, _⟩ := crossing _ ⟨lt_of_not_ge h, hl⟩
    rw [← lt, ← eq]
    exact lo.resolve_left h
  · by_cases h : 1 ≤ upperCut w
    · exact Or.inl (hint.2.trans_le (by exact_mod_cast h))
    obtain ⟨_, eq, gt⟩ := crossing _ ⟨hr, lt_of_not_ge h⟩
    rw [← gt, eq_comm (a := p), ← eq]
    exact hi.resolve_left h

open Logistic.Check (pointBox Fits fits_correct)

def Endpoint (N : ℕ) (xs : Fin n → Fin (N + 1)) (w : ℕ) :=
  0 < n ∧ 0 < N ∧ finite w ∧
  ((∀ i, xs i = 0) ∧ Fits (pointBox 0) w ∨
   (∀ i, xs i = Fin.last N) ∧ Fits (pointBox 1) w)

instance (N : ℕ) (xs : Fin n → Fin (N + 1)) (w : ℕ) : Decidable (Endpoint N xs w) := by
  unfold Endpoint finite
  infer_instance

theorem Endpoint.correct (h : Endpoint N xs w) (v : ℝ) :
    ∃ p, rounds p w ∧ ∀ q, q ∈ Icc (0 : ℝ) 1 ∧
      IsMaxOn (fun a ↦ closedLikelihood xs a v) (Icc 0 1) q ↔ q = p := by
  obtain ⟨hn, hN, fw, cases⟩ := h
  suffices ∃ p, rounds p w ∧ p ∈ Icc (0 : ℝ) 1 ∧
      IsMaxOn (fun a ↦ closedLikelihood xs a v) (Icc 0 1) p by
    obtain ⟨p, round, best⟩ := this
    have uniq := (Discrete4CMB.held_dispersion_size hn xs v).2 hN
    exact ⟨p, round, fun q ↦ ⟨fun hq ↦ uniq.unique hq best, by rintro rfl; exact best⟩⟩
  rcases cases with ⟨zero, fit⟩ | ⟨one, fit⟩
  · refine ⟨0, fits_correct fw fit ?_, by norm_num, ?_⟩
    · simp [pointBox, Generic.RationalExp.Box.Has]
    rw [show xs = fun _ ↦ 0 from funext zero]
    intro q hq
    have val := Discrete4CMB.constant_saturated_iff hn (0 : Fin (N + 1))
      (show (0 : ℝ) ∈ Icc 0 1 by norm_num) v
    exact (Discrete4CMB.constant_saturated_iff hn (0 : Fin (N + 1)) hq v).1.trans_eq
      (val.2.mpr (Or.inr (Or.inl ⟨rfl,rfl⟩))).symm
  · refine ⟨1, fits_correct fw fit ?_, by norm_num, ?_⟩
    · simp [pointBox, Generic.RationalExp.Box.Has]
    rw [show xs = fun _ ↦ Fin.last N from funext one]
    intro q hq
    have val := Discrete4CMB.constant_saturated_iff hn (Fin.last N)
      (show (1 : ℝ) ∈ Icc 0 1 by norm_num) v
    exact (Discrete4CMB.constant_saturated_iff hn (Fin.last N) hq v).1.trans_eq
      (val.2.mpr (Or.inr (Or.inr ⟨rfl,rfl⟩))).symm

end UnivariateML.CMB.Check
