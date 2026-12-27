module

public import UnivariateML.Family.HeldSweepGEV
public import UnivariateML.Family.EVGEV
public import UnivariateML.Family.GPD
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reverse exponential GEV and uniform GPD certificates

The sample and held coefficients are exact rationals. Check the proposed
maximum, reconstruct the target and test the signed nearest-even cells.

## Deviations

GEV shape comparisons cover two levels and strict minimum majorities. The post-rounding
support flag, input conversion, overflow and deferrals are external.
-/

@[expose] public section

namespace UnivariateML.ExtremeValueCheck
open Generic.Binary64 Logistic.Check Set HeldSweepGEV
variable {n : ℕ}

def Word (q : ℚ) (w : ℕ) := finite w ∧ Fits (pointBox q) w
instance (q : ℚ) (w : ℕ) : Decidable (Word q w) := by
  unfold Word finite
  infer_instance

private theorem Word.sound {q : ℚ} {w : ℕ} (h : Word q w) : rounds q w :=
  fits_correct h.1 h.2 ⟨le_rfl,le_rfl⟩

def Top (x : Fin n → ℚ) (M : ℚ) := (∀ i, x i ≤ M) ∧ ∃ j, x j = M
instance (x : Fin n → ℚ) (M : ℚ) : Decidable (Top x M) := by unfold Top; infer_instance

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i
def avg (x : Fin n → ℚ) := (∑ i, x i) / (n : ℚ)
variable {x : Fin n → ℚ} {M a : ℚ} {w v : ℕ}

private theorem Top.sound (h : Top x M) :
    (∀ i, data x i ≤ M) ∧ ∃ j, data x j = M := by
  simpa [data,Top] using h

def Joint (x : Fin n → ℚ) (M : ℚ) (w v : ℕ) :=
  Top x M ∧ (∃ i, x i < M) ∧ Word (avg x) w ∧ Word (M - avg x) v
instance (x : Fin n → ℚ) (M : ℚ) (w v : ℕ) : Decidable (Joint x M w v) := by
  unfold Joint
  infer_instance

theorem Joint.correct (ok : Joint x M w v) :
    ∃ p, GEV.IsMLE (data x) (-1) p ∧ rounds p.1 w ∧ rounds p.2 v ∧
      ∀ q, GEV.IsMLE (data x) (-1) q → q = p := by
  obtain ⟨top,⟨i,hi⟩,hw,hv⟩ := ok
  obtain ⟨hM,j,hj⟩ := top.sound
  have lt : data x i < data x j := by rw [hj]; exact Rat.cast_lt.mpr hi
  obtain ⟨best,uniq⟩ := GEV.reverse_exponential_unique ⟨i,j,lt.ne⟩ hM ⟨j,hj⟩
  refine ⟨_,best,?_,?_,uniq⟩
  · simpa [avg,data] using hw.sound
  · simpa [avg,data] using hv.sound

def Location (x : Fin n → ℚ) (M s : ℚ) (w : ℕ) :=
  Top x M ∧ 0 < s ∧ Word (M - s) w
instance (x : Fin n → ℚ) (M s : ℚ) (w : ℕ) : Decidable (Location x M s w) := by
  unfold Location
  infer_instance

theorem Location.correct (ok : Location x M a w) :
    ∃ m : ℝ, (m,(a : ℝ)) ∈ GEV.domain (data x) (-1) ∧ rounds m w ∧
      ∀ u : ℝ, (u,(a : ℝ)) ∈ GEV.domain (data x) (-1) → u ≠ m →
        GEV.logLik (data x) (-1) (u,a) < GEV.logLik (data x) (-1) (m,a) := by
  obtain ⟨top,ha,hw⟩ := ok
  obtain ⟨hM,j,hj⟩ := top.sound
  have hs : (0 : ℝ) < a := Rat.cast_pos.mpr ha
  have hn : (0 : ℝ) < n := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  refine ⟨M - (a : ℝ),(reverse_support hs).mpr (by simpa using hM),by simpa using hw.sound,?_⟩
  intro u hu ne
  have lt : (M : ℝ) - a < u := lt_of_le_of_ne (by linarith [(reverse_support hs).mp hu j]) ne.symm
  rw [reverse_value,reverse_value]
  gcongr

def Scale (x : Fin n → ℚ) (M m : ℚ) (w : ℕ) :=
  let s := max (M - m) (m - avg x)
  Top x M ∧ 0 < s ∧ Word s w
instance (x : Fin n → ℚ) (M m : ℚ) (w : ℕ) : Decidable (Scale x M m w) := by
  unfold Scale
  dsimp
  infer_instance

private theorem comparison {d b s t : ℝ} (e : s = max b d)
    (hs : 0 < s) (ht : 0 < t) (hb : b ≤ t) (ne : t ≠ s) :
    -Real.log t - d / t < -Real.log s - d / s := by
  have h := Real.log_lt_sub_one_of_pos (div_pos hs ht)
    (mt (div_eq_one_iff_eq ht.ne').mp ne.symm)
  rw [Real.log_div hs.ne' ht.ne'] at h
  have aux : 0 ≤ (s-d)*(t-s) := by
    rw [e]
    rcases le_total b d with he | he
    · simp [max_eq_right he]
    rw [max_eq_left he]
    exact mul_nonneg (sub_nonneg.mpr he) (sub_nonneg.mpr hb)
  have le : s/t - 1 ≤ d/t - d/s := by
    field_simp
    nlinarith
  linarith

theorem Scale.correct (ok : Scale x M a w) :
    ∃ s : ℝ, ((a : ℝ),s) ∈ GEV.domain (data x) (-1) ∧ rounds s w ∧
      ∀ t : ℝ, ((a : ℝ),t) ∈ GEV.domain (data x) (-1) → t ≠ s →
        GEV.logLik (data x) (-1) (a,t) < GEV.logLik (data x) (-1) (a,s) := by
  obtain ⟨top,hpos,hw⟩ := ok
  obtain ⟨hM,j,hj⟩ := top.sound
  have hn : (0 : ℝ) < n := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  let s : ℝ := ↑(max (M - a) (a - avg x))
  have hs : 0 < s := Rat.cast_pos.mpr hpos
  have e : s = max ((M : ℝ) - a) ((a : ℝ) - (avg x : ℝ)) := by simp [s]
  refine ⟨s,(reverse_support hs).mpr (fun i ↦ ?_),hw.sound,?_⟩
  · linarith [hM i,le_max_left ((M : ℝ) - a) ((a : ℝ) - (avg x : ℝ))]
  intro t ht ne
  have hp : 0 < t := ht.1
  have h := mul_lt_mul_of_pos_left (comparison e hs hp
    (by linarith [(reverse_support hp).mp ht j]) ne) hn
  have sum : ∑ i, data x i = (n : ℝ) * avg x := by
    simp only [avg,data,Rat.cast_div,Rat.cast_sum,Rat.cast_natCast]
    field_simp
  rw [reverse_value,reverse_value,sum]
  simp only [sub_div,mul_div_assoc] at *
  linarith

/-- With no threshold word, a is held. Otherwise it must be the minimum. -/
def Pareto (x : Fin n → ℚ) (M a : ℚ) (u : Option ℕ) (v : ℕ) :=
  Top x M ∧ a < M ∧ (∀ i, a ≤ x i) ∧ Word (M - a) v ∧
    match u with
    | none => True
    | some w => (∃ i, x i = a) ∧ Word a w

instance (x : Fin n → ℚ) (M a : ℚ) (u : Option ℕ) (v : ℕ) :
    Decidable (Pareto x M a u v) := by
  cases u <;> unfold Pareto <;> dsimp <;> infer_instance

def allowed (x : Fin n → ℚ) (a : ℚ) (u : Option ℕ) (p : ℝ × ℝ) :=
  (u = none → p.1 = a) ∧ p.2 ∈ GPD.scaleDomain (fun i ↦ data x i - p.1) (-1)

noncomputable def value (x : Fin n → ℚ) (p : ℝ × ℝ) :=
  GPD.logLik (fun i ↦ data x i - p.1) p.2 (-1)

theorem Pareto.correct {u : Option ℕ} (ok : Pareto x M a u v) :
    ∃ p, allowed x a u p ∧ (∀ w, u = some w → rounds p.1 w) ∧ rounds p.2 v ∧
      ∀ q, allowed x a u q → q ≠ p → value x q < value x p := by
  obtain ⟨top,lt,low,hv,choice⟩ := ok
  obtain ⟨hM,j,hj⟩ := top.sound
  have hn : (0 : ℝ) < n := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  have hs : 0 < (M : ℝ) - a := sub_pos.mpr (Rat.cast_lt.mpr lt)
  refine ⟨((a : ℝ),(M : ℝ) - a),⟨fun _ ↦ rfl,hs,fun i ↦ ?_⟩,?_,by simpa using hv.sound,?_⟩
  · exact ⟨sub_nonneg.mpr (Rat.cast_le.mpr (low i)),by simp [hM i]⟩
  · rintro w rfl
    exact choice.2.sound
  intro q hq ne
  have le : q.1 ≤ a := by
    cases u with
    | none => exact (hq.1 rfl).le
    | some w =>
      obtain ⟨⟨i,hi⟩,_⟩ := choice
      simpa [data,hi] using sub_nonneg.mp (hq.2.2 i).1
  have hi : (M : ℝ) - q.1 ≤ q.2 := by simpa [hj] using (hq.2.2 j).2
  have strict : (M : ℝ) - a < q.2 := by
    by_contra! h
    exact ne (Prod.ext (by dsimp; linarith) (by dsimp; linarith))
  simp only [value,GPD.logLik,GPD.logDensity,add_neg_cancel,zero_mul,sub_zero,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  exact mul_lt_mul_of_pos_left (neg_lt_neg (Real.log_lt_log hs strict)) hn

def count (x : Fin n → ℚ) (a : ℚ) := (Finset.univ.filter fun i ↦ x i = a).card

private theorem count_eq (x : Fin n → ℚ) (a : ℚ) :
    Frechet.minimumCount (GEV.lowerGaps (data x) a) = count x a := by
  simp [Frechet.minimumCount,GEV.lowerGaps,data,sub_eq_zero,count]

def TwoLevel (x : Fin n → ℚ) (a M : ℚ) (w v u : ℕ) :=
  a < M ∧ (∀ i, x i = a ∨ x i = M) ∧ (∃ i, x i = a) ∧ (∃ i, x i = M) ∧
  2 * count x a ≤ n ∧ Word (avg x) w ∧ Word (M - avg x) v ∧ Word (-1) u

instance (x : Fin n → ℚ) (a M : ℚ) (w v u : ℕ) : Decidable (TwoLevel x a M w v u) := by
  unfold TwoLevel
  infer_instance

theorem TwoLevel.correct {u : ℕ} (ok : TwoLevel x a M w v u) :
    ∃ p, GEV.IsMLE (data x) (-1) p ∧ rounds p.1 w ∧ rounds p.2 v ∧ rounds (-1) u ∧
      ∀ ξ ∈ Icc (-1 : ℝ) 1, ∀ q ∈ GEV.domain (data x) ξ,
        (ξ,q) ≠ (-1,p) → GEV.logLik (data x) ξ q < GEV.logLik (data x) (-1) p := by
  obtain ⟨lt,levels,lo,hi,half,hw,hv,hu⟩ := ok
  obtain ⟨best,win⟩ := EVGEV.two_level (x := data x) (Rat.cast_lt.mpr lt)
    (by simpa [data] using levels) (by simpa [data] using lo) (by simpa [data] using hi)
    (by rwa [count_eq])
  exact ⟨_,best,by simpa [avg,data] using hw.sound,by simpa [avg,data] using hv.sound,
    by simpa using hu.sound,win⟩

/-- The majority test also applies to constant samples and to more than two levels. -/
def Majority (x : Fin n → ℚ) (a : ℚ) :=
  (∀ i, a ≤ x i) ∧ (∃ i, x i = a) ∧ n < 2 * count x a

instance (x : Fin n → ℚ) (a : ℚ) : Decidable (Majority x a) := by
  unfold Majority
  infer_instance

theorem Majority.correct (ok : Majority x a) :
    ¬ BddAbove (GEV.logLik (data x) 1 '' GEV.domain (data x) 1) := by
  obtain ⟨low,⟨i,hi⟩,many⟩ := ok
  apply GEV.positive_unbounded (Nat.zero_lt_of_lt i.isLt) (by norm_num)
    (m := (a : ℝ)) (by simpa [data] using low) ⟨i,by simp [data,hi]⟩
  rw [Frechet.collapseExponent,count_eq,inv_one,one_mul]
  linarith [show (n : ℝ) < 2 * count x a by exact_mod_cast many]

end UnivariateML.ExtremeValueCheck
