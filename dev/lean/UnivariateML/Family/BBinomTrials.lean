module

public import UnivariateML.Family.BetaBinomial
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-binomial trial counts at held positive shapes

Compare the likelihood to its value at a feasible lower bound using exact
rational ratios. Strict factor comparisons outside the window exclude
every omitted trial count, even when the answer is a tie.

## Deviations

The inputs are natural counts and rational shapes. Machine input conversion,
invalid requests and resource deferrals are external.
-/

@[expose] public section

namespace UnivariateML.BBinomTrials
open Real BetaBinomial
variable {n : ℕ} {x : Fin n → ℕ} {a b : ℚ} {L U j k : ℕ}

def factor (a b : ℚ) (j k : ℕ) : ℚ :=
  (j+1) * (b + (j-k : ℕ)) / (((j-k : ℕ) + 1 : ℚ) * (a+b+j))

private theorem positive (ha : 0 < a) (hb : 0 < b) : 0 < factor a b j k := by
  unfold factor
  positivity

private theorem step (ha : 0 < a) (hb : 0 < b) (hx : ∀ i, x i ≤ j) :
    logLik (j+1) x a b = logLik j x a b + ∑ i, log (factor a b j (x i) : ℝ) := by
  have pa : (0 : ℝ) < a := Rat.cast_pos.mpr ha
  have pb : (0 : ℝ) < b := Rat.cast_pos.mpr hb
  unfold logLik
  rw [← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  have cj : (0 : ℝ) < j.choose (x i) := by exact_mod_cast Nat.choose_pos (hx i)
  have cs : (0 : ℝ) < (j+1).choose (x i) := by
    exact_mod_cast Nat.choose_pos (Nat.le_succ_of_le (hx i))
  have e : j+1-x i = j-x i+1 := by have := hx i; omega
  have ch := congrArg (fun z : ℕ ↦ log (z : ℝ)) (Nat.choose_mul_succ_eq j (x i))
  simp only [Nat.cast_mul,e,Nat.cast_add,Nat.cast_one] at ch
  rw [log_mul cj.ne' (by positivity),log_mul cs.ne' (by positivity)] at ch
  rw [e]
  simp only [risingLog, Finset.sum_range_succ, factor, Rat.cast_div, Rat.cast_mul,
    Rat.cast_add, Rat.cast_natCast, Rat.cast_one]
  rw [log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
    log_mul (by positivity) (by positivity)]
  linarith

def relative (x : Fin n → ℕ) (a b : ℚ) (L t : ℕ) : ℚ :=
  ∏ r ∈ Finset.range t, ∏ i, factor a b (L+r) (x i)

private theorem relative_pos (ha : 0 < a) (hb : 0 < b) :
    0 < relative x a b L j :=
  Finset.prod_pos fun _ _ ↦ Finset.prod_pos fun _ _ ↦ positive ha hb

private theorem relative_log (ha : 0 < a) (hb : 0 < b) (hx : ∀ i, x i ≤ L) (t : ℕ) :
    logLik (L+t) x a b = logLik L x a b + log (relative x a b L t : ℝ) := by
  induction t with
  | zero => simp [relative]
  | succ t ih =>
    rw [← Nat.add_assoc,step ha hb (fun i ↦ (hx i).trans (Nat.le_add_right L t)),ih]
    have rp : (0 : ℝ) < relative x a b L t := Rat.cast_pos.mpr (relative_pos ha hb)
    have fp (i) : (0 : ℝ) < factor a b (L+t) (x i) := Rat.cast_pos.mpr (positive ha hb)
    rw [show relative x a b L (t+1) = relative x a b L t * ∏ i, factor a b (L+t) (x i)
      by simp only [relative,Finset.prod_range_succ], Rat.cast_mul, Rat.cast_prod,
      log_mul rp.ne' (Finset.prod_pos (fun i _ ↦ fp i)).ne',
      Real.log_prod (fun i _ ↦ (fp i).ne'),add_assoc]

private theorem factor_sign (ha : 0 < a) (hb : 0 < b) (hk : k ≤ j) :
    (1 < factor a b j k ↔ a * (j+1) < k * (a+b-1)) ∧
    (factor a b j k < 1 ↔ k * (a+b-1) < a * (j+1)) := by
  have den : (0 : ℚ) < ((j-k : ℕ) + 1 : ℚ) * (a+b+j) := by positivity
  unfold factor
  rw [lt_div_iff₀ den, div_lt_iff₀ den, Nat.cast_sub hk]
  constructor <;> constructor <;> intro <;> linarith

private theorem chain {f : ℕ → ℝ} (h : L < U)
    (inc : ∀ j, L ≤ j → j < U → f j < f (j + 1)) : f L < f U := by
  induction U, h using Nat.le_induction with
  | base => exact inc L le_rfl (by omega)
  | succ j hj ih =>
    exact (ih (fun r hr lt ↦ inc r hr (by omega))).trans (inc j (by omega) (by omega))

def Window (x : Fin n → ℕ) (a b : ℚ) (L U : ℕ) :=
  0 < n ∧ 0 < a ∧ 0 < b ∧ L ≤ U ∧ (∀ i, x i ≤ L) ∧
  ((∃ i, x i = L) ∨ ∀ i, a * L < x i * (a+b-1)) ∧
  ∀ i, x i * (a+b-1) < a * (U+1)

instance (x : Fin n → ℕ) (a b : ℚ) (L U : ℕ) : Decidable (Window x a b L U) := by
  unfold Window
  infer_instance

private theorem Window.outside (ok : Window x a b L U) (hx : ∀ i, x i ≤ j)
    (out : j < L ∨ U < j) :
    ∃ r, L ≤ r ∧ r ≤ U ∧ logLik j x a b < logLik r x a b := by
  obtain ⟨hn,ha,hb,lu,feas,lo,hi⟩ := ok
  let : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  rcases out with lt|lt
  · rcases lo with ⟨i,h⟩|low
    · have := hx i; omega
    refine ⟨L,le_rfl,lu,chain (f := fun r ↦ logLik r x a b) lt ?_⟩
    intro r hr rl
    have valid (i) := (hx i).trans hr
    rw [step ha hb valid]
    apply lt_add_of_pos_right
    apply Finset.sum_pos (s := Finset.univ) _ Finset.univ_nonempty
    intro i _
    apply Real.log_pos
    have h := (factor_sign ha hb (valid i)).1.mpr
      ((mul_le_mul_of_nonneg_left (show (r : ℚ)+1 ≤ L by exact_mod_cast rl) ha.le).trans_lt (low i))
    exact_mod_cast h
  · refine ⟨U,lu,le_rfl,neg_lt_neg_iff.mp (chain (f := fun r ↦ -logLik r x a b) lt ?_)⟩
    intro r hr _
    have valid (i) := ((feas i).trans lu).trans hr
    rw [neg_lt_neg_iff,step ha hb valid]
    apply add_lt_of_neg_right
    apply Finset.sum_neg (s := Finset.univ) _ Finset.univ_nonempty
    intro i _
    apply Real.log_neg (Rat.cast_pos.mpr (positive ha hb))
    have h := (factor_sign ha hb (valid i)).2.mpr
      ((hi i).trans_le (mul_le_mul_of_nonneg_left (by exact_mod_cast Nat.succ_le_succ hr) ha.le))
    exact_mod_cast h

/-- Compare each offset with the first reported winner. Require the entire
list in increasing order and reject candidates outside the search interval. -/
def Accept (x : Fin n → ℕ) (a b : ℚ) (L U k : ℕ) (rest : List ℕ) :=
  Window x a b L U ∧ (k :: rest).Pairwise (· < ·) ∧
  (∀ r ∈ k :: rest, L ≤ r ∧ r ≤ U) ∧
  ∀ i : Fin (U-L+1),
    relative x a b L i ≤ relative x a b L (k-L) ∧
    (relative x a b L i = relative x a b L (k-L) ↔ L+i.val ∈ k :: rest)

instance (x : Fin n → ℕ) (a b : ℚ) (L U k : ℕ) (rest : List ℕ) :
    Decidable (Accept x a b L U k rest) := by
  unfold Accept
  infer_instance

/-- Exact, exhaustive maximizers of the full log likelihood on all feasible
natural trial counts, including the binomial coefficient at each size. -/
theorem Accept.correct {rest : List ℕ} (ok : Accept x a b L U k rest) :
    (k :: rest).Pairwise (· < ·) ∧ ∀ j : ℕ, j ∈ k :: rest ↔
      (∀ i, x i ≤ j) ∧ ∀ r : ℕ, (∀ i, x i ≤ r) → logLik r x a b ≤ logLik j x a b := by
  obtain ⟨win,sorted,inside,check⟩ := ok
  have ⟨_,ha,hb,_,feas,_⟩ := win
  have hk := inside k (by simp)
  have valid (r) (hr : r ∈ k :: rest) (i) := (feas i).trans (inside r hr).1
  let f (j : ℕ) := logLik j x a b
  let R (t : ℕ) : ℝ := relative x a b L t
  have pos (t) : 0 < R t := Rat.cast_pos.mpr (relative_pos ha hb)
  have val (j) (hj : L ≤ j) : f j = f L + log (R (j-L)) := by
    simpa [Nat.add_sub_of_le hj,f,R] using relative_log ha hb feas (j-L)
  have bound (j) (hl : L ≤ j) (hu : j ≤ U) : f j ≤ f k ∧ (f j = f k ↔ j ∈ k :: rest) := by
    have h := check ⟨j-L,by omega⟩
    simp only [Nat.add_sub_of_le hl] at h
    have le : R (j-L) ≤ R (k-L) := Rat.cast_le.mpr h.1
    rw [val j hl,val k hk.1,add_le_add_iff_left,add_right_inj]
    refine ⟨log_le_log (pos _) le,?_⟩
    rw [Real.log_injOn_pos.eq_iff (pos _) (pos _)]
    simpa [R] using h.2
  have best (r : ℕ) (hr : ∀ i, x i ≤ r) : f r ≤ f k := by
    by_cases h : L ≤ r ∧ r ≤ U
    · exact (bound r h.1 h.2).1
    obtain ⟨s,ls,su,lt⟩ := win.outside hr (by omega)
    exact lt.le.trans (bound s ls su).1
  refine ⟨sorted,fun j ↦ ⟨fun hj ↦ ⟨valid j hj,fun r hr ↦ ?_⟩,?_⟩⟩
  · exact (best r hr).trans_eq ((bound j (inside j hj).1 (inside j hj).2).2.mpr hj).symm
  rintro ⟨hj,maximal⟩
  by_cases h : L ≤ j ∧ j ≤ U
  · exact (bound j h.1 h.2).2.mp ((best j hj).antisymm (maximal k (valid k (by simp))))
  obtain ⟨s,ls,_,lt⟩ := win.outside hj (by omega)
  exact (lt.not_ge (maximal s (fun i ↦ (feas i).trans ls))).elim

/-- Even one out-of-range winner prevents returning the complete list. -/
def Overflow (x : Fin n → ℕ) (a b : ℚ) (L U k : ℕ) (rest : List ℕ) :=
  Accept x a b L U k rest ∧ ∃ j ∈ k :: rest, 2^63 ≤ j

instance (x : Fin n → ℕ) (a b : ℚ) (L U k : ℕ) (rest : List ℕ) :
    Decidable (Overflow x a b L U k rest) := by
  unfold Overflow
  infer_instance

theorem Overflow.correct {rest : List ℕ} (ok : Overflow x a b L U k rest) :
    ∃ j : ℕ, 2^63 ≤ j ∧ (∀ i, x i ≤ j) ∧
      ∀ r : ℕ, (∀ i, x i ≤ r) → logLik r x a b ≤ logLik j x a b := by
  obtain ⟨fit,j,hj,large⟩ := ok
  exact ⟨j,large,(fit.correct.2 j).mp hj⟩

end UnivariateML.BBinomTrials
