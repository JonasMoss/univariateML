module

public import UnivariateML.Generic.Binary64
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Nearest-even search on binary64 magnitudes

## Deviations
The comparator receives the integer cut in units of half a least subnormal.
The model uses natural numbers, adds the sign bit arithmetically and counts
comparisons. Correctness assumes the supplied comparator and sign are exact.
It does not establish that compiled C++ implements these operations.
-/

@[expose] public section

namespace UnivariateML.Generic.Binary64.Search

private theorem outer_closer {a b c x : ℝ} (ab : a ≤ b) (ac : a < c)
    (h : (b + c) / 2 ≤ x) : (x - c)^2 ≤ (x - a)^2 := by
  have h' : 0 ≤ 2*x - a - c := by linarith
  nlinarith only [mul_nonneg (sub_nonneg.mpr ac.le) h']

/-- At the last midpoint the even virtual successor owns the tie.
Beyond that midpoint it beats every finite magnitude strictly. -/
theorem no_rounds_of_overflow {v : ℝ} (h : (cut (stop - 1) : ℝ) * unit ≤ |v|) :
    ∀ w, ¬ rounds v w := by
  intro w hw
  have lt := hw.1.2
  have a := point_strict unit_pos lt
  have b := (point_strict unit_pos).monotone (show mag w ≤ stop - 1 by omega)
  rw [cut_value, show stop - 1 + 1 = stop by decide] at h
  rcases hw.2.2 stop le_rfl lt.ne' with closer | tie
  · exact (outer_closer b a h).not_gt closer
  · exact (by decide : stop % 2 ≠ 1) tie.2.2

/-- Only cuts below the overflow sentinel can be queried. -/
def ExactCmp (cmp : ℕ → Ordering) (v : ℝ) : Prop :=
  ∀ w < stop, (cmp (cut w) = .gt ↔ (cut w : ℝ) * unit < |v|) ∧
    (cmp (cut w) = .eq ↔ (cut w : ℝ) * unit = |v|)

def advance (cmp : ℕ → Ordering) (w : ℕ) : Bool :=
  match cmp (cut w) with
  | .gt => true
  | .eq => decide (w % 2 = 1)
  | .lt => false

def probe (lo hi : ℕ) := lo + (hi - lo) / 2

/-- The probe, either updated endpoint and the subtraction fit in a word. -/
theorem probe_bounds {lo hi : ℕ} (lt : lo < hi) (bound : hi ≤ stop) :
    lo ≤ probe lo hi ∧ probe lo hi < hi ∧ probe lo hi < stop ∧
    probe lo hi + 1 < 2 ^ 64 ∧ hi - lo < 2 ^ 64 := by
  unfold probe
  unfold stop at *
  omega

/-- Return the lower endpoint and the number of comparator calls. -/
def loop (cmp : ℕ → Ordering) : ℕ → ℕ → ℕ → ℕ × ℕ
  | 0, lo, _ => (lo, 0)
  | fuel + 1, lo, hi =>
    if lo < hi then
      let w := probe lo hi
      let r := if advance cmp w then loop cmp fuel (w + 1) hi else loop cmp fuel lo w
      (r.1, r.2 + 1)
    else (lo, 0)

/-- The left cut has been crossed and the right cut has not. At the
outer endpoints the corresponding test is unnecessary. -/
def bracket (cmp : ℕ → Ordering) (lo hi : ℕ) : Prop :=
  (lo = 0 ∨ advance cmp (lo - 1) = true) ∧ (hi = stop ∨ advance cmp hi = false)

/-- For an interval containing at most 2^fuel words, the search ends at
one word between the original endpoints, with both cut tests established. -/
theorem loop_spec (cmp : ℕ → Ordering) (fuel lo hi : ℕ) (le : lo ≤ hi)
    (bound : hi ≤ stop) (width : hi - lo < 2 ^ fuel) (ok : bracket cmp lo hi) :
    let r := loop cmp fuel lo hi
    lo ≤ r.1 ∧ r.1 ≤ hi ∧ bracket cmp r.1 r.1 ∧ r.2 ≤ fuel := by
  induction fuel generalizing lo hi with
  | zero =>
    have : lo = hi := by rw [pow_zero] at width; omega
    subst hi
    simpa [loop] using ok
  | succ fuel ih =>
    by_cases lt : lo < hi
    · obtain ⟨hl, hu, _⟩ := probe_bounds lt bound
      rw [pow_succ] at width
      simp only [loop, ite_eq_left lt]
      by_cases step : advance cmp (probe lo hi) = true
      · rw [ite_eq_left step]
        have hb : bracket cmp (probe lo hi + 1) hi :=
          ⟨Or.inr (by simpa using step), ok.2⟩
        obtain ⟨a, b, c, d⟩ := ih _ _ hu bound (by unfold probe; omega) hb
        exact ⟨hl.trans ((Nat.le_succ _).trans a), b, c, Nat.succ_le_succ d⟩
      · rw [ite_eq_right step]
        have hb : bracket cmp lo (probe lo hi) :=
          ⟨ok.1, Or.inr (by simpa using step)⟩
        obtain ⟨a, b, c, d⟩ := ih _ _ hl (hu.le.trans bound) (by unfold probe; omega) hb
        exact ⟨a, b.trans hu.le, c, Nat.succ_le_succ d⟩
    · have : lo = hi := by omega
      subst hi
      simpa [loop] using ok

def run (cmp : ℕ → Ordering) := loop cmp 63 0 stop

theorem run_spec (cmp : ℕ → Ordering) :
    (run cmp).1 ≤ stop ∧ bracket cmp (run cmp).1 (run cmp).1 ∧ (run cmp).2 ≤ 63 :=
  (loop_spec cmp 63 0 stop (Nat.zero_le _) le_rfl (by decide)
    ⟨Or.inl rfl, Or.inl rfl⟩).2

variable {cmp : ℕ → Ordering} {v : ℝ} {w : ℕ}

private theorem advances (hc : ExactCmp cmp v) (hw : w < stop) :
    advance cmp w = true ↔
      (cut w : ℝ) * unit < |v| ∨ (cut w : ℝ) * unit = |v| ∧ w % 2 = 1 := by
  obtain ⟨gt, eq⟩ := hc w hw
  rw [← gt, ← eq]
  cases c : cmp (cut w) <;> simp [advance, c]

theorem bracket_cell (hc : ExactCmp cmp v) (hw : w < stop) (ok : bracket cmp w w) :
    |v| ∈ Rounding.cell (lower w * unit) (cut w * unit) (w % 2 = 0) (w % 2 = 0) := by
  constructor
  · by_cases hz : w = 0
    · subst w
      simp only [lower, ↓reduceIte, Nat.cast_zero, zero_mul, Nat.zero_mod, and_true]
      exact (abs_nonneg v).lt_or_eq
    rw [lower, ite_eq_right hz]
    have h := (advances hc (show w - 1 < stop by omega)).mp (ok.1.resolve_left hz)
    exact h.imp_right fun ⟨eq, odd⟩ ↦ ⟨eq, by omega⟩
  · have h : ¬advance cmp w = true := by rw [ok.2.resolve_left hw.ne]; decide
    rw [advances hc hw] at h
    rcases lt_trichotomy |v| ((cut w : ℝ) * unit) with lt | eq | gt
    · exact Or.inl lt
    · have : w % 2 ≠ 1 := fun odd ↦ h (Or.inr ⟨eq.symm, odd⟩)
      exact Or.inr ⟨eq, by omega⟩
    · exact (h (Or.inl gt)).elim

/-- The last finite word is odd, so its upper cut belongs to overflow. -/
theorem sentinel_iff (hc : ExactCmp cmp v) :
    (run cmp).1 = stop ↔ (cut (stop - 1) : ℝ) * unit ≤ |v| := by
  obtain ⟨hw, ok, _⟩ := run_spec cmp
  have odd : (stop - 1) % 2 = 1 := by decide
  constructor
  · intro he
    rw [he] at ok
    have h := ok.1.resolve_left (by decide)
    rw [advances hc (by decide), odd, eq_self, and_true] at h
    exact le_of_lt_or_eq h
  · intro h
    by_contra ne
    have lt := lt_of_le_of_ne hw ne
    have hu := (bracket_cell hc lt ok).2
    rcases (show (run cmp).1 ≤ stop - 1 by omega).lt_or_eq with below | last
    · have hcut : cut (run cmp).1 < cut (stop - 1) := by
        rw [midpoint, midpoint]
        exact Nat.add_lt_add (grid_strict below) (grid_strict (Nat.succ_lt_succ below))
      have hs := mul_lt_mul_of_pos_right (Nat.cast_lt (α := ℝ) |>.mpr hcut) unit_pos
      exact (hs.trans_le h).not_ge (hu.elim le_of_lt fun e ↦ e.1.le)
    · rw [last, odd] at hu
      exact hu.elim h.not_gt fun e ↦ (by cases e.2)

/-- None denotes OutOfRange. A negative target retains its sign on underflow. -/
def result (cmp : ℕ → Ordering) (negative : Bool) : Option ℕ :=
  let w := (run cmp).1
  if w = stop then none else some (if negative then w + 2 ^ 63 else w)

theorem overflow_iff (hc : ExactCmp cmp v) (negative : Bool) :
    result cmp negative = none ↔ (cut (stop - 1) : ℝ) * unit ≤ |v| := by
  rw [← sentinel_iff hc]
  unfold result
  generalize (run cmp).1 = k
  dsimp only
  split <;> simp_all only [Option.some_ne_none, iff_self, eq_self]

theorem result_rounds (hc : ExactCmp cmp v) {negative : Bool}
    (sign : negative = true ↔ v < 0) (r : result cmp negative = some w) :
    rounds v w := by
  obtain ⟨hw, ok, _⟩ := run_spec cmp
  unfold result at r
  dsimp only at r
  split at r
  · contradiction
  rename_i ne
  have lt := lt_of_le_of_ne hw ne
  have near := cell_nearest unit_pos (bracket_cell hc lt ok)
  have bound : (run cmp).1 < 2 ^ 63 := lt.trans (by decide)
  have hmag : mag w = (run cmp).1 ∧ w < 2 ^ 64 ∧ (w < 2 ^ 63 ↔ 0 ≤ v) := by
    have eq := Option.some.inj r
    unfold mag
    split at eq
    · rename_i neg
      have hv := (sign.mp neg).not_ge
      simp only [hv, iff_false]
      omega
    · rename_i pos
      have hv := le_of_not_gt (mt sign.mpr pos)
      simp only [hv, iff_true]
      omega
  exact ⟨⟨hmag.2.1, hmag.1 ▸ lt⟩, hmag.2.2, hmag.1 ▸ near⟩

end UnivariateML.Generic.Binary64.Search
