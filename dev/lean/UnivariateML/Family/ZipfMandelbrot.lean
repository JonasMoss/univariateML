module

public import Mathlib.Analysis.SpecialFunctions.Pow.Real
public import Mathlib.Algebra.Order.BigOperators.GroupWithZero.Finset
import Mathlib.Algebra.BigOperators.Field
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# Finite Zipf–Mandelbrot likelihood

The data are positive ranks. The power and shift can be held or fitted.
The finite endpoint can always be profiled out, including at power zero.

## Deviations

The mathematical endpoint ranges over all positive natural numbers. The strict
comparison also holds on any smaller set containing the sample maximum.
The shape comparison is required separately when a shape is free.
-/

@[expose] public section

namespace UnivariateML.ZipfMandelbrot

noncomputable section

def weight (s v : ℝ) (k : ℕ) : ℝ :=
  Real.exp (-s * Real.log ((k : ℝ) + v))

theorem weight_eq_rpow (s : ℝ) {v : ℝ} (hv : -1 < v) {k : ℕ} (hk : 0 < k) :
    weight s v k = ((k : ℝ) + v) ^ (-s) := by
  have hk' : (1 : ℝ) ≤ (k : ℝ) := by exact_mod_cast hk
  rw [Real.rpow_def_of_pos (by linarith : 0 < (k : ℝ) + v), weight, mul_comm]

def partition (s v : ℝ) (m : ℕ) : ℝ :=
  ∑ k ∈ Finset.range m, weight s v (k + 1)

theorem partition_strictMono (s v : ℝ) : StrictMono (partition s v) := by
  apply strictMono_nat_of_lt_succ
  intro m
  unfold partition
  rw [Finset.sum_range_succ]
  exact lt_add_of_pos_right _ (Real.exp_pos _)

theorem partition_pos (s v : ℝ) {m : ℕ} (hm : 0 < m) :
    0 < partition s v m := by
  simpa [partition] using partition_strictMono s v hm

def mass (s v : ℝ) (m k : ℕ) : ℝ :=
  if 0 < k ∧ k ≤ m then weight s v k / partition s v m else 0

theorem normalized (s v : ℝ) {m : ℕ} (hm : 0 < m) :
    ∑ i ∈ Finset.range m, mass s v m (i + 1) = 1 := by
  calc
    _ = partition s v m / partition s v m := by
      conv_rhs => lhs; unfold partition
      rw [Finset.sum_div]
      refine Finset.sum_congr rfl (fun i hi => ?_)
      rw [mass, ite_eq_left ⟨Nat.succ_pos _, Finset.mem_range.mp hi⟩]
    _ = 1 := div_self (partition_pos s v hm).ne'

def likelihood (s v : ℝ) {n : ℕ} (x : Fin n → ℕ) (m : ℕ) : ℝ :=
  ∏ i, mass s v m (x i)

def peak {n : ℕ} (x : Fin n → ℕ) : ℕ :=
  Finset.univ.sup x

theorem peak_le {n m : ℕ} {x : Fin n → ℕ} :
    peak x ≤ m ↔ ∀ i, x i ≤ m := by
  simp [peak, Finset.sup_le_iff]

theorem le_peak {n : ℕ} (x : Fin n → ℕ) (i : Fin n) : x i ≤ peak x :=
  peak_le.mp le_rfl i

/-- The sample maximum strictly beats every other endpoint, even when
the power is zero or negative. -/
theorem strict_max {n : ℕ} (hn : 0 < n) (s v : ℝ)
    (x : Fin n → ℕ) (hx : ∀ i, 0 < x i) {m : ℕ} (hm : m ≠ peak x) :
    likelihood s v x m < likelihood s v x (peak x) := by
  let _ : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have hp : 0 < peak x := (hx ⟨0, hn⟩).trans_le (le_peak x _)
  have pos : ∀ i : Fin n, 0 < mass s v (peak x) (x i) := by
    intro i
    rw [mass, ite_eq_left ⟨hx i, le_peak x i⟩]
    exact div_pos (Real.exp_pos _) (partition_pos s v hp)
  unfold likelihood
  rcases lt_or_gt_of_ne hm with h | h
  · have bad : ¬ ∀ i, x i ≤ m := fun h' => h.not_ge (peak_le.mpr h')
    obtain ⟨i, hi⟩ := not_forall.mp bad
    have hz : mass s v m (x i) = 0 := ite_eq_right (fun hk => hi hk.2)
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz]
    exact Finset.prod_pos (fun i _ => pos i)
  · refine Finset.prod_lt_prod_of_nonempty₀ ?_ ?_ Finset.univ_nonempty
    · intro i _
      rw [mass, ite_eq_left ⟨hx i, (le_peak x i).trans h.le⟩]
      exact div_pos (Real.exp_pos _) (partition_pos s v (hp.trans h))
    · intro i _
      rw [mass, ite_eq_left ⟨hx i, (le_peak x i).trans h.le⟩, mass,
        ite_eq_left ⟨hx i, le_peak x i⟩]
      exact div_lt_div_of_pos_left (Real.exp_pos _) (partition_pos s v hp)
        (partition_strictMono s v h)

theorem existsUnique_mle {n : ℕ} (hn : 0 < n) (s v : ℝ)
    (x : Fin n → ℕ) (hx : ∀ i, 0 < x i) :
    ∃! m : ℕ, 0 < m ∧ ∀ k : ℕ, 0 < k → likelihood s v x k ≤ likelihood s v x m := by
  have hp : 0 < peak x := (hx ⟨0, hn⟩).trans_le (le_peak x _)
  refine ⟨peak x, ⟨hp, ?_⟩, ?_⟩
  · intro k _
    by_cases he : k = peak x
    · exact le_of_eq (congrArg (likelihood s v x) he)
    · exact (strict_max hn s v x hx he).le
  · intro k hk
    exact Classical.byContradiction fun he => (strict_max hn s v x hx he).not_ge (hk.2 _ hp)

/-- The trial shapes may be restricted to any fixed domain. Use a singleton
for two holds, a slice for one hold or the whole admissible domain otherwise. -/
def GlobalFit (D : Set (ℝ × ℝ)) {n : ℕ} (x : Fin n → ℕ)
    (m : ℕ) (θ : ℝ × ℝ) : Prop :=
  0 < m ∧ θ ∈ D ∧ ∀ k : ℕ, 0 < k → ∀ η ∈ D,
    likelihood η.1 η.2 x k ≤ likelihood θ.1 θ.2 x m

def FixedEndpointFit (D : Set (ℝ × ℝ)) {n : ℕ} (x : Fin n → ℕ)
    (m : ℕ) (θ : ℝ × ℝ) : Prop :=
  θ ∈ D ∧ ∀ η ∈ D, likelihood η.1 η.2 x m ≤ likelihood θ.1 θ.2 x m

/-- Even if one or both shapes are free, the entire argmax is obtained by
fixing the endpoint at the sample maximum. Either set may be empty. -/
theorem profile_iff {n : ℕ} (hn : 0 < n) (D : Set (ℝ × ℝ))
    (x : Fin n → ℕ) (hx : ∀ i, 0 < x i) (m : ℕ) (θ : ℝ × ℝ) :
    GlobalFit D x m θ ↔ m = peak x ∧ FixedEndpointFit D x (peak x) θ := by
  have hp : 0 < peak x := (hx ⟨0, hn⟩).trans_le (le_peak x _)
  constructor
  · rintro ⟨_, hθ, h⟩
    have he : m = peak x := by
      by_contra hne
      exact (strict_max hn θ.1 θ.2 x hx hne).not_ge (h _ hp θ hθ)
    subst m
    exact ⟨rfl, hθ, h _ hp⟩
  · rintro ⟨rfl, hθ, h⟩
    refine ⟨hp, hθ, ?_⟩
    intro k _ η hη
    by_cases he : k = peak x
    · rw [he]
      exact h η hη
    · exact (strict_max hn η.1 η.2 x hx he).le.trans (h η hη)

end

end UnivariateML.ZipfMandelbrot
