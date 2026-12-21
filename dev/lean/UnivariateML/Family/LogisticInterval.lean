module

public import UnivariateML.Family.LogisticRoot
public import UnivariateML.Generic.RationalExp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational enclosures for logistic scores

## Deviations
The bounds allow interval-valued observations, location and positive precision.
They certify the supplied exponential witnesses with a scaled Taylor bound.
Insufficient precision can leave a score sign unresolved.
-/

@[expose] public section

namespace UnivariateML.Logistic.Bounds

open Generic.RationalExp Real Set

variable {n m d : ℕ}

def diff (a b : Box) : Box := ⟨a.lo - b.hi, a.hi - b.lo⟩

private theorem diff_has {a b : Box} {x y : ℝ} (hx : a.Has x) (hy : b.Has y) :
    (diff a b).Has (x - y) := by
  unfold Box.Has diff
  push_cast
  exact ⟨sub_le_sub hx.1 hy.2, sub_le_sub hx.2 hy.1⟩

def product (a b : Box) : Box :=
  ⟨min (min (a.lo * b.lo) (a.hi * b.lo)) (min (a.lo * b.hi) (a.hi * b.hi)),
   max (max (a.lo * b.lo) (a.hi * b.lo)) (max (a.lo * b.hi) (a.hi * b.hi))⟩

private theorem product_has {a b : Box} {x y : ℝ} (hx : a.Has x) (hy : b.Has y) :
    (product a b).Has (x * y) := by
  have step (t : ℝ) :
      x * t ∈ Icc (min (a.lo * t) (a.hi * t)) (max (a.lo * t) (a.hi * t)) := by
    rcases le_total 0 t with h | h
    · exact ⟨min_le_of_left_le (mul_le_mul_of_nonneg_right hx.1 h),
        le_max_of_le_right (mul_le_mul_of_nonneg_right hx.2 h)⟩
    · exact ⟨min_le_of_right_le (mul_le_mul_of_nonpos_right hx.2 h),
        le_max_of_le_left (mul_le_mul_of_nonpos_right hx.1 h)⟩
  unfold Box.Has product
  push_cast
  rcases le_total 0 x with h | h
  · exact ⟨min_le_of_left_le ((step b.lo).1.trans (mul_le_mul_of_nonneg_left hy.1 h)),
      le_max_of_le_right ((mul_le_mul_of_nonneg_left hy.2 h).trans (step b.hi).2)⟩
  · exact ⟨min_le_of_right_le ((step b.hi).1.trans (mul_le_mul_of_nonpos_left hy.2 h)),
      le_max_of_le_left ((mul_le_mul_of_nonpos_left hy.1 h).trans (step b.lo).2)⟩

def inverse (k : Box) : Box := ⟨k.hi⁻¹, k.lo⁻¹⟩

private theorem inverse_has {k : Box} {u : ℝ} (hp : 0 < k.lo) (hk : k.Has u) :
    (inverse k).Has u⁻¹ := by
  have h : 0 < (k.lo : ℝ) := Rat.cast_pos.mpr hp
  unfold Box.Has inverse
  push_cast
  exact ⟨inv_anti₀ (h.trans_le hk.1) hk.2, inv_anti₀ h hk.1⟩

def response (w : Box) : Box :=
  ⟨1 - 2 / (1 + w.lo), 1 - 2 / (1 + w.hi)⟩

private theorem response_has {w : Box} {t : ℝ} (hp : 0 < w.lo) (h : w.Has (exp t)) :
    (response w).Has (psi t) := by
  unfold Box.Has response psi
  push_cast
  have hl : 0 < (w.lo : ℝ) := Rat.cast_pos.mpr hp
  constructor
  · exact sub_le_sub_left (div_le_div_of_nonneg_left (by norm_num)
      (by positivity) (add_le_add_right h.1 _)) _
  · exact sub_le_sub_left (div_le_div_of_nonneg_left (by norm_num)
      (by positivity) (add_le_add_right h.2 _)) _

def total (y : Fin n → Box) : Box := ⟨∑ i, (y i).lo, ∑ i, (y i).hi⟩

private theorem total_has {z : Fin n → Box} {y : Fin n → ℝ} (h : ∀ i, (z i).Has (y i)) :
    (total z).Has (∑ i, y i) := by
  simp only [Box.Has, total, Rat.cast_sum]
  exact ⟨Finset.sum_le_sum fun i _ ↦ (h i).1, Finset.sum_le_sum fun i _ ↦ (h i).2⟩

/-- Each exponential box must cover the entire interval of standardized residuals. -/
def Valid (m d : ℕ) (x : Fin n → Box) (c k : Box) (e : Fin n → Box) : Prop :=
  0 < k.lo ∧ ∀ i, 0 < (e i).lo ∧ PowerCheck m d 1 (product k (diff (x i) c)) (e i)

instance (m d : ℕ) (x : Fin n → Box) (c k : Box) (e : Fin n → Box) :
    Decidable (Valid m d x c k e) := by
  unfold Valid
  infer_instance

def location (e : Fin n → Box) : Box :=
  total fun i ↦ response (e i)

def scale (x : Fin n → Box) (c k : Box) (e : Fin n → Box) : Box :=
  total fun i ↦ diff (product (diff (x i) c) (response (e i))) (inverse k)

/-- Both score ranges hold simultaneously at every admissible point. -/
theorem correct {x e : Fin n → Box} {c k : Box} {y : Fin n → ℝ} {t s : ℝ}
    (h : Valid m d x c k e) (hx : ∀ i, (x i).Has (y i)) (hc : c.Has t) (hk : k.Has s) :
    (location e).Has (loc y t s) ∧ (scale x c k e).Has (spread y t s) := by
  have hw (i : Fin n) : (response (e i)).Has (psi (s * (y i - t))) := by
    apply response_has (h.2 i).1
    have he := power_correct (by norm_num : (0 : ℚ) < 1)
      (product_has hk (diff_has (hx i) hc)) (h.2 i).2
    simpa only [Rat.cast_one, one_mul] using he
  exact ⟨total_has hw, total_has fun i ↦
    diff_has (product_has (diff_has (hx i) hc) (hw i)) (inverse_has h.1 hk)⟩

end UnivariateML.Logistic.Bounds
