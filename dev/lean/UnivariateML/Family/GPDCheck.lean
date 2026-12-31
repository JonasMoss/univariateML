module

public import UnivariateML.Family.ExtremeValueCheck
public import UnivariateML.Family.LocScaleGPD
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-shape generalized Pareto certificates

Check both rounding cuts against the strictly decreasing log-scale score.
A cut outside the open support is strictly below the optimum. When the
threshold is free, check the minimum and its word separately.

## Deviations

The inputs are exact rationals. The uniform shape uses ExtremeValueCheck.
Parsing, resource limits and post-rounding feasibility are external.
-/

@[expose] public section
namespace UnivariateML.GPDCheck
open GPD LocScaleGPD Generic.Binary64 ExtremeValueCheck
open Weibull.Check (lowerCut upperCut)
variable {n : ℕ} {y x : Fin n → ℚ} {a k : ℚ} {v : ℕ}

def exponentQ (y : Fin n → ℚ) (k : ℚ) : ℚ :=
  ∑ i, if y i = 0 then -1 else 1/k

def inside (y : Fin n → ℚ) (k c : ℚ) := 0 < c ∧ ∀ i, 0 < c + k * y i
instance (y : Fin n → ℚ) (k c : ℚ) : Decidable (inside y k c) := by
  unfold inside
  infer_instance

def test (y : Fin n → ℚ) (k c : ℚ) : ℚ :=
  if inside y k c then (∑ i, (1+k) * y i / (c + k * y i)) - n else 1

private theorem exponent_cast (y : Fin n → ℚ) (k : ℚ) :
    (exponentQ y k : ℝ) = collapseExponent (data y) k := by
  simp only [exponentQ,collapseExponent,data,Rat.cast_sum,Rat.cast_eq_zero]
  apply Finset.sum_congr rfl
  intro i _
  split <;> simp

private theorem signs (hy : ∀ i, 0 ≤ data y i) (hk : (-1 : ℝ) < k)
    {s : ℝ} (hs : s ∈ scaleDomain (data y) k) (hz : scaleScore (data y) k s = 0)
    (ha : StrictAntiOn (scaleScore (data y) k) (scaleDomain (data y) k)) (c : ℚ) :
    (0 < test y k c ↔ (c : ℝ) < s) ∧ (test y k c = 0 ↔ (c : ℝ) = s) ∧
      (test y k c < 0 ↔ s < (c : ℝ)) := by
  have dom : inside y k c ↔ (c : ℝ) ∈ scaleDomain (data y) k := by
    simp only [scaleDomain,Set.mem_ofPred_eq,hy,true_and,ite_eq_right hk.ne']
    simp [inside,data,← Rat.cast_add,← Rat.cast_mul]
  unfold test
  split
  next hc =>
    have hm := dom.mp hc
    have cast : (((∑ i, (1+k) * y i / (c + k * y i)) - n : ℚ) : ℝ) =
        scaleScore (data y) k c := by simp [scaleScore,data]
    rw [← Rat.cast_pos (K := ℝ), ← Rat.cast_eq_zero (α := ℝ), ← Rat.cast_lt (K := ℝ), Rat.cast_zero,
      cast, ← hz]
    exact ⟨ha.lt_iff_gt hs hm,ha.injOn.eq_iff hm hs,ha.lt_iff_gt hm hs⟩
  next hc =>
    have lt : (c : ℝ) < s := by
      by_contra! h
      apply hc
      apply dom.mpr
      refine ⟨hs.1.trans_le h,fun i ↦ ⟨hy i,?_⟩⟩
      rw [ite_eq_right hk.ne']
      have hp := (hs.2 i).2
      rw [ite_eq_right hk.ne'] at hp
      exact hp.trans_le (by gcongr)
    simp [lt,lt.ne,lt.not_gt]

def Cuts (y : Fin n → ℚ) (k : ℚ) (v : ℕ) :=
  finite v ∧
  (0 < test y k (lowerCut v) ∨ test y k (lowerCut v) = 0 ∧ mag v % 2 = 0) ∧
  (test y k (upperCut v) < 0 ∨ test y k (upperCut v) = 0 ∧ ownsRight v)

instance (y : Fin n → ℚ) (k : ℚ) (v : ℕ) : Decidable (Cuts y k v) := by
  unfold Cuts finite ownsRight
  infer_instance

private theorem root (hy : ∀ i, 0 ≤ data y i) (hp : ∃ i, 0 < data y i)
    (hk : (-1 : ℝ) < k) (he : (k : ℝ) ≤ 0 ∨ 0 < collapseExponent (data y) k)
    (ok : Cuts y k v) :
    ∃ s ∈ scaleDomain (data y) k, rounds s v ∧
      ∀ t ∈ scaleDomain (data y) k, t ≠ s → logLik (data y) t k < logLik (data y) s k := by
  have hn : 0 < n := by obtain ⟨j,_⟩ := hp; exact Nat.zero_lt_of_lt j.isLt
  obtain ⟨s,hs,hz,ha,best⟩ := held_scale_root hn _ hy hp hk he
  obtain ⟨hv,lo,hi⟩ := ok
  have h := signs hy hk hs hz ha
  rw [(h _).1,(h _).2.1] at lo
  rw [(h _).2.2,(h _).2.1] at hi
  refine ⟨s,hs,signed_cell hv ?_,best⟩
  have hl : (lowerCut v : ℝ) = left v * unit := by simp [lowerCut,unit]
  have hu : (upperCut v : ℝ) = right v * unit := by simp [upperCut,unit]
  rw [← hl,← hu]
  exact ⟨lo,hi.imp_right (And.imp_left Eq.symm)⟩

def excess (x : Fin n → ℚ) (a : ℚ) (i : Fin n) := x i - a

private theorem cast_excess (x : Fin n → ℚ) (a : ℚ) :
    data (excess x a) = fun i ↦ data x i - a := by ext; simp [data,excess]

def Accept (x : Fin n → ℚ) (a k : ℚ) (u : Option ℕ) (v : ℕ) :=
  let y := excess x a
  (-1 < k) ∧ (∀ i, 0 ≤ y i) ∧ (∃ i, 0 < y i) ∧ (k ≤ 0 ∨ 0 < exponentQ y k) ∧
    Cuts y k v ∧ (∀ w ∈ u, (∃ i, x i = a) ∧ Word a w)

instance (x : Fin n → ℚ) (a k : ℚ) (u : Option ℕ) (v : ℕ) :
    Decidable (Accept x a k u v) := by
  unfold Accept
  dsimp
  infer_instance

def feasible (x : Fin n → ℚ) (a k : ℚ) (u : Option ℕ) (p : ℝ × ℝ) :=
  (u = none → p.1 = a) ∧ p.2 ∈ scaleDomain (fun i ↦ data x i - p.1) k

noncomputable def objective (x : Fin n → ℚ) (k : ℚ) (p : ℝ × ℝ) :=
  logLik (fun i ↦ data x i - p.1) p.2 k

theorem Accept.correct {u : Option ℕ} (ok : Accept x a k u v) :
    ∃ p, feasible x a k u p ∧ (∀ w ∈ u, rounds p.1 w) ∧ rounds p.2 v ∧
      ∀ q, feasible x a k u q → q ≠ p → objective x k q < objective x k p := by
  obtain ⟨hk,hy,hp,he,cuts,choice⟩ := ok
  have hξ : (-1 : ℝ) < k := by exact_mod_cast hk
  have low : ∀ i, 0 ≤ data (excess x a) i := by simpa [data] using hy
  have pos : ∃ i, 0 < data (excess x a) i := by simpa [data] using hp
  have face : (k : ℝ) ≤ 0 ∨ 0 < collapseExponent (data (excess x a)) k := by
    rw [← exponent_cast]
    simpa using he
  obtain ⟨s,hs,hv,best⟩ := root low pos hξ face cuts
  rw [cast_excess] at hs best low
  refine ⟨((a : ℝ),s),⟨fun _ ↦ rfl,hs⟩,?_,hv,?_⟩
  · intro w hw
    have word := (choice w hw).2
    exact Logistic.Check.fits_correct word.1 word.2 ⟨le_rfl,le_rfl⟩
  rintro ⟨m,t⟩ ⟨held,ht⟩ ne
  change t ∈ scaleDomain (fun i ↦ data x i - m) k at ht
  by_cases eq : m = (a : ℝ)
  · subst m
    exact best t ht (fun h ↦ ne (by rw [h]))
  cases u with
  | none => exact False.elim (eq (held rfl))
  | some w =>
    obtain ⟨j,hj⟩ := (choice w rfl).1
    have le : m ≤ a := by simpa [data,hj] using sub_nonneg.mp (ht.2 j).1
    obtain ⟨dom,lt⟩ := nonuniform_location_strict (Nat.zero_lt_of_lt j.isLt) (data x)
      hξ.ne' ⟨hξ.le,ht⟩ (fun i ↦ sub_nonneg.mp (low i)) (lt_of_le_of_ne le eq)
    rcases eq_or_ne t s with rfl | h
    · exact lt
    exact lt.trans (best t dom.2 h)

open Set Filter Topology

/-- A diverging sequence at the specified threshold also witnesses
unboundedness when that threshold is free. -/
def Unbounded (x : Fin n → ℚ) (a k : ℚ) :=
  let y := excess x a
  0 < n ∧ (∀ i, 0 ≤ y i) ∧
    ((∀ i, y i = 0) ∨ k < -1 ∨ (0 < k ∧ exponentQ y k < 0))

instance (x : Fin n → ℚ) (a k : ℚ) : Decidable (Unbounded x a k) := by
  unfold Unbounded
  dsimp
  infer_instance

theorem Unbounded.correct (ok : Unbounded x a k) (B : ℝ) :
    ∃ s ∈ scaleDomain (fun i ↦ data x i - a) k,
      B < logLik (fun i ↦ data x i - a) s k := by
  obtain ⟨hn,low,branch⟩ := ok
  rw [← cast_excess]
  let y := data (excess x a)
  have hy : ∀ i, 0 ≤ y i := by simpa [y,data] using low
  by_cases zero : ∀ i, y i = 0
  · rw [show data (excess x a) = fun _ ↦ (0 : ℝ) from funext zero]
    obtain ⟨feas,path⟩ := constant_fixed_shape_collapse hn k
    obtain ⟨s,hs,hb⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
      (path.eventually_gt_atTop B)).exists
    exact ⟨s,feas s hs,hb⟩
  have hp : ∃ i, 0 < y i := by
    obtain ⟨i,hi⟩ := not_forall.mp zero
    exact ⟨i,lt_of_le_of_ne (hy i) (Ne.symm hi)⟩
  rcases branch with he | hk | ⟨hk,he⟩
  · exact False.elim (zero (by simpa [y,data] using he))
  · exact shapeBelow_nonnegative_unbounded hn hy hp (by exact_mod_cast hk) B
  have hξ : (0 : ℝ) < k := Rat.cast_pos.mpr hk
  have hA : collapseExponent y k < 0 := by
    rw [show y = data (excess x a) from rfl, ← exponent_cast]
    exact_mod_cast he
  have path := held_positive_shape_negative_exponent y hy hξ hA
  obtain ⟨s,hs,hb⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
    (path.eventually_gt_atTop B)).exists
  have hne : (k : ℝ) ≠ -1 := by linarith
  refine ⟨s,⟨hs,fun i ↦ ⟨hy i,?_⟩⟩,hb⟩
  rw [ite_eq_right hne]
  exact add_pos_of_pos_of_nonneg hs (mul_nonneg hξ.le (hy i))

def Critical (x : Fin n → ℚ) (a k : ℚ) (free : Bool) :=
  let y := excess x a
  0 < k ∧ (∀ i, 0 ≤ y i) ∧ (∃ i, 0 < y i) ∧ exponentQ y k = 0 ∧
    (free = true → ∃ i, x i = a)

instance (x : Fin n → ℚ) (a k : ℚ) (free : Bool) : Decidable (Critical x a k free) := by
  unfold Critical
  dsimp
  infer_instance

def heights (x : Fin n → ℚ) (a k : ℚ) (free : Bool) : Set ℝ :=
  {r | ∃ m s : ℝ, (free = false → m = a) ∧ s ∈ scaleDomain (fun i ↦ data x i - m) k ∧
    r = logLik (fun i ↦ data x i - m) s k}

theorem Critical.correct {free : Bool} (ok : Critical x a k free) :
    ∃ H, IsLUB (heights x a k free) H ∧ ∀ r ∈ heights x a k free, r < H := by
  obtain ⟨hk,low,hp,he,choice⟩ := ok
  have hξ : (0 : ℝ) < k := Rat.cast_pos.mpr hk
  have hy : ∀ i, 0 ≤ data (excess x a) i := by simpa [data] using low
  have pos : ∃ i, 0 < data (excess x a) i := by simpa [data] using hp
  have hA : collapseExponent (data (excess x a)) k = 0 := by
    rw [← exponent_cast]; exact_mod_cast he
  obtain ⟨lub,strict⟩ := held_positive_shape_critical_face _ hy pos hξ hA
  rw [cast_excess] at lub strict hy
  have hn : 0 < n := by obtain ⟨i,_⟩ := hp; exact Nat.zero_lt_of_lt i.isLt
  have hnξ : -1 < (k : ℝ) := by linarith
  have bound : ∀ r ∈ heights x a k free, r <
      ∑ i, if data x i - a = 0 then (0 : ℝ) else
        -(1+1/(k : ℝ))*Real.log (k*(data x i - a)) := by
    rintro r ⟨m,s,held,hs,rfl⟩
    by_cases eq : m = (a : ℝ)
    · subst m; exact strict s hs.1
    have hf : free = true := Bool.eq_true_of_not_eq_false (fun h ↦ eq (held h))
    obtain ⟨i,hi⟩ := choice hf
    have le : m ≤ a := by simpa [data,hi] using sub_nonneg.mp (hs.2 i).1
    exact (nonuniform_location_strict hn (data x) hnξ.ne' ⟨hnξ.le,hs⟩
      (fun i ↦ sub_nonneg.mp (hy i)) (lt_of_le_of_ne le eq)).2.trans (strict s hs.1)
  refine ⟨_,⟨fun _ hr ↦ (bound _ hr).le,?_⟩,bound⟩
  intro b hb
  apply lub.2
  rintro _ ⟨s,hs,rfl⟩
  refine hb ⟨a,s,fun _ ↦ rfl,⟨hs,fun i ↦ ⟨hy i,?_⟩⟩,rfl⟩
  rw [ite_eq_right hnξ.ne']
  exact add_pos_of_pos_of_nonneg hs (mul_nonneg hξ.le (hy i))

end UnivariateML.GPDCheck
