module

public import UnivariateML.Generic.Binary64Search
public import UnivariateML.Family.FatigueCuts
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 search for joint Birnbaum–Saunders coefficients

## Deviations
The input is a vector of exact rational excesses over a fixed threshold.
The caller supplies support and nonconstancy. This does not verify decoding
or any external implementation.
-/

@[expose] public section

namespace UnivariateML.Fatigue.Search

open Generic.Binary64 Generic.Binary64.Search

variable {n : ℕ}

def scaleCut (x : Fin n → ℚ) (r : ℚ) : ℚ :=
  let mean := (∑ i, x i) / n
  let shift := fun c : ℚ ↦ ((∑ i, (x i + c)⁻¹) / n)⁻¹
  let h := shift 0
  (r - h) ^ 2 + h * (mean - h) - (r - h) * shift r

def cmp (f : ℚ → ℚ) (k : ℕ) : Ordering :=
  let v := f (k * (2 ^ 1075 : ℚ)⁻¹)
  if 0 < v then .gt else if v = 0 then .eq else .lt

def Correct (o : Option ℕ) (v : ℝ) : Prop :=
  (∀ w, o = some w → rounds v w) ∧
    (o = none ↔ (cut (stop - 1) : ℝ) * unit ≤ v)

private theorem signs (z : ℚ) :
    ((if 0 < z then Ordering.gt else if z = 0 then .eq else .lt) = .gt ↔ 0 < z) ∧
    ((if 0 < z then Ordering.gt else if z = 0 then .eq else .lt) = .eq ↔ z = 0) := by
  split_ifs <;> grind

theorem search_correct (f : ℚ → ℚ) {v : ℝ} (hv : 0 < v)
    (hs : ∀ t : ℚ, 0 < (t : ℝ) → ∃ k > (0 : ℝ), (f t : ℝ) = k * (v - t)) :
    Correct (result (cmp f) false) v := by
  have hc : ExactCmp (cmp f) v := by
    intro w _
    let t := (cut w : ℚ) * (2 ^ 1075 : ℚ)⁻¹
    have ht : (t : ℝ) = (cut w : ℝ) * unit := by simp [t, unit]
    have hp : (0 : ℝ) < t := by rw [ht]; exact mul_pos (by unfold cut; positivity) unit_pos
    obtain ⟨k, hk, eq⟩ := hs t hp
    have h₁ : 0 < f t ↔ (t : ℝ) < v := by
      rw [← Rat.cast_pos (K := ℝ), eq, mul_pos_iff_of_pos_left hk, sub_pos]
    have h₂ : f t = 0 ↔ (t : ℝ) = v := by
      rw [← Rat.cast_eq_zero (α := ℝ), eq, mul_eq_zero, or_iff_right hk.ne',
        sub_eq_zero, eq_comm]
    rw [abs_of_pos hv, ← ht, ← h₁, ← h₂]
    exact signs (f t)
  refine ⟨fun _ r ↦ result_rounds hc (by simp [hv.not_gt]) r, ?_⟩
  exact (overflow_iff hc false).trans (by rw [abs_of_pos hv])

theorem scaleCut_cast (x : Fin n → ℚ) (r : ℚ) :
    (scaleCut x r : ℝ) = F (fun i ↦ (x i : ℝ)) r := by
  unfold scaleCut F A H xi reciprocalMean avg
  push_cast
  rfl

/-- Return shape and scale, in public order. Each overflow has its own sentinel. -/
def fit (x : Fin n → ℚ) : Option ℕ × Option ℕ :=
  (result (cmp (shapeCut x)) false, result (cmp (scaleCut x)) false)

/-- Both searches round the same unique maximizer. Internally the likelihood
domain stores scale first, so the coordinates are exchanged in the conclusion. -/
theorem fit_correct (hn : 0 < n) {x : Fin n → ℚ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) :
    let t := fun i ↦ (x i : ℝ)
    let L := fun q : ℝ × ℝ ↦ logLik t q.2 q.1
    ∃ p ∈ domain, IsMaxOn L domain p ∧
      (∀ q ∈ domain, IsMaxOn L domain q → q = p) ∧
      Correct (fit x).1 p.2 ∧ Correct (fit x).2 p.1 := by
  intro t L
  have ht : ∀ i, 0 < t i := fun i ↦ Rat.cast_pos.mpr (hx i)
  obtain ⟨i, j, hij⟩ := hne
  have hd : ∃ i j, t i ≠ t j := ⟨i, j, by dsimp [t]; exact_mod_cast hij⟩
  obtain ⟨⟨b, a⟩, hp, hm, _, hu⟩ := jointMLE hn ht hd
  refine ⟨(b, a), hp, hm, hu, search_correct (shapeCut x) hp.2 ?_,
    search_correct (scaleCut x) hp.1 ?_⟩
  · intro c hc
    rw [shapeCut_cast]
    exact joint_shape_cut hn ht hd hp hm hc.le
  · intro r hr
    rw [scaleCut_cast]
    exact (joint_score_sign hn ht hd hp hm).2 _ hr

end UnivariateML.Fatigue.Search
