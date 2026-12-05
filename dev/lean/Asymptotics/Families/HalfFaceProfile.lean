module
public import Asymptotics.Basic.Model
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.Convex.Function

set_option linter.style.header false
@[expose] public section
open Real Set
namespace Asymptotics.HalfFaceProfile

/-- The power crossing penalty in reciprocal leakage coordinates, with
the surplus q = d-a held fixed. -/
noncomputable def penalty {k : ℕ} (v q : ℝ) (u : Fin k→ℝ) (t : ℝ) :=
  ∑ i, (max (1+(q-u i)*t) 0)^v

theorem positivePart_convex (r : ℝ) :
    ConvexOn ℝ (Ioi 0) (fun t : ℝ ↦ max (1+r*t) 0) := by
  refine ⟨convex_Ioi _,?_⟩
  intro x hx y hy a b ha hb hab
  simp only [smul_eq_mul]
  apply max_le
  · have h₁ := mul_le_mul_of_nonneg_left (le_max_left (1+r*x) 0) ha
    have h₂ := mul_le_mul_of_nonneg_left (le_max_left (1+r*y) 0) hb
    calc
      1+r*(a*x+b*y)=a*(1+r*x)+b*(1+r*y) := by nlinarith
      _ ≤ _ := add_le_add h₁ h₂
  · positivity

theorem mark_convex {v : ℝ} (hv : 1≤v) (r : ℝ) :
    ConvexOn ℝ (Ioi 0) (fun t : ℝ ↦ (max (1+r*t) 0)^v) := by
  let f (t : ℝ) := max (1+r*t) 0
  have hsub : f '' Ioi 0 ⊆ Ici (0:ℝ) := by
    rintro _ ⟨t,ht,rfl⟩
    exact le_max_right _ _
  have hC := (convexOn_rpow hv)
  refine ⟨convex_Ioi _,?_⟩
  intro x hx y hy a b ha hb hab
  have hh := (positivePart_convex r).2 hx hy ha hb hab
  have hm := hC.2 (hsub (mem_image_of_mem f hx)) (hsub (mem_image_of_mem f hy)) ha hb hab
  change f (a • x+b • y)^v ≤ a • (f x)^v+b • (f y)^v
  exact (rpow_le_rpow (le_max_right _ _) hh (by linarith)).trans hm

theorem positive_mark_strict {v r : ℝ} (hv : 1<v) (hr : 0<r) :
    StrictConvexOn ℝ (Ioi 0) (fun t : ℝ ↦ (max (1+r*t) 0)^v) := by
  refine ⟨convex_Ioi _,?_⟩
  intro x hx y hy hxy a b ha hb hab
  have hx' : 0<x := hx
  have hy' : 0<y := hy
  simp only [smul_eq_mul]
  rw [max_eq_left (by positivity : 0≤1+r*x),max_eq_left (by positivity : 0≤1+r*y),
    max_eq_left (by positivity : 0≤1+r*(a*x+b*y))]
  have hne : 1+r*x≠1+r*y := by
    intro he
    apply hxy
    exact (mul_left_cancel₀ hr.ne' (by linarith : r*x=r*y))
  have h := (strictConvexOn_rpow hv).2
      (show 1+r*x∈Ici (0:ℝ) by change 0≤1+r*x; positivity)
      (show 1+r*y∈Ici (0:ℝ) by change 0≤1+r*y; positivity) hne ha hb hab
  simp only [smul_eq_mul] at h
  have he : 1+r*(a*x+b*y)=a*(1+r*x)+b*(1+r*y) := by nlinarith
  rw [he]
  exact h

/-- When the surplus exceeds any observed edge mark, its penalty has
strict curvature in reciprocal leakage. This proves uniqueness of
the *width* at fixed competitive surplus, not uniqueness of surplus. -/
theorem penalty_strict {k : ℕ} {v q : ℝ} (hv : 1<v) (u : Fin k→ℝ)
    (i : Fin k) (hi : u i<q) : StrictConvexOn ℝ (Ioi 0) (penalty v q u) := by
  refine ⟨convex_Ioi _,?_⟩
  intro x hx y hy hxy a b ha hb hab
  unfold penalty
  simp only [Finset.smul_sum,← Finset.sum_add_distrib]
  apply Finset.sum_lt_sum
  · intro j hj
    exact (mark_convex hv.le (q-u j)).2 hx hy ha.le hb.le hab
  · exact ⟨i,Finset.mem_univ i,(positive_mark_strict hv (sub_pos.mpr hi)).2 hx hy hxy ha hb hab⟩

theorem width_unique {k : ℕ} {v q : ℝ} (hv : 1<v) (u : Fin k→ℝ)
    (i : Fin k) (hi : u i<q) {s t : ℝ}
    (hs : IsMinOn (penalty v q u) (Ioi 0) s) (hs' : s∈Ioi (0:ℝ))
    (ht : IsMinOn (penalty v q u) (Ioi 0) t) (ht' : t∈Ioi (0:ℝ)) :
    s=t :=
  (penalty_strict hv u i hi).eq_of_isMinOn hs ht hs' ht'

#print axioms width_unique
end Asymptotics.HalfFaceProfile
end
