module

public import Asymptotics.Families.LogConcavePeak

set_option linter.style.header false

/-!
# Peak bounds for competing log-concave densities

Separated sample windows force a common height bound above each likelihood
benchmark. The bound is uniform in the lower endpoint of the support.

## Deviations

The sample must be strictly inside the candidate support and have the
stated lower bound for mean absolute deviation about every point.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology
open scoped ENNReal
namespace Asymptotics.SupportLogConcavePeak
theorem peak_mul_distance_le_on {f : ℝ → ℝ} {a m y : ℝ}
    (hconc : ConcaveOn ℝ (Ioi a) f) (hm0 : a < m) (hy0 : a < y) (hm : f y ≤ f m)
    (hi : IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume)
    (hn : (∫ z in Ioi a, exp (f z)) = 1) :
    exp (f m) * |y - m| ≤ exp 1 * (1 + (f m - f y)) :=
  LogConcaveFit.peak_mul_distance_le hconc hm0 hy0 hm hi hn

theorem peak_mul_distance_le {f : ℝ → ℝ} {m y : ℝ}
    (hconc : ConcaveOn ℝ (Ioi 0) f) (hm0 : 0 < m) (hy0 : 0 < y) (hm : f y ≤ f m)
    (hi : IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume)
    (hn : (∫ z in Ioi 0, exp (f z)) = 1) :
    exp (f m) * |y - m| ≤ exp 1 * (1 + (f m - f y)) :=
  peak_mul_distance_le_on hconc hm0 hy0 hm hi hn

theorem uniform_peak_at_sample_dominator_on {c d : ℝ} (hd : 0 < d) :
    ∃ B M : ℝ, ∀ (a : ℝ) {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (f : ℝ→ℝ) (m : ℝ), a<m → (∀ i,a<y i) →
      ConcaveOn ℝ (Ioi a) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume →
      (∫ z in Ioi a, exp (f z))=1 → (∀ i,f (y i)≤f m) →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      exp c ≤ exp (f m) ∧
      exp (f m) ≤ B ∧ |m|≤M := by
  obtain ⟨B,M,h⟩ := LogConcaveFit.uniform_peak_at_sample_dominator (c:=c) hd
  refine ⟨B,M/d,?_⟩
  intro a n y hn f m hm0 hy0 hconc hi hnorm hmode hdev hc
  have hdm : d * (1 + |m|) ≤ (∑ i, |y i-m|)/n := hdev m
  rw [mul_add, mul_one] at hdm
  have hdev' := (le_add_of_nonneg_right (mul_nonneg hd.le (abs_nonneg m))).trans hdm
  obtain ⟨h₁,h₂,h₃⟩ := h y hn (Ioi a) f m hm0 hy0 hconc hi hnorm hmode hdev' hc
  refine ⟨h₁,h₂,(le_div_iff₀ hd).mpr ?_⟩
  rw [mul_comm]
  exact (le_add_of_nonneg_left hd.le).trans (hdm.trans h₃)

theorem uniform_peak_at_sample_dominator {c d : ℝ} (hd : 0 < d) :
    ∃ B M : ℝ, ∀ {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (f : ℝ→ℝ) (m : ℝ), 0<m → (∀ i,0<y i) →
      ConcaveOn ℝ (Ioi 0) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume →
      (∫ z in Ioi 0, exp (f z))=1 → (∀ i,f (y i)≤f m) →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      exp c ≤ exp (f m) ∧
      exp (f m) ≤ B ∧ |m|≤M := by
  obtain ⟨B,M,h⟩ := uniform_peak_at_sample_dominator_on (c:=c) hd
  exact ⟨B,M,h 0⟩

/-- All positive-gap densities on a normalized log-concave superlevel
have a common peak bound, even without assuming a mode is attained. -/
theorem uniform_peak_on {c d : ℝ} (hd : 0 < d) :
    ∃ B>0, ∀ (a : ℝ) {n : ℕ} (y : Fin n→ℝ) (_hn : 0<n)
      (f : ℝ→ℝ), (∀ i,a<y i) →
      ConcaveOn ℝ (Ioi a) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume →
      (∫ z in Ioi a, exp (f z))=1 →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      ∀ m>a,exp (f m)≤B := by
  obtain ⟨B,hB,h⟩ := LogConcaveFit.uniform_peak (c:=c) hd
  refine ⟨B,hB,?_⟩
  intro a n y hn f hy hc hi hN hdev hL
  apply h y hn (Ioi a) f hy hc hi hN _ hL
  intro m
  refine le_trans ?_ (hdev m)
  rw [mul_add, mul_one]
  exact le_add_of_nonneg_right (mul_nonneg hd.le (abs_nonneg m))

theorem uniform_peak {c d : ℝ} (hd : 0 < d) :
    ∃ B>0, ∀ {n : ℕ} (y : Fin n→ℝ) (_hn : 0<n)
      (f : ℝ→ℝ), (∀ i,0<y i) →
      ConcaveOn ℝ (Ioi 0) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume →
      (∫ z in Ioi 0, exp (f z))=1 →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      ∀ m>0,exp (f m)≤B := by
  obtain ⟨B,hB,h⟩ := uniform_peak_on (c:=c) hd
  exact ⟨B,hB,h 0⟩

end Asymptotics.SupportLogConcavePeak
