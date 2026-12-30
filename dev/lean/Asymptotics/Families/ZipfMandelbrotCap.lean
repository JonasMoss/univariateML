module

public import Asymptotics.Families.ZipfMandelbrot

set_option linter.style.header false

/-!
# The implemented integer bound for the Zipf–Mandelbrot endpoint

A finite ceiling leaves the entire maximizing set unchanged when
every observation is within that ceiling. This applies almost surely
at every positive sample size under an admissible truth.

## Deviations

This is an exact likelihood comparison over the implemented set of
integers. The numerical shift search may still miss a maximizer.
-/

@[expose] public section

open Set MeasureTheory UnivariateML.ZipfMandelbrot

namespace Asymptotics.ZipfMandelbrot

noncomputable section

def CappedFit (C : ℕ) (D : Set (ℝ × ℝ)) {n : ℕ} (x : Fin n → ℕ)
    (m : ℕ) (θ : ℝ × ℝ) : Prop :=
  0 < m ∧ m ≤ C ∧ θ ∈ D ∧ ∀ k : ℕ, 0 < k → k ≤ C → ∀ η ∈ D,
    likelihood η.1 η.2 x k ≤ likelihood θ.1 θ.2 x m

theorem capped_iff {C n : ℕ} (hn : 0 < n) (D : Set (ℝ × ℝ))
    (x : Fin n → ℕ) (hx : ∀ i, 0 < x i ∧ x i ≤ C) (m : ℕ) (θ : ℝ × ℝ) :
    CappedFit C D x m θ ↔ GlobalFit D x m θ := by
  have hc : peak x ≤ C := peak_le.mpr fun i ↦ (hx i).2
  have hp : 0 < peak x := (hx ⟨0,hn⟩).1.trans_le (le_peak x _)
  have he := profile_iff hn D x (fun i ↦ (hx i).1) m θ
  constructor
  · rintro ⟨_,_,hθ,h⟩
    have hm : m = peak x := by
      by_contra hne
      exact (strict_max hn θ.1 θ.2 x (fun i ↦ (hx i).1) hne).not_ge (h _ hp hc θ hθ)
    apply he.mpr
    subst m
    exact ⟨rfl,hθ,h _ hp hc⟩
  intro h
  exact ⟨h.1,(he.mp h).1.le.trans hc,h.2.1,fun k hk _ ↦ h.2.2 k hk⟩

theorem Sample.implemented {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {X : ℕ → Ω → ℕ} {N : ℕ} {s v : ℝ}
    (h : Sample P X s v N) (hN : N ≤ 2147483647) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ D m θ,
      CappedFit 2147483647 D (fun i : Fin n ↦ X i.val ω) m θ ↔
        GlobalFit D (fun i : Fin n ↦ X i.val ω) m θ := by
  filter_upwards [h.support] with ω hω
  intro n hn D m θ
  exact capped_iff hn D _ (fun i ↦ ⟨(hω i.val).1,(hω i.val).2.trans hN⟩) m θ

end
end Asymptotics.ZipfMandelbrot
end
