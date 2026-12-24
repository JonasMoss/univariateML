module

public import Asymptotics.Intrinsic.FirstChart
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # A first chart from the density-weighted squared score

## Deviations

Off one common null set the density is positive and differentiable on
the chart ball, including any moving joins. No derivative of the score
is required. The patch construction needs neither a representation nor local coverage.
-/
@[expose] public section
open MeasureTheory Real Set
namespace Asymptotics.Intrinsic
variable {X E : Type*} [MeasurableSpace X] [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- The derivative of the doubled root has squared norm exactly equal
to the density times the squared score norm at the same trial. -/
theorem doubledRootScore {g : E → ℝ} {y : E} {s : E →L[ℝ] ℝ}
    (hp : 0 < g y) (hd : HasFDerivAt g (g y • s) y) :
    HasFDerivAt (fun z ↦ 2 * √(g z)) (√(g y) • s) y ∧
      ‖√(g y) • s‖^2 = g y * ‖s‖^2 := by
  constructor
  · have h := (hd.sqrt hp.ne').const_smul (2 : ℝ)
    rw [smul_smul, smul_smul, show 2 * (1 / (2 * √(g y))) * g y = √(g y) by
      have hpos := sqrt_pos.mpr hp
      field_simp
      nlinarith [sq_sqrt hp.le]] at h
    exact h
  · rw [norm_smul, mul_pow, Real.norm_eq_abs, sq_abs, sq_sqrt hp.le]

/-- A common integrable upper bound on the pointwise Fisher information
gives a squared chord envelope with exactly the same constant. -/
theorem RootPatch.of_score {μ : Measure X} {p : X → ℝ} {Q : Set (X → ℝ)}
    {f : E → X → ℝ} (s : X → E → E →L[ℝ] ℝ)
    (hz : f 0 = p)
    {δ : ℝ} (hδ : 0 < δ) (hQ : ∀ h, ‖h‖ ≤ δ → f h ∈ Q)
    {W : X → ℝ} (hw : Integrable W μ)
    (hd : ∀ᵐ x ∂μ, ∀ h, ‖h‖ ≤ δ → 0 < f h x ∧
      HasFDerivAt (fun z ↦ f z x) (f h x • s x h) h ∧ f h x * ‖s x h‖^2 ≤ W x) :
    RootPatch μ p Q f ∧
      ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ 2*(√(f h x)-√(p x))) (√(p x) • s x 0) 0 := by
  have h0 : ‖(0 : E)‖ ≤ δ := by simpa using hδ.le
  have mem (w : E) : w ∈ Metric.closedBall (0 : E) δ ↔ ‖w‖ ≤ δ := by
    rw [Metric.mem_closedBall, dist_zero_right]
  refine ⟨⟨δ,W,hδ,hw,hQ,?_,?_⟩,?_⟩
  rotate_left 2
  · filter_upwards [hd] with x hx
    obtain ⟨hp, hg, _⟩ := hx 0 h0
    have h := (doubledRootScore (g := fun w ↦ f w x) hp hg).1.sub_const (2 * √(p x))
    simpa only [hz, mul_sub] using h
  · filter_upwards [hd] with x hx
    exact fun y hy ↦ (hx y ((mem y).mp hy)).2.1.continuousAt.continuousWithinAt
  intro y hy
  filter_upwards [hd] with x hx
  have h := (convex_closedBall (0 : E) δ).norm_image_sub_le_of_norm_hasFDerivWithin_le
    (f := fun z ↦ 2 * √(f z x)) (f' := fun z ↦ √(f z x) • s x z) (C := √(W x))
    (fun z hz ↦ by
      obtain ⟨hp, hg, _⟩ := hx z ((mem z).mp hz)
      exact (doubledRootScore (g := fun w ↦ f w x) hp hg).1.hasFDerivWithinAt)
    (fun z hz ↦ by
      obtain ⟨hp, hg, hb⟩ := hx z ((mem z).mp hz)
      exact Real.le_sqrt_of_sq_le ((doubledRootScore (g := fun w ↦ f w x) hp hg).2.trans_le hb))
    ((mem 0).mpr h0) ((mem y).mpr hy)
  have hn : 0 ≤ W x := (mul_nonneg (hx 0 h0).1.le (sq_nonneg _)).trans (hx 0 h0).2.2
  simpa only [sub_zero, hz, mul_sub, Real.norm_eq_abs, sq_abs, mul_pow, sq_sqrt hn]
    using pow_le_pow_left₀ (norm_nonneg _) h 2

theorem FirstChart.of_score {μ : Measure X} {p : X → ℝ} {Q : Set (X → ℝ)}
    {f : E → X → ℝ} {A : E →L[ℝ] Lp ℝ 2 μ} (s : X → E → E →L[ℝ] ℝ)
    (hz : f 0 = p)
    (hv : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ (√(p x) • s x 0) h)
    (hc : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
      ∃ h, ‖h‖ ≤ b ∧ f h = q)
    {δ : ℝ} (hδ : 0 < δ) (hQ : ∀ h, ‖h‖ ≤ δ → f h ∈ Q)
    {W : X → ℝ} (hw : Integrable W μ)
    (hd : ∀ᵐ x ∂μ, ∀ h, ‖h‖ ≤ δ → 0 < f h x ∧
      HasFDerivAt (fun z ↦ f z x) (f h x • s x h) h ∧ f h x * ‖s x h‖^2 ≤ W x) :
    FirstChart μ p Q f A (fun x ↦ √(p x) • s x 0) := by
  obtain ⟨H,hd'⟩ := RootPatch.of_score s hz hδ hQ hw hd
  exact ⟨hz,hv,hd',hc,H⟩

end Asymptotics.Intrinsic
