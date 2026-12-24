module

public import Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift
public import Mathlib.MeasureTheory.Function.L2Space
public import Mathlib.Analysis.InnerProductSpace.Projection.Basic

set_option linter.style.header false

/-!
# Orthogonal tangent decomposition of a doubled root chord

## Deviations

The tangent subspace is supplied, together with actual representatives
for evaluations. No differentiable parametrization is required.
-/

@[expose] public section
open MeasureTheory RealInnerProductSpace
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}
    {p q : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}

/-- The doubled displacement in the ambient real Hilbert space. -/
noncomputable def chord (μ : Measure X) (p q : X → ℝ) : Lp ℝ 2 μ := by
  classical
  let f := fun x ↦ 2 * (Real.sqrt (q x) - Real.sqrt (p x))
  exact if h : MemLp f 2 μ then h.toLp f else 0

theorem root_mem (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x) :
    MemLp (fun x ↦ Real.sqrt (p x)) 2 μ := by
  apply (memLp_two_iff_integrable_sq
    (Real.continuous_sqrt.comp_aestronglyMeasurable hp.aestronglyMeasurable)).mpr
  simpa only [Function.comp_apply, Real.sq_sqrt (hn _)] using hp

theorem chord_ae (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : Integrable q μ) (hm : ∀ x, 0 ≤ q x) :
    ⇑(chord μ p q) =ᵐ[μ] fun x ↦ 2 * (Real.sqrt (q x) - Real.sqrt (p x)) := by
  have h : MemLp (fun x ↦ 2 * (Real.sqrt (q x) - Real.sqrt (p x))) 2 μ :=
    ((root_mem hq hm).sub (root_mem hp hn)).const_mul 2
  unfold chord
  dsimp only
  rw [dite_eq_left h]
  exact h.coeFn_toLp

theorem norm_sq_integral (f : Lp ℝ 2 μ) : ‖f‖ ^ 2 = ∫ x, f x ^ 2 ∂μ := by
  rw [← real_inner_self_eq_norm_sq, MeasureTheory.L2.inner_def]
  simp only [Real.inner_apply, sq]

theorem chord_sq (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : Integrable q μ) (hm : ∀ x, 0 ≤ q x) :
    ‖chord μ p q‖ ^ 2 = 4 * hellingerSq μ p q := by
  rw [norm_sq_integral, hellingerSq, ← integral_const_mul]
  apply integral_congr_ae
  filter_upwards [chord_ae hp hn hq hm] with x hx
  rw [hx]
  ring

variable (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection]

theorem tangent_split (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : Integrable q μ) (hm : ∀ x, 0 ≤ q x) :
    4 * hellingerSq μ p q = ‖T.starProjection (chord μ p q)‖ ^ 2 +
      ‖chord μ p q - T.starProjection (chord μ p q)‖ ^ 2 := by
  rw [← chord_sq hp hn hq hm, ← T.starProjection_orthogonal_val]
  exact T.norm_sq_eq_add_norm_sq_starProjection _

/-- Quantitative orthogonal remainder bound, uniform over the entire ball. -/
theorem UniformFlat.tangent_error (h : UniformFlat μ p Q v)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q)
    {ε : ℝ} (he : 0 < ε) :
    ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
        ‖chord μ p q - T.starProjection (chord μ p q)‖ ^ 2 ≤ ε * r ^ 2 := by
  obtain ⟨ρ, hρ, hb⟩ := h ε he
  refine ⟨ρ, hρ, fun r hr hrρ ↦ ?_⟩
  obtain ⟨B, hi, hsmall, hall⟩ := hb r hr hrρ
  intro q hmem hd
  obtain ⟨hqi, hqn⟩ := hq q hmem
  rw [norm_sq_integral]
  refine (integral_mono_ae (Lp.memLp _).integrable_sq hi ?_).trans hsmall
  filter_upwards [hall, Lp.coeFn_sub (chord μ p q) (T.starProjection (chord μ p q)),
    chord_ae hp hn hqi hqn, hv q hmem] with x hx hsub hd' hv'
  simp only [hsub, Pi.sub_apply, hd', hv']
  have ht := pow_le_pow_left₀ (abs_nonneg _) (hx q hmem hd) 2
  rwa [sq_abs, residual] at ht

end Asymptotics.Intrinsic
end
