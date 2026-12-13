module

public import UnivariateML.Generic.DigammaSubstitution
public import UnivariateML.Generic.SectorSeries
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sector germs with holomorphic transverse coefficients

The radius in either coordinate may shrink when combining two functions.
The angle and factorial order are common to every term in a chart.

## Deviations

The digamma generator takes the Stirling estimate and holomorphy
from the isolated backport as explicit inputs.
-/

@[expose] public section

namespace UnivariateML.SectorSeries

open Set Metric FlatExpansion DigammaExpansion
noncomputable section

/-- Joint analyticity and uniform factorial estimates on some product sector. -/
def Germ (r : ℕ) (a : ℝ) (y₀ : ℂ) (f : ℂ × ℂ → ℂ) : Prop :=
  ∃ ε ρ C A : ℝ, ∃ c : ℕ → ℂ → ℂ, 0 < ε ∧ 0 < ρ ∧
    AnalyticOnNhd ℂ f (sector a ε ×ˢ ball y₀ ρ) ∧
    (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
    Bound r (sector a ε) (ball y₀ ρ) (fun x y ↦ f (x, y)) c C A

variable {r : ℕ} {a : ℝ} {y₀ : ℂ} {f g : ℂ × ℂ → ℂ}

theorem Germ.analytic (hr : 0 < r) (a : ℝ) (hf : AnalyticAt ℂ f (0, y₀)) :
    Germ r a y₀ f := by
  obtain ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, h, hc, hb⟩ :=
    DigammaSubstitution.analytic r a hf
  exact ⟨ε, ρ, _, _, c, hε, hρ, h, hc, of_power hr hC hA hb⟩

theorem Germ.digamma (he : EvenBound)
    (hd : ∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ U s)
    (hr : r = 1 ∨ r = 2) (ha : 0 < a) (ha' : a * r < 2)
    (hf : AnalyticAt ℂ f (0, y₀)) (h₀ : 0 < (f (0, y₀)).re) (h₁ : (f (0, y₀)).im = 0) :
    Germ r a y₀ (fun z ↦ U (z.1 ^ r * f z)) := by
  obtain ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, h, hc, hb⟩ :=
    DigammaSubstitution.uniform_analytic he hd hr ha ha' hf h₀ h₁
  exact ⟨ε, ρ, _, _, c, hε, hρ, h, hc, of_power (by omega : 0 < r) hC hA hb⟩

private def On (r : ℕ) (a : ℝ) (y₀ : ℂ) (f : ℂ × ℂ → ℂ) (ε ρ : ℝ) : Prop :=
  ∃ c C A, AnalyticOnNhd ℂ f (sector a ε ×ˢ ball y₀ ρ) ∧
    (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
    Bound r (sector a ε) (ball y₀ ρ) (fun x y ↦ f (x, y)) c C A

private lemma On.mono {ε ρ ε' ρ' : ℝ} (h : On r a y₀ f ε ρ)
    (hε : ε' ≤ ε) (hρ : ρ' ≤ ρ) : On r a y₀ f ε' ρ' := by
  obtain ⟨c, C, A, hf, hc, hb⟩ := h
  have hs : sector a ε' ⊆ sector a ε :=
    fun _ hx ↦ ⟨hx.1, hx.2.1.trans_le hε, hx.2.2⟩
  have ht : ball y₀ ρ' ⊆ ball y₀ ρ := ball_subset_ball hρ
  exact ⟨c, C, A, hf.mono (prod_mono hs ht), fun i ↦ (hc i).mono ht,
    hb.nonneg, hb.pos, fun x hx y hy ↦ hb.estimate x (hs hx) y (ht hy)⟩

private lemma common (hf : Germ r a y₀ f) (hg : Germ r a y₀ g) :
    ∃ ε ρ, 0 < ε ∧ 0 < ρ ∧ On r a y₀ f ε ρ ∧ On r a y₀ g ε ρ := by
  obtain ⟨ε, ρ, C, A, c, hε, hρ, h⟩ := hf
  obtain ⟨η, σ, D, B, d, hη, hσ, h'⟩ := hg
  have hl : On r a y₀ f ε ρ := ⟨c, C, A, h⟩
  have hr : On r a y₀ g η σ := ⟨d, D, B, h'⟩
  exact ⟨min ε η, min ρ σ, by positivity, by positivity,
    hl.mono (min_le_left _ _) (min_le_left _ _),
    hr.mono (min_le_right _ _) (min_le_right _ _)⟩

theorem Germ.add (hf : Germ r a y₀ f) (hg : Germ r a y₀ g) :
    Germ r a y₀ (fun z ↦ f z + g z) := by
  obtain ⟨ε, ρ, hε, hρ, ⟨c, C, A, h, hc, hb⟩, ⟨d, D, B, h', hd, hb'⟩⟩ := common hf hg
  exact ⟨ε, ρ, _, _, _, hε, hρ, h.add h', fun j ↦ (hc j).add (hd j), hb.add hb'⟩

theorem Germ.mul (ha : 0 < a) (hf : Germ r a y₀ f) (hg : Germ r a y₀ g) :
    Germ r a y₀ (fun z ↦ f z * g z) := by
  obtain ⟨ε, ρ, hε, hρ, ⟨c, C, A, h, hc, hb⟩, ⟨d, D, B, h', hd, hb'⟩⟩ := common hf hg
  refine ⟨ε, ρ, _, _, fun j y ↦ conv (fun i ↦ c i y) (fun i ↦ d i y) j, hε, hρ,
    h.mul h', ?_, hb.mul (radial_sector ha hε) hb'⟩
  intro j
  exact Finset.analyticOnNhd_fun_sum _ fun i _ ↦ (hc i).mul (hd (j - i))

end
end UnivariateML.SectorSeries
