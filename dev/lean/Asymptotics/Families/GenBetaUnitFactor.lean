module

public import Asymptotics.Families.GenBetaSingularRidge
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.Beta

set_option linter.style.header false

/-!
# Holding either factor of the unit-shape generalized beta fit

With upper shape one the identified rate is the product of lower shape
and power. Each positive product has exactly one representative on a
slice fixing either factor. The joint law divides its Gaussian coordinate
by the held factor and leaves the exponential coordinate unchanged.

## Deviations

The inclusive likelihood is used on the original data. Exact uniqueness
holds almost surely at each sample size from two onwards. The held
coefficient is positive. The other factor varies over all positive reals.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSingularRidge
open Threshold UnivariateML.Endpoint2GeneralizedBeta

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b r c : ℝ}

/-- Free coordinates are endpoint and remaining factor. -/
def factors (holdPower : Bool) (c : ℝ) (u : ℝ × ℝ) : ℝ × ℝ × ℝ :=
  if holdPower then (u.1, u.2, c) else (u.1, c, u.2)

noncomputable def factorFit (c : ℝ) (s : IIDSample P (powerLaw b r)) (n : ℕ) (ω : Ω) :=
  ((powerFit s n ω).1, (powerFit s n ω).2 / c)

theorem factor_argmax (hb : 0 < b) (hr : 0 < r) (hc : 0 < c) (holdPower : Bool)
    (s : IIDSample P (powerLaw b r)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, let D := Ici (sampleMax s n ω) ×ˢ Ioi (0 : ℝ)
      let L := fun u : ℝ × ℝ × ℝ ↦ logLik (fun i : Fin n ↦ s.obs i ω) u.1 u.2.1 1 u.2.2
      ∀ u, (u ∈ D ∧ IsMaxOn (L ∘ factors holdPower c) D u) ↔ u = factorFit c s n ω := by
  filter_upwards [free_endpoint_argmax hb s hn hr, power_fit_unique_ae hb s hn] with ω h hp
  intro D L
  let K := Ici (sampleMax s n ω) ×ˢ UnivariateML.Beta.domain
  let φ := factors holdPower c
  let v := factorFit c s n ω
  have hφ : MapsTo φ D K := by
    intro u hu
    cases holdPower
    · exact ⟨hu.1, hc, hu.2⟩
    · exact ⟨hu.1, hu.2, hc⟩
  have hv : v ∈ D := by
    have hn' : 0 < n := by omega
    have hpos : 0 < (powerFit s n ω).2 := ((hp _).mpr rfl).1.2.1
    refine ⟨?_, div_pos hpos hc⟩
    change sampleMax s n ω ≤ (powerFit s n ω).1
    rw [sampleMax_eq_fin s hn' ω, powerFit, dite_eq_left hn']
    exact le_rfl
  have he (u : ℝ × ℝ) (hu : u ∈ D) : IsMaxOn L K (φ u) ↔ u = v := by
    rw [h _ (hφ hu)]
    cases holdPower <;>
      simp [φ, factors, v, factorFit, Prod.ext_iff, eq_div_iff hc.ne', mul_comm c]
  have hmax := (he v hv).mpr rfl
  intro u
  constructor
  · rintro ⟨hu,hu'⟩
    apply (he u hu).mp
    have huv : L (φ v) ≤ L (φ u) := hu' hv
    exact fun z hz ↦ le_trans (hmax hz) huv
  · intro hu
    rw [hu]
    exact ⟨hv, fun z hz ↦ hmax (hφ hz)⟩

theorem factor_limit (hb : 0 < b) (hr : 0 < r) (_hc : 0 < c)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (b - (factorFit c s n ω).1),
      Real.sqrt n * ((factorFit c s n ω).2 - r / c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1, z.2 / c)) (fun _ ↦ P)
      ((expMeasure (r / b)).prod (gaussianReal 0 (r ^ 2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos hr hb)
  have h := (free_endpoint_limit hb hr s).continuous_comp
    (g := fun z : ℝ × ℝ ↦ (z.1, z.2 / c)) (by fun_prop)
  apply h.congr
  · intro n
    refine ae_of_all _ fun ω ↦ Prod.ext rfl ?_
    simp only [Function.comp_apply, factorFit]
    ring
  · exact ae_of_all _ fun _ ↦ rfl

end Asymptotics.GenBetaSingularRidge
end
