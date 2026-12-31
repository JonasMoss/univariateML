module

public import Asymptotics.Intrinsic.Frame
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-! # Gaussian limit from an injective root derivative

## Deviations

Uses a finite-dimensional FirstChart with a full ball of trials. LocalVC,
consistency, likelihood comparison and measurability remain separate inputs.
The frame is existential and its range is the image of the root derivative.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace InnerProductSpace
namespace Asymptotics.Intrinsic
variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {μ ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]
    {p : X → ℝ} {Q : Set (X → ℝ)}
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    {f : E → X → ℝ} {A : E →L[ℝ] Lp ℝ 2 μ} {D D' : X → E →L[ℝ] ℝ}
local notation "V" => EuclideanSpace ℝ (Fin (Module.finrank ℝ E))
local notation "L" => Lp ℝ 2 μ

theorem factor_derivative (hi : Function.Injective A) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      A = J.toContinuousLinearMap.comp B.toContinuousLinearMap := by
  let T := LinearMap.range A.toLinearMap
  let e : E ≃ₗ[ℝ] T := LinearEquiv.ofInjective A.toLinearMap hi
  let b := (stdOrthonormalBasis ℝ T).reindex (finCongr e.finrank_eq.symm)
  let B := e.toContinuousLinearEquiv.trans b.repr.toContinuousLinearEquiv
  let J := T.subtypeₗᵢ.comp b.repr.symm.toLinearIsometry
  refine ⟨B,J,?_⟩
  apply ContinuousLinearMap.ext
  intro h
  change A h = ((b.repr.symm (b.repr (e h)) : T) : L)
  rw [b.repr.symm_apply_apply]
  rfl

theorem FirstChart.changeVersion (H : FirstChart μ p Q f A D)
    (hv : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ D' x h) : FirstChart μ p Q f A D' := by
  let b := Module.finBasis ℝ E
  have he (i) : ∀ᵐ x ∂μ, D x (b i) = D' x (b i) := (H.version _).symm.trans (hv _)
  refine ⟨H.zero,hv,?_,H.cover,H.localData⟩
  filter_upwards [H.deriv,ae_all_iff.mpr he] with x hx hb
  have hd : (D x).toLinearMap = (D' x).toLinearMap := b.ext (fun i ↦ hb i)
  have heq : D x = D' x := ContinuousLinearMap.ext fun h ↦ LinearMap.congr_fun hd h
  rwa [← heq]

theorem FirstChart.gaussian_of_rank_complexity [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    (H : FirstChart μ p Q f A D) (hi : Function.Injective A)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (h : RootComplexity μ ν p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      A = J.toContinuousLinearMap.comp B.toContinuousLinearMap ∧
      TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  obtain ⟨B,J,rfl⟩ := factor_derivative hi
  have hr (u : V) (δ : ℝ) (hδ : 0 < δ) : ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ := by
    simpa only [ContinuousLinearMap.comp_apply, ContinuousLinearEquiv.coe_coe,
      B.apply_symm_apply, LinearIsometry.coe_toContinuousLinearMap] using
      H.reach (fun q h ↦ ⟨(hq q h).2.1, (hq q h).2.2.1⟩) (B.symm u) δ hδ
  obtain ⟨s,hs,hmom,hiso,hj,hc⟩ := frame_of_reach J hl H.truth hq hr
  have H' := H.changeVersion
    (D' := fun x ↦ √(p x) • (innerSL ℝ (s x)).comp B.toContinuousLinearMap)
    (fun y ↦ hj (B y))
  exact ⟨B,J,rfl,FirstChart.gaussian_of_complexity B J hj H' hl hq hs hmom hiso S hc h hcons hf hm⟩

theorem FirstChart.gaussian_of_injective [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    (H : FirstChart μ p Q f A D) (hi : Function.Injective A)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (h : LocalVC μ p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      A = J.toContinuousLinearMap.comp B.toContinuousLinearMap ∧
      TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) :=
  H.gaussian_of_rank_complexity hi hl hq S h.complexity hcons hf hm

end Asymptotics.Intrinsic
