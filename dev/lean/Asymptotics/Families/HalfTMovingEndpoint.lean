module
public import Asymptotics.Threshold.JumpReduction
public import Asymptotics.Basic.Model
public import UnivariateML.Family.SkewLSHalfT
import all UnivariateML.Family.SkewLSHalfT
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfTMovingEndpoint
open Asymptotics.Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ} [IsProbabilityMeasure Q]

/-- Any attained global half-t fit, even when its positive nuisance
coordinates are selected jointly, must use the sample minimum. -/
theorem finite_fit_endpoint {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {D : Set (ℝ×ℝ)} (hD : ∀ q ∈ D, 0<q.1 ∧ 0<q.2)
    {p : ℝ×ℝ×ℝ} (hp : p.2∈D) (hf : ∀ i,p.1≤x i)
    (hm : IsMaxOn (fun q : ℝ×ℝ×ℝ ↦ UnivariateML.SkewLSHalfT.logLik x q.1 q.2.1 q.2.2)
      {q | q.2∈D ∧ ∀ i,q.1≤x i} p) :
    p.1=UnivariateML.Endpoint.sampleMin hn x := by
  obtain ⟨hmin, i, hi⟩ := UnivariateML.Endpoint.min_spec hn x
  have hle := hf i
  rw [hi] at hle
  apply le_antisymm hle
  by_contra! hlt
  have h := UnivariateML.SkewLSHalfT.endpoint_mono x hn (hD p.2 hp).1 (hD p.2 hp).2 hlt hmin
  exact h.not_ge (hm (show (UnivariateML.Endpoint.sampleMin hn x,p.2) ∈
    {q : ℝ×ℝ×ℝ | q.2∈D ∧ ∀ i,q.1≤x i} from ⟨hp,hmin⟩))

/-- The samplewise condition is global maximization, not a rate or
localization hypothesis. D may fix scale or allow both nuisance coordinates. -/
def GlobalFits (s : IIDSample P Q) (m : EstimatorSequence Ω (ℝ×ℝ×ℝ))
    (D : Set (ℝ×ℝ)) : Prop :=
  ∀ n>0, ∀ᵐ ω ∂P,
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    let p := m.estimate n ω
    p.2∈D ∧ (∀ i,p.1≤x i) ∧
      IsMaxOn (fun q : ℝ×ℝ×ℝ ↦ UnivariateML.SkewLSHalfT.logLik x q.1 q.2.1 q.2.2)
        {q | q.2∈D ∧ ∀ i,q.1≤x i} p

omit [IsProbabilityMeasure P] [IsProbabilityMeasure Q] in
theorem global_fit_endpoint (s : IIDSample P Q) (m : EstimatorSequence Ω (ℝ×ℝ×ℝ))
    {D : Set (ℝ×ℝ)} (hD : ∀ q∈D,0<q.1 ∧ 0<q.2) (hm : GlobalFits s m D)
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (m.estimate n ω).1=sampleMin s n ω := by
  filter_upwards [hm n hn] with ω hw
  rw [sampleMin_eq_fin s hn]
  exact finite_fit_endpoint hn _ hD hw.1 hw.2.1 hw.2.2

theorem ht_fit_endpoint_limit {μ σ ν : ℝ} (hσ : 0<σ) (hν : 0<ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ)) {D : Set (ℝ×ℝ)}
    (hD : ∀ q∈D,0<q.1 ∧ 0<q.2) (hm : GlobalFits s m D) :
    let f := 2 * Real.Gamma ((ν+1)/2) / (Real.Gamma (ν/2) * Real.sqrt (ν*Real.pi) * σ)
    let := isProbabilityMeasure_expMeasure (show 0<f by dsimp [f]; positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).1-μ))
      atTop id (fun _ ↦ P) (expMeasure f) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2 * Real.Gamma ((ν+1)/2) / (Real.Gamma (ν/2) * Real.sqrt (ν*Real.pi) * σ) by positivity)
  refine (ht_endpoint_limit hσ hν s).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : 0<n
  · filter_upwards [global_fit_endpoint s m hD hm hn] with ω hw
    rw [hw]
  · have : n=0 := by omega
    subst n
    simp

theorem hnorm_fit_endpoint_limit {μ σ : ℝ} (hσ : 0<σ)
    (s : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ)) {D : Set (ℝ×ℝ)}
    (hD : ∀ q∈D,0<q.1 ∧ 0<q.2) (hm : GlobalFits s m D) :
    let := isProbabilityMeasure_expMeasure (show 0<Real.sqrt (2 / Real.pi) / σ by positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).1-μ))
      atTop id (fun _ ↦ P) (expMeasure (Real.sqrt (2 / Real.pi) / σ)) := by
  let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2 / Real.pi) / σ by positivity)
  refine (hnorm_endpoint_limit hσ s).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : 0<n
  · filter_upwards [global_fit_endpoint s m hD hm hn] with ω hw
    rw [hw]
  · have : n=0 := by omega
    subst n
    simp

end Asymptotics.HalfTMovingEndpoint
