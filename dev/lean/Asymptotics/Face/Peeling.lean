module

public import Asymptotics.Face.Local
public import Asymptotics.Chaining.Shell

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # The consistent, possibly nonconcave route -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

/-- Relative remainder control with a constant term; unlike the pure
quadratic bound this permits moving-kink empirical fluctuations. -/
@[expose] def RelativePeeling (P : Measure Ω) (D : ℕ → Set E) (A : ℕ → Ω → E → ℝ)
    (J : E →L[ℝ] E) (U : ℕ → Ω → E) : Prop :=
  ∀ ε>0, ∀ η : ℝ≥0∞, 0<η → ∃ r>0, ∀ᶠ n in atTop,
    P {w | ∃ h ∈ D n, ‖h‖ ≤ scale n*r ∧
      ε*(1+‖h‖^2) < |A n w h-criterion J (U n w) h|}<η

theorem bounded_of_peeling {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hp : p ∈ D) {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} (hU : BoundedInProbability P U)
    (hexp : RelativePeeling P (localDomain D p) (contrast sample ℓ p) J U)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hcons : Consistent P m.estimate p) :
    BoundedInProbability P (rootNError m.estimate p) := by
  refine bounded_of_window hp H hU (fun η hη ↦ ?_) m hmax hcons
  obtain ⟨r, hr, he⟩ := hexp (H.curvature / 8) (by positivity [H.positive]) η hη
  refine ⟨r, hr, he.mono fun n hn ↦ lt_of_le_of_lt (measure_mono fun ω hω ↦ ?_) hn⟩
  obtain ⟨h, hh, hr', herr⟩ := hω
  exact ⟨h, hh, hr', lt_of_le_of_lt (by nlinarith [H.positive, sq_nonneg ‖h‖]) herr⟩

theorem uniform_of_peeling {D : ℕ → Set E} {A : ℕ → Ω → E → ℝ}
    {J : E →L[ℝ] E} {U : ℕ → Ω → E}
    (hexp : RelativePeeling P D A J U) : UniformExpansion P D A J U := by
  intro R ε hε
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨r,hr,he⟩ := hexp (ε/(2*(1+R^2))) (div_pos hε (by positivity)) η hη
  have hs : Tendsto scale atTop atTop := by
    apply tendsto_atTop_mono (f := fun n : ℕ ↦ Real.sqrt (n:ℝ))
    · intro n; exact Real.sqrt_le_sqrt (le_max_left _ _)
    · exact Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [he, hs.eventually (eventually_ge_atTop (R/r))] with n hn hnr
  apply lt_of_le_of_lt (measure_mono ?_) hn
  rintro w ⟨h,hh,hnorm,herr⟩
  refine ⟨h,hh,hnorm.trans ((div_le_iff₀ hr).mp hnr),?_⟩
  have hR : 0≤R := (norm_nonneg _).trans hnorm
  have hsq : ‖h‖^2≤R^2 := by gcongr
  have hle : ε/(2*(1+R^2))*(1+‖h‖^2)≤ε/2 := by
    calc
      _ ≤ ε/(2*(1+R^2))*(1+R^2) := by gcongr
      _ = ε/2 := by field_simp [show 1+R^2≠0 by positivity]
  exact (hle.trans_lt (by linarith)).trans_le herr

/-- The local, possibly nonconcave route uses consistency to enter the
neighborhood where the relative one-sided quadratic estimate applies. -/
theorem peeling_mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hrel : RelativePeeling P (localDomain D p) (contrast sample ℓ p) J U)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hcons : Consistent P m.estimate p)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q :=
  (mle_limit hd hp H hCLT (uniform_of_peeling hrel) m hmax
    (bounded_of_peeling hp H (boundedInProbability_of_limit hCLT) hrel m hmax hcons) hℓm).2

end Asymptotics.Face

end
