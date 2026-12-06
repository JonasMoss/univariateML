module

public import Asymptotics.Face.Likelihood
public import Asymptotics.Families.PeelingLocal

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
  intro η hη
  have hquarter : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨S, hS, hu⟩ := hU (η / 4) hquarter
  obtain ⟨r, hr, he⟩ := hexp (H.curvature/8) (by positivity [H.positive]) (η/4) hquarter
  let R := max 1 (4 * S / H.curvature)
  let A := contrast sample ℓ p
  let B := localDomain D p
  let M := rootNError m.estimate p
  refine ⟨R, zero_le_one.trans (le_max_left _ _), ?_⟩
  have hc := (tendstoInMeasure_iff_norm.mp hcons) r hr
  filter_upwards [hu, he,
    hc.eventually (Iio_mem_nhds hquarter),
    (minimizes_local hmax).eventually (Iio_mem_nhds hquarter),
    eventually_gt_atTop (0 : ℕ)] with n hnU hnE hnC hnM hn
  let S₁ := {ω | S < ‖U n ω‖}
  let S₂ := {ω | ∃ h ∈ B n, ‖h‖ ≤ scale n * r ∧
    (H.curvature / 8) * (1+‖h‖ ^ 2) < |A n ω h - criterion J (U n ω) h|}
  let S₃ := {ω | r ≤ ‖m.estimate n ω - p‖}
  let S₄ := {ω | ¬ (M n ω ∈ B n ∧ IsMinOn (A n ω) (B n) (M n ω))}
  have hs : {ω | R < ‖M n ω‖} ⊆ S₁ ∪ S₂ ∪ S₃ ∪ S₄ := by
    intro ω hw
    by_contra hh
    simp only [mem_union, not_or] at hh
    let x := M n ω
    have hx : R < ‖x‖ := hw
    have hxpos : 0 < ‖x‖ := (zero_le_one.trans (le_max_left _ _)).trans_lt hx
    have hxsmall : ‖x‖ ≤ scale n * r := by
      change ‖Real.sqrt (n : ℝ) • (m.estimate n ω - p)‖ ≤ _
      rw [norm_smul, ← scale_eq hn, Real.norm_of_nonneg (scale_pos n).le]
      exact mul_le_mul_of_nonneg_left (le_of_lt (not_le.mp hh.1.2)) (scale_pos n).le
    have hmin := not_not.mp hh.2
    have hAx : A n ω x ≤ 0 :=
      (hmin.2 (zero_mem_local D p hp n)).trans (by simp [A, contrast])
    have herror := (abs_le.mp (le_of_not_gt
      (fun h ↦ hh.1.1.2 ⟨x, hmin.1, hxsmall, h⟩))).1
    have hlin := (real_inner_le_norm (U n ω) x).trans
      (mul_le_mul_of_nonneg_right (le_of_not_gt hh.1.1.1) (norm_nonneg _))
    have hq := H.lower x
    have hhx := mul_lt_mul_of_pos_right ((div_lt_iff₀ H.positive).mp ((le_max_right _ _).trans_lt hx)) hxpos
    have hhx' : 4 * (S * ‖x‖) < H.curvature * ‖x‖ ^ 2 := by nlinarith only [hhx]
    have hx1 : 1<‖x‖ := (le_max_left _ _).trans_lt hx
    have hcurv := mul_nonneg H.positive.le (show 0≤‖x‖^2-1 by nlinarith)
    unfold criterion at herror
    linarith
  calc
    _ ≤ P (S₁ ∪ S₂ ∪ S₃ ∪ S₄) := measure_mono hs
    _ ≤ P S₁ + P S₂ + P S₃ + P S₄ :=
      (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ < η := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnU hnE) hnC) hnM
      have eq : η / 4 + η / 4 + η / 4 + η / 4 = η := by
        calc
          _ = (η / 4) * 4 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact eq ▸ ht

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
