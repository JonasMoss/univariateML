module

public import Asymptotics.Face.BoundExpansion
public import Asymptotics.Face.BoundLaw
public import Asymptotics.Face.BoundSign
public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Halfspace
public import Asymptotics.Local.BoundAttainment
public import Asymptotics.Local.BoundGradient
public import Asymptotics.Local.BoundVariational

set_option linter.style.header false

/-!
# Smooth likelihood with one active linear bound

The inverse-information score determines both the first-order fit and
whether the exact optimizer hits the bound. The second statement needs
control of the fitted gradient because the projected law has a boundary atom.

## Deviations

These limits are pointwise. The transfer lemma uses only approximation
and sign agreement. In the likelihood theorems the model extends across the
bound and the feasible set agrees locally with a halfspace. The global
theorem also uses convexity and a simultaneous exterior likelihood gap.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- Joint projected Gaussian law and exact selection frequency. -/
def OneBoundLimit (P : Measure Ω) [IsProbabilityMeasure P] (estimate : ℕ → Ω → V)
    (t v : V) (J : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  let x := rootNError estimate t
  let proj := Face.project v (op J⁻¹ v)
  let Q := multivariateGaussian (0 : V) J⁻¹
  Consistent P estimate t ∧
    TendstoInDistribution x atTop proj (fun _ ↦ P) Q ∧
    TendstoInDistribution (fun n ω ↦ (x n ω, if ⟪v, x n ω⟫ = 0 then (1 : ℝ) else 0))
      atTop (fun z ↦ (proj z, if ⟪v, z⟫ ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P) Q ∧
    Tendsto (fun n ↦ P {ω | ⟪v, estimate n ω - t⟫ = 0}) atTop (𝓝 (1 / 2))

/-- Existence of a measurable fitting sequence, asymptotic uniqueness, and
the one-bound law for every measurable sequence maximizing with high probability. -/
def GlobalBoundLaw (s : IIDSample P ν) (L : X → V → ℝ) (D : Set V) (t v : V)
    (J : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  (∃ m, MaximizesInProbability s L D m) ∧
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D q})
      atTop (𝓝 0) ∧
    ∀ m, MaximizesInProbability s L D m → OneBoundLimit P m.estimate t v J

/-- The variance along a nonzero bound normal is strictly positive. -/
theorem inverse_information_pos {J : Matrix (Fin d) (Fin d) ℝ} {v : V}
    (hJ : J.PosDef) (hv : v ≠ 0) : 0 < ⟪v, op J⁻¹ v⟫ := by
  rw [inner_toEuclideanCLM]
  simpa using (Matrix.posDef_inv_iff.mpr hJ).dotProduct_mulVec_pos
    (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))

/-- Transfer the Gaussian limit of an unconstrained step to a projected
estimate and its exact contact indicator. The sign can be read from a
second step differing by a term that vanishes in probability. -/
theorem oneBoundLimit_of_approx {J : Matrix (Fin d) (Fin d) ℝ} {b a : ℕ → Ω → V} {t v : V}
    (hJ : J.PosDef) (hv : v ≠ 0) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate t)
    (hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹))
    (herr : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate t n ω -
      Face.project v (op J⁻¹ v) (b n ω)) atTop (fun _ ↦ 0))
    (he : TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0))
    (hgood : Tendsto (fun n ↦ P {ω | ¬ (⟪v, rootNError m.estimate t n ω⟫ = 0 ↔
      ⟪v, a n ω⟫ ≤ 0)}) atTop (𝓝 0)) :
    OneBoundLimit P m.estimate t v J := by
  let A := op J⁻¹
  let x := rootNError m.estimate t
  let Q := multivariateGaussian (0 : V) J⁻¹
  have hInv := Matrix.posDef_inv_iff.mpr hJ
  have hpos := inverse_information_pos hJ hv
  have hp := Face.continuous_project v (A v)
  have hlim := hCLT.continuous_comp hp
  have hx (n : ℕ) : AEMeasurable (x n) P :=
    (((m.measurable_estimate n).sub_const t).const_smul (Real.sqrt (n : ℝ))).aemeasurable
  let variance := ⟪v, A v⟫.toNNReal
  have ht : variance ≠ 0 := (Real.toNNReal_pos.mpr hpos).ne'
  let := nullSingletonClass_gaussianReal (μ := 0) ht
  have hg : HasLaw (fun u : V ↦ ⟪v, u⟫) (gaussianReal 0 variance) Q :=
    Face.gaussian_information_coordinate hInv.posSemidef v
  have ha : ∀ᵐ u ∂Q, ⟪v, u⟫ ≠ 0 := by
    have hz : (gaussianReal 0 variance) {0} = 0 := measure_singleton _
    rw [← hg.map_eq, Measure.map_apply_of_aemeasurable hg.aemeasurable
      (measurableSet_singleton _)] at hz
    simp only [ae_iff, ne_eq, not_not]
    exact hz
  have hb : TendstoInDistribution (fun n ω ↦ ⟪v, b n ω⟫) atTop id (fun _ ↦ P)
      (gaussianReal 0 variance) := by
    have hc := hCLT.continuous_comp (show Continuous (fun u : V ↦ ⟪v, u⟫) by fun_prop)
    refine ⟨hc.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have hl := hc.tendsto
    have heq : (⟨Q.map (fun u : V ↦ ⟪v, u⟫), inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨(gaussianReal 0 variance).map id, inferInstance⟩ := by
      apply Subtype.ext
      simpa using hg.map_eq
    change Tendsto (β := ProbabilityMeasure ℝ) _ atTop
      (nhds (⟨Q.map (fun u : V ↦ ⟪v, u⟫), _⟩ : ProbabilityMeasure ℝ)) at hl
    rw [heq] at hl
    exact hl
  obtain ⟨hsign,hprob⟩ := Face.bound_sign (x := x) (a := a) (b := b) (v := v) hb ht he hgood
  refine ⟨hcons, limit_of_sub_tendstoInMeasure hlim hx herr,
    Face.joint_bound_limit (v := v) hCLT ha hp hx herr hsign, ?_⟩
  apply hprob.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hs : Real.sqrt (n : ℝ) ≠ 0 := by positivity
  simp [x, rootNError, real_inner_smul_right, hs]

variable {p : InteriorPoint (EuclideanSpace ℝ (Fin d))}
  {L : X → EuclideanSpace ℝ (Fin d) → ℝ}
  {g : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d)}
  {H : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
  {J : Matrix (Fin d) (Fin d) ℝ}

/-- A consistent exact fit near a single active bound. -/
theorem LocalLikelihood.bound_limit (h : LocalLikelihood (ν := ν) p L g H)
    (mom : ScoreMoments ν (fun y ↦ g y p.truth) J)
    (hm : (∫ x, H x p.truth ∂ν) = -op J) (s : IIDSample P ν)
    (v : V) (hv : v ≠ 0) {D : Set V}
    (hd : ∀ᶠ z in 𝓝 p.truth, z ∈ D ↔ 0 ≤ ⟪v, z - p.truth⟫)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate p.truth)
    (hfit : MaximizesInProbability s L D m) :
    OneBoundLimit P m.estimate p.truth v J := by
  let A := op J⁻¹
  let x := rootNError m.estimate p.truth
  let z := normalizedScore s (fun y ↦ g y p.truth)
  let b := fun n ω ↦ A (z n ω)
  let Q := multivariateGaussian (0 : V) J⁻¹
  have hinv (y : V) : op J (A y) = y := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp mom.posDef.isUnit), map_one]
    rfl
  have hpos := inverse_information_pos mom.posDef hv
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) Q := mom.inverse_information_clt s
  have hp := Face.continuous_project v (A v)
  have hlim := hCLT.continuous_comp hp
  have hvi := h.bound_variational s m v hd hcons hfit
  obtain ⟨herr,a,he,hgood⟩ := Face.perturbed_projection (Face.matrixInformation mom.posDef)
    A hinv hpos (x := x) (z := z) (boundedInProbability_of_limit hlim) hvi
    (h.gradient_remainder s m hcons (op J) hm)
  exact oneBoundLimit_of_approx (a := a) (b := b) mom.posDef hv m hcons hCLT herr he hgood

/-- A simultaneous gap upgrades the local law to the global MLE. -/
theorem LocalLikelihood.global_bound_limit [IsProbabilityMeasure ν]
    (h : LocalLikelihood (ν := ν) p L g H)
    (mom : ScoreMoments ν (fun y ↦ g y p.truth) J)
    (hm : (∫ x, H x p.truth ∂ν) = -op J) (s : IIDSample P ν)
    (v : V) (hv : v ≠ 0) {D : Set V} (hD : Convex ℝ D)
    (hd : ∀ᶠ z in 𝓝 p.truth, z ∈ D ↔ 0 ≤ ⟪v, z - p.truth⟫)
    (hl : ∀ q ∈ p.domain, Measurable (fun x ↦ L x q))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s L p.truth)
      (D \ Metric.ball p.truth ε) δ) :
    GlobalBoundLaw s L D p.truth v J := by
  have ht : p.truth ∈ D := hd.self_of_nhds.mpr (by simp)
  have hc : ∃ r > (0 : ℝ), IsClosed (D ∩ Metric.closedBall p.truth r) := by
    obtain ⟨r,hr,hrd⟩ := Metric.mem_nhds_iff.mp hd
    refine ⟨r / 2, by positivity, ?_⟩
    have he : D ∩ Metric.closedBall p.truth (r / 2) =
        {z | 0 ≤ ⟪v, z - p.truth⟫} ∩ Metric.closedBall p.truth (r / 2) := by
      ext z
      simp only [mem_inter_iff, mem_ofPred_eq]
      exact and_congr_left fun hz ↦ hrd (Metric.closedBall_subset_ball (half_lt_self hr) hz)
    rw [he]
    exact (isClosed_le continuous_const (by fun_prop)).inter Metric.isClosed_closedBall
  obtain ⟨hex,hcons,huniq⟩ := h.bound_attainment mom.posDef hm s hD ht hc hl hgap
  exact ⟨hex,huniq,fun m hf ↦ h.bound_limit mom hm s v hv hd m (hcons m hf) hf⟩

end Asymptotics

end
