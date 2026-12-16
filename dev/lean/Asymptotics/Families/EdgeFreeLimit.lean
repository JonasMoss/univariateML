module

public import Asymptotics.Families.EdgeFreePath
public import Asymptotics.Families.EdgeFreeze
import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Uniform likelihood limit on positive widths with free shape

The local expansion retains the trial shape in each crossing cost.
Freezing that cost at the true shape uses the tight number of arrivals
in the capped window. The regular term keeps both coordinates of the
Gaussian score.

## Deviations

The trial space is compact with strictly positive widths. The conclusion
is convergence of the field in the uniform topology, before maximizing.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {T : Type*} [MetricSpace T] [CompactSpace T] {D A : T → ℝ} {N : ℝ → ℝ}
  {L φ : ℝ → ℝ → ℝ} {c v R : ℝ} {f : ℝ → E} {J : Matrix (Fin 2) (Fin 2) ℝ}

/-- A pathwise eventual comparison with an exceptional event of vanishing
probability. Only the error itself needs to be measurable. -/
private theorem error_measure {X : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (X n) P)
    {B : ℕ → Set Ω} (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0))
    {ε : ℝ} (he : ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ω ∉ B n → X n ω < ε) :
    Tendsto (fun n ↦ P {ω | ε ≤ X n ω}) atTop (𝓝 0) := by
  let G := fun n ↦ {ω | (hm n).mk (X n) ω < ε} ∪ toMeasurable P (B n)
  have hg (n : ℕ) : MeasurableSet (G n) :=
    (measurableSet_lt (hm n).measurable_mk measurable_const).union (measurableSet_toMeasurable _ _)
  have hgood : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [he, ae_all_iff.mpr fun n ↦ (hm n).ae_eq_mk] with ω hw hx
    filter_upwards [hw] with n hn
    by_cases h : ω ∈ B n
    · exact Or.inr (subset_toMeasurable _ _ h)
    exact Or.inl (show (hm n).mk (X n) ω < ε by rw [← hx n]; exact hn h)
  have ht := (tendsto_measure_compl_of_ae_eventually hg hgood).add hb
  rw [zero_add] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  rw [← measure_toMeasurable (B n)]
  refine (measure_mono_ae ?_).trans (measure_union_le _ _)
  filter_upwards [(hm n).ae_eq_mk] with ω hx hω
  by_cases h : ω ∈ toMeasurable P (B n)
  · exact Or.inr h
  exact Or.inl fun hg ↦ (not_lt.mpr (hx ▸ hω : ε ≤ (hm n).mk (X n) ω)) (hg.resolve_right h)

variable (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
  (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
  (hφm : Measurable (φ v)) (hb : JointExpansion s N φ v c f (op J))
  (hs : ScoreMoments (halfLaw (L v) c) f J) (hR : 0 < R)
  (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
  (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ c * R)

include hφm hb hs hR hcap in
theorem Family.free_error :
    let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
    TendstoInMeasure P (fun n ω ↦ freePath s h hN hφ η hD hA ha n ω -
      field J η hD hA (markPath s g n ω, normalizedScore s f n ω)) atTop 0 := by
  intro g
  let _ := compound_probability (c := c) hR
    (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
  have hw := h.field_limit s hs hR η hD hA continuous_const ha (fun _ ↦ h.shape) hcap
  have hy := freePath_meas s h hN hφ η hD hA ha hφm
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  simp only [Pi.zero_apply, sub_zero]
  have hε := half_pos (half_pos he)
  refine error_measure (fun n ↦ ((hy n).sub (hw.forall_aemeasurable n)).norm)
    (h.freeze s hR η hA ha hcap _ hε) ?_
  let d : C(T, ℝ) := ⟨D, hD⟩
  let a : C(T, ℝ) := ⟨A, hA⟩
  let M := 1 + ‖d‖ + ‖a‖ + ‖η‖
  have hM : 0 < M := by unfold M; positivity
  filter_upwards [hb.approx h.peak hM] with ω hω
  filter_upwards [hω _ hε, jointTrial_pos h.shape η] with n hn hp hgood
  have hf := not_not.mp hgood
  refine lt_of_le_of_lt ((ContinuousMap.norm_le _ (half_pos he).le).mpr ?_) (half_lt_self he)
  intro t
  have hd : |D t| ≤ M := by
    have hz : |D t| ≤ ‖d‖ := d.norm_coe_le_norm t
    unfold M
    linarith [norm_nonneg a, norm_nonneg η]
  have ha' : A t ≤ M := by
    have hz : |A t| ≤ ‖a‖ := a.norm_coe_le_norm t
    unfold M
    linarith [le_abs_self (A t), norm_nonneg d, norm_nonneg η]
  have hr : ‖η t‖ ≤ M := by
    unfold M
    linarith [η.norm_coe_le_norm t, norm_nonneg d, norm_nonneg a]
  simp only [Pi.sub_apply, ContinuousMap.sub_apply, Real.norm_eq_abs,
    freePath_apply s h hN hφ η hD hA ha hp]
  rw [field_apply h]
  have hl := hn L (D t) (A t) (η t) hd (ha t).le ha' hr
  apply abs_le.mpr
  constructor <;> linarith only [(abs_le.mp hl).1, (abs_le.mp hl).2,
    (abs_le.mp (hf t)).1, (abs_le.mp (hf t)).2]

include hφm hb hs hR hcap in
theorem Family.free_limit :
    let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
    let _ := compound_probability (c := c) hR
      (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
    TendstoInDistribution (freePath s h hN hφ η hD hA ha) atTop
      (field J η hD hA) (fun _ ↦ P)
      ((compound c R g).prod (multivariateGaussian 0 J)) := by
  let _ := compound_probability (c := c) hR
    (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
  have hw := h.field_limit s hs hR η hD hA continuous_const ha (fun _ ↦ h.shape) hcap
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hw
    (h.free_error s hN hφ hφm hb hs hR η hD hA ha hcap)
    (freePath_meas s h hN hφ η hD hA ha hφm)

end Asymptotics.ThinEdge
