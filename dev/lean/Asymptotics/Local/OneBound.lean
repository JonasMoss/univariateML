module

public import Asymptotics.Face.BoundGeometry
public import Asymptotics.Face.ExactSelection
public import Asymptotics.Face.Exponential
public import Asymptotics.Basic.Limit
public import Asymptotics.Local.BoundAttainment
public import Asymptotics.Local.BoundGradient
public import Asymptotics.Local.BoundVariational
import Asymptotics.Inference.Variance
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-!
# Smooth likelihood with one active linear bound

The inverse-information score determines both the first-order fit and
whether the exact optimizer hits the bound. The variational inequality
identifies the fit exactly as the projection of a perturbed unconstrained
step, so the same perturbation decides exact contact. The projected
displacement and the decision are functions of the same Gaussian limit,
and joint convergence keeps their dependence. The selection probability
is the one-bound instance `ExactSelection.gaussian_probability`.

## Deviations

These limits are pointwise. The transfer lemma uses only approximation
and sign agreement; the event correspondence for the perturbed score is an
input, with no measurability of the perturbation required. In the
likelihood theorems the model extends across the bound and the feasible set
agrees locally with a halfspace. The global theorem also uses convexity and
a simultaneous exterior likelihood gap.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Face

section Expansion
variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]

omit [InnerProductSpace ℝ E] in
private theorem absorb {x b f : ℕ → Ω → E}
    (hb : BoundedInProbability P b)
    (h : ∀ c > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ (‖f n ω‖ ≤ c * ‖x n ω‖ ∧
      ‖x n ω - b n ω‖ ≤ c * ‖x n ω‖)}) atTop (𝓝 0)) :
    TendstoInMeasure P f atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  refine ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R,hR,ht⟩ := hb _ hη'
  let c := min (1/2 : ℝ) (ε / (2 * R + 1))
  have hc : 0 < c := by unfold c; positivity
  filter_upwards [ht, (h c hc).eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hw
  by_contra hm
  simp only [mem_union, mem_ofPred_eq, not_or, not_lt, not_not] at hm
  have htri := norm_add_le (x n ω - b n ω) (b n ω)
  rw [sub_add_cancel] at htri
  have hc' : c ≤ 1 / 2 := min_le_left _ _
  have hx : ‖x n ω‖ ≤ 2 * R := by
    linarith [hm.1, hm.2.2, mul_le_mul_of_nonneg_right hc' (norm_nonneg (x n ω))]
  have ht' : c * (2 * R + 1) ≤ ε :=
    (le_div_iff₀ (by positivity : 0 < 2 * R + 1)).mp (min_le_right _ _)
  have hf := (hm.2.1.trans_lt (mul_lt_mul_of_pos_left (hx.trans_lt (lt_add_one _)) hc)).trans_le ht'
  exact hf.not_ge (by simpa using hw)

/-- The same vanishing perturbation accounts for the projected error
and the distinction between positive and zero depth. -/
theorem perturbed_projection [FiniteDimensional ℝ E] {J : E →L[ℝ] E}
    (H : Information J) (A : E →L[ℝ] E) (hinv : ∀ y, J (A y) = y)
    {v : E} (hd : 0 < ⟪v, A v⟫) {x z g : ℕ → Ω → E}
    (hb : BoundedInProbability P (fun n ω ↦ project v (A v) (A (z n ω))))
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v,x n ω⟫ ∧
      ∀ y : E, 0 ≤ ⟪v,y⟫ → ⟪g n ω, y - x n ω⟫ ≤ 0)}) atTop (𝓝 0))
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (z n ω - J (x n ω))‖ ≤ ε * ‖x n ω‖}) atTop (𝓝 0)) :
    let b := fun n ω ↦ A (z n ω)
    let u := fun n ω ↦ project v (A v) (b n ω)
    TendstoInMeasure P (fun n ω ↦ x n ω - u n ω) atTop (fun _ ↦ 0) ∧
      ∃ a : ℕ → Ω → E, TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0) ∧
        Tendsto (fun n ↦ P {ω | ¬ (⟪v,x n ω⟫ = 0 ↔ ⟪v,a n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  intro b u
  let r := fun n ω ↦ g n ω - (z n ω - J (x n ω))
  let a := fun n ω ↦ b n ω + A (r n ω)
  have he : Tendsto (fun n ↦ P {ω | x n ω ≠ project v (A v) (a n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hvi
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hne hok ↦ hne ?_
    apply project_optimal H (hinv v) hd hok.1
    have hEq : J (a n ω) - J (x n ω) = g n ω := by
      unfold a b r
      rw [map_add, hinv, hinv]
      abel
    rw [hEq]
    exact hok.2
  obtain ⟨C,hC,hLip⟩ := project_lipschitz v (A v)
  have hsmall (c : ℝ) (hc : 0 < c) : Tendsto (fun n ↦ P {ω | ¬
      (‖a n ω - b n ω‖ ≤ c * ‖x n ω‖ ∧ ‖x n ω - u n ω‖ ≤ c * ‖x n ω‖)}) atTop (𝓝 0) := by
    let K := (C + 1) * (‖A‖ + 1)
    have hK : 0 < K := by unfold K; positivity
    have ht := he.add (hr (c / K) (by positivity))
    rw [zero_add] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hω
    by_contra hx
    obtain ⟨h1,h2⟩ := not_or.mp hx
    have heq : x n ω = project v (A v) (a n ω) := not_not.mp h1
    have hrem : ‖r n ω‖ ≤ c / K * ‖x n ω‖ := not_not.mp h2
    have hbase : ‖a n ω - b n ω‖ ≤ ‖A‖ * ‖r n ω‖ := by
      unfold a
      rw [add_sub_cancel_left]
      exact A.le_opNorm _
    have htot : K * ‖r n ω‖ ≤ c * ‖x n ω‖ := by
      simpa only [← mul_assoc, mul_div_cancel₀ _ hK.ne'] using
        mul_le_mul_of_nonneg_left hrem hK.le
    apply hω
    constructor
    · have hle : ‖A‖ ≤ K := by unfold K; nlinarith [norm_nonneg A]
      exact hbase.trans ((mul_le_mul_of_nonneg_right hle (norm_nonneg _)).trans htot)
    · calc
        _ = ‖project v (A v) (a n ω) - project v (A v) (b n ω)‖ := by rw [heq]
        _ ≤ C * ‖a n ω - b n ω‖ := hLip _ _
        _ ≤ C * (‖A‖ * ‖r n ω‖) := mul_le_mul_of_nonneg_left hbase hC.le
        _ ≤ K * ‖r n ω‖ := by
          rw [← mul_assoc]
          exact mul_le_mul_of_nonneg_right (by unfold K; nlinarith [norm_nonneg A]) (norm_nonneg _)
        _ ≤ _ := htot
  refine ⟨absorb (x := x) hb ?_, a, absorb (x := x) hb hsmall, ?_⟩
  · intro c hc
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hsmall c hc)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun ω hn h ↦ hn ⟨h.2,h.2⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hn h ↦ hn ?_
    rw [h, project_depth hd, max_eq_left_iff]

end Expansion

section JointLaw
variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Replace each coordinate of the joint continuous-mapping limit by its
observed counterpart. The second replacement uses exact event agreement. -/
theorem joint_bound_limit {x b : ℕ → Ω → E} {v : E} {B : Ω' → E} {proj : E → E}
    (hCLT : TendstoInDistribution b atTop B (fun _ ↦ P) Q)
    (ha : ∀ᵐ ω ∂Q, ⟪v, B ω⟫ ≠ 0) (hp : Continuous proj)
    (hx : ∀ n, AEMeasurable (x n) P)
    (herr : TendstoInMeasure P (fun n ω ↦ x n ω - proj (b n ω)) atTop (fun _ ↦ 0))
    (hsign : Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, b n ω⟫ ≤ 0)})
      atTop (𝓝 0)) :
    TendstoInDistribution
      (fun n ω ↦ (x n ω, if ⟪v, x n ω⟫ = 0 then (1 : ℝ) else 0)) atTop
      (fun ω ↦ (proj (B ω), if ⟪v, B ω⟫ ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P) Q := by
  let f (u : E) := (proj u, if ⟪v, u⟫ ≤ 0 then (1 : ℝ) else 0)
  let g (u : E) := (u, if ⟪v, u⟫ = 0 then (1 : ℝ) else 0)
  have hc : Continuous (fun u : E ↦ ⟪v, u⟫) := continuous_const.inner continuous_id
  have hf : Measurable f := hp.measurable.prodMk
    (Measurable.ite (measurableSet_le hc.measurable measurable_const)
      measurable_const measurable_const)
  have hg : Measurable g := measurable_id.prodMk
    (Measurable.ite (measurableSet_eq_fun hc.measurable measurable_const)
      measurable_const measurable_const)
  have hcont : ∀ᵐ ω ∂Q, ContinuousAt f (B ω) := by
    filter_upwards [ha] with ω hω
    rcases lt_or_gt_of_ne hω with h | h
    · apply (hp.prodMk (continuous_const (y := (1 : ℝ)))).continuousAt.congr
      filter_upwards [hc.continuousAt.eventually (gt_mem_nhds h)] with u hu
      simp only [f, ite_eq_left (le_of_lt hu)]
    · apply (hp.prodMk (continuous_const (y := (0 : ℝ)))).continuousAt.congr
      filter_upwards [hc.continuousAt.eventually (lt_mem_nhds h)] with u hu
      simp only [f, ite_eq_right (not_le.mpr hu)]
  refine limit_of_sub_tendstoInMeasure (hCLT.comp_of_ae_continuousAt_eval hf hcont)
    (fun n ↦ hg.comp_aemeasurable (hx n)) ?_
  rw [tendstoInMeasure_iff_norm] at herr ⊢
  intro ε hε
  have lim := (herr ε hε).add hsign
  rw [zero_add] at lim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds lim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases he : ⟪v, x n ω⟫ = 0 ↔ ⟪v, b n ω⟫ ≤ 0
  · left
    simpa only [mem_ofPred_eq, Function.comp_apply, f, Prod.mk_sub_mk, sub_zero, he,
      sub_self, Prod.norm_def, norm_zero, max_eq_left (norm_nonneg _)] using hω
  · exact Or.inr he

end JointLaw

end Asymptotics.Face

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
  have hr : TendstoInMeasure P (fun n ω ↦ ⟪v, a n ω⟫ - ⟪v, b n ω⟫) atTop (fun _ ↦ 0) := by
    simpa only [inner_sub_right, inner_zero_right] using
      consistent_map he (f := fun z ↦ ⟪v, z⟫) (by fun_prop)
  have hsign := Face.ExactSelection.bridge_of_remainder (B := fun n ↦ {ω | ⟪v, x n ω⟫ = 0})
    (G := fun n ↦ {ω | ⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0}) hb (measure_singleton _) hr hgood fun n ω hw h ↦ by
      refine Iff.trans (show ⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0 from hw) ?_
      rcases le_total 0 ⟪v, b n ω⟫ with hp | hn
      · rw [abs_of_nonneg hp] at h
        constructor <;> intro <;> linarith [abs_lt.mp h]
      · rw [abs_of_nonpos hn] at h
        constructor <;> intro <;> linarith [abs_lt.mp h]
  have hprob := Face.ExactSelection.gaussian_probability ht hb hsign
  refine ⟨hcons, limit_of_sub_tendstoInMeasure hlim hx herr,
    Face.joint_bound_limit (v := v) hCLT ha hp hx herr hsign, ?_⟩
  apply hprob.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hs : Real.sqrt (n : ℝ) ≠ 0 := by positivity
  simp [x, rootNError, real_inner_smul_right, hs]

section Score

variable {f : X → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}

/-- A first-order approximation by the projected inverse-information score.
A perturbation vanishing in probability also recovers exact contact. -/
theorem score_bound_approx (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω V) {t : V}
    {g : ℕ → Ω → V}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (v : V) (hv : v ≠ 0)
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v, rootNError m.estimate t n ω⟫ ∧
      ∀ y : V, 0 ≤ ⟪v, y⟫ → ⟪g n ω, y - rootNError m.estimate t n ω⟫ ≤ 0)}) atTop (𝓝 0)) :
    let x := rootNError m.estimate t
    let b := fun n ω ↦ op J⁻¹ (normalizedScore s f n ω)
    TendstoInMeasure P (fun n ω ↦ x n ω - Face.project v (op J⁻¹ v) (b n ω))
      atTop (fun _ ↦ 0) ∧
      ∃ a : ℕ → Ω → V, TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0) ∧
        Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  let A := op J⁻¹
  have hinv (y : V) : op J (A y) = y := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp mom.posDef.isUnit), map_one]
    rfl
  have hCLT := mom.inverse_information_clt s
  have hlim := hCLT.continuous_comp (Face.continuous_project v (A v))
  exact Face.perturbed_projection (Face.matrixInformation mom.posDef)
    A hinv (inverse_information_pos mom.posDef hv) (x := rootNError m.estimate t)
    (z := normalizedScore s f) (boundedInProbability_of_limit hlim) hvi hr

/-- A fitted score with a relative linearization error and the halfspace
variational inequality gives both the limit law and exact contact frequency. -/
theorem score_bound_limit (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω V) {t : V} (hcons : Consistent P m.estimate t)
    {g : ℕ → Ω → V}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (v : V) (hv : v ≠ 0)
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v, rootNError m.estimate t n ω⟫ ∧
      ∀ y : V, 0 ≤ ⟪v, y⟫ → ⟪g n ω, y - rootNError m.estimate t n ω⟫ ≤ 0)}) atTop (𝓝 0)) :
    OneBoundLimit P m.estimate t v J := by
  obtain ⟨herr, a, he, hgood⟩ := score_bound_approx s mom m hr v hv hvi
  exact oneBoundLimit_of_approx (a := a) mom.posDef hv m hcons
    (mom.inverse_information_clt s) herr he hgood

end Score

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
    OneBoundLimit P m.estimate p.truth v J :=
  score_bound_limit s mom m hcons (h.gradient_remainder s m hcons (op J) hm) v hv
    (h.bound_variational s m v hd hcons hfit)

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
