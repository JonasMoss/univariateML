module

public import Asymptotics.Local.Likelihood
public import Asymptotics.Confine.Basic
public import Asymptotics.Edge.CurvatureSelection
import all Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Strict local concavity from regular likelihood data

The local derivative envelope and negative definite expected Hessian
give strict concavity on one fixed ball, eventually almost surely. The
same high probability event works for all parameters and all directions.

## Deviations

Uniqueness over the full fitting region requires both attainment and
simultaneous localization of all maxima in addition to local curvature.
-/

public section
open Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.LocalLikelihood
open OneSidedCurvature

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X] {P : Measure Ω} {ν : Measure X}
  {d : ℕ}

variable {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {L : X → EuclideanSpace ℝ (Fin d) → ℝ}
  {g : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d)}
  {H : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
  {J : Matrix (Fin d) (Fin d) ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

private theorem lines (h : LocalLikelihood (ν := ν) p L g H) :
    LineDerivatives (fun _ ↦ Metric.ball p.truth h.radius) L
      (fun x z w ↦ ⟪w, g x z⟫_ℝ) (fun x z w ↦ ⟪w, H x z w⟫_ℝ) := by
  intro x z w t hw ht
  have hd : HasDerivAt (fun u : ℝ ↦ z + u • w) w t := by
    simpa using ((hasDerivAt_id t).smul_const w).const_add z
  have hz := Metric.ball_subset_closedBall ht
  dsimp only
  constructor
  · rw [← real_inner_comm w (g x (z + t • w))]
    exact (h.deriv_log x _ hz).comp_hasDerivAt t hd
  · have h' := (innerSL ℝ w).hasFDerivAt.comp_hasDerivAt t
      ((h.deriv_gradient x _ hz).comp_hasDerivAt t hd)
    rw [map_smul (H x (z + t • w)) ‖w‖⁻¹ w, real_inner_smul_left, real_inner_smul_right]
    have hn := norm_ne_zero_iff.mpr hw
    rw [show ‖w‖ ^ 2 * (‖w‖⁻¹ * (‖w‖⁻¹ * ⟪w, H x (z + t • w) w⟫_ℝ)) =
      ⟪w, H x (z + t • w) w⟫_ℝ by field_simp]
    exact h'

private theorem negative [IsProbabilityMeasure ν] (h : LocalLikelihood (ν := ν) p L g H)
    (hJ : J.PosDef)
    (hm : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J) (s : IIDSample P ν) :
    NegativeOn s p.truth (fun _ ↦ Metric.ball p.truth h.radius)
      (fun x z w ↦ ⟪w, H x z w⟫_ℝ) (Metric.sphere 0 1) := by
  refine uniform_negative_event s (isCompact_sphere _ _) h.radius_pos ?feas ?ho ?hd ?hm ?hc
    h.integrable_envelope ?hb ?hn
  case hb =>
    refine ae_of_all _ fun x z hz w hw ↦ ?_
    rw [Metric.mem_sphere, dist_zero_right] at hw
    apply (real_inner_le_norm _ _).trans
    rw [hw, one_mul]
    exact ((H x z).le_opNorm w).trans (by
      rw [hw, mul_one]
      exact h.bound _ _ (Metric.ball_subset_closedBall hz.1))
  case hn =>
    intro w hw _
    have hw' : w ≠ 0 := by
      rw [Metric.mem_sphere, dist_zero_right] at hw
      exact norm_ne_zero_iff.mp (hw ▸ one_ne_zero)
    have hpos : 0 < ⟪w, Matrix.toEuclideanCLM (𝕜 := ℝ) J w⟫_ℝ := by
      rw [Matrix.inner_toEuclideanCLM]
      simpa using hJ.dotProduct_mulVec_pos
        (show WithLp.ofLp w ≠ 0 from fun he ↦ hw' (WithLp.ofLp_injective 2 he))
    let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
      (innerSL ℝ w).comp (ContinuousLinearMap.apply ℝ V w)
    have h0 := Metric.mem_closedBall_self (x := p.truth) h.radius_pos.le
    have hi : Integrable (fun x ↦ H x p.truth) ν :=
      h.integrable_envelope.mono' (h.measurable_hessian _ h0).aestronglyMeasurable
        (ae_of_all _ fun x ↦ h.bound x _ h0)
    change (∫ x, ev (H x p.truth) ∂ν) < 0
    rw [ev.integral_comp_comm hi, hm, map_neg]
    exact neg_neg_of_pos hpos
  case feas => exact ae_of_all _ fun _ ↦ Metric.mem_ball_self h.radius_pos
  case ho => exact fun _ ↦ Metric.isOpen_ball
  case hd =>
    intro q hq
    simp [hq]
  case hm =>
    intro q hq w _
    let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
      (innerSL ℝ w).comp (ContinuousLinearMap.apply ℝ V w)
    exact ev.continuous.measurable.comp
      (h.measurable_hessian _ (Metric.ball_subset_closedBall hq))
  case hc =>
    intro x
    exact continuous_snd.continuousOn.inner
      (((h.continuous_hessian x).comp continuous_fst.continuousOn
        (show MapsTo Prod.fst ((Metric.ball p.truth h.radius ∩ Metric.ball p.truth h.radius) ×ˢ
          Metric.sphere (0 : V) 1) _ from
            fun _ hz ↦ Metric.ball_subset_closedBall hz.1.1)).clm_apply
          continuous_snd.continuousOn)

/-- A common strict concavity neighborhood for regular fitted criteria. -/
theorem strictConcave_event [IsProbabilityMeasure ν] [IsProbabilityMeasure P]
    (h : LocalLikelihood (ν := ν) p L g H) (hJ : J.PosDef)
    (hm : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J) (s : IIDSample P ν) :
    ∃ r > 0, Metric.ball p.truth r ⊆ p.domain ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧
        ∀ n ω, ω ∈ G n →
          StrictConcaveOn ℝ (Metric.ball p.truth r) (sampleLogLikelihood s L n ω) := by
  have he (r : ℝ) (hr : r ∈ Ioc 0 h.radius) (n : ℕ) (ω : Ω) :
      feasible s (fun _ ↦ Metric.ball p.truth h.radius) p.truth r n ω = Metric.ball p.truth r :=
    inter_eq_self_of_subset_left fun _ hz _ _ ↦ Metric.ball_subset_ball hr.2 hz
  obtain ⟨r,hr,G,hG,ha,hc⟩ := (negative h hJ hm s).strictConcave_event (lines h) h.radius_pos
    (fun r hr n ω ↦ by rw [he r hr]; exact convex_ball _ _)
  simp_rw [he r hr] at hc
  exact ⟨r,hr.1, (Metric.ball_subset_ball hr.2).trans
    (Metric.ball_subset_closedBall.trans h.ball_subset), G,hG,ha,hc⟩

/-- Combine the exterior gap and compact exclusion into a gap outside each
neighborhood. The compact set may lie in a larger ambient domain. -/
theorem gap_of_compact [IsProbabilityMeasure P] {Θ : Type*} [TopologicalSpace Θ]
    (s : IIDSample P ν) {θ : Θ} {F : X → Θ → ℝ} {D R : Set Θ}
    (hgap : ∃ K : Set Θ, IsCompact K ∧ K ⊆ R ∧ θ ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s F θ) (D \ K) δ)
    (hc : ∀ {K A : Set Θ}, IsCompact K → K ⊆ R → θ ∈ K → IsCompact A → A ⊆ K →
      θ ∉ A → ∃ δ > 0, Excludes P (meanGap s F θ) A δ)
    {U : Set Θ} (hU : U ∈ 𝓝 θ) :
    ∃ δ > 0, Excludes P (meanGap s F θ) (D \ U) δ := by
  obtain ⟨K,hK,hKR,hp,a,ha,hout⟩ := hgap
  let A := K \ interior U
  have hA : IsCompact A := hK.diff isOpen_interior
  obtain ⟨b,hb,hin⟩ := hc hK hKR hp hA sdiff_subset
    (fun hz ↦ hz.2 (mem_interior_iff_mem_nhds.mpr hU))
  refine ⟨min a b, lt_min ha hb, (hout.union hin).mono ?_ le_rfl⟩
  intro q hq
  by_cases hmem : q ∈ K
  · exact Or.inr ⟨hmem, fun h ↦ hq.2 (interior_subset h)⟩
  · exact Or.inl ⟨hq.1, hmem⟩

/-- Restrict global separation to any isometric slice through truth. -/
theorem slice_gap {Θ : Type*} [MetricSpace Θ] (s : IIDSample P ν) {θ : Θ}
    {F : X → Θ → ℝ} {D : Set Θ} {φ : V → Θ} {t : V}
    (hi : Isometry φ) (ht : φ t = θ)
    (hgap : ∀ {U : Set Θ}, U ∈ 𝓝 θ → ∃ δ > 0, Excludes P (meanGap s F θ) (D \ U) δ) :
    ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s (fun x z ↦ F x (φ z)) t)
      ((φ ⁻¹' D) \ Metric.ball t ε) δ := by
  intro ε hε
  obtain ⟨δ,hδ,G,hG,h⟩ := hgap (Metric.ball_mem_nhds θ hε)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n ω hw q hq
  change δ < meanGap s F (φ t) n ω (φ q)
  rw [ht]
  refine h n ω hw (φ q) ⟨hq.1, ?_⟩
  rw [Metric.mem_ball, ← ht, hi.dist_eq]
  exact hq.2

/-- A simultaneous gap outside each ball plus attainment upgrades local
curvature to uniqueness on the full domain with probability tending to one. -/
theorem global_unique [IsProbabilityMeasure ν] [IsProbabilityMeasure P]
    (h : LocalLikelihood (ν := ν) p L g H) (hJ : J.PosDef)
    (hm : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (s : IIDSample P ν) {D : Set V} (hd : p.domain ⊆ D)
    (hex : ∃ m, MaximizesInProbability s L D m)
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap s L p.truth)
      (D \ Metric.ball p.truth ε) δ) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D q})
      atTop (𝓝 0) := by
  obtain ⟨r,hr,hsub,A,hA,_,hc⟩ := h.strictConcave_event hJ hm s
  obtain ⟨δ,hδ,B,hB,hcomp⟩ := hgap r hr
  obtain ⟨m,hmax⟩ := hex
  let C (n : ℕ) := {ω | m.estimate n ω ∈ D ∧
    IsMaxOn (sampleLogLikelihood s L n ω) D (m.estimate n ω)}
  have hC : Tendsto (fun n ↦ P (C n)ᶜ) atTop (𝓝 0) := hmax
  have hev := (hA.add hB).add hC
  rw [zero_add, zero_add] at hev
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hev
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine le_trans (b := P (((A n)ᶜ ∪ (B n)ᶜ) ∪ (C n)ᶜ)) (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hn
  obtain ⟨h12,h3⟩ := not_or.mp hn
  obtain ⟨h1,h2⟩ := not_or.mp h12
  have ha : ω ∈ C n := not_not.mp h3
  have hloc (q : V) (hq : q ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D q) :
      q ∈ Metric.ball p.truth r := by
    by_contra hq'
    have hx := hcomp n ω (not_not.mp h2) q ⟨hq.1,hq'⟩
    apply (hδ.trans hx).not_ge
    unfold meanGap empiricalMean
    rw [smul_eq_mul, smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hq.2 (hd p.truth_mem)) (by positivity))
  apply hω
  refine ⟨m.estimate n ω, ha, fun z hz ↦ ?_⟩
  exact (hc n ω (not_not.mp h1)).eq_of_isMaxOn
    (hz.2.of_subset (hsub.trans hd)) (ha.2.of_subset (hsub.trans hd)) (hloc z hz) (hloc _ ha)

end Asymptotics.LocalLikelihood
end
