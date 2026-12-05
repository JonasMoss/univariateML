module

public import Asymptotics.Families.C1Near
public import Asymptotics.Held.CoordinateGeneral
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-! # Isometric affine slices of the C1 likelihood route -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def matrixEquiv {I : Matrix (Fin k) (Fin k) ℝ} (hI : I.PosDef) : F ≃L[ℝ] F := by
  let A := op I
  let B := op I⁻¹
  have hd := (Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit
  have hAB (x : F) : A (B x) = x := by
    dsimp [A,B]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv _ hd,map_one]
    rfl
  have hBA (x : F) : B (A x) = x := by
    dsimp [A,B]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul _ hd,map_one]
    rfl
  exact ContinuousLinearEquiv.ofBijective A
    (LinearMap.ker_eq_bot.mpr (Function.LeftInverse.injective hBA))
    (LinearMap.range_eq_top.mpr (Function.RightInverse.surjective hAB))

theorem matrixEquiv_operator {I : Matrix (Fin k) (Fin k) ℝ} (hI : I.PosDef) :
    (matrixEquiv hI : F →L[ℝ] F) = op I := by
  unfold matrixEquiv
  exact ContinuousLinearEquiv.coe_ofBijective _ _ _

noncomputable def c1_restrict {p : InteriorPoint E} {L : X → E → ℝ}
    {g : X → E} {J : E ≃L[ℝ] E} (H : Chaining.C1LocalLikelihood ν p L g J)
    {I : Matrix (Fin d) (Fin d) ℝ} (hs : ScoreMoments ν g I)
    (hJ : (J : E →L[ℝ] E)=op I) (A : F →L[ℝ] E) (ha : Isometry A) (t : F) :
    Chaining.C1LocalLikelihood ν (point A p t)
      (fun x z ↦ L x (chart A p.truth t z)) (fun x ↦ A.adjoint (g x))
      (matrixEquiv (information_posDef ha.injective hs.posDef)) := by
  let f := chart A p.truth t
  have hf : Isometry f := chart_isometry A ha p.truth t
  have ht : f t=p.truth := by simp [f,chart]
  have hdist (z : F) : dist (f z) p.truth=dist z t := by rw [← ht,hf.dist_eq]
  let R : Metric.closedBall (point A p t).truth H.radius → Metric.closedBall p.truth H.radius :=
    fun z ↦ ⟨f z,Metric.mem_closedBall.mpr (by rw [hdist]; exact z.prop)⟩
  have hR : Isometry R := by
    apply Isometry.of_dist_eq
    intro z w
    exact hf.dist_eq z w
  have hdiff (z : F) : f z-p.truth=A (z-t) := by simp [f,chart]
  have hn (z : F) : ‖f z-p.truth‖=‖z-t‖ := by
    simpa only [dist_eq_norm] using hdist z
  have hinner (z : F) (x : X) : ⟪A.adjoint (g x),z-t⟫_ℝ=⟪g x,f z-p.truth⟫_ℝ := by
    rw [hdiff]
    exact ContinuousLinearMap.adjoint_inner_left A _ _
  have hinfo (v w : F) :
      ⟪matrixEquiv (information_posDef ha.injective hs.posDef) v,w⟫_ℝ =
        ⟪J (A v),A w⟫_ℝ := by
    change ⟪(matrixEquiv (information_posDef ha.injective hs.posDef) : F →L[ℝ] F) v,w⟫_ℝ =
      ⟪(J : E →L[ℝ] E) (A v),A w⟫_ℝ
    rw [matrixEquiv_operator,information_operator,ContinuousLinearMap.comp_apply,
      ContinuousLinearMap.adjoint_inner_left,hJ]
    rfl
  refine {
    radius := H.radius
    radius_pos := H.radius_pos
    ball_subset := fun z hz ↦ H.ball_subset (R ⟨z,hz⟩).prop
    remainder := fun z ↦ H.remainder (R z)
    expansion := ?_
    zero_remainder := ?_
    continuous_remainder := fun x ↦ (H.continuous_remainder x).comp hR.continuous
    measurable_remainder := fun z ↦ H.measurable_remainder (R z)
    lp_remainder := fun z ↦ H.lp_remainder (R z)
    lipschitz := H.lipschitz
    lip_remainder := ?_
    mean_expansion := ?_
    symmetric := ?_
    positive := ?_ }
  · intro z x
    change L x (f z)-L x (f t)=⟪A.adjoint (g x),(z:F)-t⟫_ℝ+
      ‖(z:F)-t‖*H.remainder (R z) x
    rw [ht,hinner,← hn]
    exact H.expansion (R z) x
  · intro x
    have he : R ⟨t,Metric.mem_closedBall_self H.radius_pos.le⟩ =
        ⟨p.truth,Metric.mem_closedBall_self H.radius_pos.le⟩ := Subtype.ext ht
    change H.remainder (R ⟨t,_⟩) x=0
    rw [he]
    exact H.zero_remainder x
  · intro z w
    have h := H.lip_remainder (R z) (R w)
    change (∫ x,(H.remainder (R z) x-H.remainder (R w) x)^4 ∂ν)≤
      (H.lipschitz:ℝ)^4*dist (R z) (R w)^4 at h
    rw [hR.dist_eq] at h
    exact h
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := H.mean_expansion ε hε
    refine ⟨δ,hδ,fun z hz ↦ ?_⟩
    have hh := h (R z) (by
      change dist (f (z:F)) p.truth<δ
      rw [hdist]
      exact hz)
    change |‖f z-p.truth‖*(∫ x,H.remainder (R z) x ∂ν)+
      ⟪J (f z-p.truth),f z-p.truth⟫_ℝ/2|≤ε*‖f z-p.truth‖^2 at hh
    rw [hn,hdiff] at hh
    change |‖(z:F)-t‖*(∫ x,H.remainder (R z) x ∂ν)+
      ⟪matrixEquiv (information_posDef ha.injective hs.posDef) ((z:F)-t),(z:F)-t⟫_ℝ/2|≤_
    rw [hinfo]
    exact hh
  · intro v w
    rw [hinfo,hinfo]
    exact H.symmetric _ _
  · intro v hv
    rw [hinfo]
    apply H.positive
    exact fun h ↦ hv (ha.injective (h.trans (map_zero A).symm))

theorem near_consistent_of_excludes (sample : IIDSample P ν)
    {L : X → E → ℝ} {domain : Set E} {truth : F} {f : F → E}
    (hf : Isometry f) (ht : f truth ∈ domain)
    (hsep : ∀ ε > (0:ℝ), ∃ δ>0, Excludes P (meanGap sample L (f truth))
      (domain \ Metric.ball (f truth) ε) δ)
    (m : EstimatorSequence Ω F)
    (hm : FiniteNear.NearMaximizes sample (fun x t ↦ L x (f t)) (f ⁻¹' domain) m) :
    Consistent P m.estimate truth := by
  apply consistent_of_positive_excludes m (K := f ⁻¹' domain)
    (C := meanGap sample (fun x t ↦ L x (f t)) truth) (domain := f ⁻¹' domain)
    (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩
    · simp
    · simp
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := hsep ε hε
    refine ⟨δ,hδ,(excludes_preimage h f).mono ?_ le_rfl⟩
    intro t ht
    refine ⟨ht.1,?_⟩
    rw [Metric.mem_ball,hf.dist_eq]
    exact not_lt_of_ge ht.2
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have h : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp h ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hm 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,?_⟩
    have hh := h.2 truth ht
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample (fun x t ↦ L x (f t)) n w truth -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample (fun x t ↦ L x (f t)) n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

end Asymptotics.Held
