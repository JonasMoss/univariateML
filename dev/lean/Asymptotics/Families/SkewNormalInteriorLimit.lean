module

public import Asymptotics.Families.SkewNormalInteriorMoments
import all Asymptotics.Families.SkewNormalInteriorMoments
public import Asymptotics.Families.StudentNear
import all Asymptotics.Families.StudentNear
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Families.StudentHeldSmallDf

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable directLogDensity_continuousOn)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Consistency on the full direct domain from arbitrary truth, including
both slant escapes, with mean likelihood slack tending to zero. -/
theorem consistent_near {p : V} (hp : p ∈ directDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ directDomain ∧
      meanGap sample directLogDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  apply consistent_of_positive_excludes m (K := K) ⟨1,one_pos,hE⟩ _ hs hfit
  intro ε hε
  obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hKD hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

theorem near_mle_consistent {p : V} (hp : p ∈ directDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : StudentNear.NearMaximizes sample directLogDensity directDomain m) :
    Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hfit 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,?_⟩
    have hh := h.2 p hp
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample directLogDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample directLogDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

/-- Full all-free regular skew-normal MLE limit in reported xi, omega,
alpha coordinates. The fit can visit the normal point; only the truth
is assumed to have nonzero slant. -/
theorem near_mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : StudentNear.NearMaximizes sample directLogDensity directDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_mle_consistent hp sample m hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact ⟨hcons,(StudentNear.efficient_near hl m (information_posDef hp ha)
    (mean_hessian hp) (gradient_measurable p) (score_projection_memLp hp)
    (score_projection_mean hp) (score_variance hp) hcons hfit).2⟩

theorem mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample directLogDensity directDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply near_mle_limit hp ha sample m
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

/-- Regular nonzero-slant coordinate slices with the entire fitted domain
(including alpha=0 if free). -/
theorem held_mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice e p z))
      (StudentHeld.slice e p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨hl⟩ := localLikelihood hp
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  apply Held.coordinate_mle_limit_confined hl (mean_hessian hp) (scoreMoments hp ha)
    (K := K) ⟨1,one_pos,hE⟩ _ e m hfit
  intro ε hε
  obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hKD hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩


open Singular.SkewNormal (millsRatio)
open UnivariateML.SkewLSGaussian (φ Φ phi_pos cdf_pos)

theorem gradient_independent_held_zero {p v : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    (hheld : v 0 = 0 ∨ v 2 = 0) {k : ℝ}
    (h : ∀ x, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let w := p 1
  have hw : 0 < w := hp
  let b := millsRatio 0
  have hb : 0 < b := div_pos (phi_pos _) (cdf_pos _)
  have hEq (y : ℝ) : (v 0/w+v 2*b)*y+v 1/w*(-1+y^2) = k := by
    have hh := h (p 0+w*y)
    have hz : z (p 0+w*y) p = y := by
      unfold z
      change (p 0+w*y-p 0)/w = y
      field_simp [hw.ne']
      ring
    have hu : u (p 0+w*y) p = 0 := by unfold u; rw [ha,hz,zero_mul]
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,gradient,scoreCoord,
      Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.head_cons,
      Matrix.tail_cons,hz,hu,ha,zero_mul,sub_zero] at hh
    dsimp [w,b] at *
    nlinarith only [hh,show y/p 1*v 0 = v 0/p 1*y by ring,
      show (-1+y^2)/p 1*v 1 = v 1/p 1*(-1+y^2) by ring]
  have h0 := hEq 0
  have h1 := hEq 1
  have h2 := hEq (-1)
  norm_num at h0 h1 h2
  have hv1 : v 1 = 0 := by
    have hh : v 1/w = 0 := by linarith only [h0,h1,h2]
    exact (div_eq_zero_iff.mp hh).resolve_right hw.ne'
  have hlin : v 0/w+v 2*b = 0 := by linarith only [h1,h2]
  have hv : v 0 = 0 ∧ v 2 = 0 := by
    rcases hheld with h|h
    · rw [h,zero_div,zero_add] at hlin
      exact ⟨h,(mul_eq_zero.mp hlin).resolve_right hb.ne'⟩
    · rw [h,zero_mul,add_zero] at hlin
      exact ⟨(div_eq_zero_iff.mp hlin).resolve_right hw.ne',h⟩
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact hv.1
  · exact hv1
  · exact hv.2

theorem information_hermitian (p : V) : (information p).IsHermitian := by
  ext i j
  simp [Matrix.conjTranspose_apply, information, covariance_comm]

theorem held_scoreMoments_zero {p : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    {k : ℕ} (e : Fin k ↪ Fin 3) (hheld : (0:Fin 3) ∉ range e ∨ (2:Fin 3) ∉ range e) :
    ScoreMoments (law p) (fun x ↦ (Held.includeCoordinates e).adjoint (gradient x p))
      (Held.information (Held.includeCoordinates e) (information p)) := by
  let A := Held.includeCoordinates e
  let J := Held.information A (information p)
  letI := probability hp
  have hs (t : EuclideanSpace ℝ (Fin k)) :
      MemLp (fun x ↦ ⟪A.adjoint (gradient x p),t⟫) 2 (law p) := by
    simp_rw [ContinuousLinearMap.adjoint_inner_left]
    exact score_projection_memLp hp (A t)
  have hc (t : EuclideanSpace ℝ (Fin k)) :
      (∫ x, ⟪A.adjoint (gradient x p),t⟫ ∂law p) = 0 := by
    simp_rw [ContinuousLinearMap.adjoint_inner_left]
    exact score_projection_mean hp (A t)
  have hv (t : EuclideanSpace ℝ (Fin k)) :
      Var[fun x ↦ ⟪A.adjoint (gradient x p),t⟫;law p] = ⟪op J t,t⟫ := by
    rw [Held.information_quadratic]
    simp only [ContinuousLinearMap.adjoint_inner_left]
    exact score_variance hp (A t)
  have hpos : J.PosDef := by
    rw [Matrix.posDef_iff_dotProduct_mulVec]
    refine ⟨?_,?_⟩
    · change star J = J
      apply (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)).injective
      change op (star J) = op J
      rw [map_star,Held.information_operator,ContinuousLinearMap.star_eq_adjoint]
      rw [ContinuousLinearMap.adjoint_comp,ContinuousLinearMap.adjoint_comp,
        ContinuousLinearMap.adjoint_adjoint,← ContinuousLinearMap.star_eq_adjoint,← map_star]
      rw [show star (information p) = information p from (information_hermitian p).eq]
      rfl
    · intro t ht
      let v : EuclideanSpace ℝ (Fin k) := WithLp.toLp 2 t
      suffices hvar : 0 < Var[fun x ↦ ⟪A.adjoint (gradient x p),v⟫;law p] by
        rw [hv,real_inner_comm,Matrix.inner_toEuclideanCLM] at hvar
        simpa [v] using hvar
      apply lt_of_le_of_ne' (variance_nonneg _ _)
      intro hz
      have hae := ae_eq_integral_of_variance_eq_zero (hs v) hz
      have hac : (volume : Measure ℝ) ≪ law p := fun U hU ↦ (law_null_iff hp U).mp hU
      have hcont : Continuous (fun x ↦ ⟪A.adjoint (gradient x p), v⟫) :=
        (A.adjoint.continuous.comp ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
          (continuous_pi fun i ↦ scoreCoord_continuous p i))).inner continuous_const
      have he := Measure.eq_of_ae_eq (hac.ae_eq hae) hcont continuous_const
      have hzero : (A v) 0 = 0 ∨ (A v) 2 = 0 := hheld.imp
        (fun h ↦ Held.includeCoordinates_held e v h) (fun h ↦ Held.includeCoordinates_held e v h)
      have hEq (x : ℝ) : ⟪gradient x p,A v⟫ = ∫ x, ⟪A.adjoint (gradient x p), v⟫ ∂law p := by
        rw [← ContinuousLinearMap.adjoint_inner_left]
        exact congrFun he x
      have hzv := gradient_independent_held_zero hp ha hzero hEq
      have hv0 : v = 0 := (Held.includeCoordinates_isometry e).injective (hzv.trans (map_zero A).symm)
      exact ht (congrArg WithLp.ofLp hv0)
  exact ⟨hpos,A.adjoint.continuous.measurable.comp (gradient_measurable p),hs,hc,hv⟩

/-- At the normal point, holding at least one of location and slant
removes the null score direction; all allowed fitted competitors remain. -/
theorem held_mle_limit_zero {p : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hheld : (0:Fin 3) ∉ range e ∨ (2:Fin 3) ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice e p z))
      (StudentHeld.slice e p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let t := Held.freeTruth e p
  let A := Held.includeCoordinates e
  let f := StudentHeld.slice e p
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  have hcons : Consistent P m.estimate t := by
    apply Held.consistent_of_excludes (L := directLogDensity) (domain := directDomain)
      (K := K) (f := f) (truth := t) sample (StudentHeld.slice_isometry e p)
      (by change StudentHeld.slice e p (Held.freeTruth e p) ∈ directDomain; rw [StudentHeld.slice_truth]; exact hp) ?_ ?_ m hfit
    · simpa [f,t,StudentHeld.slice_truth] using (show ∃ δ > (0:ℝ), Excludes P
        (meanGap sample directLogDensity p) (directDomain \ K) δ from ⟨1,one_pos,hE⟩)
    · intro ε hε
      change ∃ δ > (0:ℝ), Excludes P (meanGap sample directLogDensity (StudentHeld.slice e p (Held.freeTruth e p)))
        (K ∩ {θ | ε ≤ dist θ (StudentHeld.slice e p (Held.freeTruth e p))}) δ
      rw [StudentHeld.slice_truth]
      obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hKD hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩
  obtain ⟨hl⟩ := localLikelihood hp
  have hl' := Held.local_restrict hl A (Held.includeCoordinates_isometry e) t
  have hs := held_scoreMoments_zero hp ha e hheld
  have he := hl'.efficient (sample := sample) m hs.posDef
    (by simpa [Held.point,Held.chart,parameter,A] using Held.mean_hessian_restrict hl A (mean_hessian hp))
    (by simpa [Held.point,Held.chart,parameter,A] using hs.measurable_score)
    (by simpa [Held.point,Held.chart,parameter,A] using hs.square_integrable)
    (by simpa [Held.point,Held.chart,parameter,A] using hs.centered)
    (by simpa [Held.point,Held.chart,parameter,A] using hs.variance)
    hcons hfit.tendsto_failure_isMaxOn
  exact ⟨hcons,by simpa [A,t,Held.point,parameter,Held.includeCoordinates_information] using he.2⟩


open StudentHeldRows (oneFree twoFree)

/-- Hold alpha, with a nonzero-slant truth. -/
theorem hold_alpha {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (twoFree 2) p z))
      (StudentHeld.slice (twoFree 2) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2) p) ((information p).submatrix (twoFree 2) (twoFree 2)) :=
  held_mle_limit hp ha sample (twoFree 2) m hfit

/-- Hold xi, with a nonzero-slant truth. -/
theorem hold_xi {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (twoFree 0) p z))
      (StudentHeld.slice (twoFree 0) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p) ((information p).submatrix (twoFree 0) (twoFree 0)) :=
  held_mle_limit hp ha sample (twoFree 0) m hfit

/-- Hold omega, with a nonzero-slant truth. -/
theorem hold_omega {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (twoFree 1) p z))
      (StudentHeld.slice (twoFree 1) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1) p) ((information p).submatrix (twoFree 1) (twoFree 1)) :=
  held_mle_limit hp ha sample (twoFree 1) m hfit

/-- Hold alpha and omega, with a nonzero-slant truth. -/
theorem hold_alpha_omega {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (oneFree 0) p z))
      (StudentHeld.slice (oneFree 0) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p) ((information p).submatrix (oneFree 0) (oneFree 0)) :=
  held_mle_limit hp ha sample (oneFree 0) m hfit

/-- Hold alpha and xi, with a nonzero-slant truth. -/
theorem hold_alpha_xi {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (oneFree 1) p z))
      (StudentHeld.slice (oneFree 1) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p) ((information p).submatrix (oneFree 1) (oneFree 1)) :=
  held_mle_limit hp ha sample (oneFree 1) m hfit

/-- Hold omega and xi, with a nonzero-slant truth. -/
theorem hold_omega_xi {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (oneFree 2) p z))
      (StudentHeld.slice (oneFree 2) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p) ((information p).submatrix (oneFree 2) (oneFree 2)) :=
  held_mle_limit hp ha sample (oneFree 2) m hfit

/-- Hold xi, at alpha=0 (regular held slice). -/
theorem hold_xi_zero {p : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (twoFree 0) p z))
      (StudentHeld.slice (twoFree 0) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p) ((information p).submatrix (twoFree 0) (twoFree 0)) := by
  apply held_mle_limit_zero hp ha sample (twoFree 0) _ m hfit
  left
  rintro ⟨j,hj⟩
  fin_cases j <;> simp [twoFree,Fin.succAboveEmb,Fin.succAbove] at hj

/-- Hold omega and xi, at alpha=0 (regular held slice). -/
theorem hold_omega_xi_zero {p : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice (oneFree 2) p z))
      (StudentHeld.slice (oneFree 2) p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p) ((information p).submatrix (oneFree 2) (oneFree 2)) := by
  apply held_mle_limit_zero hp ha sample (oneFree 2) _ m hfit
  left
  rintro ⟨j,hj⟩
  change (2:Fin 3) = 0 at hj
  exact (by decide : (2:Fin 3) ≠ 0) hj

end Asymptotics.SkewNormalInterior
