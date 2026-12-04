module

public import Asymptotics.Families.InvPareto
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.MeasureTheory.Group.MeasurableEquiv
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped Matrix InnerProductSpace
open scoped ENNReal

namespace Asymptotics.Lomax.Held

open Asymptotics.Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

@[expose] def sliceInterior (p : Parameter) (hp : p ∈ reportedDomain) : InteriorPoint Parameter :=
  ⟨reportedDomain,reportedDomain_open,p,hp⟩

noncomputable def explicitHessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix x p)

private theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0*v 0+A i 1*v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

private theorem hasFDerivAt_score_explicit {p : Parameter} (hp : p ∈ reportedDomain) (x : ℝ) :
    HasFDerivAt (score x) (explicitHessian x p) p := by
  let y := positiveObs x
  have hy := positiveObs_pos x
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  have hu : 0 < 1+p 1*y := by positivity
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have hD := (h₁.mul_const y).const_add 1
  have hInv₀ := (hasDerivAt_inv hk.ne').comp_hasFDerivAt p h₀
  have hInv₁ := (hasDerivAt_inv hr.ne').comp_hasFDerivAt p h₁
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := hInv₀.sub (hD.log hu.ne')
    change HasFDerivAt (fun v : Parameter ↦ (v 0)⁻¹-log (1+v 1*y)) _ p
    refine hh.congr_fderiv ?_
    ext v
    change _ = (explicitHessian x p v) 0
    simp [explicitHessian,op_apply,hessianMatrix,smul_apply,sub_apply,y]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := hInv₁.sub (((h₀.add_const 1).mul_const y).mul ((hasDerivAt_inv hu.ne').comp_hasFDerivAt p hD))
    change HasFDerivAt (fun v : Parameter ↦ (v 1)⁻¹-(v 0+1)*y*(1+v 1*y)⁻¹) _ p
    refine hh.congr_fderiv ?_
    ext v
    change _ = (explicitHessian x p v) 1
    simp [explicitHessian,op_apply,hessianMatrix,smul_apply,sub_apply,y]
    field_simp
    ring

open scoped Matrix.Norms.Elementwise in
private theorem op_continuous : Continuous
    (op : Matrix (Fin 2) (Fin 2) ℝ → Parameter →L[ℝ] Parameter) :=
  (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
    |>.continuous_of_finiteDimensional

private theorem hessian_continuousOn (x : ℝ) :
    ContinuousOn (explicitHessian x) reportedDomain := by
  apply op_continuous.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  let y := positiveObs x
  have hy := positiveObs_pos x
  have hc (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := (pr i).continuous
  have h₀ : ContinuousOn (fun p : Parameter ↦ (p 0)⁻¹) reportedDomain :=
    (hc 0).continuousOn.inv₀ (fun p hp ↦ (show 0 < p 0 from hp.1).ne')
  have h₁ : ContinuousOn (fun p : Parameter ↦ (p 1)⁻¹) reportedDomain :=
    (hc 1).continuousOn.inv₀ (fun p hp ↦ (show 0 < p 1 from hp.2).ne')
  have hq : ContinuousOn (fun p : Parameter ↦ y/(1+p 1*y)) reportedDomain :=
    continuousOn_const.div ((continuous_const.add ((hc 1).mul continuous_const)).continuousOn)
      (fun p hp ↦ by have hr : 0 < p 1 := hp.2; positivity)
  fin_cases i <;> fin_cases j
  · exact (h₀.pow 2).neg
  · exact hq.neg
  · exact hq.neg
  · exact (h₁.pow 2).neg.add (((hc 0).continuousOn.add continuousOn_const).mul (hq.pow 2))

private theorem hessian_entry_measurable (p : Parameter) (i j : Fin 2) :
    Measurable (fun x ↦ hessianMatrix x p i j) := by
  have hq : Measurable (fun x ↦ positiveObs x/(1+p 1*positiveObs x)) :=
    measurable_positiveObs.div (measurable_const.add (measurable_positiveObs.const_mul _))
  fin_cases i <;> fin_cases j
  · exact measurable_const
  · exact hq.neg
  · exact hq.neg
  · exact measurable_const.add ((hq.pow_const 2).const_mul _)

private theorem hessian_measurable (p : Parameter) : Measurable (fun x ↦ explicitHessian x p) := by
  apply op_continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  apply Measurable.of_eval
  exact hessian_entry_measurable p i

private noncomputable def entryBound (loK loR hiK : ℝ) : ℝ :=
  loK⁻¹^2 + loR⁻¹ + loR⁻¹^2 + (hiK+1)*loR⁻¹^2

private theorem hessian_entry_bound {p : Parameter} {loK loR hiK : ℝ}
    (hk : 0 < loK) (hr : 0 < loR) (hkl : loK ≤ p 0) (hrl : loR ≤ p 1)
    (hku : p 0 ≤ hiK) (x : ℝ) (i j : Fin 2) :
    ‖hessianMatrix x p i j‖ ≤ entryBound loK loR hiK := by
  have hk' := hk.trans_le hkl
  have hr' := hr.trans_le hrl
  have hhi := hk'.trans_le hku
  have hq := ratio_bound (positiveObs_pos x) hr hrl
  have hi₀ := inv_le_inv₀ hk' hk |>.mpr hkl
  have hi₁ := inv_le_inv₀ hr' hr |>.mpr hrl
  have hs₀ := pow_le_pow_left₀ (inv_nonneg.mpr hk'.le) hi₀ 2
  have hs₁ := pow_le_pow_left₀ (inv_nonneg.mpr hr'.le) hi₁ 2
  have hs₂ := pow_le_pow_left₀ hq.1 hq.2 2
  have hmul := mul_le_mul (show p 0+1 ≤ hiK+1 by linarith)
    hs₂ (sq_nonneg _) (by linarith)
  unfold entryBound
  fin_cases i <;> fin_cases j
  · change |-(p 0)⁻¹^2| ≤ _
    rw [abs_of_nonpos (neg_nonpos.mpr (sq_nonneg _)),neg_neg]
    nlinarith [inv_nonneg.mpr hr.le,mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(positiveObs x/(1+p 1*positiveObs x))| ≤ _
    rw [abs_neg,abs_of_nonneg hq.1]
    nlinarith [mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(positiveObs x/(1+p 1*positiveObs x))| ≤ _
    rw [abs_neg,abs_of_nonneg hq.1]
    nlinarith [mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(p 1)⁻¹^2 + (p 0+1)*(positiveObs x/(1+p 1*positiveObs x))^2| ≤ _
    refine (abs_add_le _ _).trans ?_
    rw [abs_neg,abs_of_nonneg (sq_nonneg _),abs_of_nonneg (mul_nonneg (by linarith) (sq_nonneg _))]
    nlinarith [sq_nonneg loK⁻¹,inv_nonneg.mpr hr.le]

private theorem norm_hessian_le {p : Parameter} {loK loR hiK : ℝ}
    (hk : 0 < loK) (hr : 0 < loR) (hkl : loK ≤ p 0) (hrl : loR ≤ p 1)
    (hku : p 0 ≤ hiK) (x : ℝ) :
    ‖explicitHessian x p‖ ≤ 4*entryBound loK loR hiK := by
  let B := entryBound loK loR hiK
  have hhi := (hk.trans_le hkl).trans_le hku
  have hB : 0 ≤ B := by unfold B entryBound; positivity
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 2) : ‖explicitHessian x p v i‖ ≤ 2 * B * ‖v‖ := by
    rw [explicitHessian,op_apply]
    refine (norm_add_le _ _).trans ?_
    rw [norm_mul,norm_mul]
    have h (j : Fin 2) : ‖hessianMatrix x p i j‖*‖v j‖ ≤ B*‖v‖ :=
      mul_le_mul (hessian_entry_bound hk hr hkl hrl hku x i j) (PiLp.norm_apply_le v j)
        (norm_nonneg _) hB
    linarith [h 0,h 1]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) : ‖explicitHessian x p v i‖^2 ≤ (2*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) _
  nlinarith [hh 0,hh 1,sq_nonneg (B*‖v‖)]

/-- The Hessian envelope is deterministic on a positive parameter ball. -/
noncomputable def sliceLocal {p : Parameter} (hp : p ∈ reportedDomain) :
    LocalLikelihood (ν := reportedLaw p) (sliceInterior p hp) reportedLogDensity score explicitHessian := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  let r := min (p 0/2) (p 1/2)
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  have hpos : 0 < r := lt_min (half_pos hk) (half_pos hr)
  have hb (q : Parameter) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) :
      |q i-p i| ≤ r := by
    have hh := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    exact hh
  have hlo₀ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : p 0/2 ≤ q 0 := by
    linarith [(abs_le.mp (hb q hq 0)).1,min_le_left (p 0/2) (p 1/2)]
  have hlo₁ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : p 1/2 ≤ q 1 := by
    linarith [(abs_le.mp (hb q hq 1)).1,min_le_right (p 0/2) (p 1/2)]
  have hhi₀ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : q 0 ≤ p 0+r := by
    linarith [(abs_le.mp (hb q hq 0)).2]
  have hsub : Metric.closedBall p r ⊆ reportedDomain := fun q hq ↦
    ⟨(half_pos hk).trans_le (hlo₀ q hq),(half_pos hr).trans_le (hlo₁ q hq)⟩
  refine ⟨r,hpos,hsub,fun x _ hq ↦ hasFDerivAt_reportedLogDensity (hsub hq) x,
    fun x _ hq ↦ hasFDerivAt_score_explicit (hsub hq) x,
    fun x ↦ (hessian_continuousOn x).mono hsub,
    fun q _ ↦ hessian_measurable q,fun _ ↦ 4*entryBound (p 0/2) (p 1/2) (p 0+r),
    integrable_const _,?_⟩
  intro x q hq
  exact norm_hessian_le (half_pos hk) (half_pos hr) (hlo₀ q hq) (hlo₁ q hq) (hhi₀ q hq) x

theorem explicitHessian_eq {p : Parameter} (hp : p ∈ reportedDomain) (x : ℝ) :
    explicitHessian x p = Lomax.hessian x p :=
  (hasFDerivAt_score_explicit hp x).unique (Lomax.hasFDerivAt_score hp x)

theorem sliceMean {p : Parameter} (hp : p ∈ reportedDomain) :
    (∫ x, explicitHessian x p ∂reportedLaw p) = -op (information p) := by
  simp_rw [explicitHessian_eq hp]
  exact mean_hessian hp

/-- Both one-coordinate holds; the free coefficient is in its original units. -/
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ reportedDomain)
    (s : IIDSample P (reportedLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ reportedLogDensity x (Asymptotics.Held.chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := confines (p := toPair p) hp s
  let K' := toPair ⁻¹' K
  have he (S : Set (ℝ × ℝ)) (d : ℝ)
      (h : Excludes P (meanGap s safeLogDensity (toPair p)) S d) :
      Excludes P (meanGap s reportedLogDensity p) (toPair ⁻¹' S) d := by
    obtain ⟨G,hG,hb⟩ := h
    exact ⟨G,hG,fun n w hw q hq ↦ hb n w hw (toPair q) hq⟩
  have hconf : ∃ d > 0, Excludes P (meanGap s reportedLogDensity p)
      (reportedDomain \ K') d :=
    ⟨δ,hδ,he _ _ ((excludes_safe_iff s).mpr hE)⟩
  have hsep (ε : ℝ) (hε : 0 < ε) : ∃ d > 0,
      Excludes P (meanGap s reportedLogDensity p) (K' ∩ {q | ε ≤ dist q p}) d := by
    let A := K ∩ {q | ε ≤ dist (report q) p}
    have hA : IsCompact A := hK.inter_right
      (isClosed_le continuous_const (continuous_report.dist continuous_const))
    have hpA : toPair p ∉ A := by
      intro hh
      have h := hh.2
      change ε ≤ dist (report (toPair p)) p at h
      rw [report_toPair,dist_self] at h
      exact (not_le_of_gt hε) h
    obtain ⟨d,hd,h⟩ := compact_separation hp s hKd hA inter_subset_left hpA
    exact ⟨d,hd,(he _ _ ((excludes_safe_iff s).mpr h)).mono (by
      intro q hq
      exact ⟨hq.1,by change ε ≤ dist (report (toPair q)) p; rw [report_toPair]; exact hq.2⟩) le_rfl⟩
  have h := mle_limit_confined (sliceLocal hp) (sliceMean hp)
    (scoreMoments hp) hconf hsep (coordinate i) (coordinate_isometry i)
    (scalar (p i)) m hm
  simpa [coordinate_information] using h

end Asymptotics.Lomax.Held

namespace Asymptotics.InvPareto.Held

open Asymptotics.Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Explicit reciprocal law, using the measurable involution rather than
the opaque checkpoint definition of the reciprocal equivalence. -/
@[expose] noncomputable def inverseLaw (p : Parameter) : Measure ℝ :=
  (Lomax.reportedLaw p).map (MeasurableEquiv.inv ℝ)

private theorem map_inverseLaw (p : Parameter) :
    (inverseLaw p).map (MeasurableEquiv.inv ℝ) = Lomax.reportedLaw p := by
  rw [inverseLaw, Measure.map_map (MeasurableEquiv.inv ℝ).measurable
    (MeasurableEquiv.inv ℝ).measurable]
  have he : (MeasurableEquiv.inv ℝ : ℝ → ℝ) ∘ MeasurableEquiv.inv ℝ = id := by
    funext x
    change (x⁻¹)⁻¹ = x
    exact inv_inv x
  rw [he,Measure.map_id]

private noncomputable def inverseSample {p : Parameter} (s : IIDSample P (inverseLaw p)) :
    IIDSample P (Lomax.reportedLaw p) where
  obs i := (MeasurableEquiv.inv ℝ) ∘ s.obs i
  independent := (s.mapObservations (MeasurableEquiv.inv ℝ).measurable).independent
  law i := by
    have h := (s.mapObservations (MeasurableEquiv.inv ℝ).measurable).law i
    change HasLaw ((MeasurableEquiv.inv ℝ) ∘ s.obs i) ((inverseLaw p).map (MeasurableEquiv.inv ℝ)) P at h
    rwa [map_inverseLaw] at h

/-- Both inverse-Pareto single holds in the physical reciprocal law. -/
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (inverseLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (Lomax.Held.sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  let f := chart (coordinate i) p (scalar (p i))
  let D := (point (coordinate i) (Lomax.Held.sliceInterior p hp) (scalar (p i))).domain
  let e := MeasurableEquiv.inv ℝ
  have hk (x : ℝ) (z : EuclideanSpace ℝ (Fin 1)) (_ : z ∈ D) :
      Lomax.reportedLogDensity (e x) (f z) =
        logDensity x (f z) + 2*Real.log ((e x)⁻¹) := by
    unfold Lomax.reportedLogDensity logDensity pairLogDensity
    change Lomax.safeLogDensity x⁻¹ (Lomax.toPair (f z)) =
      Lomax.safeLogDensity x⁻¹ (Lomax.toPair (f z))-2*Real.log x+2*Real.log ((x⁻¹)⁻¹)
    rw [inv_inv,sub_add_cancel]
  have h := s.maximizesInProbability_mapObservations_iff e
    (L := fun x z ↦ logDensity x (f z)) (K := fun x z ↦ Lomax.reportedLogDensity x (f z))
    (D := D) (c := fun y ↦ 2*Real.log y⁻¹) hk m
  exact Lomax.Held.mle_limit i hp (inverseSample s) m (h.mpr hm)

end Asymptotics.InvPareto.Held

end
