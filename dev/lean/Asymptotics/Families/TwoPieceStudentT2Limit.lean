module

public import Asymptotics.Families.TwoPieceStudentT2Local
public import Asymptotics.Families.TwoPieceStudentFaceConfine
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Cone limit at the two-piece t2 face in ordinary widths -/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentT2

open TwoPieceStudentRegular (V chartDomain chartLog)
open TwoPieceStudentT2Local (law information logDensity information_posDef)
open Face FaceHessianCommon
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem ambient_truth {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2) :
    p∈TwoPieceStudentT2Local.domain := by
  exact ⟨hp.1,hp.2.1,by rw [hshape]; norm_num,by rw [hshape]; norm_num⟩

theorem chart_convex : Convex ℝ chartDomain :=
  ((convex_Ioi (0:ℝ)).linear_preimage (pr 1).toLinearMap).inter
    (((convex_Ioi (0:ℝ)).linear_preimage (pr 2).toLinearMap).inter
      (((convex_Ici (0:ℝ)).linear_preimage (pr 3).toLinearMap).inter
        ((convex_Iic (1/2:ℝ)).linear_preimage (pr 3).toLinearMap)))

def heldSkew (s : ℝ) : Set V := chartDomain ∩ {q | q 2=s^2*q 1}

theorem heldSkew_convex (s : ℝ) : Convex ℝ (heldSkew s) := by
  apply chart_convex.inter
  let A : V →ₗ[ℝ] ℝ := (pr 2).toLinearMap-s^2 • (pr 1).toLinearMap
  convert (convex_singleton (0:ℝ)).linear_preimage A using 1
  ext q
  change q 2=s^2*q 1 ↔ q 2-s^2*q 1=0
  exact sub_eq_zero.symm

theorem localMap_tends (p h : V) :
    Tendsto (fun n : ℕ ↦ Face.localMap p n h) atTop (𝓝 p) := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]
    rfl
  simpa [Face.localMap_apply] using tendsto_const_nhds.add (hs.smul_const h)

theorem tangent_t2 {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2) :
    tangent chartDomain p={h | h 3≤0} := by
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ 3) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h∈chartDomain := hn
    have hs : p 3+(Face.scale n)⁻¹*h 3≤1/2 := hq.2.2.2
    rw [hshape] at hs
    exact nonpos_of_mul_nonpos_right (by linarith) (inv_pos.mpr (scale_pos n))
  · intro h hh
    have hs : ∀ᶠ n in atTop, Face.localMap p n h∈TwoPieceStudentT2Local.domain :=
      (localMap_tends p h).eventually
        (TwoPieceStudentT2Local.domain_open.mem_nhds (ambient_truth hp hshape))
    obtain ⟨n,hn⟩ := hs.exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈chartDomain from ⟨hn.1,hn.2.1,hn.2.2.1.le,?_⟩⟩
    change p 3+(Face.scale n)⁻¹*h 3≤1/2
    rw [hshape]
    exact add_le_of_nonpos_right (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh)

theorem tangent_heldSkew {p : V} {k : ℝ} (hp : p∈heldSkew k) (hshape : p 3=1/2) :
    tangent (heldSkew k) p={h | h 3≤0 ∧ h 2=k^2*h 1} := by
  apply Subset.antisymm
  · apply closure_minimal _ ((isClosed_le (PiLp.continuous_apply 2 _ 3) continuous_const).inter
      (isClosed_eq (PiLp.continuous_apply 2 _ 2) (continuous_const.mul (PiLp.continuous_apply 2 _ 1))))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h∈heldSkew k := hn
    have hfirst : h∈tangent chartDomain p :=
      subset_closure (mem_iUnion.mpr ⟨n,hq.1⟩)
    rw [tangent_t2 hp.1 hshape] at hfirst
    refine ⟨hfirst,?_⟩
    have he : p 2=k^2*p 1 := hp.2
    have hh' : p 2+(Face.scale n)⁻¹*h 2=k^2*(p 1+(Face.scale n)⁻¹*h 1) := hq.2
    have hmul : (Face.scale n)⁻¹*(h 2-k^2*h 1)=0 := by rw [he] at hh'; linarith
    exact sub_eq_zero.mp ((mul_eq_zero.mp hmul).resolve_left (inv_ne_zero (scale_pos n).ne'))
  · intro h hh
    have hs : ∀ᶠ n in atTop, Face.localMap p n h∈TwoPieceStudentT2Local.domain :=
      (localMap_tends p h).eventually
        (TwoPieceStudentT2Local.domain_open.mem_nhds (ambient_truth hp.1 hshape))
    obtain ⟨n,hn⟩ := hs.exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈heldSkew k from
      ⟨⟨hn.1,hn.2.1,hn.2.2.1.le,?_⟩,?_⟩⟩
    · change p 3+(Face.scale n)⁻¹*h 3≤1/2
      rw [hshape]
      exact add_le_of_nonpos_right (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh.1)
    · change p 2+(Face.scale n)⁻¹*h 2=k^2*(p 1+(Face.scale n)⁻¹*h 1)
      rw [show p 2=k^2*p 1 from hp.2,show h 2=k^2*h 1 from hh.2]
      ring

open UnivariateML.TwoPieceStudent (halfMoment)
open TwoPieceStudentRegular (halfOrd)

theorem halfOrd_differentiable {v : ℝ} (hv : 1<v) :
    DifferentiableAt ℝ halfOrd v := by
  unfold halfOrd halfMoment
  have h1 : DifferentiableAt ℝ Gamma ((v-1)/2) :=
    (hasDerivAt_Gamma_of_pos (by linarith)).differentiableAt
  have h2 : DifferentiableAt ℝ Gamma (v/2) :=
    (hasDerivAt_Gamma_of_pos (by linarith)).differentiableAt
  have hd1 : DifferentiableAt ℝ (fun y : ℝ ↦ Gamma ((y-1)/2)) v :=
    h1.fun_comp' v (g:=Gamma) (f:=fun y : ℝ ↦ (y-1)/2) (by fun_prop)
  have hd2 : DifferentiableAt ℝ (fun y : ℝ ↦ Gamma (y/2)) v :=
    h2.fun_comp' v (g:=Gamma) (f:=fun y : ℝ ↦ y/2) (by fun_prop)
  have hden : DifferentiableAt ℝ (fun y : ℝ ↦ sqrt π*Gamma (y/2)) v := hd2.const_mul _
  have hroot : DifferentiableAt ℝ (fun y : ℝ ↦ sqrt y) v := differentiableAt_id.sqrt (show v≠0 by linarith)
  exact hroot.mul (hd1.div hden (mul_ne_zero (sqrt_pos.2 pi_pos).ne'
      (Gamma_pos_of_pos (by linarith)).ne'))

/-- Mean, ordinary t scale, raw skew and df. The SD is deliberately not
a reported coordinate at t2. -/
noncomputable def ordinaryReport (q : V) : V :=
  WithLp.toLp 2 ![q 0+halfOrd ((q 3)⁻¹)*(q 2-q 1),sqrt (q 1*q 2),sqrt (q 2/q 1),(q 3)⁻¹]

theorem ordinaryReport_differentiable {q : V} (hq : q∈TwoPieceStudentT2Local.domain) :
    DifferentiableAt ℝ ordinaryReport q := by
  have h (i : Fin 4) : DifferentiableAt ℝ (fun q : V ↦ q i) q := (pr i).differentiableAt
  have ht : 1<(q 3)⁻¹ := (one_lt_inv₀ hq.2.2.1).mpr hq.2.2.2
  have hh := (halfOrd_differentiable ht).comp q ((h 3).inv hq.2.2.1.ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.differentiableAt.comp
  apply differentiableAt_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).add (hh.mul ((h 2).sub (h 1)))
  · exact ((h 1).mul (h 2)).sqrt (mul_ne_zero hq.1.ne' hq.2.1.ne')
  · have hd : DifferentiableAt ℝ (fun q : V ↦ q 2/q 1) q :=
      by
        change DifferentiableAt ℝ (fun x : V ↦ x 2 * (x 1)⁻¹) q
        exact (h 2).fun_mul ((h 1).inv hq.1.ne')
    exact hd.sqrt (div_ne_zero hq.2.1.ne' hq.1.ne')
  · exact (h 3).inv hq.2.2.1.ne'

/-- A measurable completion used only away from the t2 neighborhood. -/
noncomputable def report : V → V := by
  classical
  exact TwoPieceStudentT2Local.domain.piecewise ordinaryReport (fun _ ↦ 0)

theorem report_measurable : Measurable report := by
  classical
  have hc : ContinuousOn ordinaryReport TwoPieceStudentT2Local.domain :=
    fun q hq ↦ (ordinaryReport_differentiable hq).continuousAt.continuousWithinAt
  exact hc.measurable_piecewise continuousOn_const
    TwoPieceStudentT2Local.domain_open.measurableSet

theorem report_deriv {q : V} (hq : q∈TwoPieceStudentT2Local.domain) :
    HasFDerivAt report (fderiv ℝ ordinaryReport q) q := by
  apply (ordinaryReport_differentiable hq).hasFDerivAt.congr_of_eventuallyEq
  filter_upwards [TwoPieceStudentT2Local.domain_open.mem_nhds hq] with u hu
  simp [report,hu]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- No local consistency, score, information or envelope hypotheses remain:
only the model-domain and maximizing-estimator conditions. -/
theorem mle_limit_restricted {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef (ambient_truth hp hshape))
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) := by
  have hc : Consistent P m.estimate p :=
    TwoPieceStudentFace.consistent hp hD ht s m hm
  exact ⟨hc,TwoPieceStudentT2Local.mle_limit_of_consistent (ambient_truth hp hshape) hd ht s m hm hc⟩

theorem mle_limit {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity chartDomain m) :
    let I := matrixInformation (information_posDef (ambient_truth hp hshape))
    let b := argmax (C:=tangent chartDomain p) isClosed_closure (zero_mem_tangent _ _ hp) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hp hshape Subset.rfl chart_convex hp s m hm

theorem hold_skew {p : V} {k : ℝ} (hp : p∈heldSkew k) (hshape : p 3=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (heldSkew k) m) :
    let I := matrixInformation (information_posDef (ambient_truth hp.1 hshape))
    let b := argmax (C:=tangent (heldSkew k) p) isClosed_closure (zero_mem_tangent _ _ hp) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hp.1 hshape inter_subset_left (heldSkew_convex k) hp s m hm

/-- The delta transfer to ordinary reported scale, including the df
rather than inverse df. This also applies to the held-skew cone. -/
theorem reported_limit {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef (ambient_truth hp hshape))
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    TendstoInDistribution (rootNError (fun n ↦ report ∘ m.estimate n) (report p)) atTop
      (fderiv ℝ ordinaryReport p ∘ b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  Reparam.delta_method (report_deriv (ambient_truth hp hshape)) report_measurable
    (mle_limit_restricted hp hshape hD hd ht s m hm).2

end Asymptotics.TwoPieceStudentT2
