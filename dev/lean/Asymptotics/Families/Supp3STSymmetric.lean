module
public import Asymptotics.Families.Supp3STDirectLip
public import Asymptotics.Singular.SkewNormalLimit
import all Asymptotics.Singular.SkewNormalMoments

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ContDiff ENNReal NNReal
namespace Asymptotics.Supp3STSymmetric
open Twopiece3NormalDirect
open Singular.SkewNormal (centeredDomain toDirect truthAt)

noncomputable def directPoint (q : N) (t : ℝ) : V :=
  truth (toDirect q) + t • Supp3STDirectLip.axis

noncomputable def centeredEll (x : ℝ) (q : N) (t : ℝ) :=
  ell x (directPoint q t)

theorem directPoint_zero (q : N) : directPoint q 0 = truth (toDirect q) := by
  simp [directPoint]

theorem centerLine_eq {q : N} (hq : q ∈ centeredDomain) (x : ℝ) :
    centeredEll x q 0 = Singular.SkewNormal.logDensity x q := by
  rw [centeredEll,directPoint_zero,ell_at_truth (Singular.SkewNormal.toDirect_mem hq)]
  rfl

theorem directPoint_continuousAt {q : N} (hq : q ∈ centeredDomain) (t : ℝ) :
    ContinuousAt (fun r : N × ℝ ↦ directPoint r.1 r.2) (q,t) := by
  have h := Singular.SkewNormal.continuousOn_toDirect.continuousAt
    (Singular.SkewNormal.centeredDomain_open.mem_nhds hq)
  have hT : Continuous (truth : N → V) := by
    unfold truth
    fun_prop
  have h1 : ContinuousAt (fun r : N×ℝ ↦ toDirect r.1) (q,t) :=
    h.comp_of_eq continuous_fst.continuousAt rfl
  have h2 : ContinuousAt (fun r : N×ℝ ↦ truth (toDirect r.1)) (q,t) :=
    hT.continuousAt.comp h1
  exact h2.add (continuous_snd.continuousAt.smul continuousAt_const)

/-- At normal truth the perturbation from the reciprocal-df direction
is uniformly first order in that coordinate, even when the centred
skew coordinate approaches zero at a much faster or slower rate.
This is a pointwise result, not a stochastic shell estimate. -/
theorem reciprocal_remainder (x : ℝ) {m s : ℝ} (hs : 0<s) :
    ∀ ε>0, ∀ᶠ r : N × ℝ in 𝓝 (truthAt m s,0),
      |centeredEll x r.1 r.2-centeredEll x r.1 0-
        r.2*((((x-m)/s)^4-2*((x-m)/s)^2-1)/4)|≤ε*|r.2| := by
  intro ε hε
  let p := truthAt m s
  have hp : p∈Singular.SkewNormal.directDomain := hs
  have hc : p∈centeredDomain := Singular.SkewNormal.truthAt_mem m s hs
  have hD : directPoint p 0=truth p := by
    rw [directPoint_zero,Singular.SkewNormal.toDirect_truthAt]
  let L := innerSL ℝ (SkewStudentNormalInformation.score p x)
  obtain ⟨δ,hδ,hL⟩ := Chaining.strict_lip_of_contDiffAt (ell_C1 hp x)
    (Supp3STDirectLip.direct_derivative hp x) ε hε
  have h1 : ∀ᶠ r : N×ℝ in 𝓝 (p,0), directPoint r.1 r.2∈Metric.closedBall (truth p) δ := by
    have h := directPoint_continuousAt hc 0
    exact h.tendsto (by simpa [hD] using Metric.closedBall_mem_nhds (truth p) hδ)
  have h2 : ∀ᶠ r : N×ℝ in 𝓝 (p,0), directPoint r.1 0∈Metric.closedBall (truth p) δ := by
    have h := (directPoint_continuousAt hc 0).comp_of_eq
      (show ContinuousAt (fun r : N×ℝ ↦ (r.1, (0:ℝ))) (p,0) by fun_prop) rfl
    exact h.tendsto (by simpa [hD] using Metric.closedBall_mem_nhds (truth p) hδ)
  filter_upwards [h1,h2] with r hr hr'
  have h := hL _ _ hr hr'
  have he : directPoint r.1 r.2-directPoint r.1 0=r.2 • Supp3STDirectLip.axis := by
    simp [directPoint]
  rw [he,map_smul,norm_smul] at h
  have hn : ‖Supp3STDirectLip.axis‖=1 := by
    rw [← sq_eq_sq₀ (norm_nonneg _) (by norm_num : (0:ℝ)≤1)]
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_four]
    norm_num [Supp3STDirectLip.axis]
  have hscore : L Supp3STDirectLip.axis=(((x-m)/s)^4-2*((x-m)/s)^2-1)/4 := by
    have hd : SkewStudentNormalInformation.coord p x 3 =
        SkewStudentNormalCDF.shapeScore (p 2) (SkewNormalInterior.z x p) := rfl
    simp [L,SkewStudentNormalInformation.score,PiLp.inner_apply,Fin.sum_univ_four,
      Supp3STDirectLip.axis]
    rw [hd]
    simp [SkewStudentNormalCDF.shapeScore,SkewNormalInterior.z,p,truthAt]
  change |ell x (directPoint r.1 r.2)-ell x (directPoint r.1 0)-r.2 • L Supp3STDirectLip.axis|≤_ at h
  rw [hn,hscore,Real.norm_eq_abs,mul_one,smul_eq_mul] at h
  exact h

noncomputable def reciprocalScore (x m s : ℝ) :=
  (((x-m)/s)^4-2*((x-m)/s)^2-1)/4

/-- The actual joint score at symmetry exists in the SN centred chart
augmented with reciprocal df. No differentiability of the inverse
cubic chart at zero is required. -/
theorem centered_derivative (x : ℝ) {m s : ℝ} (hs : 0<s) :
    HasFDerivAt (fun r : N×ℝ ↦ centeredEll x r.1 r.2)
      ((innerSL ℝ (Singular.SkewNormal.symmetryScore x m s)).comp
          (ContinuousLinearMap.fst ℝ N ℝ) +
        reciprocalScore x m s • ContinuousLinearMap.snd ℝ N ℝ)
      (truthAt m s,0) := by
  let p := truthAt m s
  have hc : p∈centeredDomain := Singular.SkewNormal.truthAt_mem m s hs
  have hd := Singular.SkewNormal.logDensity_hasFDerivAt x hc
  have hscore : Singular.SkewNormal.fullScore x p = Singular.SkewNormal.symmetryScore x m s := by
    dsimp [p,truthAt]
    rw [Singular.SkewNormal.fullScore_symmetry]
    rfl
  rw [hscore] at hd
  have he : HasFDerivAt (fun r : N×ℝ ↦ centeredEll x r.1 0)
      ((innerSL ℝ (Singular.SkewNormal.symmetryScore x m s)).comp
        (ContinuousLinearMap.fst ℝ N ℝ)) (p,0) := by
    apply (hd.comp (p,0) (ContinuousLinearMap.fst ℝ N ℝ).hasFDerivAt).congr_of_eventuallyEq
    filter_upwards [continuous_fst.continuousAt.tendsto
      (Singular.SkewNormal.centeredDomain_open.mem_nhds hc)] with r hr
    exact centerLine_eq hr x
  have hcor : HasFDerivAt (fun r : N×ℝ ↦ centeredEll x r.1 r.2-centeredEll x r.1 0)
      (reciprocalScore x m s • ContinuousLinearMap.snd ℝ N ℝ) (p,0) := by
    rw [hasFDerivAt_iff_isLittleO]
    apply Asymptotics.isLittleO_iff.mpr
    intro ε hε
    filter_upwards [reciprocal_remainder x hs ε hε] with r hr
    change ‖centeredEll x r.1 r.2-centeredEll x r.1 0-
      (centeredEll x p 0-centeredEll x p 0)-
      (reciprocalScore x m s • ContinuousLinearMap.snd ℝ N ℝ) (r-(p,0))‖ ≤ ε*‖r-(p,0)‖
    have hlin : (reciprocalScore x m s • ContinuousLinearMap.snd ℝ N ℝ) (r-(p,0))=reciprocalScore x m s*r.2 := by
      change reciprocalScore x m s*(r.2-0)=_
      ring
    rw [hlin,sub_self,sub_zero,Real.norm_eq_abs]
    rw [mul_comm (reciprocalScore x m s)]
    exact hr.trans (mul_le_mul_of_nonneg_left
      (show |r.2|≤‖r-(p,0)‖ by
        have h := norm_snd_le (r-(p,0))
        change ‖r.2-0‖≤_ at h
        simpa [Real.norm_eq_abs] using h) hε.le)
  convert he.add hcor using 1
  funext r
  simp only [Pi.add_apply]
  ring

/-- Orthogonalized local score: the fourth component removes the
scale projection of the reciprocal-df score. -/
noncomputable def efficientScore (x : ℝ) : V :=
  WithLp.toLp 2 ![x,x^2-1,(x^3-3*x)/6,(x^4-6*x^2+3)/4]

noncomputable def information : Matrix (Fin 4) (Fin 4) ℝ :=
  Matrix.diagonal ![1,2,1/6,3/2]

private noncomputable def projPoly (v : V) : Polynomial ℝ :=
  Polynomial.monomial 0 (-v 1+3*v 3/4) +
  Polynomial.monomial 1 (v 0-v 2/2) +
  Polynomial.monomial 2 (v 1-3*v 3/2) +
  Polynomial.monomial 3 (v 2/6) +
  Polynomial.monomial 4 (v 3/4)

private theorem projPoly_eval (v : V) (x : ℝ) : (projPoly v).eval x = ⟪efficientScore x,v⟫ := by
  simp [projPoly,efficientScore,PiLp.inner_apply,Fin.sum_univ_four]
  ring

private theorem projection_mean (v : V) : (∫ x, ⟪efficientScore x,v⟫ ∂gaussianReal 0 1) = 0 := by
  simp_rw [←projPoly_eval]
  change Singular.SkewNormal.Epoly (projPoly v)=0
  simp only [projPoly,Singular.SkewNormal.Epoly_add,Singular.SkewNormal.Epoly_monomial]
  rw [show (∫ x : ℝ, x^0 ∂gaussianReal 0 1)=1 by simp,
    Singular.SkewNormal.gaussian_odd_moment 1 (by decide),
    Face.StudentT.gaussian_even_moments.1,
    Singular.SkewNormal.gaussian_odd_moment 3 (by decide),
    Face.StudentT.gaussian_even_moments.2.1]
  ring

private theorem projection_memLp (v : V) : MemLp (fun x ↦ ⟪efficientScore x,v⟫) 2 (gaussianReal 0 1) := by
  simp_rw [←projPoly_eval]
  apply (memLp_two_iff_integrable_sq (by fun_prop)).2
  simp_rw [←Polynomial.eval_pow]
  exact Singular.SkewNormal.gaussian_poly_integrable _

private theorem projection_second (v : V) :
    (∫ x, ⟪efficientScore x,v⟫^2 ∂gaussianReal 0 1) =
      (v 0)^2+2*(v 1)^2+(v 2)^2/6+3*(v 3)^2/2 := by
  let a := -v 1+3*v 3/4
  let b := v 0-v 2/2
  let c := v 1-3*v 3/2
  let d := v 2/6
  let e := v 3/4
  simp_rw [←projPoly_eval,←Polynomial.eval_pow]
  change Singular.SkewNormal.Epoly (projPoly v ^ 2)=_
  rw [show projPoly v ^ 2 =
      Polynomial.monomial 0 (a^2) +
      Polynomial.monomial 1 (2*a*b) +
      Polynomial.monomial 2 (b^2+2*a*c) +
      Polynomial.monomial 3 (2*a*d+2*b*c) +
      Polynomial.monomial 4 (c^2+2*a*e+2*b*d) +
      Polynomial.monomial 5 (2*b*e+2*c*d) +
      Polynomial.monomial 6 (d^2+2*c*e) +
      Polynomial.monomial 7 (2*d*e) +
      Polynomial.monomial 8 (e^2) by
    apply Polynomial.funext
    intro x
    simp [projPoly,a,b,c,d,e]
    ring]
  simp only [Singular.SkewNormal.Epoly_add,Singular.SkewNormal.Epoly_monomial]
  obtain ⟨m2,m4,m6,m8⟩ := Face.StudentT.gaussian_even_moments
  rw [show (∫ x : ℝ, x^0 ∂gaussianReal 0 1)=1 by simp,
    Singular.SkewNormal.gaussian_odd_moment 1 (by decide),m2,
    Singular.SkewNormal.gaussian_odd_moment 3 (by decide),m4,
    Singular.SkewNormal.gaussian_odd_moment 5 (by decide),m6,
    Singular.SkewNormal.gaussian_odd_moment 7 (by decide),m8]
  dsimp [a,b,c,d,e]
  ring

theorem scoreMoments : ScoreMoments (gaussianReal 0 1) efficientScore information := by
  have hI : information.PosDef := by
    apply Matrix.PosDef.diagonal
    intro i
    fin_cases i <;> norm_num [information]
  have hM : Measurable efficientScore := by unfold efficientScore; fun_prop
  refine ⟨hI,hM,projection_memLp,projection_mean,?_⟩
  intro v
  rw [←covariance_self (projection_memLp v).aemeasurable,
    covariance_eq_sub (projection_memLp v) (projection_memLp v),projection_mean,mul_zero,sub_zero]
  have h : ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) information v,v⟫ =
      (v 0)^2+2*(v 1)^2+(v 2)^2/6+3*(v 3)^2/2 := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [information,Matrix.mulVec,dotProduct,Fin.sum_univ_four]
    ring
  simpa [pow_two,h] using projection_second v

#print axioms scoreMoments
#print axioms centered_derivative
#print axioms reciprocal_remainder
end Asymptotics.Supp3STSymmetric
