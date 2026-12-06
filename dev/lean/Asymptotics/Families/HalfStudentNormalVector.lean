module
public import Asymptotics.Families.HalfNormalSelectionCoupling
public import Asymptotics.Families.HalfVectorCoupling
public import Asymptotics.Families.HalfStudentNormalEdgeExpansion

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix
namespace Asymptotics.HalfStudentNormalVector
open HalfStudentNormalConfine HalfStudentNormalBulk HalfNormalSelectionCoupling
open SgedHalfFaceExperiment HalfNormalProfileLimit HalfFacePathLaw
abbrev E := EuclideanSpace ℝ (Fin 2)
noncomputable def score (b x : ℝ) : E := WithLp.toLp 2 ![uScore (x/b),tScore (x/b)]
noncomputable def cov : Matrix (Fin 2) (Fin 2) ℝ := ![![1/2,-1],![-1,7/2]]
noncomputable def normal : Measure E := multivariateGaussian 0 cov
instance : IsProbabilityMeasure normal := by unfold normal; infer_instance
instance : IsGaussian normal := by unfold normal; infer_instance

theorem cov_pos : cov.PosSemidef := by
  rw [Matrix.posSemidef_iff_dotProduct_mulVec]
  constructor
  · change covᴴ=cov
    ext i j
    rw [Matrix.conjTranspose_apply]
    fin_cases i <;> fin_cases j <;> simp [cov]
  · intro z
    simp [cov,dotProduct,Matrix.mulVec,Fin.sum_univ_two]
    nlinarith [sq_nonneg (z 0-2*z 1),sq_nonneg (z 1)]

theorem score_measurable (b : ℝ) : Measurable (score b) := by
  apply (PiLp.continuous_toLp 2 _).measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp [uScore,tScore] <;> fun_prop

theorem score_memLp {b : ℝ} (hb : 0<b) : MemLp (score b) 2 (Q b) := by
  apply (memLp_piLp_iff).mpr
  intro i
  fin_cases i
  · change MemLp (fun x ↦ uScore (x/b)) 2 (Q b)
    exact (memLp_two_iff_integrable_sq (by unfold uScore; fun_prop)).mpr (score_integrable_sq hb).1
  · change MemLp (fun x ↦ tScore (x/b)) 2 (Q b)
    exact (memLp_two_iff_integrable_sq (by unfold tScore; fun_prop)).mpr (score_integrable_sq hb).2

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem vector_clt {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    TendstoInDistribution (normalizedScore s (score b)) atTop id (fun _ ↦ P) normal := by
  apply TendstoInDistribution.of_inner (X':=id) (P':=normal) aemeasurable_id
  · intro n
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (score_measurable b).comp_aemeasurable (s.law i).aemeasurable).const_smul (sqrt (n:ℝ))⁻¹
  intro a
  let L : E →L[ℝ] ℝ := innerSL ℝ a
  have hL (x : E) : L x=⟪x,a⟫ := by change ⟪a,x⟫=⟪x,a⟫; exact real_inner_comm _ _
  have hG : HasGaussianLaw (fun x : E ↦ ⟪x,a⟫) normal := by
    rw [← funext hL]
    exact (IsGaussian.hasGaussianLaw_id (μ:=normal)).map L
  have hm : (∫ x : E, ⟪x,a⟫ ∂normal)=0 := by
    have h := L.integral_comp_comm (IsGaussian.integrable_id (μ:=normal))
    simpa [normal,hL,L] using h
  have hv : Var[fun x : E ↦ ⟪x,a⟫;normal]=variance (a 0) (a 1) := by
    rw [show (fun x : E ↦ ⟪x,a⟫)=(fun x : E ↦ ⟪a,x⟫) from funext fun x ↦ real_inner_comm _ _,
      ← covarianceBilin_self (IsGaussian.memLp_id normal 2 (by norm_num)) a,
      show normal=multivariateGaussian 0 cov by rfl,covarianceBilin_multivariateGaussian cov_pos]
    simp [cov,HalfNormalSelectionCoupling.variance,PiLp.inner_apply,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
    ring
  have hmap := hG.map_eq_gaussianReal
  rw [hm,hv] at hmap
  have H := projection_clt hb s (a 0) (a 1)
  have he (n : ℕ) (ω : Ω) : ⟪normalizedScore s (score b) n ω,a⟫=
      normalizedScore s (scoreProjection b (a 0) (a 1)) n ω := by
    unfold normalizedScore
    rw [real_inner_smul_left,sum_inner]
    congr 1
    apply Finset.sum_congr rfl
    intro i hi
    simp [score,scoreProjection,PiLp.inner_apply,Fin.sum_univ_two,mul_comm]
  refine ⟨fun n ↦ (H.forall_aemeasurable n).congr (ae_of_all _ fun ω ↦ (he n ω).symm),by fun_prop,?_⟩
  have hh : (⟨normal.map (fun x : E ↦ ⟪id x,a⟫),inferInstance⟩ : ProbabilityMeasure ℝ)=
      ⟨(gaussianReal 0 (HalfNormalSelectionCoupling.variance (a 0) (a 1)).toNNReal).map id,inferInstance⟩ := by
    apply Subtype.ext
    change normal.map (fun x : E ↦ ⟪x,a⟫) = (gaussianReal 0 (HalfNormalSelectionCoupling.variance (a 0) (a 1)).toNNReal).map id
    rw [Measure.map_id]
    exact hmap
  rw [hh]
  apply H.tendsto.congr
  intro n
  apply Subtype.ext
  exact Measure.map_congr (ae_of_all _ fun ω ↦ (he n ω).symm)
/-- Joint Poisson square-mark path and the two actual Student bulk
scores under the half-normal truth. -/
theorem mark_vector_limit {b R : ℝ} (hb : 0<b) (hR : 0<R)
    (s : IIDSample P (Q b)) :
    let _ := markLaw_probability (b:=sqrt 2*b) hR
    TendstoInDistribution (fun n ω ↦
      (markPath s (mark R) n ω,normalizedScore s (score b) n ω))
      atTop id (fun _ ↦ P) ((markLaw (sqrt 2*b) R).prod normal) := by
  classical
  let B := sqrt 2*b
  have hB : 0<B := by positivity
  let _ := half_probability (v:=2) (by norm_num) hB
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (halfLaw 2 B))
  let _ := markLaw_probability (b:=B) hR
  have hpath := (mark_joint_limit hB hR s).continuous_comp continuous_fst
  have hp : TendstoInDistribution (markPath s (mark R)) atTop id (fun _ ↦ P) (markLaw B R) := by
    refine ⟨fun n ↦ hpath.forall_aemeasurable n,aemeasurable_id,?_⟩
    have h := hpath.tendsto
    have he : (⟨((markLaw B R).prod (gaussianReal 0 (2/B^2).toNNReal)).map (Prod.fst ∘ id),inferInstance⟩ : ProbabilityMeasure C(K,ℝ))=
      ⟨(markLaw B R).map id,inferInstance⟩ := by
      apply Subtype.ext
      change ((markLaw B R).prod (gaussianReal 0 (2/B^2).toNNReal)).map Prod.fst=(markLaw B R).map id
      simp [Measure.map_fst_prod]
    rw [he] at h
    exact h
  have hc : Continuous (halfDensity 2 B) := by unfold halfDensity; fun_prop
  have he : halfDensity 2 B 0=peak 2 B := by simp [halfDensity,Real.zero_rpow (by norm_num : (2:ℝ)≠0)]
  have edge : Edge.EdgeLaw (Q b) (peak 2 B) 1 := by
    rw [← he]
    exact Twopiece2PoissonWindows.half_density_edge hc
      (halfDensity_nonneg (by norm_num) hB) (by rw [he]; exact peak_pos (by norm_num) hB) _ rfl
  let f (n : ℕ) (x : ℝ) := if n=0 then 0 else mark R ((n:ℝ)*x)
  have hf (n : ℕ) (t : K) : Measurable (fun x ↦ f n x t) :=
    by by_cases hn : n=0 <;> simp only [f,hn,if_true,if_false]
       · exact measurable_const
       · exact (ContinuousMap.measurable_eval t).comp ((mark_cont R).measurable.comp (by fun_prop))
  have hz (n : ℕ) (x : ℝ) (hx : R/(n:ℝ)<x) : f n x=0 := by
    by_cases hn : n=0
    · simp [hn,f]
    · simp only [f,hn,if_false]
      exact mark_zero hR (by rw [mul_comm]; exact (div_lt_iff₀ (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))).mp hx)
  have hEq (n : ℕ) (ω : Ω) : HalfVectorCoupling.samplePath s f n ω=markPath s (mark R) n ω := by
    by_cases hn : n=0
    · subst n
      simp [HalfVectorCoupling.samplePath,markPath]
    · simp [HalfVectorCoupling.samplePath,markPath,f,hn]
  have hp' := hp.congr (fun n ↦ ae_of_all _ fun ω ↦ (hEq n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have H := HalfVectorCoupling.functional_coupling edge hR s f hf hz
    (score_measurable b) (score_memLp hb) ⟨markLaw B R,inferInstance⟩ ⟨normal,inferInstance⟩ hp' (vector_clt hb s)
  exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ congrArg (fun p ↦ (p,normalizedScore s (score b) n ω)) (hEq n ω)) (ae_of_all _ fun _ ↦ rfl)

end Sample
#print axioms mark_vector_limit
#print axioms vector_clt
end Asymptotics.HalfStudentNormalVector
end
