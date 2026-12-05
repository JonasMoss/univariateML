module

public import Asymptotics.Families.ShiftedGompertzConfine
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.Coordinates
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Held-rate shifted Gompertz at zero shape -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ShiftedGompertzHeldFace

noncomputable section

open ShiftedGompertz Asymptotics.Face Asymptotics.FaceHessianCommon

local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def T (b x : ℝ) : ℝ := Real.exp (-b*max x 0)

theorem T_bounds {b : ℝ} (hb : 0 < b) (x : ℝ) : 0 < T b x ∧ T b x ≤ 1 :=
  ⟨Real.exp_pos _,Real.exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) (le_max_right _ _))⟩

theorem T_continuous (b : ℝ) : Continuous (T b) := by unfold T; fun_prop

def D (b x : ℝ) := 1-T b x
def A (b x : ℝ) (z : U) := 1+z 0*D b x

def L (b x : ℝ) (z : U) := -(z 0)*T b x+Real.log (A b x z)

def score (b x : ℝ) (z : U) : U :=
  Held.scalar (-T b x+D b x/A b x z)

def curvature (b x : ℝ) (z : U) : ℝ := -(D b x/A b x z)^2
def H (b x : ℝ) (z : U) : U →L[ℝ] U := curvature b x z • ContinuousLinearMap.id ℝ U

theorem A_lower {b : ℝ} (hb : 0 < b) (x : ℝ) {z : U} (hz : -(1/2:ℝ) ≤ z 0) :
    1/2 ≤ A b x z := by
  have ht := T_bounds hb x
  have hd : 0 ≤ D b x := by unfold D; linarith
  have hd' : D b x ≤ 1 := by unfold D; linarith
  unfold A
  nlinarith [mul_le_mul_of_nonneg_right hz hd]

theorem log_derivative {b : ℝ} (hb : 0 < b) (x : ℝ) {z : U} (hz : -(1/2:ℝ) ≤ z 0) :
    HasFDerivAt (L b x) (innerSL ℝ (score b x z)) z := by
  have ha : A b x z ≠ 0 := ne_of_gt (lt_of_lt_of_le (by norm_num) (A_lower hb x hz))
  have h := (((pr 0).hasFDerivAt (x:=z)).neg.mul_const (T b x)).add
    ((((pr 0).hasFDerivAt (x:=z)).mul_const (D b x)).const_add 1 |>.log ha)
  convert h using 1
  · funext q; simp [L,A]
  · ext v
    simp [score,Held.scalar,PiLp.inner_apply,Fin.sum_univ_one,Real.inner_apply,A,div_eq_mul_inv]
    ring

theorem score_derivative {b : ℝ} (hb : 0 < b) (x : ℝ) {z : U} (hz : -(1/2:ℝ) ≤ z 0) :
    HasFDerivAt (score b x) (H b x z) z := by
  have ha : A b x z ≠ 0 := ne_of_gt (lt_of_lt_of_le (by norm_num) (A_lower hb x hz))
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  have hi : i=0 := Subsingleton.elim _ _
  subst i
  apply HasFDerivAt.hasFDerivWithinAt
  have hA := (((pr 0).hasFDerivAt (x:=z)).mul_const (D b x)).const_add 1
  have h := ((hasDerivAt_inv ha).comp_hasFDerivAt z hA).const_mul
    (D b x) |>.const_add (-T b x)
  convert h using 1
  · funext q
    simp [score,Held.scalar,div_eq_mul_inv,A,add_comm]
  · ext v
    simp [H,curvature,ContinuousLinearMap.comp_apply,smul_eq_mul]
    field_simp [ha]

theorem H_continuous {b : ℝ} (hb : 0 < b) (x : ℝ) :
    ContinuousOn (H b x) {z : U | -(1/2:ℝ) ≤ z 0} := by
  intro z hz
  have ha : A b x z ≠ 0 := ne_of_gt (lt_of_lt_of_le (by norm_num) (A_lower hb x hz))
  apply ContinuousAt.continuousWithinAt
  unfold H curvature A
  unfold A at ha
  fun_prop (disch := assumption)

theorem H_measurable (b : ℝ) (z : U) : Measurable (fun x ↦ H b x z) := by
  unfold H curvature A D T
  fun_prop

theorem H_bound {b : ℝ} (hb : 0 < b) (x : ℝ) {z : U} (hz : -(1/2:ℝ) ≤ z 0) :
    ‖H b x z‖ ≤ 4 := by
  have ha := A_lower hb x hz
  have hd : 0 ≤ D b x ∧ D b x ≤ 1 := by have h := T_bounds hb x; unfold D; constructor <;> linarith
  have hd' : 0 ≤ D b x/A b x z := div_nonneg hd.1 (by linarith)
  have hle : D b x/A b x z ≤ 2 := (div_le_iff₀ (by linarith)).mpr (by linarith)
  rw [H,norm_smul,ContinuousLinearMap.norm_id, mul_one,curvature,Real.norm_eq_abs,abs_neg,abs_of_nonneg (sq_nonneg _)]
  nlinarith [pow_le_pow_left₀ hd' hle 2]

def point : InteriorPoint U := ⟨univ,isOpen_univ,0,mem_univ _⟩

theorem law_probability_zero {b : ℝ} (hb : 0 < b) : IsProbabilityMeasure (law (b,0)) :=
  law_probability ⟨hb,le_rfl⟩

def localLikelihood {b : ℝ} (hb : 0 < b) :
    LocalLikelihood (ν:=law (b,0)) point (L b) (score b) (H b) := by
  letI := law_probability_zero hb
  have hnear (z : U) (hz : z ∈ Metric.closedBall (0:U) (1/2)) : -(1/2:ℝ) ≤ z 0 := by
    have hz' : ‖z‖ ≤ (1/2:ℝ) := by simpa [Metric.mem_closedBall,dist_zero_right] using hz
    have hh := (PiLp.norm_apply_le z 0).trans hz'
    exact (abs_le.mp (by simpa [Real.norm_eq_abs] using hh)).1
  refine ⟨1/2,by norm_num,subset_univ _,fun x z hz ↦ log_derivative hb x (hnear z hz),
    fun x z hz ↦ score_derivative hb x (hnear z hz),fun x ↦ (H_continuous hb x).mono hnear,
    fun z _ ↦ H_measurable b z,fun _ ↦ 4,integrable_const _,fun x z hz ↦ H_bound hb x (hnear z hz)⟩

theorem T_moment {b : ℝ} (hb : 0 < b) (j : ℕ) :
    (∫ x, (T b x)^j ∂law (b,0)) = 1/((j:ℝ)+1) := by
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (measurable_logDensity (b,0)).exp.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul]
  have he : (∫ x in Ioi (0:ℝ), Real.exp (logDensity x (b,0))*(T b x)^j) =
      ∫ x in Ioi (0:ℝ), b*Real.exp (-(((j:ℝ)+1)*b)*x) := by
    apply setIntegral_congr_fun measurableSet_Ioi
    intro x hx
    have hx' : 0 ≤ x := (show 0 < x from hx).le
    simp [logDensity,T,max_eq_left hx',Real.exp_sub,Real.exp_log hb]
    rw [← Real.exp_nat_mul]
    rw [div_eq_mul_inv,← Real.exp_neg, mul_assoc,← Real.exp_add]
    congr 2
    ring
  rw [he,MeasureTheory.integral_const_mul,integral_exp_mul_Ioi (neg_neg_of_pos (mul_pos (by positivity : 0 < (j:ℝ)+1) hb))]
  simp only [mul_zero,Real.exp_zero,neg_div_neg_eq,one_div]
  field_simp

theorem T_memLp {b : ℝ} (hb : 0 < b) : MemLp (T b) 2 (law (b,0)) := by
  letI := law_probability_zero hb
  apply (memLp_two_iff_integrable_sq (T_continuous b).aestronglyMeasurable).mpr
  apply (integrable_const (1:ℝ)).mono' ((T_continuous b).pow 2).aestronglyMeasurable
  filter_upwards with x
  rw [Real.norm_eq_abs,abs_of_nonneg (sq_nonneg _)]
  change (T b x)^2 ≤ 1
  simpa using pow_le_pow_left₀ (T_bounds hb x).1.le (T_bounds hb x).2 2

theorem score_zero (b x : ℝ) : score b x 0 = Held.scalar (1-2*T b x) := by
  ext i
  simp [score,A,D,Held.scalar]
  ring

theorem scalar_score_mean {b : ℝ} (hb : 0 < b) :
    (∫ x,1-2*T b x ∂law (b,0)) = 0 := by
  letI := law_probability_zero hb
  rw [integral_sub (integrable_const _) (((T_memLp hb).integrable (by norm_num)).const_mul _),
    integral_const,MeasureTheory.integral_const_mul,(show (∫ x,T b x ∂law (b,0))=1/2 from by have hh := T_moment hb 1; norm_num at hh ⊢; exact hh)]
  norm_num

theorem scalar_score_square {b : ℝ} (hb : 0 < b) :
    (∫ x,(1-2*T b x)^2 ∂law (b,0)) = 1/3 := by
  letI := law_probability_zero hb
  have h1 := (T_memLp hb).integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq (T_continuous b).aestronglyMeasurable).mp (T_memLp hb)
  simp_rw [show ∀ t : ℝ, (1-2*t)^2=1-4*t+4*t^2 by intro; ring]
  change (∫ x,(fun x : ℝ ↦ 1-4*T b x) x+(fun x : ℝ ↦ 4*(T b x)^2) x ∂law (b,0)) = _
  rw [integral_add (f := fun x : ℝ ↦ 1-4*T b x) ((integrable_const (1:ℝ)).sub (h1.const_mul (4:ℝ))) (h2.const_mul (4:ℝ)),
    integral_sub (integrable_const _) (h1.const_mul _),integral_const,MeasureTheory.integral_const_mul,
    MeasureTheory.integral_const_mul,(show (∫ x,T b x ∂law (b,0))=1/2 from by have hh := T_moment hb 1; norm_num at hh ⊢; exact hh),T_moment hb 2]
  norm_num

def information : Matrix (Fin 1) (Fin 1) ℝ := !![1/3]

theorem information_posDef : information.PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    fin_cases i; fin_cases j
    simp [information,Matrix.conjTranspose_apply]
  · intro x hx
    have hx0 : x 0 ≠ 0 := by
      intro he
      apply hx
      funext i
      fin_cases i
      exact he
    simp [information,dotProduct,Matrix.mulVec,Fin.sum_univ_one]
    nlinarith [sq_pos_of_ne_zero hx0]

theorem scalar_score_memLp {b : ℝ} (hb : 0 < b) :
    MemLp (fun x ↦ 1-2*T b x) 2 (law (b,0)) := by
  letI := law_probability_zero hb
  exact (memLp_const _).sub ((T_memLp hb).const_mul _)

theorem scoreMoments {b : ℝ} (hb : 0 < b) :
    ScoreMoments (law (b,0)) (fun x ↦ score b x 0) information := by
  letI := law_probability_zero hb
  have hproj (v : U) (x : ℝ) : ⟪score b x 0,v⟫_ℝ = (1-2*T b x)*v 0 := by
    simp [score_zero,Held.scalar,PiLp.inner_apply,Fin.sum_univ_one,Real.inner_apply]
    ring
  refine ⟨information_posDef,?_,?_,?_,?_⟩
  · simp_rw [score_zero]
    exact Held.measurable_scalar.comp (by unfold T; fun_prop)
  · intro v
    simp_rw [hproj]
    exact (scalar_score_memLp hb).mul_const _
  · intro v
    simp_rw [hproj]
    rw [MeasureTheory.integral_mul_const,scalar_score_mean hb,zero_mul]
  · intro v
    simp_rw [hproj]
    rw [variance_mul_const,variance_eq_sub ((scalar_score_memLp hb))]
    simp only [Pi.pow_apply]
    rw [scalar_score_square hb,scalar_score_mean hb]
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [information,Matrix.mulVec,dotProduct,Fin.sum_univ_one]
    ring

theorem mean_H {b : ℝ} (hb : 0 < b) :
    (∫ x,H b x 0 ∂law (b,0)) = -op information := by
  letI := law_probability_zero hb
  have h1 := (T_memLp hb).integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq (T_continuous b).aestronglyMeasurable).mp (T_memLp hb)
  have he (x : ℝ) : curvature b x 0 = -1+2*T b x-(T b x)^2 := by
    simp [curvature,A,D]
    ring
  have hI : (∫ x,curvature b x 0 ∂law (b,0)) = -(1/3) := by
    simp_rw [he]
    change (∫ x,(fun x : ℝ ↦ -1+2*T b x) x-(fun x : ℝ ↦ (T b x)^2) x ∂law (b,0)) = _
    rw [integral_sub (f:=fun x : ℝ ↦ -1+2*T b x) ((integrable_const (-1:ℝ)).add (h1.const_mul (2:ℝ))) h2,
      integral_add (integrable_const _) (h1.const_mul _),
      integral_const,MeasureTheory.integral_const_mul,(show (∫ x,T b x ∂law (b,0))=1/2 from by have hh := T_moment hb 1; norm_num at hh ⊢; exact hh),T_moment hb 2]
    norm_num
  unfold H
  rw [integral_smul_const,hI]
  ext v i
  fin_cases i
  simp [information,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_one,smul_eq_mul]

theorem concave_L {b : ℝ} (hb : 0 < b) (x : ℝ) :
    ConcaveOn ℝ (coordinateDomain (0:Fin 1)) (L b x) := by
  refine ⟨coordinateDomain_convex 0,?_⟩
  intro z hz w hw a c ha hc hac
  have hA (z : U) (hz : z ∈ coordinateDomain (0:Fin 1)) : 0 < A b x z :=
    lt_of_lt_of_le (by norm_num) (A_lower hb x (by have : 0≤z 0 := hz; linarith))
  have hlog := strictConcaveOn_log_Ioi.concaveOn.2 (show A b x z ∈ Ioi 0 from hA z hz)
    (show A b x w ∈ Ioi 0 from hA w hw) ha hc hac
  have he : A b x (a • z+c • w) = a*A b x z+c*A b x w := by
    simp [A,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
    nlinarith
  simp only [smul_eq_mul] at hlog
  simp only [L,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,he]
  linarith

theorem joint_measurable (b : ℝ) : Measurable (fun z : ℝ × U ↦ L b z.1 z.2) := by
  unfold L A D T
  fun_prop

theorem likelihood_eq (b x : ℝ) (z : U) :
    L b x z = clippedLog x (b,z 0)-(Real.log b-b*max x 0) := by
  simp [L,clippedLog,logDensity,A,D,T]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mle_limit_face {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law (b,0))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L b) (coordinateDomain (0:Fin 1)) m) :
    let I := matrixInformation information_posDef
    let a := argmax (C:=tangent (coordinateDomain (0:Fin 1)) (0:U)) isClosed_closure
      (zero_mem_tangent _ _ (show (0:U) ∈ coordinateDomain (0:Fin 1) by simp [coordinateDomain])) I
    Consistent P m.estimate 0 ∧
      TendstoInDistribution (rootNError m.estimate 0) atTop
        (a ∘ (op information : U → U)) (fun _ ↦ P) (multivariateGaussian 0 information⁻¹) :=
  coordinate_limit (localLikelihood hb) (scoreMoments hb) (mean_H hb)
    s 0 rfl (concave_L hb) (joint_measurable b) m hm

theorem profile_lr {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law (b,0))) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L b) (coordinateDomain (0:Fin 1)) m)
    (hf : MaximizesInProbability s (L b) (coordinateNull (0:Fin 1)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L b) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L b) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw :=
  coordinate_lr (localLikelihood hb) (scoreMoments hb) (mean_H hb)
    s 0 rfl (concave_L hb) (joint_measurable b) m f hm hf

end
end Asymptotics.ShiftedGompertzHeldFace
end
