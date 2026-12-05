module

public import Asymptotics.Families.NIGContinuationIGConfinement
public import Asymptotics.Families.NIGContinuationIGMgf
public import Asymptotics.Basic.Gaussian
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace ENNReal NNReal
open Asymptotics.NIGContinuationIGLaw Asymptotics.NIGContinuationIGInformation
open Asymptotics.NIGContinuationIGConfinement Asymptotics.NIGContinuationIGMgf
namespace Asymptotics.NIGContinuationIGScoreMoments

abbrev V := EuclideanSpace ℝ (Fin 4)

noncomputable def score (h t x : ℝ) : V :=
  WithLp.toLp 2 ![shapeScore h t x,rateScore h t x,locationScore h t x,noiseScore h t x]

noncomputable def information (h t : ℝ) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ score h t x i) (fun x ↦ score h t x j) (law h t)

theorem projection_eq (h t x : ℝ) (v : V) :
    ⟪score h t x,v⟫_ℝ=projection h t (v 0) (v 1) (v 2) (v 3) x := by
  simp [score,projection,PiLp.inner_apply,Fin.sum_univ_four]

theorem score_measurable (h t : ℝ) : Measurable (score h t) := by
  unfold score
  apply (WithLp.measurable_toLp 2 (Fin 4→ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> dsimp [shapeScore,rateScore,locationScore,noiseScore] <;> fun_prop

theorem projected_memLp {h t : ℝ} (hh : 0<h) (ht : 0<t) (v : V) :
    MemLp (fun x ↦ ⟪score h t x,v⟫_ℝ) 2 (law h t) := by
  simp_rw [projection_eq]
  exact projection_memLp hh ht _ _ _ _

theorem coord_memLp {h t : ℝ} (hh : 0<h) (ht : 0<t) (i : Fin 4) :
    MemLp (fun x ↦ score h t x i) 2 (law h t) := by
  simpa [EuclideanSpace.inner_single_right] using projected_memLp hh ht (EuclideanSpace.single i 1)

theorem projected_mean {h t : ℝ} (hh : 0<h) (ht : 0<t) (v : V) :
    (∫ x,⟪score h t x,v⟫_ℝ ∂law h t)=0 := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have hm (i : Fin 4) : (∫ x,score h t x i ∂law h t)=0 := by
    obtain ⟨h1,h2,h3,h4⟩ := score_means hh ht
    fin_cases i <;> simp [score] <;> assumption
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((coord_memLp hh ht i).integrable (by norm_num)).mul_const (v i))]
  simp [integral_mul_const,hm]

theorem score_variance {h t : ℝ} (hh : 0<h) (ht : 0<t) (v : V) :
    Var[fun x ↦ ⟪score h t x,v⟫_ℝ;law h t]=
      ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information h t) v,v⟫_ℝ := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have hmem := coord_memLp hh ht
  rw [←covariance_self (projected_memLp hh ht v).aemeasurable,
    real_inner_comm v (Matrix.toEuclideanCLM (𝕜:=ℝ) (information h t) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (hmem i).mul_const (v i))
    (fun i ↦ (hmem i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {h t : ℝ} (hh : 0<h) (ht : 0<t) : (information h t).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  have hv : ¬ (v 0=0 ∧ v 1=0 ∧ v 2=0 ∧ v 3=0) := by
    intro H
    apply hx
    funext i
    fin_cases i <;> [exact H.1;exact H.2.1;exact H.2.2.1;exact H.2.2.2]
  have H := projection_variance_pos hh ht (v 0) (v 1) (v 2) (v 3) hv
  have H' : 0<Var[fun z ↦ ⟪score h t z,v⟫_ℝ;law h t] := by
    simpa only [projection_eq] using H
  rw [score_variance hh ht,real_inner_comm,Matrix.inner_toEuclideanCLM] at H'
  simpa [v] using H'

/-- The genuine four-coordinate positive-rate IG trace score satisfies
all Gaussian CLT moment conditions. The expected Hessian and uniform
likelihood expansion remain separate obligations. -/
theorem scoreMoments {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    ScoreMoments (law h t) (score h t) (information h t) :=
  ⟨information_posDef hh ht,score_measurable h t,projected_memLp hh ht,
    projected_mean hh ht,score_variance hh ht⟩

#print axioms scoreMoments
end Asymptotics.NIGContinuationIGScoreMoments
end
