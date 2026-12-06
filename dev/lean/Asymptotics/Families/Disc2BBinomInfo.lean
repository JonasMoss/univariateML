module

public import Asymptotics.Families.Disc2BBinomCellLAN
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.BetaBinomialPoissonEffective
import all Asymptotics.Face.NBinomUnconditional
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Families.Disc2BBinomNormalizer
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2BBinomInfo
open BetaBinomialPoissonEffective (C1 C2 C3)
open Disc2BBinomWeightTaylor (U V)
open Disc2BBinomPoissonExpansion (X Y)
open Disc2BBinomNormalizer (Amean Bmean)
local notation "E" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (n:=Fin 3) (𝕜:=ℝ)

noncomputable def truth (μ : ℝ) : E := WithLp.toLp 2 ![μ,0,0]
noncomputable def score (μ : ℝ) (k : ℕ) : E :=
  WithLp.toLp 2 ![C1 μ k/μ,C2 μ k/2,-C3 μ k/3]
noncomputable def Jmat (μ : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  Matrix.diagonal ![μ⁻¹,μ^2/2,2*μ^3/3]

theorem posDef {μ : ℝ} (hμ : 0<μ) : (Jmat μ).PosDef := by
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> simp <;> positivity

theorem information_inner (μ : ℝ) (x y : E) :
    ⟪op (Jmat μ) x,y⟫_ℝ=μ⁻¹*x 0*y 0+μ^2/2*x 1*y 1+2*μ^3/3*x 2*y 2 := by
  rw [real_inner_comm,inner_toEuclideanCLM]
  simp [Jmat,Matrix.mulVec_diagonal,dotProduct,Fin.sum_univ_succ]
  ring

theorem poly6_integrable (r : ℝ≥0) (a b c d e f g : ℝ) :
    Integrable (fun k : ℕ ↦ a*(k:ℝ)^6+b*(k:ℝ)^5+c*(k:ℝ)^4+d*(k:ℝ)^3+e*(k:ℝ)^2+f*k+g)
      (poissonMeasure r) := by
  have h1 : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure r) := by simpa using Face.NBinom.integrable_power r 1
  have h6 := (Face.NBinom.integrable_power r 6).const_mul a
  have h5 := (Face.NBinom.integrable_power r 5).const_mul b
  have h4 := (Face.NBinom.integrable_power r 4).const_mul c
  have h3 := (Face.NBinom.integrable_power r 3).const_mul d
  have h2 := (Face.NBinom.integrable_power r 2).const_mul e
  exact (((((h6.add h5).add h4).add h3).add h2).add (h1.const_mul f)).add (integrable_const g)


theorem score_poly {μ : ℝ} (hμ : 0<μ) (v : E) (k : ℕ) :
    ⟪score μ k,v⟫_ℝ =
      let a := -v 2/3
      let b := v 1/2+(μ+1)*v 2
      let c := v 0/μ-(2*μ+1)*v 1/2-(3*μ^2+3*μ+2)*v 2/3
      let d := -v 0+μ^2*v 1/2+μ^3*v 2/3
      a*(k:ℝ)^3+b*(k:ℝ)^2+c*k+d := by
  rw [PiLp.inner_apply,Fin.sum_univ_succ,Fin.sum_univ_two]
  simp [score,Fin.sum_univ_succ]
  unfold C1 C2 C3
  field_simp [hμ.ne']
  ring

theorem score_squared {μ : ℝ} (hμ : 0<μ) (v : E) (k : ℕ) :
    ⟪score μ k,v⟫_ℝ^2 =
      let a := -v 2/3
      let b := v 1/2+(μ+1)*v 2
      let c := v 0/μ-(2*μ+1)*v 1/2-(3*μ^2+3*μ+2)*v 2/3
      let d := -v 0+μ^2*v 1/2+μ^3*v 2/3
      a^2*(k:ℝ)^6+2*a*b*(k:ℝ)^5+(b^2+2*a*c)*(k:ℝ)^4+
        (2*a*d+2*b*c)*(k:ℝ)^3+(c^2+2*b*d)*(k:ℝ)^2+2*c*d*k+d^2 := by
  rw [score_poly hμ]
  dsimp
  ring

theorem score_square_integrable {μ : ℝ} (hμ : 0<μ) (v : E) :
    MemLp (fun k ↦ ⟪score μ k,v⟫_ℝ) 2 (poissonMeasure μ.toNNReal) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).2
  simp_rw [score_squared hμ]
  exact poly6_integrable _ _ _ _ _ _ _ _

theorem score_centered {μ : ℝ} (hμ : 0<μ) (v : E) :
    (∫ k,⟪score μ k,v⟫_ℝ ∂poissonMeasure μ.toNNReal)=0 := by
  simp_rw [score_poly hμ]
  convert Face.NBinom.poly_integral μ.toNNReal 0 (-v 2/3) (v 1/2+(μ+1)*v 2)
    (v 0/μ-(2*μ+1)*v 1/2-(3*μ^2+3*μ+2)*v 2/3) (-v 0+μ^2*v 1/2+μ^3*v 2/3) using 1
  · simp
  · rw [Real.coe_toNNReal _ hμ.le]
    field_simp [hμ.ne']
    ring

theorem score_variance {μ : ℝ} (hμ : 0<μ) (v : E) :
    Var[fun k ↦ ⟪score μ k,v⟫_ℝ;poissonMeasure μ.toNNReal]=⟪op (Jmat μ) v,v⟫_ℝ := by
  rw [variance_eq_integral Measurable.of_discrete.aemeasurable,score_centered hμ]
  simp_rw [sub_zero,score_squared hμ]
  rw [BetaBinomialPoissonEffective.polynomial_integral,Real.coe_toNNReal _ hμ.le,information_inner]
  field_simp [hμ.ne']
  ring

theorem score_moments {μ : ℝ} (hμ : 0<μ) :
    ScoreMoments (poissonMeasure μ.toNNReal) (score μ) (Jmat μ) :=
  ⟨posDef hμ,Measurable.of_discrete,score_square_integrable hμ,score_centered hμ,score_variance hμ⟩

theorem score_clt {μ : ℝ} (hμ : 0<μ) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (poissonMeasure μ.toNNReal)) :
    TendstoInDistribution (normalizedScore s (score μ)) atTop (op (Jmat μ) : E → E)
      (fun _ ↦ P) (multivariateGaussian 0 (Jmat μ)⁻¹) := by
  exact FaceHessianCommon.score_clt (g:=fun k _ ↦ score μ k) (p:=truth μ) (score_moments hμ) s


/-- Charlier expansion of the first log-weight term. -/
theorem U_eq (m d s : ℝ) (k : ℕ) :
    U m d s k=d*(C2 m k-m^2)/2-s*(C3 m k+m^3)/3 := by
  induction k with
  | zero => unfold U C2 C3; simp
  | succ k ih =>
    unfold U at ih ⊢
    rw [Finset.sum_range_succ,ih]
    unfold C2 C3 X Y
    push_cast
    ring

noncomputable def S (p : ℕ) (k : ℕ) := ∑ j∈Finset.range k,(j:ℝ)^p

theorem S0 (k : ℕ) : S 0 k=k := by simp [S]
theorem S1 (k : ℕ) : S 1 k=(k:ℝ)*((k:ℝ)-1)/2 := by simp [S,Face.NBinom.sum_counts]
theorem S2 (k : ℕ) : S 2 k=(k:ℝ)*((k:ℝ)-1)*(2*k-1)/6 := Face.NBinom.sum_squares k
theorem S3 (k : ℕ) : S 3 k=(k:ℝ)^2*((k:ℝ)-1)^2/4 := by
  induction k with
  | zero => simp [S]
  | succ k ih => unfold S at ih ⊢; rw [Finset.sum_range_succ,ih]; push_cast; ring

theorem S4 (k : ℕ) : S 4 k=(k:ℝ)*((k:ℝ)-1)*(2*k-1)*(3*(k:ℝ)^2-3*k-1)/30 := by
  induction k with
  | zero => simp [S]
  | succ k ih => unfold S at ih ⊢; rw [Finset.sum_range_succ,ih]; push_cast; ring

noncomputable def vc (m d s : ℝ) : Fin 5→ℝ :=
  ![(m*d+m^2*s)^2/2,-(m*d+m^2*s)*m*s,
    (m*s)^2/2-(d+(m+1)*s)^2/2,(d+(m+1)*s)*s,-s^2/2]

theorem V_eq (m d s : ℝ) (k : ℕ) :
    V m d s k=∑ i : Fin 5,vc m d s i*S i.val k := by
  unfold V
  simp only [S,Finset.mul_sum]
  rw [Finset.sum_comm]
  apply Finset.sum_congr rfl
  intro j hj
  unfold vc X Y
  simp [Fin.sum_univ_succ]
  ring

theorem S_integrable (m : ℝ≥0) (i : Fin 5) : Integrable (S i.val) (poissonMeasure m) := by
  fin_cases i
  · convert Face.NBinom.integrable_power m 1 using 1
    funext k; simp [S0]
  · convert Face.NBinom.poly_integrable m 0 0 (1/2) (-1/2) 0 using 1
    ext k; rw [S1]; ring
  · convert Face.NBinom.poly_integrable m 0 (1/3) (-1/2) (1/6) 0 using 1
    ext k; rw [S2]; ring
  · convert Face.NBinom.poly_integrable m (1/4) (-1/2) (1/4) 0 0 using 1
    ext k; rw [S3]; ring
  · convert poly6_integrable m 0 (1/5) (-1/2) (1/3) 0 (-1/30) 0 using 1
    ext k; rw [S4]; ring

noncomputable def Smean (m : ℝ) : Fin 5→ℝ :=
  ![m,m^2/2,m^3/3+m^2/2,m^4/4+m^3+m^2/2,
    m^5/5+3*m^4/2+7*m^3/3+m^2/2]

theorem Smean_eq {m : ℝ} (hm : 0<m) (i : Fin 5) :
    (∫ k,S i.val k ∂poissonMeasure m.toNNReal)=Smean m i := by
  fin_cases i
  · simp_rw [S0]
    rw [(Face.NBinom.poisson_raw_moments m.toNNReal).1,Real.coe_toNNReal _ hm.le]
    rfl
  · have he : S 1=fun k : ℕ ↦ 0*(k:ℝ)^4+0*(k:ℝ)^3+(1/2)*(k:ℝ)^2+(-1/2)*k+0 := by ext k; rw [S1]; ring
    change (∫ k,S 1 k ∂poissonMeasure m.toNNReal)=_
    rw [he,Face.NBinom.poly_integral,Real.coe_toNNReal _ hm.le]
    dsimp [Smean]; ring
  · have he : S 2=fun k : ℕ ↦ 0*(k:ℝ)^4+(1/3)*(k:ℝ)^3+(-1/2)*(k:ℝ)^2+(1/6)*k+0 := by ext k; rw [S2]; ring
    change (∫ k,S 2 k ∂poissonMeasure m.toNNReal)=_
    rw [he,Face.NBinom.poly_integral,Real.coe_toNNReal _ hm.le]
    dsimp [Smean]; ring
  · have he : S 3=fun k : ℕ ↦ (1/4)*(k:ℝ)^4+(-1/2)*(k:ℝ)^3+(1/4)*(k:ℝ)^2+0*k+0 := by ext k; rw [S3]; ring
    change (∫ k,S 3 k ∂poissonMeasure m.toNNReal)=_
    rw [he,Face.NBinom.poly_integral,Real.coe_toNNReal _ hm.le]
    dsimp [Smean]; ring
  · have he : S 4=fun k : ℕ ↦ 0*(k:ℝ)^6+(1/5)*(k:ℝ)^5+(-1/2)*(k:ℝ)^4+(1/3)*(k:ℝ)^3+0*(k:ℝ)^2+(-1/30)*k+0 := by ext k; rw [S4]; ring
    change (∫ k,S 4 k ∂poissonMeasure m.toNNReal)=_
    rw [he,BetaBinomialPoissonEffective.polynomial_integral,Real.coe_toNNReal _ hm.le]
    dsimp [Smean]; ring

theorem V_integrable (m d s : ℝ) : Integrable (V m d s) (poissonMeasure m.toNNReal) := by
  rw [show V m d s=(fun k ↦ ∑ i : Fin 5,vc m d s i*S i.val k) from funext (V_eq m d s)]
  exact integrable_finsetSum _ (fun i _ ↦ (S_integrable _ i).const_mul _)

theorem Vmean_eq {m : ℝ} (hm : 0<m) (d s : ℝ) :
    (∫ k,V m d s k ∂poissonMeasure m.toNNReal)=∑ i : Fin 5,vc m d s i*Smean m i := by
  simp_rw [V_eq]
  rw [integral_finsetSum _ (fun i _ ↦ (S_integrable _ i).const_mul _)]
  simp_rw [integral_const_mul,Smean_eq hm]

theorem U_projection {m : ℝ} (hm : 0<m) (d s : ℝ) (k : ℕ) :
    U m d s k=⟪score m k,WithLp.toLp 2 ![(0:ℝ),d,s]⟫_ℝ-(d*m^2/2+s*m^3/3) := by
  rw [U_eq]
  simp [score,PiLp.inner_apply,Fin.sum_univ_succ]
  ring

theorem U_memLp {m : ℝ} (hm : 0<m) (d s : ℝ) : MemLp (U m d s) 2 (poissonMeasure m.toNNReal) := by
  rw [show U m d s=(fun k ↦ ⟪score m k,WithLp.toLp 2 ![(0:ℝ),d,s]⟫_ℝ-(d*m^2/2+s*m^3/3)) from funext (U_projection hm d s)]
  exact (score_square_integrable hm _).sub (memLp_const _)

theorem base_expectation {m : ℝ} (hm : 0<m) {f : ℕ→ℝ}
    (hf : Integrable f (poissonMeasure m.toNNReal)) :
    ∑' k,Disc2BBinomWeightTaylor.base m k*f k/exp m=∫ k,f k ∂poissonMeasure m.toNNReal := by
  apply HasSum.tsum_eq
  convert DiscreteCommon.hasSum_integral_mass _ (fun k ↦ rfl) hf using 1
  funext k
  rw [poissonMeasure_real_singleton,Real.coe_toNNReal _ hm.le,exp_neg]
  unfold Disc2BBinomWeightTaylor.base
  ring

theorem Amean_eq {m : ℝ} (hm : 0<m) (d s : ℝ) :
    Amean m d s= -(d*m^2/2+s*m^3/3) := by
  unfold Amean
  rw [base_expectation hm ((U_memLp hm d s).integrable (by norm_num))]
  simp_rw [U_projection hm]
  rw [integral_sub ((score_square_integrable hm _).integrable (by norm_num)) (integrable_const _),
    score_centered hm,integral_const,probReal_univ,one_smul,zero_sub]

theorem Bmean_eq {m : ℝ} (hm : 0<m) (d s : ℝ) :
    Bmean m d s-(Amean m d s)^2/2=
      (∑ i : Fin 5,vc m d s i*Smean m i)+m^2*d^2/4+m^3*s^2/3 := by
  have hU := U_memLp hm d s
  have hU2 : Integrable (fun k ↦ (U m d s k)^2) (poissonMeasure m.toNNReal) :=
    (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mp hU
  have hV := V_integrable m d s
  have hA : Amean m d s=∫ k,U m d s k ∂poissonMeasure m.toNNReal := base_expectation hm (hU.integrable (by norm_num))
  have hB : Bmean m d s=(∫ k,(U m d s k)^2 ∂poissonMeasure m.toNNReal)/2+
      ∫ k,V m d s k ∂poissonMeasure m.toNNReal := by
    unfold Bmean
    have hi : Integrable (fun k ↦ (U m d s k)^2/2+V m d s k) (poissonMeasure m.toNNReal) := (hU2.div_const 2).add hV
    rw [base_expectation hm hi,integral_add (hU2.div_const 2) hV,integral_div]
  have hvar : Var[U m d s;poissonMeasure m.toNNReal]=m^2*d^2/2+2*m^3*s^2/3 := by
    rw [show U m d s=(fun k ↦ ⟪score m k,WithLp.toLp 2 ![(0:ℝ),d,s]⟫_ℝ-(d*m^2/2+s*m^3/3)) from funext (U_projection hm d s)]
    rw [variance_sub_const Measurable.of_discrete.aestronglyMeasurable,score_variance hm,information_inner]
    simp
    ring
  rw [variance_eq_sub hU] at hvar
  change (∫ k,(U m d s k)^2 ∂poissonMeasure m.toNNReal)-(∫ k,U m d s k ∂poissonMeasure m.toNNReal)^2=_ at hvar
  rw [hB,hA,Vmean_eq hm]
  linarith only [hvar]


#print axioms Bmean_eq
#print axioms score_moments
#print axioms score_clt
end Asymptotics.Disc2BBinomInfo
end
