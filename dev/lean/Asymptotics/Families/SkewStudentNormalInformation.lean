module

public import Asymptotics.Families.SkewStudentNormalCDF
public import Asymptotics.Families.SkewNormalInteriorMoments
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.SkewStudentNormalInformation

open Singular.SkewNormal (directDomain millsRatio millsRatio_linear_bound)
open SkewNormalInterior (law z)
open SkewStudentNormalCDF (shapeScore)
open UnivariateML.SkewLSGaussian (φ Φ phi_pos cdf_pos)
local notation "N" => SkewNormalInterior.V
local notation "V" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)

noncomputable def coord (p : N) (x : ℝ) (j : Fin 4) : ℝ :=
  Fin.lastCases (shapeScore (p 2) (z x p)) (fun i : Fin 3 ↦ SkewNormalInterior.scoreCoord x p i) j

noncomputable def score (p : N) (x : ℝ) : V := WithLp.toLp 2 (fun j ↦ coord p x j)

theorem shape_continuous (α : ℝ) : Continuous (shapeScore α) := by
  have h : Continuous (fun y ↦ millsRatio (α*y)) :=
    SkewNormalInterior.mills_continuous.comp (continuous_const.mul continuous_id)
  change Continuous (fun y ↦ (y^4-2*y^2-1)/4+
    millsRatio (α*y)*(α*y*(1-(2+α^2)*y^2)/4))
  fun_prop

theorem coord_continuous (p : N) (j : Fin 4) : Continuous (fun x ↦ coord p x j) := by
  refine Fin.lastCases ?_ (fun i ↦ ?_) j
  · exact (shape_continuous (p 2)).comp ((continuous_id.sub continuous_const).div_const _)
  · simpa [coord] using SkewNormalInterior.scoreCoord_continuous p i

theorem shape_bound {p : N} (hp : p∈directDomain) :
    ∃ C>0,∀ x, |shapeScore (p 2) (z x p)|≤C*(1+|x|)^4 := by
  obtain ⟨B,hB,hM⟩ := millsRatio_linear_bound
  have hσ : 0<p 1 := hp
  let A := (1+|p 0|)/p 1
  have hA : 0<A := div_pos (by positivity) hp
  let D := |p 2| * A
  have hD : 0≤D := by dsimp [D]; positivity
  let C := (A^4+2*A^2+1+B*(1+D)*D*(1+(2+(p 2)^2)*A^2))/4
  refine ⟨C,by dsimp [C]; positivity,fun x ↦ ?_⟩
  let W := 1+|x|
  have hW : 1≤W := by dsimp [W]; linarith [abs_nonneg x]
  have hW0 : 0≤W := zero_le_one.trans hW
  have hz : |z x p|≤A*W := by
    unfold z
    rw [abs_div,abs_of_pos (show 0<p 1 from hp)]
    apply (div_le_iff₀ hp).2
    dsimp [A,W]
    field_simp [hσ.ne']
    nlinarith [abs_sub x (p 0),mul_nonneg (abs_nonneg x) (abs_nonneg (p 0))]
  have hu : |p 2*z x p|≤D*W := by
    rw [abs_mul]
    exact (mul_le_mul_of_nonneg_left hz (abs_nonneg _)).trans_eq (by dsimp [D]; ring)
  have hm : |millsRatio (p 2*z x p)|≤B*(1+D)*W := by
    have hh := mul_le_mul_of_nonneg_left hu hB.le
    have h' := hM (p 2*z x p)
    nlinarith only [hh,h',mul_le_mul_of_nonneg_left hW hB.le]
  have hz2 := pow_le_pow_left₀ (abs_nonneg _) hz 2
  rw [sq_abs,mul_pow] at hz2
  have hz4 := pow_le_pow_left₀ (abs_nonneg _) hz 4
  rw [show |z x p|^4=(z x p)^4 by calc
    _ = (|z x p|^2)^2 := by ring
    _ = _ := by rw [sq_abs]; ring,mul_pow] at hz4
  have hW2 : 1≤W^2 := one_le_pow₀ hW
  have hW4 : 1≤W^4 := one_le_pow₀ hW
  have hW24 : W^2≤W^4 := pow_le_pow_right₀ hW (by norm_num)
  have hc : 0≤2+(p 2)^2 := by positivity
  have hpoly : |1-(2+(p 2)^2)*(z x p)^2|≤(1+(2+(p 2)^2)*A^2)*W^2 := by
    refine (abs_sub _ _).trans ?_
    rw [abs_one,abs_of_nonneg (mul_nonneg hc (sq_nonneg _))]
    nlinarith only [hW2,mul_le_mul_of_nonneg_left hz2 hc]
  have hp1 : |(z x p)^4-2*(z x p)^2-1|≤(A^4+2*A^2+1)*W^4 := by
    refine (abs_sub _ _).trans ((add_le_add (abs_sub _ _) le_rfl).trans ?_)
    rw [abs_one,abs_of_nonneg (by positivity : 0≤(z x p)^4),
      abs_of_nonneg (by positivity : 0≤2*(z x p)^2)]
    nlinarith only [hz4,hz2,hW4,mul_le_mul_of_nonneg_left hW24 (show 0≤A^2 by positivity)]
  have hM' := mul_le_mul hm hu (abs_nonneg _) (by positivity)
  have hC' := mul_le_mul hM' hpoly (abs_nonneg _) (by positivity)
  change |((z x p)^4-2*(z x p)^2-1)/4+
    millsRatio (p 2*z x p)*(p 2*z x p*(1-(2+(p 2)^2)*(z x p)^2)/4)|≤C*W^4
  refine (abs_add_le _ _).trans ?_
  rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<4),abs_mul,abs_div,
    abs_of_pos (by norm_num : (0:ℝ)<4),abs_mul]
  dsimp [C]
  nlinarith only [hp1,hC']

theorem shape_memLp {p : N} (hp : p∈directDomain) :
    MemLp (fun x ↦ shapeScore (p 2) (z x p)) 2 (law p) := by
  obtain ⟨C,hC,hb⟩ := shape_bound hp
  apply (memLp_two_iff_integrable_sq ((shape_continuous (p 2)).comp
    ((continuous_id.sub continuous_const).div_const _)).aestronglyMeasurable).2
  apply ((SkewNormalInterior.power_integrable hp 4).const_mul (256*C^2)).mono'
    (((shape_continuous (p 2)).comp ((continuous_id.sub continuous_const).div_const _)).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(shapeScore (p 2) (z x p))^2‖≤256*C^2*(1+x^8)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have h := pow_le_pow_left₀ (abs_nonneg _) (hb x) 2
  rw [sq_abs,mul_pow,← pow_mul] at h
  norm_num at h
  refine h.trans ?_
  have hW : (1+|x|)^8≤256*(1+x^8) := by
    by_cases h : |x|≤1
    · have hh := pow_le_pow_left₀ (by positivity : 0≤1+|x|) (show 1+|x|≤2 by linarith) 8
      norm_num at hh
      nlinarith [show 0≤x^8 by positivity]
    · have hh := pow_le_pow_left₀ (by positivity : 0≤1+|x|) (show 1+|x|≤2*|x| by linarith [le_of_not_ge h]) 8
      rw [mul_pow,show |x|^8=x^8 by calc
        _ = (|x|^2)^4 := by ring
        _ = _ := by rw [sq_abs]; ring] at hh
      norm_num at hh
      nlinarith
  nlinarith only [mul_le_mul_of_nonneg_left hW (sq_nonneg C)]


theorem shape_mean {p : N} (hp : p∈directDomain) :
    (∫ x,shapeScore (p 2) (z x p) ∂law p)=0 := by
  let α := p 2
  let F (y : ℝ) := 2*φ y*Φ (α*y)*shapeScore α y
  let q : N := WithLp.toLp 2 ![0,1,α]
  have hq : q∈directDomain := by norm_num [q,directDomain]
  have hI : Integrable F := by
    letI := SkewNormalInterior.probability hq
    have hi := (shape_memLp hq).integrable (by norm_num)
    have hh := (SkewNormalInterior.integrable_law_iff hq _).mp hi
    simpa [q,z,Singular.SkewNormal.density,F] using hh
  have hφ (y : ℝ) : φ (-y)=φ y := by
    rw [UnivariateML.SkewLSGaussian.phi_formula,UnivariateML.SkewLSGaussian.phi_formula,neg_sq]
  have hFpair (y : ℝ) : F y+F (-y)=2*φ y*((y^4-2*y^2-1)/4) := by
    unfold F shapeScore
    rw [show α*(-y)= -(α*y) by ring,hφ y,hφ (α*y),UnivariateML.SkewLSGaussian.cdf_reflect]
    have hc : Φ (α*y)≠0 := (cdf_pos _).ne'
    have hc' : 1-Φ (α*y)≠0 := (sub_pos.mpr (UnivariateML.SkewLSGaussian.cdf_lt_one _)).ne'
    field_simp [hc,hc'] <;> ring
  have hneg : (∫ y,F (-y))=∫ y,F y := by
    have h := Measure.integral_comp_mul_left F (-1)
    simpa [smul_eq_mul] using h
  have hIneg : Integrable (fun y ↦ F (-y)) := by
    simpa using hI.comp_mul_left' (R:=(-1:ℝ)) (by norm_num)
  have hG : (∫ y,φ y*((y^4-2*y^2-1)/4))=0 := by
    have h := Face.StudentT.score_mean 2
    rw [integral_gaussianReal_eq_integral_smul (by norm_num : (1:ℝ≥0)≠0)] at h
    simpa [φ,Face.StudentT.score,smul_eq_mul] using h
  have hh : (∫ y,F y)+(∫ y,F (-y))=0 := by
    rw [← integral_add hI hIneg]
    simp_rw [hFpair]
    have he : (fun y : ℝ ↦ 2*φ y*((y^4-2*y^2-1)/4))=fun y ↦ 2*(φ y*((y^4-2*y^2-1)/4)) := by funext y; ring
    rw [he,integral_const_mul,hG,mul_zero]
  have hF0 : (∫ y,F y)=0 := by linarith
  have hs : 0<p 1 := hp
  rw [SkewNormalInterior.integral_law hp]
  have he : (fun x ↦ Singular.SkewNormal.density x p*shapeScore (p 2) (z x p))=
      fun x ↦ (p 1)⁻¹*F ((x-p 0)/p 1) := by
    funext x
    unfold Singular.SkewNormal.density z F α
    ring
  rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ F (x/p 1)),
    Measure.integral_comp_div,abs_of_pos hs,smul_eq_mul,hF0,mul_zero,mul_zero]

theorem coord_memLp {p : N} (hp : p∈directDomain) (j : Fin 4) :
    MemLp (fun x ↦ coord p x j) 2 (law p) := by
  refine Fin.lastCases ?_ (fun i ↦ ?_) j
  · exact shape_memLp hp
  · simpa [coord] using SkewNormalInterior.scoreCoord_memLp hp i

theorem coord_mean {p : N} (hp : p∈directDomain) (j : Fin 4) :
    (∫ x,coord p x j ∂law p)=0 := by
  refine Fin.lastCases ?_ (fun i ↦ ?_) j
  · exact shape_mean hp
  · simpa [coord] using SkewNormalInterior.scoreCoord_mean hp i

theorem score_continuous (p : N) : Continuous (score p) :=
  (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp (continuous_pi fun j ↦ coord_continuous p j)

theorem projection_memLp {p : N} (hp : p∈directDomain) (v : V) :
    MemLp (fun x ↦ ⟪score p x,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun j _ ↦ (coord_memLp hp j).mul_const (v j)

theorem projection_mean {p : N} (hp : p∈directDomain) (v : V) :
    (∫ x,⟪score p x,v⟫_ℝ ∂law p)=0 := by
  letI := SkewNormalInterior.probability hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum]
  · apply Finset.sum_eq_zero
    intro j _
    change (∫ x,coord p x j*v j ∂law p)=0
    rw [integral_mul_const,coord_mean hp j,zero_mul]
  · intro j _
    exact ((coord_memLp hp j).integrable (by norm_num)).mul_const _

noncomputable def information (p : N) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ coord p x i) (fun x ↦ coord p x j) (law p)

theorem projection_variance {p : N} (hp : p∈directDomain) (v : V) :
    Var[fun x ↦ ⟪score p x,v⟫_ℝ;law p]=⟪op (information p) v,v⟫_ℝ := by
  letI := SkewNormalInterior.probability hp
  have h := coord_memLp hp
  rw [← covariance_self (projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 4,coord p x i*v i)
    (fun x ↦ ∑ j : Fin 4,coord p x j*v j) (law p)=_
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem score_independent {p : N} (hp : p∈directDomain) (ha : p 2≠0) {v : V} {k : ℝ}
    (h : ∀ x,⟪score p x,v⟫_ℝ=k) : v=0 := by
  have hs : 0<p 1 := hp
  have hEq (y : ℝ) : (v 0/p 1)*(y-p 2*millsRatio (p 2*y))+
      (v 1/p 1)*(-1+y^2-p 2*y*millsRatio (p 2*y))+v 2*y*millsRatio (p 2*y)+
      v 3*shapeScore (p 2) y=k := by
    have hz : z (p 0+p 1*y) p=y := by unfold z; field_simp [hs.ne']; ring
    have hu : SkewNormalInterior.u (p 0+p 1*y) p=p 2*y := by unfold SkewNormalInterior.u; rw [hz]
    -- The four coordinate projections of the score.
    have h0 : coord p (p 0+p 1*y) 0=(y-p 2*millsRatio (p 2*y))/p 1 := by
      rw [show (0:Fin 4) = (0:Fin 3).castSucc from rfl, coord, Fin.lastCases_castSucc]
      simp [SkewNormalInterior.scoreCoord,hz,hu]
    have h1 : coord p (p 0+p 1*y) 1=(-1+y^2-p 2*y*millsRatio (p 2*y))/p 1 := by
      rw [show (1:Fin 4) = (1:Fin 3).castSucc from rfl, coord, Fin.lastCases_castSucc]
      simp [SkewNormalInterior.scoreCoord,hz,hu]
    have h2 : coord p (p 0+p 1*y) 2=y*millsRatio (p 2*y) := by
      rw [show (2:Fin 4) = (2:Fin 3).castSucc from rfl, coord, Fin.lastCases_castSucc]
      simp [SkewNormalInterior.scoreCoord,hz,hu]
    have h3 : coord p (p 0+p 1*y) 3=shapeScore (p 2) y := by
      rw [show (3:Fin 4) = Fin.last 3 from rfl, coord, Fin.lastCases_last, hz]
    have hh' := h (p 0+p 1*y)
    change ⟪score p (p 0+p 1*y),v⟫_ℝ=k at hh'
    rw [PiLp.inner_apply,Fin.sum_univ_four] at hh'
    simp only [Real.inner_apply, score, WithLp.ofLp_toLp] at hh'
    change coord p (p 0+p 1*y) 0*v 0+coord p (p 0+p 1*y) 1*v 1+
      coord p (p 0+p 1*y) 2*v 2+coord p (p 0+p 1*y) 3*v 3=k at hh'
    rw [h0,h1,h2,h3] at hh'
    calc
      _ = _ := by ring
      _ = k := hh'
  obtain ⟨h0,h1,h2,h3⟩ := SkewStudentNormalCDF.standardized_rank ha hEq
  ext i
  fin_cases i
  · exact (div_eq_zero_iff.mp h0).resolve_right hs.ne'
  · exact (div_eq_zero_iff.mp h1).resolve_right hs.ne'
  · exact h2
  · exact h3

theorem information_posDef {p : N} (hp : p∈directDomain) (ha : p 2≠0) :
    (information p).PosDef := by
  letI := SkewNormalInterior.probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪score p y,v⟫_ℝ;law p] by
    rw [projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (SkewNormalInterior.law_null_iff hp A).mp hA
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) ((score_continuous p).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_independent hp ha (congrFun he)))

/-- Full finite positive-definite score covariance at nonzero slant. -/
theorem scoreMoments {p : N} (hp : p∈directDomain) (ha : p 2≠0) :
    ScoreMoments (law p) (score p) (information p) :=
  ⟨information_posDef hp ha,(score_continuous p).measurable,
    projection_memLp hp,projection_mean hp,projection_variance hp⟩

end Asymptotics.SkewStudentNormalInformation
