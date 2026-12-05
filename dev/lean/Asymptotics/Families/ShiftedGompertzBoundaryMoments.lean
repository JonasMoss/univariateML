module

public import Asymptotics.Families.ShiftedGompertzLimit
public import Asymptotics.Families.ShiftedGompertzHeldFace
public import Asymptotics.Families.GompertzBoundaryMoments
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
set_option maxHeartbeats 500000

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ShiftedGompertzBoundary

noncomputable section

open ShiftedGompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "T" => ShiftedGompertzHeldFace.T

theorem face_mem {p : V} (hb : 0 < p 0) (hz : p 1 = 0) : p ∈ fitDomain := by
  exact ⟨hb,by change 0 ≤ p 1; rw [hz]⟩

theorem face_law {p : V} (hz : p 1=0) : law (physical p) = law (p 0,0) := by
  simp [physical,hz]

theorem face_prob {p : V} (hb : 0 < p 0) (hz : p 1=0) : IsProbabilityMeasure (law (physical p)) :=
  law_probability (face_mem hb hz)

theorem raw_moment {p : V} (hb : 0 < p 0) (hz : p 1=0) (j : ℕ) :
    (∫ x,x^j ∂law (physical p)) = (j.factorial:ℝ)/(p 0)^j := by
  let q : V := !₂[Real.log (p 0),0]
  have h := GompertzBoundary.raw_moment (p:=q) rfl j
  rw [GompertzBoundary.law_eq_shifted (p:=q) rfl] at h
  change (∫ x,x^j ∂law (Real.exp (Real.log (p 0)),0)) =
    (j.factorial:ℝ)/(Real.exp (Real.log (p 0)))^j at h
  rw [Real.exp_log hb] at h
  rw [face_law hz]
  exact h

theorem mixed_moment {b : ℝ} (hb : 0 < b) :
    (∫ x,x*T b x ∂law (b,0)) = 1/(4*b) := by
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (measurable_logDensity (b,0)).exp.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul]
  have he : (∫ x in Ioi (0:ℝ), Real.exp (logDensity x (b,0))*(x*T b x)) =
      ∫ x in Ioi (0:ℝ), b*(x * Real.exp (-(2*b*x))) := by
    apply setIntegral_congr_fun measurableSet_Ioi
    intro x hx
    have hx' : 0 ≤ x := (show 0 < x from hx).le
    simp [logDensity,ShiftedGompertzHeldFace.T,max_eq_left hx',Real.exp_sub,Real.exp_log hb,Real.exp_neg]
    rw [show 2*b*x=b*x+b*x by ring,Real.exp_add]
    ring
  rw [he,MeasureTheory.integral_const_mul]
  have h := Real.integral_rpow_mul_exp_neg_mul_Ioi (a:=2) (r:=2*b) (by norm_num) (by positivity : 0<2*b)
  norm_num [Real.Gamma_nat_eq_factorial] at h
  rw [h]
  field_simp
  norm_num

theorem score_zero {p : V} (hz : p 1=0) (x : ℝ) :
    G x p = !₂[(p 0)⁻¹-max x 0,1-2*T (p 0) x] := by
  ext i
  fin_cases i <;> simp [G,score,s0,s1,A,t,hz,ShiftedGompertzHeldFace.T] <;> ring

theorem G_continuous {p : V} (hz : p 1=0) : Continuous (fun x ↦ G x p) := by
  have he (x : ℝ) := score_zero hz x
  simp_rw [he]
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons]
  · change Continuous (fun x : ℝ ↦ (p 0)⁻¹-max x 0)
    fun_prop
  · change Continuous (fun x : ℝ ↦ 1-2*T (p 0) x)
    exact continuous_const.sub ((ShiftedGompertzHeldFace.T_continuous (p 0)).const_mul 2)

theorem score0_ae {p : V} (hz : p 1=0) :
    (fun x ↦ G x p 0) =ᵐ[law (physical p)] fun x ↦ (p 0)⁻¹-x := by
  filter_upwards [law_ae_pos (physical p)] with x hx
  simp [score_zero hz,max_eq_left hx.le]

theorem score1_eq {p : V} (hz : p 1=0) (x : ℝ) :
    G x p 1 = 1-2*T (p 0) x := by simp [score_zero hz]

theorem score_memLp {p : V} (hb : 0<p 0) (hz : p 1=0) (i : Fin 2) :
    MemLp (fun x ↦ G x p i) 2 (law (physical p)) := by
  let := face_prob hb hz
  fin_cases i
  · change MemLp (fun x ↦ G x p 0) 2 (law (physical p))
    have hx : MemLp (fun x : ℝ ↦ x) 2 (law (physical p)) :=
      (memLp_two_iff_integrable_sq (by fun_prop)).mpr (power_integrable (face_mem hb hz) 2)
    exact ((memLp_const ((p 0)⁻¹)).sub hx).ae_eq (score0_ae hz).symm
  · change MemLp (fun x ↦ G x p 1) 2 (law (physical p))
    simp_rw [score1_eq hz]
    rw [face_law hz]
    exact ShiftedGompertzHeldFace.scalar_score_memLp hb

theorem score_coord_mean {p : V} (hb : 0<p 0) (hz : p 1=0) (i : Fin 2) :
    (∫ x,G x p i ∂law (physical p))=0 := by
  let := face_prob hb hz
  fin_cases i
  · change (∫ x,G x p 0 ∂law (physical p)) = 0
    rw [integral_congr_ae (score0_ae hz),integral_sub (integrable_const _) (obs_integrable (face_mem hb hz)),
      integral_const]
    have h := raw_moment hb hz 1
    norm_num at h
    rw [h]
    simp [one_div]
  · change (∫ x,G x p 1 ∂law (physical p))=0
    simp_rw [score1_eq hz]
    rw [face_law hz]
    exact ShiftedGompertzHeldFace.scalar_score_mean hb

theorem score00_square {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,(G x p 0)^2 ∂law (physical p)) = 1/(p 0)^2 := by
  let := face_prob hb hz
  have he : (fun x ↦ (G x p 0)^2) =ᵐ[law (physical p)] fun x ↦ ((p 0)⁻¹-x)^2 :=
    (score0_ae hz).mono fun _ h ↦ congrArg (fun t : ℝ ↦ t^2) h
  rw [integral_congr_ae he]
  have h1 := obs_integrable (face_mem hb hz)
  have h2 := power_integrable (face_mem hb hz) 2
  simp_rw [show ∀ x : ℝ, ((p 0)⁻¹-x)^2=((p 0)⁻¹)^2-2*(p 0)⁻¹*x+x^2 by intro; ring]
  rw [integral_add (f:=fun x : ℝ ↦ ((p 0)⁻¹)^2-2*(p 0)⁻¹*x)
    ((integrable_const (((p 0)⁻¹)^2)).sub (h1.const_mul (2*(p 0)⁻¹))) h2,
    integral_sub (integrable_const (((p 0)⁻¹)^2)) (h1.const_mul (2*(p 0)⁻¹)),integral_const,
    MeasureTheory.integral_const_mul,raw_moment hb hz 2]
  have hm := raw_moment hb hz 1
  norm_num at hm
  rw [hm]
  simp
  ring

theorem score11_square {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,(G x p 1)^2 ∂law (physical p)) = 1/3 := by
  simp_rw [score1_eq hz]
  rw [face_law hz]
  exact ShiftedGompertzHeldFace.scalar_score_square hb

theorem score01_product {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,G x p 0*G x p 1 ∂law (physical p)) = -1/(2*p 0) := by
  let := face_prob hb hz
  have he : (fun x ↦ G x p 0*G x p 1) =ᵐ[law (physical p)]
      fun x ↦ ((p 0)⁻¹-x)*(1-2*T (p 0) x) :=
    (score0_ae hz).mono fun x h ↦ by
      change G x p 0 = _ at h
      change G x p 0*G x p 1 = _
      rw [h,score1_eq hz]
  rw [integral_congr_ae he]
  have h1 := obs_integrable (face_mem hb hz)
  have hT : MemLp (T (p 0)) 2 (law (physical p)) := by
    rw [face_law hz]; exact ShiftedGompertzHeldFace.T_memLp hb
  have h2 := hT.integrable (by norm_num)
  have hx : MemLp (fun x : ℝ ↦ x) 2 (law (physical p)) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).mpr (power_integrable (face_mem hb hz) 2)
  have h3 : Integrable (fun x : ℝ ↦ x*T (p 0) x) (law (physical p)) := hx.integrable_mul hT
  simp_rw [show ∀ x : ℝ, ((p 0)⁻¹-x)*(1-2*T (p 0) x) =
      ((p 0)⁻¹-x)-2*(p 0)⁻¹*T (p 0) x+2*(x*T (p 0) x) by intro; ring]
  rw [integral_add (f:=fun x : ℝ ↦ ((p 0)⁻¹-x)-2*(p 0)⁻¹*T (p 0) x)
    (((integrable_const ((p 0)⁻¹)).sub h1).sub (h2.const_mul (2*(p 0)⁻¹))) (h3.const_mul (2:ℝ)),
    integral_sub (f:=fun x : ℝ ↦ (p 0)⁻¹-x) ((integrable_const ((p 0)⁻¹)).sub h1) (h2.const_mul (2*(p 0)⁻¹)),
    integral_sub (integrable_const ((p 0)⁻¹)) h1,integral_const,MeasureTheory.integral_const_mul,
    MeasureTheory.integral_const_mul]
  have hm := raw_moment hb hz 1
  norm_num at hm
  rw [hm,face_law hz]
  let := ShiftedGompertzHeldFace.law_probability_zero hb
  have hT1 := ShiftedGompertzHeldFace.T_moment hb 1
  norm_num at hT1
  rw [hT1,mixed_moment hb]
  simp [one_div]
  field_simp
  <;> ring

theorem information_zero {p : V} (hb : 0<p 0) (hz : p 1=0) :
    information p = !![(p 0)⁻¹^2,-1/(2*p 0);-1/(2*p 0),1/3] := by
  let := face_prob hb hz
  ext i j
  unfold information
  rw [covariance_eq_sub (score_memLp hb hz i) (score_memLp hb hz j),
    score_coord_mean hb hz i,score_coord_mean hb hz j,zero_mul,sub_zero]
  fin_cases i <;> fin_cases j
  · change (∫ x,G x p 0*G x p 0 ∂law (physical p)) = _
    simp_rw [← pow_two]
    rw [score00_square hb hz]
    simp [one_div,inv_pow]
  · exact score01_product hb hz
  · change (∫ x,G x p 1*G x p 0 ∂law (physical p)) = _
    simp_rw [mul_comm (G _ p 1)]
    exact score01_product hb hz
  · change (∫ x,G x p 1*G x p 1 ∂law (physical p)) = _
    simp_rw [← pow_two]
    exact score11_square hb hz

theorem score_projection_memLp {p : V} (hb : 0<p 0) (hz : p 1=0) (v : V) :
    MemLp (fun x ↦ ⟪G x p,v⟫_ℝ) 2 (law (physical p)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hb hz i).mul_const (v i)

theorem score_projection_mean {p : V} (hb : 0<p 0) (hz : p 1=0) (v : V) :
    (∫ x,⟪G x p,v⟫_ℝ ∂law (physical p)) = 0 := by
  let := face_prob hb hz
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hb hz i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_coord_mean hb hz]

theorem score_projection_variance {p : V} (hb : 0<p 0) (hz : p 1=0) (v : V) :
    Var[fun x ↦ ⟪G x p,v⟫_ℝ;law (physical p)] = ⟪op (information p) v,v⟫_ℝ := by
  let := face_prob hb hz
  have h := score_memLp hb hz
  rw [← covariance_self (score_projection_memLp hb hz v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (information p).PosDef := by
  rw [information_zero hb hz]
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> simp [Matrix.conjTranspose_apply]
  · intro x hx
    have hh : 0 < (x 0*(p 0)⁻¹-x 1/2)^2+(x 1)^2/12 := by
      by_cases h1 : x 1=0
      · have h0 : x 0 ≠ 0 := by
          intro he; apply hx; funext i; fin_cases i <;> assumption
        rw [h1]
        simp
        exact sq_pos_of_ne_zero (mul_ne_zero h0 (inv_ne_zero hb.ne'))
      · exact add_pos_of_nonneg_of_pos (sq_nonneg _) (div_pos (sq_pos_of_ne_zero h1) (by norm_num))
    simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
    rw [show -1/(2*p 0) = -(p 0)⁻¹/2 by field_simp,← inv_pow]
    nlinarith

theorem scoreMoments {p : V} (hb : 0<p 0) (hz : p 1=0) :
    ScoreMoments (law (physical p)) (fun x ↦ G x p) (information p) :=
  ⟨information_posDef hb hz,(G_continuous hz).measurable,
    score_projection_memLp hb hz,score_projection_mean hb hz,score_projection_variance hb hz⟩

theorem h00_zero {p : V} (hz : p 1=0) (x : ℝ) :
    h00 (max x 0) p = -(p 0)⁻¹^2 := by simp [h00,hz]

theorem h01_zero {p : V} (hz : p 1=0) (x : ℝ) :
    h01 (max x 0) p = 2*max x 0*T (p 0) x := by
  simp [h01,A,hz,t,ShiftedGompertzHeldFace.T]
  ring

theorem h11_zero {p : V} (hz : p 1=0) (x : ℝ) :
    h11 (max x 0) p = -1+2*T (p 0) x-(T (p 0) x)^2 := by
  simp [h11,A,hz,t,ShiftedGompertzHeldFace.T]
  ring

theorem h00_integrable {p : V} (hb : 0<p 0) (hz : p 1=0) :
    Integrable (fun x ↦ h00 (max x 0) p) (law (physical p)) := by
  let := face_prob hb hz
  simp_rw [h00_zero hz]
  exact integrable_const _

theorem h01_integrable {p : V} (hb : 0<p 0) (hz : p 1=0) :
    Integrable (fun x ↦ h01 (max x 0) p) (law (physical p)) := by
  have hx : MemLp (fun x : ℝ ↦ x) 2 (law (physical p)) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).mpr (power_integrable (face_mem hb hz) 2)
  have hT : MemLp (T (p 0)) 2 (law (physical p)) := by
    rw [face_law hz]; exact ShiftedGompertzHeldFace.T_memLp hb
  have h : Integrable (fun x : ℝ ↦ x*T (p 0) x) (law (physical p)) := hx.integrable_mul hT
  apply (h.const_mul 2).congr
  filter_upwards [law_ae_pos (physical p)] with x hx
  have he := h01_zero hz x
  rw [max_eq_left hx.le] at he
  change 2*(x*T (p 0) x) = h01 (max x 0) p
  rw [max_eq_left hx.le,he]
  ring

theorem h11_integrable {p : V} (hb : 0<p 0) (hz : p 1=0) :
    Integrable (fun x ↦ h11 (max x 0) p) (law (physical p)) := by
  let := face_prob hb hz
  have hT : MemLp (T (p 0)) 2 (law (physical p)) := by
    rw [face_law hz]; exact ShiftedGompertzHeldFace.T_memLp hb
  have h1 := hT.integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq (ShiftedGompertzHeldFace.T_continuous (p 0)).aestronglyMeasurable).mp hT
  simp_rw [h11_zero hz]
  exact ((integrable_const (-1:ℝ)).add (h1.const_mul 2)).sub h2

theorem h00_mean {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,h00 (max x 0) p ∂law (physical p)) = -(p 0)⁻¹^2 := by
  let := face_prob hb hz
  simp_rw [h00_zero hz]
  simp

theorem h01_mean {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,h01 (max x 0) p ∂law (physical p)) = 1/(2*p 0) := by
  have he : (fun x ↦ h01 (max x 0) p) =ᵐ[law (physical p)]
      fun x : ℝ ↦ 2*(x*T (p 0) x) := by
    filter_upwards [law_ae_pos (physical p)] with x hx
    have he := h01_zero hz x
    rw [max_eq_left hx.le] at he
    change h01 (max x 0) p = 2*(x*T (p 0) x)
    rw [max_eq_left hx.le,he]
    ring
  rw [integral_congr_ae he,MeasureTheory.integral_const_mul,face_law hz,mixed_moment hb]
  ring

theorem h11_mean {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x,h11 (max x 0) p ∂law (physical p)) = -(1/3) := by
  let := face_prob hb hz
  have hT : MemLp (T (p 0)) 2 (law (physical p)) := by
    rw [face_law hz]; exact ShiftedGompertzHeldFace.T_memLp hb
  have h1 := hT.integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq (ShiftedGompertzHeldFace.T_continuous (p 0)).aestronglyMeasurable).mp hT
  simp_rw [h11_zero hz]
  rw [integral_sub (f:=fun x : ℝ ↦ -1+2*T (p 0) x) ((integrable_const (-1:ℝ)).add (h1.const_mul (2:ℝ))) h2,
    integral_add (integrable_const _) (h1.const_mul _),integral_const,MeasureTheory.integral_const_mul]
  let := ShiftedGompertzHeldFace.law_probability_zero hb
  rw [face_law hz]
  have hT1 := ShiftedGompertzHeldFace.T_moment hb 1
  norm_num at hT1
  rw [hT1,ShiftedGompertzHeldFace.T_moment hb 2]
  norm_num

theorem mean_hessian {p : V} (hb : 0<p 0) (hz : p 1=0) :
    (∫ x, HH x p ∂law (physical p)) = -op (information p) := by
  unfold HH H
  rw [integral_add (f:=fun x ↦ h00 (max x 0) p • B00+h01 (max x 0) p • B01) (((h00_integrable hb hz).smul_const B00).add ((h01_integrable hb hz).smul_const B01))
    ((h11_integrable hb hz).smul_const B11),
    integral_add ((h00_integrable hb hz).smul_const B00) ((h01_integrable hb hz).smul_const B01)]
  simp_rw [integral_smul_const,h00_mean hb hz,h01_mean hb hz,h11_mean hb hz,information_zero hb hz]
  ext v i
  fin_cases i <;> simp [B00,B01,B11,ContinuousLinearMap.smulRight_apply,
    Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_two] <;> ring


theorem t_bounds {p : V} (hb : 0 < p 0) {x : ℝ} (hx : 0 ≤ x) :
    0 < t x p ∧ t x p ≤ 1 :=
  ⟨Real.exp_pos _,Real.exp_le_one_iff.mpr (by nlinarith)⟩

theorem A_lower {p : V} (hb : 0 < p 0) (hη : -(1/2:ℝ) ≤ p 1) {x : ℝ} (hx : 0 ≤ x) :
    1/2 ≤ A x p := by
  have ht := t_bounds hb hx
  unfold A
  nlinarith [mul_le_mul_of_nonneg_right hη (sub_nonneg.mpr ht.2)]

theorem log_deriv {x : ℝ} {p : V} (hb0 : 0 < p 0) (hη : -(1/2:ℝ) ≤ p 1) (hx : 0 ≤ x) :
    HasFDerivAt (fun q ↦ logDensity x (physical q)) (innerSL ℝ (score x p)) p := by
  have ha := ((show 0 < (1/2:ℝ) by norm_num).trans_le (A_lower hb0 hη hx)).ne'
  have hb := hb0.ne'
  have h := ((((pr 0).hasFDerivAt (x:=p)).log hb).sub
      (((pr 0).hasFDerivAt (x:=p)).mul_const x) |>.sub
      (((pr 1).hasFDerivAt (x:=p)).mul (t_deriv x p))).add ((A_deriv x p).log ha)
  convert h using 1
  · rfl
  · ext v
    simp [score,s0,s1,PiLp.inner_apply,Fin.sum_univ_two,
      Real.inner_apply,smul_eq_mul,div_eq_mul_inv]
    ring

theorem score_deriv {x : ℝ} {p : V} (hb0 : 0 < p 0) (hη : -(1/2:ℝ) ≤ p 1) (hx : 0 ≤ x) :
    HasFDerivAt (score x) (H x p) p := by
  have ha := ((show 0 < (1/2:ℝ) by norm_num).trans_le (A_lower hb0 hη hx)).ne'
  have hb := hb0.ne'
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hN := (((pr 1).hasFDerivAt (x:=p)).mul_const x).mul (t_deriv x p)
    have hI := (hasDerivAt_inv hb).comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
    have hAI := (hasDerivAt_inv ha).comp_hasFDerivAt p (A_deriv x p)
    have h := ((hI.sub_const x).add hN).add (hN.mul hAI)
    convert h using 1
    · funext q; simp [score,s0,s1,div_eq_mul_inv]
    · ext v
      change (H x p v) 0 = _
      simp [H_apply,h00,h01,ContinuousLinearMap.comp_apply,smul_eq_mul]
      field_simp [hb,ha]
      unfold A
      ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have hAI := (hasDerivAt_inv ha).comp_hasFDerivAt p (A_deriv x p)
    have h := (t_deriv x p).neg.add (((t_deriv x p).const_sub 1).mul hAI)
    convert h using 1
    · funext q; simp [score,s0,s1,div_eq_mul_inv]
    · ext v
      change (H x p v) 1 = _
      simp [H_apply,h01,h11,ContinuousLinearMap.comp_apply,smul_eq_mul]
      field_simp [ha]
      unfold A
      ring


theorem hessian_bounds {p : V} (hb : 0 < p 0) (hη : |p 1| ≤ 1/2)
    {x : ℝ} (hx : 0 ≤ x) :
    |h00 x p| ≤ ((p 0)⁻¹)^2+3*x^2 ∧ |h01 x p| ≤ 5*x ∧ |h11 x p| ≤ 4 := by
  have ht := t_bounds hb hx
  have ha := A_lower hb (abs_le.mp hη).1 hx
  have ha' : 0 < A x p := by linarith
  have hT : |t x p| ≤ 1 := by rw [abs_of_pos ht.1]; exact ht.2
  have hA : |(A x p)⁻¹| ≤ 2 := by
    rw [abs_of_pos (inv_pos.mpr ha')]
    have hh := (inv_le_inv₀ ha' (by norm_num : (0:ℝ)<1/2)).mpr ha
    norm_num at hh ⊢
    exact hh
  have hT' : |t x p/A x p| ≤ 2 := by
    rw [div_eq_mul_inv,abs_mul]
    exact (mul_le_mul hT hA (abs_nonneg _) (by norm_num : (0:ℝ)≤1)).trans_eq (one_mul _)
  have hA2 : 1/4 ≤ (A x p)^2 := by nlinarith
  have hT2 : 0 ≤ t x p/(A x p)^2 ∧ t x p/(A x p)^2 ≤ 4 :=
    ⟨div_nonneg ht.1.le (sq_nonneg _),(div_le_iff₀ (sq_pos_of_pos ha')).mpr (by linarith)⟩
  have hD : 0 ≤ (1-t x p)/A x p ∧ (1-t x p)/A x p ≤ 2 :=
    ⟨div_nonneg (sub_nonneg.mpr ht.2) ha'.le,(div_le_iff₀ ha').mpr (by linarith)⟩
  have h1 : |p 1*x^2*t x p| ≤ x^2 := by
    rw [abs_mul,abs_mul,abs_of_nonneg (sq_nonneg x)]
    have h := mul_le_mul hη hT (abs_nonneg _) (by norm_num : (0:ℝ)≤1/2)
    calc
      _ = (|p 1| * |t x p|)*x^2 := by ring
      _ ≤ (1/2)*x^2 := by simpa using mul_le_mul_of_nonneg_right h (sq_nonneg x)
      _ ≤ _ := by nlinarith [sq_nonneg x]
  have h2 : |p 1*x^2*t x p/A x p| ≤ x^2 := by
    rw [show p 1*x^2*t x p/A x p=p 1*x^2*(t x p/A x p) by ring,
      abs_mul,abs_mul,abs_of_nonneg (sq_nonneg x)]
    have h := mul_le_mul hη hT' (abs_nonneg _) (by norm_num : (0:ℝ)≤1/2)
    calc
      _ = (|p 1| * |t x p/A x p|)*x^2 := by ring
      _ ≤ _ := by simpa using mul_le_mul_of_nonneg_right h (sq_nonneg x)
  have h3 : |p 1*x*t x p/A x p| ≤ x := by
    rw [show p 1*x*t x p/A x p=p 1*x*(t x p/A x p) by ring,abs_mul,abs_mul,abs_of_nonneg hx]
    have h := mul_le_mul hη hT' (abs_nonneg _) (by norm_num : (0:ℝ)≤1/2)
    calc
      _ = (|p 1| * |t x p/A x p|)*x := by ring
      _ ≤ _ := by simpa using mul_le_mul_of_nonneg_right h hx
  have hsq : (p 1*x*t x p/A x p)^2 ≤ x^2 := by
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h3 2
  refine ⟨?_,?_,?_⟩
  · unfold h00
    have h₁ := abs_add_le (-(p 0)⁻¹^2) (-(p 1*x^2*t x p))
    have h₂ := abs_add_le (-(p 0)⁻¹^2-p 1*x^2*t x p) (-(p 1*x^2*t x p/A x p))
    have h₃ := abs_add_le (-(p 0)⁻¹^2-p 1*x^2*t x p-p 1*x^2*t x p/A x p)
      (-((p 1*x*t x p/A x p)^2))
    simp only [← sub_eq_add_neg,abs_neg] at h₁ h₂ h₃
    rw [abs_of_nonneg (sq_nonneg ((p 0)⁻¹))] at h₁
    rw [abs_of_nonneg (sq_nonneg (p 1*x*t x p/A x p))] at h₃
    linarith
  · rw [h01,show x*t x p/(A x p)^2=x*(t x p/(A x p)^2) by ring,
      abs_of_nonneg (add_nonneg (mul_nonneg hx ht.1.le) (mul_nonneg hx hT2.1))]
    nlinarith [mul_le_mul_of_nonneg_left ht.2 hx,mul_le_mul_of_nonneg_left hT2.2 hx]
  · rw [h11,abs_neg,abs_of_nonneg (sq_nonneg _)]
    nlinarith [pow_le_pow_left₀ hD.1 hD.2 2]

theorem H_norm_bound {p : V} (hb : 0 < p 0) (hη : |p 1| ≤ 1/2)
    {x : ℝ} (hx : 0 ≤ x) :
    ‖H x p‖ ≤ (((p 0)⁻¹)^2+3*x^2)*‖B00‖+5*x*‖B01‖+4*‖B11‖ := by
  have h := hessian_bounds hb hη hx
  calc
    _ ≤ ‖h00 x p • B00‖+‖h01 x p • B01‖+‖h11 x p • B11‖ :=
      (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ ≤ _ := by
      simp only [norm_smul,Real.norm_eq_abs]
      have h0 := mul_le_mul_of_nonneg_right h.1 (norm_nonneg B00)
      have h1 := mul_le_mul_of_nonneg_right h.2.1 (norm_nonneg B01)
      have h2 := mul_le_mul_of_nonneg_right h.2.2 (norm_nonneg B11)
      linarith

theorem H_param_continuous (x : ℝ) (hx : 0 ≤ x) :
    ContinuousOn (H x) {p : V | 0<p 0 ∧ -(1/2:ℝ)≤p 1} := by
  intro p hp
  have hb : p 0 ≠ 0 := (show 0<p 0 from hp.1).ne'
  have ha : A x p ≠ 0 := (lt_of_lt_of_le (by norm_num : 0<(1/2:ℝ)) (A_lower hp.1 hp.2 hx)).ne'
  apply ContinuousAt.continuousWithinAt
  unfold H h00 h01 h11 A t
  unfold A t at ha
  have hsq := pow_ne_zero 2 ha
  fun_prop (disch := first | assumption | exact hsq)

theorem H_measurable (p : V) : Measurable (fun x ↦ HH x p) := by
  unfold HH H h00 h01 h11 A t
  fun_prop

def ambientPoint (p : V) : InteriorPoint V := ⟨univ,isOpen_univ,p,mem_univ _⟩

def localLikelihood {p : V} (hb : 0<p 0) (hz : p 1=0) :
    LocalLikelihood (ν:=law (physical p)) (ambientPoint p) L G HH := by
  let r := min (p 0/2) (1/2)
  have hr : 0 < r := lt_min (by positivity) (by norm_num)
  have hcoord (q : V) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) : |q i-p i|≤r := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hbq (q : V) (hq : q ∈ Metric.closedBall p r) : p 0/2 ≤ q 0 := by
    have h := (abs_le.mp (hcoord q hq 0)).1
    have h' : r ≤ p 0/2 := min_le_left _ _
    linarith
  have hηq (q : V) (hq : q ∈ Metric.closedBall p r) : |q 1| ≤ 1/2 := by
    have h := (hcoord q hq 1).trans (min_le_right (p 0/2) (1/2))
    simpa [hz] using h
  have hpos (q : V) (hq : q ∈ Metric.closedBall p r) : 0<q 0 :=
    (show 0<p 0/2 by positivity).trans_le (hbq q hq)
  let C := ((p 0/2)⁻¹)^2*‖B00‖+4*‖B11‖
  let D := 3*‖B00‖
  let E := 5*‖B01‖
  let := face_prob hb hz
  refine {
    radius := r
    radius_pos := hr
    ball_subset := subset_univ _
    deriv_log := fun x q hq ↦ log_deriv (hpos q hq) (abs_le.mp (hηq q hq)).1 (le_max_right x 0)
    deriv_gradient := fun x q hq ↦ score_deriv (hpos q hq) (abs_le.mp (hηq q hq)).1 (le_max_right x 0)
    continuous_hessian := fun x ↦ (H_param_continuous (max x 0) (le_max_right x 0)).mono
      (fun q hq ↦ ⟨hpos q hq,(abs_le.mp (hηq q hq)).1⟩)
    measurable_hessian := fun q _ ↦ H_measurable q
    envelope := fun x ↦ C+D*(max x 0)^2+E*max x 0
    integrable_envelope := ?_, bound := ?_ }
  · have hI := ((integrable_const C).add ((power_integrable (face_mem hb hz) 2).const_mul D)).add
      ((obs_integrable (face_mem hb hz)).const_mul E)
    apply hI.congr
    filter_upwards [law_ae_pos (physical p)] with x hx
    simp [max_eq_left hx.le]
  · intro x q hq
    have hinv := (inv_le_inv₀ (hpos q hq) (show 0<p 0/2 by positivity)).mpr (hbq q hq)
    have hs := pow_le_pow_left₀ (inv_nonneg.mpr (hpos q hq).le) hinv 2
    have h := H_norm_bound (hpos q hq) (hηq q hq) (le_max_right x 0)
    have hh := mul_le_mul_of_nonneg_right hs (norm_nonneg B00)
    dsimp [C,D,E,HH]
    nlinarith


open Asymptotics.Face Asymptotics.FaceHessianCommon

def nullDomain : Set V := fitDomain ∩ {q | q 1 = 0}

theorem fit_convex : Convex ℝ fitDomain := by
  let coord (i : Fin 2) := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).toLinearMap
  exact ((convex_Ioi (0:ℝ)).linear_preimage (coord 0)).inter
    ((convex_Ici (0:ℝ)).linear_preimage (coord 1))

theorem null_convex : Convex ℝ nullDomain :=
  fit_convex.inter ((convex_singleton (0:ℝ)).linear_preimage (pr 1).toLinearMap)

theorem null_mem {p : V} (hb : 0<p 0) (hz : p 1=0) : p ∈ nullDomain :=
  ⟨face_mem hb hz,hz⟩

theorem local_rate_positive {p h : V} (hb : 0<p 0) :
    ∀ᶠ n in atTop, 0 < Face.localMap p n h 0 := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]
    rfl
  have hl : Tendsto (fun n : ℕ ↦ p 0+(Face.scale n)⁻¹*h 0) atTop (𝓝 (p 0)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h 0))
  exact hl.eventually (Ioi_mem_nhds hb)

theorem fit_tangent {p : V} (hb : 0<p 0) (hz : p 1=0) :
    tangent fitDomain p = {h | 0 ≤ ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} := by
  have he : {h : V | 0 ≤ ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} =
      {h : V | 0 ≤ h 1} := by ext h; rw [mem_ofPred_eq,mem_ofPred_eq,EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h ∈ fitDomain := hn
    have hη : 0 ≤ Face.localMap p n h 1 := hq.2
    change 0 ≤ p 1+(Face.scale n)⁻¹*h 1 at hη
    rw [hz,zero_add] at hη
    exact nonneg_of_mul_nonneg_right hη (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (local_rate_positive (h:=h) hb).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h ∈ fitDomain from ⟨hn,?_⟩⟩
    change 0 ≤ p 1+(Face.scale n)⁻¹*h 1
    rw [hz,zero_add]
    exact mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh

theorem null_tangent {p : V} (hb : 0<p 0) (hz : p 1=0) :
    tangent nullDomain p = {h | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} := by
  have he : {h : V | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} =
      {h : V | h 1=0} := by ext h; rw [mem_ofPred_eq,mem_ofPred_eq,EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h ∈ nullDomain := hn
    have hη : Face.localMap p n h 1=0 := hq.2
    change p 1+(Face.scale n)⁻¹*h 1=0 at hη
    rw [hz,zero_add] at hη
    exact (mul_eq_zero.mp hη).resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    obtain ⟨n,hn⟩ := (local_rate_positive (h:=h) hb).exists
    have hη : Face.localMap p n h 1=0 := by
      change p 1+(Face.scale n)⁻¹*h 1=0
      rw [hz,show h 1=0 from hh,mul_zero,add_zero]
    exact subset_closure (mem_iUnion.mpr ⟨n,show Face.localMap p n h ∈ nullDomain from
      ⟨⟨hn,hη ▸ le_rfl⟩,hη⟩⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_restricted {p : V} (hb : 0<p 0) (hz : p 1=0)
    {D : Set V} (hD : D ⊆ fitDomain) (ht : p ∈ D)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L D m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=p)
    (C:=meanGap s L p) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,hE⟩ := full_domain_excludes_vector (face_mem hb hz) s hε
    exact ⟨δ,hδ,hE.mono (fun q hq ↦ ⟨hD hq.1,hq.2⟩) le_rfl⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

theorem joint_measurable : Measurable (fun z : ℝ × V ↦ L z.1 z.2) := by
  unfold L clippedLog physical logDensity
  fun_prop

theorem sample_measurable {p : V} (s : IIDSample P (law (physical p))) (f : Ω → V)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s L n ω (f ω)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ joint_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_restricted {p : V} (hb : 0<p 0) (hz : p 1=0)
    {D : Set V} (hD : D ⊆ fitDomain) (hd : Convex ℝ D) (ht : p ∈ D)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L D m) :
    let I := matrixInformation (scoreMoments hb hz).posDef
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) := by
  have hc := consistent_restricted hb hz hD ht s m hm
  have h := joint_expansions (localLikelihood hb hz) (mean_hessian hb hz)
    (matrixInformation (scoreMoments hb hz).posDef) s (D:=D)
  have h' := Face.local_mle_limit hd ht (matrixInformation (scoreMoments hb hz).posDef)
    (FaceHessianCommon.score_clt (scoreMoments hb hz) s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))
  exact ⟨hc,h'.1⟩

theorem mle_limit_face {p : V} (hb : 0<p 0) (hz : p 1=0)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m) :
    let I := matrixInformation (scoreMoments hb hz).posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (face_mem hb hz)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hb hz Subset.rfl fit_convex (face_mem hb hz) s m hm

theorem profile_lr {p : V} (hb : 0<p 0) (hz : p 1=0)
    (s : IIDSample P (law (physical p))) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m)
    (hf : MaximizesInProbability s L nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s L n ω (m.estimate n ω) -
        sampleLogLikelihood s L n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hv : EuclideanSpace.basisFun (Fin 2) ℝ 1 ≠ 0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 1) h
    simp [EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hb hz s m hm).2
  have hF := (mle_limit_restricted hb hz inter_subset_left null_convex (null_mem hb hz) s f hf).2
  exact profiled_lr (localLikelihood hb hz) (scoreMoments hb hz) (mean_hessian hb hz)
    s fit_convex null_convex (face_mem hb hz) (null_mem hb hz)
    hv (fit_tangent hb hz) (null_tangent hb hz) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ (f.measurable_estimate n).aemeasurable n))


end
end Asymptotics.ShiftedGompertzBoundary
end
