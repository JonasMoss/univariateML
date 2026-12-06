module

public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.Families.GB2LogLaw
public import Asymptotics.Families.GammaRatioSeam
import all Asymptotics.Families.TrGamma

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace ProbabilityTheory Matrix
open scoped InnerProductSpace ENNReal Matrix

namespace Asymptotics.GammaFace

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 4)

def nuisance (p : Parameter) : TrGamma.Parameter := WithLp.toLp 2 ![p 0,p 1,p 2]

def domain : Set Parameter := {p | nuisance p ∈ TrGamma.domain ∧ 0 ≤ p 3}

def poweredObs (y : ℝ) (p : TrGamma.Parameter) : ℝ :=
  exp (p 1*(y-log (p 2)))

/-- An extension of the powered-gamma log density in inverse upper shape.
For t>0 this is the GB2 log density, with q=1/t and b=b0*q^(1/a). -/
def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  TrGamma.logDensity y (nuisance p) + GammaRatioSeam.ratioExt (p 0) (p 3) +
    GammaRatioSeam.kernelExt (p 0) (poweredObs y (nuisance p)) (p 3)

theorem logDensity_face (y : ℝ) (p : Parameter) (ht : p 3 = 0) :
    logDensity y p = TrGamma.logDensity y (nuisance p) := by
  simp [logDensity,ht,GammaRatioSeam.ratioExt_zero,GammaRatioSeam.kernelExt_zero]

theorem logDensity_interior {p : Parameter} (hp : p ∈ domain) (ht : 0 < p 3) (y : ℝ) :
    logDensity y p =
      GB2LogLaw.logDensity (log (p 2)-log (p 3)/p 1) (p 1) (p 0) (p 3)⁻¹ y := by
  have h0 : 0 < p 0 := hp.1.1
  have h1 : 0 < p 1 := hp.1.2.1
  have h2 : 0 < p 2 := hp.1.2.2
  unfold logDensity poweredObs
  rw [GammaRatioSeam.ratioExt_identity h0 ht,
    GammaRatioSeam.kernelExt_identity (exp_pos _) ht,GB2LogLaw.logDensity_eq]
  unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss
  change log (p 1)-log (Gamma (p 0))-
    (exp (p 1*(y-log (p 2)))-p 0*(p 1*(y-log (p 2))))+
    (log (Gamma ((p 3)⁻¹+p 0))-log (Gamma (p 3)⁻¹)-p 0*log (p 3)⁻¹)+
    ( -((p 3)⁻¹+p 0)*log (1+p 3*exp (p 1*(y-log (p 2))))+
      exp (p 1*(y-log (p 2)))) = _
  have hbeta : UnivariateML.Beta.logBeta (p 0,(p 3)⁻¹) =
      log (Gamma (p 0))+log (Gamma (p 3)⁻¹)-log (Gamma (p 0+(p 3)⁻¹)) := by
    unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
    rw [log_div (mul_pos (Gamma_pos_of_pos h0) (Gamma_pos_of_pos (inv_pos.mpr ht))).ne'
      (Gamma_pos_of_pos (add_pos h0 (inv_pos.mpr ht))).ne',
      log_mul (Gamma_pos_of_pos h0).ne' (Gamma_pos_of_pos (inv_pos.mpr ht)).ne']
  have he : p 1*(y-(log (p 2)-log (p 3)/p 1)) =
      p 1*(y-log (p 2))+log (p 3) := by field_simp; ring
  rw [hbeta,he,exp_add,exp_log ht,log_inv,add_comm ((p 3)⁻¹) (p 0)]
  ring

def transverseScore (y : ℝ) (p : TrGamma.Parameter) : ℝ :=
  let Y := poweredObs y p
  Y^2/2-p 0*Y+p 0*(p 0-1)/2

theorem transverse_derivative (y : ℝ) (p : TrGamma.Parameter) :
    HasDerivAt (fun t ↦ logDensity y (WithLp.toLp 2 ![p 0,p 1,p 2,t]))
      (transverseScore y p) 0 := by
  have h := (GammaRatioSeam.seamScore_first (p 0) (poweredObs y p)).const_add
    (TrGamma.logDensity y p)
  convert h using 1
  funext t
  have he : nuisance (WithLp.toLp 2 ![p 0,p 1,p 2,t]) = p := by ext i; fin_cases i <;> rfl
  unfold logDensity
  rw [he]
  change TrGamma.logDensity y p+GammaRatioSeam.ratioExt (p 0) t+
    GammaRatioSeam.kernelExt (p 0) (poweredObs y p) t = _
  ring
  rfl

private theorem exp_poly_independent {A B C D E K : ℝ}
    (h : ∀ z : ℝ, A+B*z+(C+D*z)*exp z+E*exp (2*z) = K) :
    B = 0 ∧ C = 0 ∧ D = 0 ∧ E = 0 := by
  let f (z : ℝ) := A+B*z+(C+D*z)*exp z+E*exp (2*z)
  let g (z : ℝ) := B+(D+C+D*z)*exp z+2*E*exp (2*z)
  let j (z : ℝ) := (2*D+C+D*z)*exp z+4*E*exp (2*z)
  have hf (z : ℝ) : HasDerivAt f (g z) z := by
    have h1 := ((hasDerivAt_id z).const_mul B).const_add A
    have h2 := (((hasDerivAt_id z).const_mul D).const_add C).mul (hasDerivAt_exp z)
    have h3 := (((hasDerivAt_id z).const_mul 2).exp).const_mul E
    convert (h1.add h2).add h3 using 1 <;> first | rfl | (simp [g]; ring)
  have hg (z : ℝ) : HasDerivAt g (j z) z := by
    have h1 := (((hasDerivAt_id z).const_mul D).const_add (D+C)).mul (hasDerivAt_exp z)
    have h2 := (((hasDerivAt_id z).const_mul 2).exp).const_mul (2*E)
    convert ((h1.const_add B).add h2) using 1 <;> first | rfl | (simp [j]; ring)
  have hconst : f = fun _ ↦ K := funext h
  have hg0 (z : ℝ) : g z = 0 := by rw [← (hf z).deriv,hconst,deriv_const]
  have hj0 (z : ℝ) : j z = 0 := by
    rw [← (hg z).deriv,show g = fun _ ↦ 0 from funext hg0,deriv_const]
  have hsub (z : ℝ) : -B+D*exp z+2*E*exp (2*z) = 0 := by
    have he := hj0 z
    have hh := hg0 z
    dsimp [j] at he
    dsimp [g] at hh
    linarith
  have hdiff (z : ℝ) : D*exp z+4*E*exp (2*z) = 0 := by
    have h1 := (hasDerivAt_exp z).const_mul D
    have h2 := (((hasDerivAt_id z).const_mul 2).exp).const_mul (2*E)
    have hd : HasDerivAt (fun z : ℝ ↦ -B+D*exp z+2*E*exp (2*z))
        (D*exp z+4*E*exp (2*z)) z := by
      convert ((h1.const_add (-B)).add h2) using 1 <;> first | rfl | (simp only [id_eq]; ring)
    rw [← hd.deriv,show (fun z : ℝ ↦ -B+D*exp z+2*E*exp (2*z)) = fun _ ↦ 0 from funext hsub,
      deriv_const]
  have hdiv (z : ℝ) : D+4*E*exp z = 0 := by
    have hz := hdiff z
    rw [show 2*z=z+z by ring,exp_add] at hz
    have he : exp z*(D+4*E*exp z) = 0 := by linear_combination hz
    exact (mul_eq_zero.mp he).resolve_left (exp_ne_zero _)
  have hD := hdiv 0
  have hE := hdiv 1
  rw [exp_zero,mul_one] at hD
  have hprod : 4*E*(exp (1:ℝ)-1) = 0 := by nlinarith only [hD,hE]
  have hpos : 0 < exp (1:ℝ)-1 := by linarith [add_one_le_exp (1:ℝ)]
  have hE0 : E = 0 := by
    have he := (mul_eq_zero.mp hprod).resolve_right hpos.ne'
    linarith
  have hD0 : D = 0 := by linarith
  have hB0 : B = 0 := by
    have he := hsub 0
    rw [hD0,hE0] at he
    linarith
  have hC0 : C = 0 := by
    have he := hg0 0
    simp [g,hB0,hD0,hE0] at he
    exact he
  exact ⟨hB0,hC0,hD0,hE0⟩

/-- The transverse score and every nuisance score of the powered-gamma
face are independent modulo constants. Hence any held subset has the
same independence property. -/
theorem score_projection_constant {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain)
    (v : TrGamma.Parameter) (c K : ℝ)
    (h : ∀ y : ℝ, (∑ i, TrGamma.score y p i*v i)+c*transverseScore y p = K) :
    v = 0 ∧ c = 0 := by
  have hb : p 1 ≠ 0 := hp.2.1.ne'
  have ha : p 2 ≠ 0 := hp.2.2.ne'
  have he (z : ℝ) :
      (-(deriv Gamma (p 0)/Gamma (p 0))*v 0+(1/p 1)*v 1-
          p 1*p 0/p 2*v 2+c*p 0*(p 0-1)/2)+
      (v 0+p 0/p 1*v 1)*z+
      (p 1/p 2*v 2-c*p 0-v 1/p 1*z)*exp z+c/2*exp (2*z) = K := by
    have hh := h (z/p 1+log (p 2))
    rw [Fin.sum_univ_three] at hh
    unfold transverseScore poweredObs at hh
    change (p 1*(z/p 1+log (p 2)-log (p 2))-
        deriv Gamma (p 0)/Gamma (p 0))*v 0+
      (1/p 1+(p 0-exp (p 1*(z/p 1+log (p 2)-log (p 2))))*
        (z/p 1+log (p 2)-log (p 2)))*v 1+
      (p 1*(exp (p 1*(z/p 1+log (p 2)-log (p 2)))-p 0)/p 2)*v 2+
      c*((exp (p 1*(z/p 1+log (p 2)-log (p 2))))^2/2-
        p 0*exp (p 1*(z/p 1+log (p 2)-log (p 2)))+p 0*(p 0-1)/2) = K at hh
    rw [add_sub_cancel_right, mul_div_cancel₀ _ hb] at hh
    rw [show exp (2*z) = (exp z)^2 by rw [two_mul,exp_add]; ring]
    linear_combination hh
  have hh (z : ℝ) := he z
  have h' := exp_poly_independent (A := -(deriv Gamma (p 0)/Gamma (p 0))*v 0+
      (1/p 1)*v 1-p 1*p 0/p 2*v 2+c*p 0*(p 0-1)/2)
    (B := v 0+p 0/p 1*v 1) (C := p 1/p 2*v 2-c*p 0)
    (D := -v 1/p 1) (E := c/2) (K := K) (by
      intro z; convert he z using 1 <;> ring)
  obtain ⟨hB,hC,hD,hE⟩ := h'
  have hc : c = 0 := by linarith
  have hv1 : v 1 = 0 := by simpa [div_eq_zero_iff,hb] using hD
  have hv0 : v 0 = 0 := by simpa [hv1] using hB
  have hv2 : v 2 = 0 := by simpa [hc,hb,ha] using hC
  refine ⟨?_,hc⟩
  ext i
  fin_cases i
  · exact hv0
  · exact hv1
  · exact hv2

theorem poweredObs_moment {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (n : ℕ) :
    (∫ y, (poweredObs y p)^n ∂TrGamma.law p) = Gamma (p 0+(n:ℝ))/Gamma (p 0) := by
  let q : TrGamma.Parameter := WithLp.toLp 2 ![p 0+n,p 1,p 2]
  have hq : q ∈ TrGamma.domain := ⟨by change 0 < p 0+(n:ℝ); positivity [hp.1],hp.2.1,hp.2.2⟩
  have hratio (y : ℝ) :
      TrGamma.ratio p q y = Gamma (p 0)/Gamma (p 0+(n:ℝ))*(poweredObs y p)^n := by
    have hlog : TrGamma.logDensity y q - TrGamma.logDensity y p =
        log (Gamma (p 0))-log (Gamma (p 0+(n:ℝ)))+(n:ℝ)*(p 1*(y-log (p 2))) := by
      let W := p 1*(y-log (p 2))
      change (log (p 1)-log (Gamma (p 0+(n:ℝ)))-(exp W-(p 0+(n:ℝ))*W)) -
        (log (p 1)-log (Gamma (p 0))-(exp W-p 0*W)) = _
      ring
    rw [TrGamma.ratio,hlog,exp_add,exp_sub,exp_log (Gamma_pos_of_pos hp.1),
      exp_log (Gamma_pos_of_pos (show 0 < p 0+(n:ℝ) from hq.1)),exp_nat_mul]
    rfl
  let := TrGamma.law_isProbabilityMeasure hp
  let := TrGamma.law_isProbabilityMeasure hq
  have h := TrGamma.integral_ratio hp hq (fun _ ↦ (1:ℝ))
  simp only [smul_eq_mul,mul_one,integral_const,probReal_univ,one_smul] at h
  simp_rw [hratio,integral_const_mul] at h
  have hpos : 0 < Gamma (p 0)/Gamma (p 0+(n:ℝ)) :=
    div_pos (Gamma_pos_of_pos hp.1) (Gamma_pos_of_pos hq.1)
  have hh := (eq_div_iff hpos.ne').mpr (by linarith : (∫ y, poweredObs y p ^ n ∂TrGamma.law p) *
      (Gamma (p 0)/Gamma (p 0+(n:ℝ))) = 1)
  rw [hh]
  field_simp [Gamma_pos_of_pos hp.1 |>.ne',Gamma_pos_of_pos hq.1 |>.ne']

theorem poweredObs_memLp {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (n : ℕ) :
    MemLp (fun y ↦ (poweredObs y p)^n) 2 (TrGamma.law p) := by
  have he : Continuous (fun y ↦ (poweredObs y p)^n) := by unfold poweredObs; fun_prop
  apply (memLp_two_iff_integrable_sq he.measurable.aestronglyMeasurable).mpr
  have h : Integrable (fun y ↦ exp ((2*n*p 1)*y)) (TrGamma.law p) :=
    TrGamma.integrable_exp hp (by positivity [hp.1,hp.2.1])
  refine (h.const_mul (exp (-(2*n*p 1)*log (p 2)))).congr (ae_of_all _ fun y ↦ ?_)
  change exp (-(2*n*p 1)*log (p 2))*exp ((2*n*p 1)*y) = (exp (p 1*(y-log (p 2)))^n)^2
  rw [← exp_add,← exp_nat_mul,← exp_nat_mul]
  congr 1
  push_cast
  ring

theorem transverse_memLp {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    MemLp (fun y ↦ transverseScore y p) 2 (TrGamma.law p) := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h1 := poweredObs_memLp hp 1
  have h2 := poweredObs_memLp hp 2
  simp only [pow_one] at h1
  have h := ((h2.const_mul (1/2)).sub (h1.const_mul (p 0))).add
    (memLp_const (p 0*(p 0-1)/2))
  exact h.ae_eq (ae_of_all _ fun y ↦ by
      change 1/2*poweredObs y p^2-p 0*poweredObs y p+p 0*(p 0-1)/2 = _
      unfold transverseScore; ring)

theorem transverse_mean {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseScore y p ∂TrGamma.law p) = 0 := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h1 := (poweredObs_memLp hp 1).integrable (by norm_num)
  have h2 := (poweredObs_memLp hp 2).integrable (by norm_num)
  simp only [pow_one] at h1
  have hi : Integrable (fun y ↦ (poweredObs y p)^2/2-p 0*poweredObs y p) (TrGamma.law p) :=
    (h2.div_const 2).sub (h1.const_mul (p 0))
  change (∫ y, (poweredObs y p)^2/2-p 0*poweredObs y p+p 0*(p 0-1)/2 ∂TrGamma.law p) = 0
  rw [integral_add hi (integrable_const _),integral_sub (h2.div_const 2) (h1.const_mul _),
    integral_div,integral_const_mul,integral_const,probReal_univ,one_smul]
  have hm1 := poweredObs_moment hp 1
  have hm2 := poweredObs_moment hp 2
  simp only [pow_one,Nat.cast_one,Nat.cast_ofNat] at hm1 hm2
  rw [hm1,hm2,show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne']
  field_simp [Gamma_pos_of_pos hp.1 |>.ne'] <;> ring

def faceScore (y : ℝ) (p : TrGamma.Parameter) : Parameter :=
  WithLp.toLp 2 ![TrGamma.score y p 0,TrGamma.score y p 1,TrGamma.score y p 2,
    transverseScore y p]

theorem faceScore_continuous (p : TrGamma.Parameter) : Continuous (fun y ↦ faceScore y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hc (i : Fin 3) : Continuous (fun y ↦ TrGamma.score y p i) := by
    exact (PiLp.continuous_apply 2 _ i).comp (TrGamma.continuous_score p)
  fin_cases i
  · exact hc 0
  · exact hc 1
  · exact hc 2
  · change Continuous (fun y ↦ transverseScore y p)
    unfold transverseScore poweredObs
    have h : Continuous (fun y : ℝ ↦ exp (p 1*(y-log (p 2)))) := by fun_prop
    exact (((h.pow 2).div_const 2).sub (h.const_mul (p 0))).add continuous_const

theorem faceScore_memLp {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (i : Fin 4) :
    MemLp (fun y ↦ faceScore y p i) 2 (TrGamma.law p) := by
  fin_cases i
  · exact TrGamma.score_memLp hp 0
  · exact TrGamma.score_memLp hp 1
  · exact TrGamma.score_memLp hp 2
  · exact transverse_memLp hp

theorem faceScore_projection_memLp {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (v : Parameter) :
    MemLp (fun y ↦ ⟪faceScore y p,v⟫_ℝ) 2 (TrGamma.law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (faceScore_memLp hp i).mul_const (v i)

theorem faceScore_coord_mean {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (i : Fin 4) :
    (∫ y, faceScore y p i ∂TrGamma.law p) = 0 := by
  fin_cases i
  · exact TrGamma.score_coord_mean hp 0
  · exact TrGamma.score_coord_mean hp 1
  · exact TrGamma.score_coord_mean hp 2
  · exact transverse_mean hp

theorem faceScore_mean {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (v : Parameter) :
    (∫ y, ⟪faceScore y p,v⟫_ℝ ∂TrGamma.law p) = 0 := by
  let := TrGamma.law_isProbabilityMeasure hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((faceScore_memLp hp i).mul_const (v i)).integrable (by norm_num))]
  simp_rw [integral_mul_const,faceScore_coord_mean hp,zero_mul,Finset.sum_const_zero]

def information (p : TrGamma.Parameter) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ cov[fun y ↦ faceScore y p i,fun y ↦ faceScore y p j;TrGamma.law p]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem score_variance {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (v : Parameter) :
    Var[fun y ↦ ⟪faceScore y p,v⟫_ℝ;TrGamma.law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h := faceScore_memLp hp
  rw [← covariance_self (faceScore_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (information p).PosDef := by
  let := TrGamma.law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪faceScore y p,v⟫_ℝ;TrGamma.law p] by
    rw [score_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (faceScore_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ TrGamma.law p := by
    rw [TrGamma.law_eq_withDensity hp]
    apply withDensity_absolutelyContinuous' ((TrGamma.measurable_logDensity p).exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((faceScore_continuous p).inner continuous_const) continuous_const
  let u : TrGamma.Parameter := WithLp.toLp 2 ![v 0,v 1,v 2]
  have hh (y : ℝ) : (∑ i, TrGamma.score y p i*u i)+v 3*transverseScore y p =
      ∫ y, ⟪faceScore y p,v⟫_ℝ ∂TrGamma.law p := by
    have he' : ⟪faceScore y p,v⟫_ℝ = (∫ y, ⟪faceScore y p,v⟫_ℝ ∂TrGamma.law p) := congrFun he y
    have heq : ⟪faceScore y p,v⟫_ℝ = ∑ i, faceScore y p i*v i := by simp [PiLp.inner_apply,mul_comm]
    rw [heq,Fin.sum_univ_four] at he'
    rw [Fin.sum_univ_three]
    change TrGamma.score y p 0*v 0+TrGamma.score y p 1*v 1+
        TrGamma.score y p 2*v 2+v 3*transverseScore y p = _
    have h' : faceScore y p 0*v 0+faceScore y p 1*v 1+faceScore y p 2*v 2+
        faceScore y p 3*v 3 = _ := he'
    change TrGamma.score y p 0*v 0+TrGamma.score y p 1*v 1+
      TrGamma.score y p 2*v 2+transverseScore y p*v 3 = _ at h'
    linarith
  obtain ⟨hu,hv3⟩ := score_projection_constant hp u (v 3) _ hh
  have hv0 : v 0 = 0 := congrArg (fun w : TrGamma.Parameter ↦ w 0) hu
  have hv1 : v 1 = 0 := congrArg (fun w : TrGamma.Parameter ↦ w 1) hu
  have hv2 : v 2 = 0 := congrArg (fun w : TrGamma.Parameter ↦ w 2) hu
  apply hx
  funext i
  fin_cases i <;> assumption

theorem scoreMoments {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    ScoreMoments (TrGamma.law p) (fun y ↦ faceScore y p) (information p) :=
  ⟨information_posDef hp,(faceScore_continuous p).measurable,faceScore_projection_memLp hp,
    faceScore_mean hp,score_variance hp⟩


theorem gamma_moment_one {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p ∂TrGamma.law p) = p 0 := by
  have h := poweredObs_moment hp 1
  simp only [pow_one,Nat.cast_one,Gamma_add_one hp.1.ne'] at h
  rwa [mul_div_cancel_right₀ _ (Gamma_pos_of_pos hp.1).ne'] at h

theorem gamma_moment_two {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p ^ 2 ∂TrGamma.law p) = p 0*(p 0+1) := by
  rw [poweredObs_moment hp 2]
  push_cast
  rw [show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne']
  field_simp [Gamma_pos_of_pos hp.1 |>.ne'] <;> ring

theorem gamma_moment_three {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p ^ 3 ∂TrGamma.law p) = p 0*(p 0+1)*(p 0+2) := by
  rw [poweredObs_moment hp 3]
  push_cast
  rw [show p 0+3=p 0+2+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+2 ≠ 0),
    show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne']
  field_simp [Gamma_pos_of_pos hp.1 |>.ne'] <;> ring

theorem gamma_moment_four {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p ^ 4 ∂TrGamma.law p) = p 0*(p 0+1)*(p 0+2)*(p 0+3) := by
  rw [poweredObs_moment hp 4]
  push_cast
  rw [show p 0+4=p 0+3+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+3 ≠ 0),
    show p 0+3=p 0+2+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+2 ≠ 0),
    show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne']
  field_simp [Gamma_pos_of_pos hp.1 |>.ne'] <;> ring

def transverseQuadratic (y : ℝ) (p : TrGamma.Parameter) : ℝ :=
  let Y := poweredObs y p
  p 0*Y^2/2-Y^3/3-p 0*(p 0-1)*(2*p 0-1)/12

theorem transverse_quadratic_mean {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseQuadratic y p ∂TrGamma.law p) = -p 0*(p 0+3)/4 := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h2 := (poweredObs_memLp hp 2).integrable (by norm_num)
  have h3 := (poweredObs_memLp hp 3).integrable (by norm_num)
  have hi : Integrable (fun y ↦ p 0*poweredObs y p^2/2-poweredObs y p^3/3)
      (TrGamma.law p) := ((h2.const_mul (p 0)).div_const 2).sub (h3.div_const 3)
  unfold transverseQuadratic
  simp only
  rw [integral_sub hi (integrable_const _),
    integral_sub ((h2.const_mul (p 0)).div_const 2) (h3.div_const 3),
    integral_div,integral_div,integral_const_mul,integral_const,probReal_univ,one_smul,
    gamma_moment_two hp,gamma_moment_three hp]
  ring

theorem transverse_square_mean {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, (transverseScore y p)^2 ∂TrGamma.law p) = p 0*(p 0+3)/2 := by
  let := TrGamma.law_isProbabilityMeasure hp
  let k := p 0
  let C := k*(k-1)/2
  have he (y : ℝ) : (transverseScore y p)^2 =
      (1/4)*poweredObs y p^4-k*poweredObs y p^3+(k^2+C)*poweredObs y p^2-
        2*k*C*poweredObs y p+C^2 := by
    unfold transverseScore
    dsimp [k,C]
    ring
  have h1 := (poweredObs_memLp hp 1).integrable (by norm_num)
  have h2 := (poweredObs_memLp hp 2).integrable (by norm_num)
  have h3 := (poweredObs_memLp hp 3).integrable (by norm_num)
  have h4 := (poweredObs_memLp hp 4).integrable (by norm_num)
  simp only [pow_one] at h1
  have hA : Integrable (fun y ↦ (1/4)*poweredObs y p^4-k*poweredObs y p^3)
      (TrGamma.law p) := (h4.const_mul _).sub (h3.const_mul _)
  have hB : Integrable (fun y ↦ (1/4)*poweredObs y p^4-k*poweredObs y p^3+
      (k^2+C)*poweredObs y p^2) (TrGamma.law p) := hA.add (h2.const_mul _)
  have hD : Integrable (fun y ↦ (1/4)*poweredObs y p^4-k*poweredObs y p^3+
      (k^2+C)*poweredObs y p^2-2*k*C*poweredObs y p) (TrGamma.law p) :=
    hB.sub (h1.const_mul _)
  simp_rw [he]
  rw [integral_add hD (integrable_const _),integral_sub hB (h1.const_mul _),
    integral_add hA (h2.const_mul _),integral_sub (h4.const_mul _) (h3.const_mul _)]
  simp only [integral_const_mul,integral_const,probReal_univ,one_smul]
  rw [gamma_moment_four hp,gamma_moment_three hp,gamma_moment_two hp,gamma_moment_one hp]
  dsimp [k,C]
  ring

/-- The inverse-shape entry of the information identity at the face. -/
theorem transverse_information_identity {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    (∫ y, 2*transverseQuadratic y p ∂TrGamma.law p) =
      -(∫ y, (transverseScore y p)^2 ∂TrGamma.law p) := by
  rw [integral_const_mul,transverse_quadratic_mean hp,transverse_square_mean hp]
  ring


theorem log_power_moment {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) (n : ℕ) :
    (∫ y, poweredObs y p^n*(p 1*(y-log (p 2))) ∂TrGamma.law p) =
      Gamma (p 0+(n:ℝ))/Gamma (p 0)*TrGamma.psi (p 0+(n:ℝ)) := by
  let q : TrGamma.Parameter := WithLp.toLp 2 ![p 0+(n:ℝ),p 1,p 2]
  have hq : q ∈ TrGamma.domain := ⟨by change 0 < p 0+(n:ℝ); positivity [hp.1],hp.2.1,hp.2.2⟩
  let W (y : ℝ) := p 1*(y-log (p 2))
  have hratio (y : ℝ) : TrGamma.ratio p q y =
      Gamma (p 0)/Gamma (p 0+(n:ℝ))*(poweredObs y p)^n := by
    have hlog : TrGamma.logDensity y q-TrGamma.logDensity y p =
        log (Gamma (p 0))-log (Gamma (p 0+(n:ℝ)))+(n:ℝ)*W y := by
      change (log (p 1)-log (Gamma (p 0+(n:ℝ)))-(exp (W y)-(p 0+(n:ℝ))*W y))-
        (log (p 1)-log (Gamma (p 0))-(exp (W y)-p 0*W y)) = _
      ring
    rw [TrGamma.ratio,hlog,exp_add,exp_sub,exp_log (Gamma_pos_of_pos hp.1),
      exp_log (Gamma_pos_of_pos (show 0 < p 0+(n:ℝ) from hq.1)),exp_nat_mul]
    rfl
  let := TrGamma.law_isProbabilityMeasure hq
  have hi : Integrable W (TrGamma.law q) := by
    have h := integrable_of_mem_interior_integrableExpSet
      (TrGamma.expSet_interior hq (t := 0) (by simpa using hq.1))
    exact (h.sub (integrable_const (log (p 2)))).const_mul _
  have hm : (∫ y, W y ∂TrGamma.law q) = TrGamma.psi (p 0+(n:ℝ)) := by
    have h := TrGamma.score_coord_mean hq 0
    change (∫ y, W y-TrGamma.psi (p 0+(n:ℝ)) ∂TrGamma.law q) = 0 at h
    rw [integral_sub hi (integrable_const _),integral_const,probReal_univ,one_smul] at h
    linarith
  rw [TrGamma.integral_ratio hp hq W] at hm
  simp_rw [hratio,smul_eq_mul,mul_assoc,integral_const_mul] at hm
  change Gamma (p 0)/Gamma (p 0+(n:ℝ))*
    (∫ y, poweredObs y p^n*W y ∂TrGamma.law p) = _ at hm
  have hpos : 0 < Gamma (p 0)/Gamma (p 0+(n:ℝ)) :=
    div_pos (Gamma_pos_of_pos hp.1) (Gamma_pos_of_pos hq.1)
  have he := (eq_div_iff hpos.ne').mpr (by linarith only [hm] :
    (∫ y, poweredObs y p^n*W y ∂TrGamma.law p)*
      (Gamma (p 0)/Gamma (p 0+(n:ℝ))) = TrGamma.psi (p 0+(n:ℝ)))
  rw [he]
  field_simp [Gamma_pos_of_pos hp.1 |>.ne',Gamma_pos_of_pos hq.1 |>.ne']

theorem psi_add_one {k : ℝ} (hk : 0 < k) : TrGamma.psi (k+1) = TrGamma.psi k + k⁻¹ := by
  have hg := Real.hasDerivAt_Gamma_of_pos hk
  have h2 := (hasDerivAt_id k).mul (hg.congr_deriv hg.deriv.symm)
  have he : (fun k : ℝ ↦ Gamma (k+1)) =ᶠ[𝓝 k] fun k ↦ k*Gamma k := by
    filter_upwards [Ioi_mem_nhds hk] with z hz
    exact Gamma_add_one (ne_of_gt hz)
  have h1' : HasDerivAt (fun k : ℝ ↦ Gamma (k+1)) (deriv Gamma (k+1)) k := by
    have hh := Real.hasDerivAt_Gamma_of_pos (by linarith : 0 < k+1)
    have h := hh.comp k ((hasDerivAt_id k).add_const 1)
    simpa only [hh.deriv,one_mul,mul_one,Function.comp_def,id_eq] using h
  have h := (h1'.congr_of_eventuallyEq he.symm).unique h2
  simp only [id_eq,one_mul] at h
  unfold TrGamma.psi
  rw [Gamma_add_one hk.ne',h]
  field_simp [hk.ne',Gamma_pos_of_pos hk |>.ne']
  ring


/-- Every observation has a C² extension on a neighborhood of every feasible
point, including the face. The neighborhood is allowed to depend on y. -/
theorem contDiffAt_logDensity (y : ℝ) {p : Parameter} (hp : p ∈ domain) :
    ContDiffAt ℝ 2 (logDensity y) p := by
  have h0 : 0 < p 0 := hp.1.1
  have h1 : 0 < p 1 := hp.1.2.1
  have h2 : 0 < p 2 := hp.1.2.2
  have ht : 0 ≤ p 3 := hp.2
  have hc (i : Fin 4) : ContDiffAt ℝ 2 (fun p : Parameter ↦ p i) p :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).contDiff.contDiffAt
  have hw := (hc 1).mul ((contDiffAt_const (c := y)).sub ((hc 2).log h2.ne'))
  have he := hw.exp
  have hγ : ContDiffAt ℝ 2 (log ∘ Gamma) (p 0) := (TrGamma.analyticAt_logGamma h0).contDiffAt
  have hG : ContDiffAt ℝ 2 (fun p : Parameter ↦ log (Gamma (p 0))) p := by
    change ContDiffAt ℝ 2 ((log ∘ Gamma) ∘ (fun p : Parameter ↦ p 0)) p
    exact hγ.comp p (hc 0)
  have hbase : ContDiffAt ℝ 2 (fun p : Parameter ↦ TrGamma.logDensity y (nuisance p)) p := by
    change ContDiffAt ℝ 2 (fun p : Parameter ↦ log (p 1)-log (Gamma (p 0))-
      (exp (p 1*(y-log (p 2)))-p 0*(p 1*(y-log (p 2))))) p
    exact (((hc 1).log h1.ne').sub hG).sub (he.sub ((hc 0).mul hw))
  have hQ : ContDiffAt ℝ 2 (fun p : Parameter ↦ (p 0,p 3)) p :=
    (hc 0).prodMk (hc 3)
  have hq := (GammaRatioSeam.contDiffAt_ratioExt (p 0,p 3)
    (by positivity : 0 < 1+p 0*p 3)).comp p hQ
  have hK : ContDiffAt ℝ 2 (fun p : Parameter ↦ (p 0,poweredObs y (nuisance p),p 3)) p := by
    exact (hc 0).prodMk (he.prodMk (hc 3))
  have hk := (GammaRatioSeam.contDiffAt_kernelExt (p 0,poweredObs y (nuisance p),p 3)
    (by unfold poweredObs; positivity)).comp p hK
  exact (hbase.add hq).add hk


end
end Asymptotics.GammaFace
