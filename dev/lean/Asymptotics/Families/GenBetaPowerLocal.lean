module

public import Asymptotics.Families.KumarLocal
public import Asymptotics.Families.BetaPrimeLocal
public import Asymptotics.Families.LocalRootCommon
public import UnivariateML.Family.Endpoint2GeneralizedBeta
import all Asymptotics.Families.FiniteNear
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.GenBetaPowerLocal

noncomputable section

abbrev V := EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "ψ" => TrGamma.psi

open Kumar (base r h base_pos base_lt_one base_ne_zero log_base_bounds log_base_left log_base_right)

def positiveDomain : Set V := {p | 0 < p 0 ∧ 0 < p 1 ∧ 0 < p 2}
def domain : Set V := positiveDomain ∩ {p | p 2 ≠ 1}

/-- Coordinates are (shape3/power, shape1/lower, shape2/upper).
The observation is log(-log(x/scale)). -/
def logDensity (z : ℝ) (p : V) : ℝ :=
  log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*exp z+
    (p 2-1)*log (base (p 0) z)+z

abbrev law (p : V) := LocalDensity.law logDensity p

def score (z : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![(p 0)⁻¹-p 1*exp z+(p 2-1)*r (p 0) z,
    ψ (p 1+p 2)-ψ (p 1)-p 0*exp z,
    ψ (p 1+p 2)-ψ (p 2)+log (base (p 0) z)]

def hessianMatrix (z : ℝ) (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  let s := deriv ψ (p 1+p 2)
  !![-(p 0)⁻¹^2-(p 2-1)*h (p 0) z,-exp z,r (p 0) z;
    -exp z,s-deriv ψ (p 1),s;
    r (p 0) z,s,s-deriv ψ (p 2)]

def hessian (z : ℝ) (p : V) : V →L[ℝ] V := op (hessianMatrix z p)

theorem isOpen_positiveDomain : IsOpen positiveDomain := by
  have h (i : Fin 3) : IsOpen {p : V | 0 < p i} :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 _ i)
  exact (h 0).inter ((h 1).inter (h 2))

theorem isOpen_domain : IsOpen domain :=
  isOpen_positiveDomain.inter (isOpen_ne.preimage (PiLp.continuous_apply 2 _ 2))

private theorem hasDerivAt_logGamma {p : ℝ} (hp : 0 < p) :
    HasDerivAt (log ∘ Real.Gamma) (ψ p) p := by
  have H := Real.hasDerivAt_Gamma_of_pos hp
  rw [TrGamma.psi,H.deriv]
  exact H.log (Gamma_pos_of_pos hp).ne'

theorem hasFDerivAt_logDensity {p : V} (hp : p∈positiveDomain) (z : ℝ) :
    HasFDerivAt (logDensity z) (innerSL ℝ (score z p)) p := by
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hc := (pr 2).hasFDerivAt (x := p)
  have hG1 := (hasDerivAt_logGamma hp.2.1).comp_hasFDerivAt p hb
  have hG2 := (hasDerivAt_logGamma hp.2.2).comp_hasFDerivAt p hc
  have hGs := (hasDerivAt_logGamma (add_pos hp.2.1 hp.2.2)).comp_hasFDerivAt p (hb.add hc)
  have hl := (Kumar.hasDerivAt_log_base hp.1 z).comp_hasFDerivAt p ha
  have hd := ((((ha.log hp.1.ne').sub ((hG1.add hG2).sub hGs)).sub
    ((ha.mul hb).mul_const (exp z))).add ((hc.sub_const 1).mul hl)).add_const z
  have he : logDensity z =ᶠ[𝓝 p] fun q ↦ log (q 0)-
    (log (Gamma (q 1))+log (Gamma (q 2))-log (Gamma (q 1+q 2)))-
    q 0*q 1*exp z+(q 2-1)*log (base (q 0) z)+z := by
    filter_upwards [isOpen_positiveDomain.mem_nhds hp] with q hq
    unfold logDensity
    rw [BetaPrime.logBeta_eq hq.2.1 hq.2.2]
  refine (hd.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [score,PiLp.inner_apply,Fin.sum_univ_three,sub_apply,smul_apply]
  ring

theorem hasFDerivAt_score {p : V} (hp : p∈positiveDomain) (z : ℝ) :
    HasFDerivAt (score z) (hessian z p) p := by
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hc := (pr 2).hasFDerivAt (x := p)
  have g1 := ((TrGamma.analyticAt_psi hp.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt p hb
  have g2 := ((TrGamma.analyticAt_psi hp.2.2).differentiableAt.hasDerivAt).comp_hasFDerivAt p hc
  have gs := ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2)).differentiableAt.hasDerivAt).comp_hasFDerivAt p (hb.add hc)
  have hr := (Kumar.hasDerivAt_r hp.1 z).comp_hasFDerivAt p ha
  have hl := (Kumar.hasDerivAt_log_base hp.1 z).comp_hasFDerivAt p ha
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ha
  have hop (v : V) (i : Fin 3) :
      (hessian z p v) i = (hessianMatrix z p *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hIa.sub (hb.mul_const (exp z))).add ((hc.sub_const 1).mul hr)).congr_fderiv ?_
    ext v
    change _ = (hessian z p v) 0
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply,inv_pow]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g1).sub (ha.mul_const (exp z))).congr_fderiv ?_
    ext v
    change _ = (hessian z p v) 1
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g2).add hl).congr_fderiv ?_
    ext v
    change _ = (hessian z p v) 2
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    ring

theorem continuous_logDensity (p : V) : Continuous (fun z ↦ logDensity z p) := by
  unfold logDensity base
  by_cases ha : p 0=0
  · simp [ha]; fun_prop
  · fun_prop (disch := intro z; exact base_ne_zero ha z)

theorem continuous_score (p : V) : Continuous (fun z ↦ score z p) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  by_cases ha : p 0=0
  · fin_cases i <;> simp [score,r,base,ha] <;> fun_prop
  · fin_cases i <;> unfold r base <;> fun_prop (disch := intro z; exact base_ne_zero ha z)

theorem continuous_hessian (p : V) : Continuous (fun z ↦ hessian z p) := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  by_cases ha : p 0=0
  · fin_cases i <;> fin_cases j <;> simp [hessianMatrix,r,h,base,ha] <;> fun_prop
  · fin_cases i <;> fin_cases j <;> unfold hessianMatrix r h base <;>
      fun_prop (disch := intro z; first | exact base_ne_zero ha z | exact pow_ne_zero _ (base_ne_zero ha z))

theorem continuousOn_hessian (z : ℝ) : ContinuousOn (hessian z) positiveDomain := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have h0 := (hc 0).continuousOn (s := positiveDomain)
  have h2 := (hc 2).continuousOn (s := positiveDomain)
  have hu := continuous_exp.comp_continuousOn (h0.mul_const (exp z)).neg
  have hv := (continuousOn_const (c := (1:ℝ))).sub hu
  have hvne (p : V) (hp : p∈positiveDomain) : base (p 0) z ≠ 0 := (base_pos hp.1 z).ne'
  have hr := (hu.const_mul (exp z)).div hv hvne
  have hh := (hu.const_mul ((exp z)^2)).div (hv.pow 2) (fun p hp ↦ pow_ne_zero _ (hvne p hp))
  have hψ (i : Fin 3) : ContinuousOn (fun p : V ↦ deriv ψ (p i)) positiveDomain := by
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact hp.1 | exact hp.2.1 | exact hp.2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : V ↦ q i) (hc i).continuousAt).continuousWithinAt
  have hψs : ContinuousOn (fun p : V ↦ deriv ψ (p 1+p 2)) positiveDomain := by
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2)).deriv.continuousAt.comp
      (f := fun q : V ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have h00 := (((h0.inv₀ (fun p hp ↦ hp.1.ne')).pow 2).neg).sub
    ((h2.sub (continuousOn_const (c := (1:ℝ)))).mul hh)
  fin_cases i <;> fin_cases j
  · exact h00
  · exact continuousOn_const
  · exact hr
  · exact continuousOn_const
  · exact hψs.sub (hψ 1)
  · exact hψs
  · exact hr
  · exact hψs
  · exact hψs.sub (hψ 2)


theorem density_normalized {p : V} (hp : p∈positiveDomain) :
    (∫⁻ z, ENNReal.ofReal (exp (logDensity z p))) = 1 := by
  let u (z : ℝ) := exp (-(p 0*exp z))
  let d (z : ℝ) := -(p 0)*exp z*u z
  have hu (z : ℝ) : 0<u z := exp_pos _
  have hv (z : ℝ) : u z<1 := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hp.1 (exp_pos _)))
  have hder (z : ℝ) : HasDerivWithinAt u (d z) univ z := by
    have hh := (((hasDerivAt_exp z).const_mul (p 0)).neg.exp)
    apply hh.hasDerivWithinAt.congr_deriv
    dsimp [d,u]; ring
  have hi : InjOn u univ := by
    intro x _ y _ h
    exact exp_injective (mul_left_cancel₀ hp.1.ne' (neg_inj.mp (exp_injective h)))
  have hr : u '' univ=Ioo 0 1 := by
    ext w
    constructor
    · rintro ⟨z,_,rfl⟩
      exact ⟨hu z,hv z⟩
    · intro hw
      have hq : 0< -log w/p 0 := div_pos (neg_pos.mpr (log_neg hw.1 hw.2)) hp.1
      refine ⟨log (-log w/p 0),mem_univ _,?_⟩
      dsimp [u]
      rw [exp_log hq,mul_div_cancel₀ _ hp.1.ne',neg_neg,exp_log hw.1]
  have hd (z : ℝ) : exp (logDensity z p)=|d z| * betaPDFReal (p 1) (p 2) (u z) := by
    have hdn : d z<0 := by
      change -(p 0)*exp z*u z<0
      exact mul_neg_of_neg_of_pos (mul_neg_of_neg_of_pos (neg_neg_of_pos hp.1) (exp_pos _)) (hu z)
    have hB := beta_pos hp.2.1 hp.2.2
    have hb : base (p 0) z=1-u z := rfl
    rw [abs_of_neg hdn,betaPDFReal,ite_eq_left ⟨hu z,hv z⟩]
    unfold logDensity UnivariateML.Beta.logBeta
    rw [GB2LogLaw.beta_normalizer,Real.rpow_def_of_pos (hu z),
      Real.rpow_def_of_pos (sub_pos.mpr (hv z)),hb]
    have hlu : log (u z)=-(p 0*exp z) := log_exp _
    rw [show log (p 0)-log (ProbabilityTheory.beta (p 1) (p 2))-p 0*p 1*exp z+
        (p 2-1)*log (1-u z)+z =
      (log (p 0)+z+log (u z)-log (ProbabilityTheory.beta (p 1) (p 2)))+
      (log (u z)*(p 1-1)+log (1-u z)*(p 2-1)) by rw [hlu]; ring]
    rw [exp_add,exp_sub,exp_add,exp_add,exp_log hp.1,exp_log (hu z),exp_log hB,exp_add]
    dsimp [d]
    ring
  have hh := lintegral_image_eq_lintegral_abs_deriv_mul MeasurableSet.univ
    (fun z _ ↦ hder z) hi (betaPDF (p 1) (p 2))
  rw [hr,Measure.restrict_univ] at hh
  simp_rw [hd,ENNReal.ofReal_mul (abs_nonneg _)]
  change (∫⁻ z, ENNReal.ofReal |d z| * betaPDF (p 1) (p 2) (u z))=1
  rw [← hh,← lintegral_betaPDF_eq_one hp.2.1 hp.2.2,← lintegral_indicator measurableSet_Ioo]
  apply lintegral_congr
  intro x
  by_cases hx : x∈Ioo (0:ℝ) 1
  · simp [hx]
  · rw [Set.indicator_of_notMem hx]
    by_cases hz : x≤0
    · exact (betaPDF_eq_zero_of_nonpos hz).symm
    · exact (betaPDF_eq_zero_of_one_le (le_of_not_gt (fun hlt ↦ hx ⟨lt_of_not_ge hz,hlt⟩))).symm

theorem law_isProbabilityMeasure {p : V} (hp : p∈positiveDomain) :
    IsProbabilityMeasure (law p) := by
  constructor
  change (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p)))) univ=1
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  exact density_normalized hp


def leftConstant (p : V) : ℝ :=
  log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)+(p 2-1)*log (p 0)
def leftError (p : V) : ℝ := |p 2-1| * log (1+p 0)
def rightConstant (p : V) : ℝ := log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)
def rightError (p : V) : ℝ := |p 2-1| * log (1+(p 0)⁻¹)
def tailRate (p : V) := p 0*p 1

theorem left_density_bounds {p : V} (hp : p∈positiveDomain) {z : ℝ} (hz : z≤0) :
    leftConstant p-leftError p-tailRate p+p 2*z≤logDensity z p ∧
      logDensity z p≤leftConstant p+leftError p+p 2*z := by
  have hb := log_base_left hp.1 hz
  have hab : |log (base (p 0) z)-(log (p 0)+z)| ≤log (1+p 0) :=
    abs_le.mpr ⟨by linarith [hb.1],by linarith [hb.2]⟩
  have hs : |(p 2-1)*(log (base (p 0) z)-(log (p 0)+z))| ≤leftError p := by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hab (abs_nonneg (p 2-1))
  obtain ⟨hlo,hhi⟩ := abs_le.mp hs
  have he := mul_le_mul_of_nonneg_left (exp_le_one_iff.mpr hz) (mul_pos hp.1 hp.2.1).le
  unfold logDensity leftConstant tailRate
  constructor <;> nlinarith only [hlo,hhi,he,mul_pos (mul_pos hp.1 hp.2.1) (exp_pos z)]

theorem right_density_bounds {p : V} (hp : p∈positiveDomain) {z : ℝ} (hz : 0≤z) :
    rightConstant p-rightError p-tailRate p*exp z+z≤logDensity z p ∧
      logDensity z p≤rightConstant p+rightError p-tailRate p*exp z+z := by
  have hb := log_base_right hp.1 hz
  have hab : |log (base (p 0) z)| ≤log (1+(p 0)⁻¹) := by
    rw [abs_of_nonpos hb.2]
    linarith [hb.1]
  have hs : |(p 2-1)*log (base (p 0) z)| ≤rightError p := by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hab (abs_nonneg (p 2-1))
  obtain ⟨hlo,hhi⟩ := abs_le.mp hs
  unfold logDensity rightConstant tailRate
  constructor <;> nlinarith only [hlo,hhi]

theorem tilted_volume_integrable {p : V} (hp : p∈positiveDomain) {t : ℝ}
    (ht : -p 2<t) : Integrable (fun z ↦ exp (logDensity z p+t*z)) := by
  let a := tailRate p
  have ha : 0<a := mul_pos hp.1 hp.2.1
  let C := leftConstant p+leftError p
  let D := rightConstant p+rightError p
  have hleft (z : ℝ) (hz : z≤0) : logDensity z p+t*z≤C+(p 2+t)*z := by
    dsimp [C]; nlinarith only [(left_density_bounds hp hz).2]
  have hright (z : ℝ) (hz : 0≤z) : logDensity z p+t*z≤D-a*exp z+(1+t)*z := by
    dsimp [D]; nlinarith only [(right_density_bounds hp hz).2]
  have htail (z : ℝ) (hz : 0≤z) : -a*exp z+(1+t)*z≤(t+2)^2/(2*a)-z := by
    have hE : z^2/2≤exp z := by
      have h := Real.quadratic_le_exp_of_nonneg hz
      linarith
    have hsq := sq_nonneg (a*z-(t+2))
    have h := mul_le_mul_of_nonneg_left hE ha.le
    have hquad : (t+2)*z-a*exp z≤(t+2)^2/(2*a) := by
      apply (le_div_iff₀ (show 0<2*a by positivity)).mpr
      nlinarith [mul_nonneg ha.le (show 0≤a*exp z-a*z^2/2 by linarith)]
    linarith
  rw [← integrableOn_univ,← Iic_union_Ioi (a := (0:ℝ)),integrableOn_union]
  constructor
  · apply ((integrableOn_exp_mul_Iic (show 0<p 2+t by linarith) 0).const_mul (exp C)).mono'
    · exact (continuous_exp.comp ((continuous_logDensity p).add (continuous_id.const_mul t))).measurable.aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Iic] with z hz
      rw [norm_of_nonneg (exp_pos _).le,← exp_add]
      exact exp_le_exp.mpr (hleft z hz)
  · apply ((integrableOn_exp_mul_Ioi (show (-1:ℝ)<0 by norm_num) 0).const_mul
      (exp (D+(t+2)^2/(2*a)))).mono'
    · exact (continuous_exp.comp ((continuous_logDensity p).add (continuous_id.const_mul t))).measurable.aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz
      rw [norm_of_nonneg (exp_pos _).le,← exp_add]
      apply exp_le_exp.mpr
      have h := hright z hz.le
      linarith [htail z hz.le]

theorem integrable_exp {p : V} (hp : p∈positiveDomain) {t : ℝ}
    (ht : -p 2<t) : Integrable (fun z ↦ exp (t*z)) (law p) := by
  change Integrable _ (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p))))
  have hm : Measurable (fun z ↦ ENNReal.ofReal (exp (logDensity z p))) :=
    (continuous_exp.comp (continuous_logDensity p)).measurable.ennreal_ofReal
  rw [integrable_withDensity_iff hm (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (exp_pos _).le,← exp_add,add_comm (t*_)]
  exact tilted_volume_integrable hp ht

theorem expSet_interior {p : V} (hp : p∈positiveDomain) :
    (0:ℝ) ∈ interior (integrableExpSet (fun z : ℝ ↦ z) (law p)) := by
  apply interior_mono (s := Ioi (-p 2))
  · intro t ht
    exact integrable_exp hp ht
  · rw [isOpen_Ioi.interior_eq]
    exact neg_lt_zero.mpr hp.2.2

theorem integrable_obs {p : V} (hp : p∈positiveDomain) :
    Integrable (fun z : ℝ ↦ z) (law p) :=
  integrable_of_mem_interior_integrableExpSet (expSet_interior hp)

theorem continuousOn_logBeta : ContinuousOn
    (fun p : V ↦ UnivariateML.Beta.logBeta (p 1,p 2)) positiveDomain := by
  let f (p : V) : BetaPrime.Parameter := WithLp.toLp 2 ![p 1,p 2,1]
  have hf : Continuous f := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact PiLp.continuous_apply 2 _ 1
    · exact PiLp.continuous_apply 2 _ 2
    · exact continuous_const
  exact BetaPrime.continuousOn_logBeta.comp hf.continuousOn
    (fun p hp ↦ ⟨hp.2.1,hp.2.2,one_pos⟩)

theorem continuousOn_leftUpper : ContinuousOn (fun p : V ↦ leftConstant p+leftError p) positiveDomain := by
  have hc (i : Fin 3) : ContinuousOn (fun p : V ↦ p i) positiveDomain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have h0 := (hc 0).log (fun p hp ↦ hp.1.ne')
  have hb := (hc 2).sub (continuousOn_const (c := (1:ℝ)))
  have hl := ((continuousOn_const (c := (1:ℝ))).add (hc 0)).log
    (fun p hp ↦ (show 0<1+p 0 by linarith [hp.1]).ne')
  exact ((h0.sub continuousOn_logBeta).add (hb.mul h0)).add (hb.abs.mul hl)

theorem continuousOn_rightUpper : ContinuousOn (fun p : V ↦ rightConstant p+rightError p) positiveDomain := by
  have hc (i : Fin 3) : ContinuousOn (fun p : V ↦ p i) positiveDomain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have h0 := (hc 0).log (fun p hp ↦ hp.1.ne')
  have hb := (hc 2).sub (continuousOn_const (c := (1:ℝ)))
  have hl := ((continuousOn_const (c := (1:ℝ))).add
      ((hc 0).inv₀ (fun p hp ↦ hp.1.ne'))).log
    (fun p hp ↦ (show 0<1+(p 0)⁻¹ by linarith [inv_pos.mpr hp.1]).ne')
  exact (h0.sub continuousOn_logBeta).add (hb.abs.mul hl)

theorem reference_ratio_bound {K : Set V} (hK : IsCompact K)
    (hne : K.Nonempty) (hKD : K ⊆ domain) :
    ∃ w∈domain,∃ C>0,∀ z q,q∈K → LocalDensity.ratio logDensity w q z≤C := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨a,ha,ha'⟩ := hK.exists_isMinOn hne ((hc 0).mul (hc 1)).continuousOn
  obtain ⟨b,hb,hb'⟩ := hK.exists_isMinOn hne (hc 2).continuousOn
  let u := min (b 2/2) (1/2)
  have hu : 0<u := lt_min (half_pos (hKD hb).1.2.2) (by norm_num)
  let w : V := WithLp.toLp 2 ![1,tailRate a/2,u]
  have hw : w∈domain := ⟨⟨one_pos,half_pos (mul_pos (hKD ha).1.1 (hKD ha).1.2.1),hu⟩,
    ne_of_lt ((min_le_right _ _).trans_lt (by norm_num))⟩
  obtain ⟨A,hA⟩ := hK.bddAbove_image (continuousOn_leftUpper.mono (hKD.trans inter_subset_left))
  obtain ⟨B,hB⟩ := hK.bddAbove_image (continuousOn_rightUpper.mono (hKD.trans inter_subset_left))
  let C := max (A-leftConstant w+leftError w+tailRate w) (B-rightConstant w+rightError w)
  refine ⟨w,hw,exp C,exp_pos _,?_⟩
  intro z q hq
  unfold LocalDensity.ratio
  apply exp_le_exp.mpr
  have hqa : tailRate w≤tailRate q := by
    change 1*(tailRate a/2)≤tailRate q
    rw [one_mul]
    exact (half_lt_self (mul_pos (hKD ha).1.1 (hKD ha).1.2.1)).le.trans (ha' hq)
  have hqb : w 2≤q 2 := (min_le_left _ _).trans ((half_lt_self (hKD hb).1.2.2).le.trans (hb' hq))
  by_cases hz : z≤0
  · have h₁ := (left_density_bounds (hKD hq).1 hz).2
    have h₂ := (left_density_bounds hw.1 hz).1
    have h₃ := hA (mem_image_of_mem _ hq)
    dsimp [C]
    linarith [mul_le_mul_of_nonpos_right hqb hz,
      le_max_left (A-leftConstant w+leftError w+tailRate w) (B-rightConstant w+rightError w)]
  · have hz' := le_of_not_ge hz
    have h₁ := (right_density_bounds (hKD hq).1 hz').2
    have h₂ := (right_density_bounds hw.1 hz').1
    have h₃ := hB (mem_image_of_mem _ hq)
    dsimp [C]
    linarith [mul_le_mul_of_nonneg_right hqa (exp_pos z).le,
      le_max_right (A-leftConstant w+leftError w+tailRate w) (B-rightConstant w+rightError w)]


theorem r_eq {a : ℝ} (ha : 0<a) (z : ℝ) :
    r a z=exp z/(exp (a*exp z)-1) := by
  unfold r base
  rw [exp_neg]
  have h := exp_pos (a*exp z)
  have h' : 0<exp (a*exp z)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos ha (exp_pos z)))
  field_simp [h.ne',h'.ne']

theorem r_distinct {a : ℝ} (ha : 0<a) :
    r a (log (2/a)) < r a (log (1/a)) := by
  rw [r_eq ha,r_eq ha,exp_log (div_pos (by norm_num) ha),exp_log (div_pos one_pos ha),
    mul_div_cancel₀ _ ha.ne',mul_div_cancel₀ _ ha.ne']
  have h1 : 0<exp 1-1 := sub_pos.mpr (one_lt_exp_iff.mpr one_pos)
  have h2 : 0<exp 2-1 := sub_pos.mpr (one_lt_exp_iff.mpr (by norm_num))
  apply (div_lt_div_iff₀ h2 h1).mpr
  rw [show (2:ℝ)=1+1 by ring,exp_add]
  have h : 2*(exp 1-1)<exp 1*exp 1-1 := by
    have hsq := sq_pos_of_pos h1
    nlinarith
  have hh := mul_lt_mul_of_pos_left h (inv_pos.mpr ha)
  simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc,one_add_one_eq_two] using hh

theorem score_relations {p : V} (hp : p∈positiveDomain) (v : V)
    (hc : ∃ c : ℝ, ∀ z, ⟪score z p,v⟫_ℝ=c) :
    v 2=0 ∧ p 1*v 0+p 0*v 1=0 ∧ (p 2-1)*v 0=0 := by
  obtain ⟨c,hc⟩ := hc
  let A := p 1*v 0+p 0*v 1
  let B := (p 2-1)*v 0
  let C := (p 0)⁻¹*v 0+(ψ (p 1+p 2)-ψ (p 1))*v 1+
    (ψ (p 1+p 2)-ψ (p 2))*v 2-c
  have he (z : ℝ) : A*exp z=B*r (p 0) z+v 2*log (base (p 0) z)+C := by
    have hh := hc z
    simp [score,PiLp.inner_apply,Fin.sum_univ_three] at hh
    dsimp [A,B,C]
    linarith only [hh]
  have hA : A=0 := by
    by_contra hn
    let M := |B| *(p 0)⁻¹+|v 2| *log (1+(p 0)⁻¹)+|C|
    have hvp : 0< |A| := abs_pos.mpr hn
    let z := max 0 (M/|A|+1)
    have hz : 0≤z := le_max_left _ _
    have hbig : M< |A| *exp z := by
      have hh := mul_le_mul_of_nonneg_left (add_one_le_exp z) hvp.le
      have hm := mul_le_mul_of_nonneg_left (le_max_right 0 (M/|A|+1)) hvp.le
      rw [mul_add,mul_div_cancel₀ _ hvp.ne'] at hm
      linarith
    have hlog := log_base_right hp.1 hz
    have hlog' : |log (base (p 0) z)| ≤log (1+(p 0)⁻¹) := by
      rw [abs_of_nonpos hlog.2]; linarith [hlog.1]
    have hr := Kumar.r_le hp.1 z
    have hr0 := Kumar.r_nonneg hp.1 z
    have h1 := abs_add_le (B*r (p 0) z+v 2*log (base (p 0) z)) C
    rw [← he z,abs_mul,abs_of_pos (exp_pos _)] at h1
    have h2 := abs_add_le (B*r (p 0) z) (v 2*log (base (p 0) z))
    rw [abs_mul B,abs_mul (v 2),abs_of_nonneg hr0] at h2
    dsimp [M] at hbig
    linarith [mul_le_mul_of_nonneg_left hr (abs_nonneg B),
      mul_le_mul_of_nonneg_left hlog' (abs_nonneg (v 2))]
  have hv2 : v 2=0 := by
    by_contra hn
    let M := |B| *(p 0)⁻¹+|C|
    have hvp : 0< |v 2| := abs_pos.mpr hn
    let z := min 0 (-(M/|v 2|+|log (p 0)|+1))
    have hz : z≤0 := min_le_left _ _
    have hb := (log_base_left hp.1 hz).2
    have hneg : log (base (p 0) z)≤0 := log_nonpos (base_pos hp.1 _).le (base_lt_one _ _).le
    have hbig : M< |v 2| *|log (base (p 0) z)| := by
      rw [abs_of_nonpos hneg]
      have h := mul_le_mul_of_nonneg_left (min_le_right 0 (-(M/|v 2|+|log (p 0)|+1))) hvp.le
      have h' := mul_le_mul_of_nonneg_left hb hvp.le
      have h'' := mul_le_mul_of_nonneg_left (le_abs_self (log (p 0))) hvp.le
      rw [mul_neg,mul_add,mul_add,mul_div_cancel₀ _ hvp.ne'] at h
      linarith
    have hh := he z
    rw [hA,zero_mul] at hh
    have heq : v 2*log (base (p 0) z)=-(B*r (p 0) z+C) := by linarith
    have h := abs_add_le (B*r (p 0) z) C
    rw [← abs_neg,← heq,abs_mul] at h
    rw [abs_mul,abs_of_nonneg (Kumar.r_nonneg hp.1 z)] at h
    dsimp [M] at hbig
    linarith [mul_le_mul_of_nonneg_left (Kumar.r_le hp.1 z) (abs_nonneg B)]
  have hB : B=0 := by
    have h1 := he (log (1/p 0))
    have h2 := he (log (2/p 0))
    simp only [hA,hv2,zero_mul,add_zero] at h1 h2
    have hm : B*(r (p 0) (log (1/p 0))-r (p 0) (log (2/p 0)))=0 := by
      linarith only [h1,h2]
    exact (mul_eq_zero.mp hm).resolve_right (sub_pos.mpr (r_distinct hp.1)).ne'
  exact ⟨hv2,hA,hB⟩

theorem score_independent {p : V} (hp : p∈domain) (v : V)
    (hc : ∃ c : ℝ, ∀ z, ⟪score z p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨h2,hA,hB⟩ := score_relations hp.1 v hc
  have h0 : v 0=0 := (mul_eq_zero.mp hB).resolve_left (sub_ne_zero.mpr hp.2)
  rw [h0,mul_zero,zero_add] at hA
  have h1 : v 1=0 := (mul_eq_zero.mp hA).resolve_left hp.1.1.ne'
  ext i
  fin_cases i <;> assumption


open TrGamma (Growth growthProfile)

theorem growthProfile_pow_integrable {p : V} (hp : p∈positiveDomain) (n : ℕ) :
    Integrable (fun y ↦ (growthProfile 1 y)^n) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : MemLp (fun y : ℝ ↦ y) (n:ℝ≥0∞) (law p) := by
    have hh := memLp_of_mem_interior_integrableExpSet (expSet_interior hp) (n:NNReal)
    simpa using hh
  have he : MemLp exp (n:ℝ≥0∞) (law p) := by
    by_cases hn : n=0
    · subst n; simpa using (continuous_exp.aestronglyMeasurable : AEStronglyMeasurable exp (law p))
    · have h := integrable_norm_rpow_iff (p := (n:ℝ≥0∞))
        (continuous_exp.aestronglyMeasurable : AEStronglyMeasurable exp (law p))
        (by exact_mod_cast hn) (by simp)
      have hi : Integrable (fun y ↦ ‖exp y‖^(n:ℝ)) (law p) := by
        simp_rw [Real.norm_eq_abs,abs_of_pos (exp_pos _),Real.rpow_natCast,← Real.exp_nat_mul]
        exact integrable_exp hp (t:=n) (by linarith [hp.2.2,show (0:ℝ)≤n by positivity])
      exact h.mp hi
  have h : MemLp (growthProfile 1) (n:ℝ≥0∞) (law p) := by
    have hh : growthProfile 1 = fun y ↦ 1+|y|+exp y := by funext y; simp [growthProfile]
    rw [hh]
    exact ((memLp_const 1).add hy.abs).add he
  refine h.integrable_norm_pow'.congr (ae_of_all _ fun y ↦ ?_)
  change ‖growthProfile 1 y‖^n=_
  rw [Real.norm_eq_abs,abs_of_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _))]

theorem score_hessian_growth {K : Set V} (hK : IsCompact K) (hKD : K ⊆ positiveDomain) :
    ∃ C≥0,∃ N : ℕ,∀ y p,p∈K →
      ‖score y p‖≤C*(growthProfile 1 y)^N ∧ ‖hessian y p‖≤C*(growthProfile 1 y)^N := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have g (i : Fin 3) : Growth K 1 (fun _ p ↦ p i) := Growth.coeff hK (hc i).continuousOn
  have ga : Growth K 1 (fun _ p ↦ (p 0)⁻¹) :=
    Growth.coeff hK ((hc 0).continuousOn.inv₀ (fun p hp ↦ (hKD hp).1.ne'))
  have ge : Growth K 1 (fun y _ ↦ exp y) :=
    ⟨1,one_pos.le,1,fun y p hp ↦ by
      rw [abs_of_pos (exp_pos _),pow_one,one_mul]
      unfold growthProfile
      simp; linarith [abs_nonneg y]⟩
  have gr : Growth K 1 (fun y p ↦ r (p 0) y) := by
    obtain ⟨C,hC,N,hN⟩ := ga
    refine ⟨C,hC,N,fun y p hp ↦ ?_⟩
    rw [abs_of_nonneg (Kumar.r_nonneg (hKD hp).1 _)]
    exact (Kumar.r_le (hKD hp).1 _).trans ((le_abs_self _).trans (hN y p hp))
  have ghh : Growth K 1 (fun y p ↦ h (p 0) y) := by
    obtain ⟨C,hC,N,hN⟩ := (Growth.const (S:=K) (B:=1) 2).mul (ga.pow 2)
    refine ⟨C,hC,N,fun y p hp ↦ ?_⟩
    rw [abs_of_nonneg (Kumar.h_nonneg (hKD hp).1 _)]
    exact (Kumar.h_le (hKD hp).1 _).trans ((le_abs_self _).trans (hN y p hp))
  have gl : Growth K 1 (fun _ p ↦ log (1+(p 0)⁻¹)) := by
    apply Growth.coeff hK
    exact ((continuousOn_const (c := (1:ℝ))).add ((hc 0).continuousOn.inv₀
      (fun p hp ↦ (hKD hp).1.ne'))).log (fun p hp ↦ (show 0<1+(p 0)⁻¹ by
        have := inv_pos.mpr (hKD hp).1; linarith).ne')
  have glog : Growth K 1 (fun y p ↦ log (base (p 0) y)) := by
    -- the envelope controls |y| separately via its explicit profile
    obtain ⟨D,hD,M,hM⟩ := gl
    refine ⟨1+D,by positivity,1+M,?_⟩
    intro y p hp
    have hlog := log_base_bounds (hKD hp).1 y
    rw [abs_of_nonpos (neg_nonneg.mp hlog.1)]
    have hy : |y| ≤growthProfile 1 y := by unfold growthProfile; linarith [exp_pos (1*y)]
    have hprof := TrGamma.growthProfile_one_le 1 y
    have h1 := pow_le_pow_right₀ hprof (Nat.le_add_right 1 M)
    have h2 := pow_le_pow_right₀ hprof (Nat.le_add_left M 1)
    have hh := (le_abs_self _).trans (hM y p hp)
    rw [add_mul,one_mul]
    linarith [mul_le_mul_of_nonneg_left h2 hD,show growthProfile 1 y≤growthProfile 1 y^(1+M) by
      simpa only [pow_one] using h1]
  have gψ (i : Fin 3) : Growth K 1 (fun _ p ↦ ψ (p i)) := by
    apply Growth.coeff hK
    intro p hp
    have hpos : 0<p i := by fin_cases i <;> first | exact (hKD hp).1 | exact (hKD hp).2.1 | exact (hKD hp).2.2
    exact ((TrGamma.analyticAt_psi hpos).continuousAt.comp
      (f := fun q : V ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gdψ (i : Fin 3) : Growth K 1 (fun _ p ↦ deriv ψ (p i)) := by
    apply Growth.coeff hK
    intro p hp
    have hpos : 0<p i := by fin_cases i <;> first | exact (hKD hp).1 | exact (hKD hp).2.1 | exact (hKD hp).2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : V ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gψs : Growth K 1 (fun _ p ↦ ψ (p 1+p 2)) := by
    apply Growth.coeff hK
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hKD hp).2.1 (hKD hp).2.2)).continuousAt.comp
      (f := fun q : V ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have gdψs : Growth K 1 (fun _ p ↦ deriv ψ (p 1+p 2)) := by
    apply Growth.coeff hK
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hKD hp).2.1 (hKD hp).2.2)).deriv.continuousAt.comp
      (f := fun q : V ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have gq := (g 2).sub (Growth.const 1)
  have gs (i : Fin 3) : Growth K 1 (fun y p ↦ score y p i) := by
    fin_cases i
    · exact (ga.sub ((g 1).mul ge)).add (gq.mul gr)
    · exact (gψs.sub (gψ 1)).sub ((g 0).mul ge)
    · exact (gψs.sub (gψ 2)).add glog
  have gh (i : Fin 3 × Fin 3) : Growth K 1 (fun y p ↦ hessianMatrix y p i.1 i.2) := by
    rcases i with ⟨i,j⟩
    fin_cases i <;> fin_cases j
    · exact ((ga.pow 2).neg).sub (gq.mul ghh)
    · exact ge.neg
    · exact gr
    · exact ge.neg
    · exact gdψs.sub (gdψ 1)
    · exact gdψs
    · exact gr
    · exact gdψs
    · exact gdψs.sub (gdψ 2)
  obtain ⟨Cs,hCs,Ns,hs⟩ := TrGamma.growth_uniform_fin gs
  obtain ⟨Ch,hCh,Nh,hh⟩ := TrGamma.growth_uniform_fin gh
  refine ⟨3*Cs+9*Ch,by positivity,Ns+Nh,?_⟩
  intro y p hp
  let Z := growthProfile 1 y
  have hZ : 1≤Z := TrGamma.growthProfile_one_le _ _
  have hs' : ‖score y p‖≤3*Cs*Z^Ns := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖score y p i‖^2≤(Cs*Z^Ns)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      simpa [Real.norm_eq_abs] using hs i y p hp
    nlinarith only [h 0,h 1,h 2,sq_nonneg (Cs*Z^Ns)]
  have hh' : ‖hessian y p‖≤9*(Ch*Z^Nh) := by
    apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
    intro v
    have hrow (i : Fin 3) : ‖hessian y p v i‖≤3*(Ch*Z^Nh)*‖v‖ := by
      rw [show (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      rw [Matrix.mulVec,dotProduct,Fin.sum_univ_three]
      have h (j : Fin 3) : ‖hessianMatrix y p i j*v j‖≤(Ch*Z^Nh)*‖v‖ := by
        rw [norm_mul]
        exact mul_le_mul (by simpa [Real.norm_eq_abs] using hh (i,j) y p hp)
          (PiLp.norm_apply_le v j) (norm_nonneg _) (by positivity)
      have hsum := norm_add_le (hessianMatrix y p i 0*v 0) (hessianMatrix y p i 1*v 1)
      exact (norm_add_le _ _).trans (by linarith [hsum,h 0,h 1,h 2])
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖hessian y p v i‖^2≤(3*(Ch*Z^Nh)*‖v‖)^2 :=
      pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
    nlinarith only [h 0,h 1,h 2,sq_nonneg (Ch*Z^Nh*‖v‖)]
  constructor
  · exact hs'.trans (mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_right _ _))
      (by positivity) (by positivity))
  · calc
      _ ≤ _ := hh'
      _ = 9*Ch*Z^Nh := by ring
      _ ≤ _ := mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_left _ _))
        (by positivity) (by positivity)

theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian := by
  refine ⟨isOpen_domain,fun p hp ↦ law_isProbabilityMeasure hp.1,
    continuous_logDensity,continuous_score,continuous_hessian,
    fun y ↦ (continuousOn_hessian y).mono inter_subset_left,
    fun p hp y ↦ hasFDerivAt_logDensity hp.1 y,
    fun p hp y ↦ hasFDerivAt_score hp.1 y,fun p hp v ↦ score_independent hp v,?_⟩
  intro p hp
  obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
  let r₀ := ρ/2
  have hr₀ : 0<r₀ := half_pos hρ
  let K := Metric.closedBall p r₀
  have hKD : K⊆domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
  obtain ⟨q,hq,C,hC,hRatio⟩ := reference_ratio_bound (isCompact_closedBall p r₀)
    ⟨p,Metric.mem_closedBall_self hr₀.le⟩ hKD
  obtain ⟨D,hD,N,hGrowth⟩ := score_hessian_growth (isCompact_closedBall p r₀) (hKD.trans inter_subset_left)
  let B := fun y ↦ D*(growthProfile 1 y)^N
  have hBi (p : V) (hp : p∈domain) : Integrable B (law p) :=
    (growthProfile_pow_integrable hp.1 N).const_mul D
  have hB2i (p : V) (hp : p∈domain) : Integrable (fun y ↦ B y^2) (law p) := by
    simpa [B,mul_pow,pow_mul] using (growthProfile_pow_integrable hp.1 (N*2)).const_mul (D^2)
  exact ⟨r₀,hr₀,hKD,q,hq,C,hC,B,hBi p hp,hB2i p hp,hBi q hq,hB2i q hq,
    fun y q hq ↦ ⟨hRatio y q hq,(hGrowth y q hq).1,(hGrowth y q hq).2⟩⟩


def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ := LocalDensity.information logDensity score p

def localLikelihood {p : V} (hp : p∈domain) :
    LocalLikelihood (ν := law p) (LocalDensity.interior regularDensity p hp) logDensity score hessian :=
  LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : V} (hp : p∈domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ y,hessian y p ∂law p) = -op (information p) :=
  LocalDensity.mean_hessian regularDensity hp

theorem coeff_nonneg_of_left_bound {A C : ℝ} (h : ∀ z≤0,A*z≤C) : 0≤A := by
  by_contra hn
  have ha : 0< -A := neg_pos.mpr (lt_of_not_ge hn)
  let z := -( |C|/(-A)+1 )
  have hz : z≤0 := by dsimp [z]; exact neg_nonpos.mpr (by positivity)
  have hh := h z hz
  dsimp [z] at hh
  have he : A * -(|C|/(-A)+1)=|C|-A := by field_simp [ha.ne',show A≠0 by linarith]; ring
  rw [he] at hh
  linarith [le_abs_self C]

theorem coeff_nonpos_of_right_bound {A C : ℝ} (h : ∀ z≥0,A*exp z≤C) : A≤0 := by
  by_contra hn
  have ha : 0<A := lt_of_not_ge hn
  let z := max 0 (|C|/A+1)
  have hz : 0≤z := le_max_left _ _
  have hh := h z hz
  have h1 := mul_le_mul_of_nonneg_left (add_one_le_exp z) ha.le
  have h2 := mul_le_mul_of_nonneg_left (le_max_right 0 (|C|/A+1)) ha.le
  rw [mul_add,mul_div_cancel₀ _ ha.ne'] at h2
  linarith [le_abs_self C]

theorem tail_identification {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain)
    (h : (fun z ↦ logDensity z p) = fun z ↦ logDensity z q) :
    p 2=q 2 ∧ tailRate p=tailRate q := by
  have he (p q : V) (hp : p∈positiveDomain) (hq : q∈positiveDomain)
      (h : (fun z ↦ logDensity z p) = fun z ↦ logDensity z q) :
      q 2≤p 2 ∧ tailRate q≤tailRate p := by
    constructor
    · have hh : ∀ z≤0,(p 2-q 2)*z≤leftConstant q+leftError q-leftConstant p+leftError p+tailRate p := by
        intro z hz
        linarith [(left_density_bounds hp hz).1,(left_density_bounds hq hz).2,congrFun h z]
      exact sub_nonneg.mp (coeff_nonneg_of_left_bound hh)
    · have hh : ∀ z≥0,(tailRate q-tailRate p)*exp z≤
          rightConstant q+rightError q-rightConstant p+rightError p := by
        intro z hz
        linarith [(right_density_bounds hp hz).1,(right_density_bounds hq hz).2,congrFun h z]
      exact sub_nonpos.mp (coeff_nonpos_of_right_bound hh)
  exact ⟨le_antisymm (he q p hq hp h.symm).1 (he p q hp hq h).1,
    le_antisymm (he q p hq hp h.symm).2 (he p q hp hq h).2⟩

theorem log_base_tendsto_zero {a : ℝ} (ha : 0<a) :
    Tendsto (fun z ↦ log (base a z)) atTop (𝓝 0) := by
  have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
    ((tendsto_const_mul_atTop_of_pos ha).mpr tendsto_exp_atTop))
  have h' := (tendsto_const_nhds (x := (1:ℝ))).sub h
  have he : Tendsto (base a) atTop (𝓝 1) := by
    change Tendsto (fun z ↦ 1-exp (-(a*exp z))) atTop (𝓝 1)
    simpa [Function.comp_apply] using h'
  have hl := (continuousAt_log one_ne_zero).tendsto.comp he
  change Tendsto (log ∘ base a) atTop (𝓝 0)
  simpa using hl

theorem identifiable {p q : V} (hp : p∈domain) (hq : q∈domain)
    (h : (fun z ↦ logDensity z p) = fun z ↦ logDensity z q) : p=q := by
  obtain ⟨h2,hA⟩ := tail_identification hp.1 hq.1 h
  have he (z : ℝ) : rightConstant q-rightConstant p=
      (p 2-1)*(log (base (p 0) z)-log (base (q 0) z)) := by
    have hh := congrFun h z
    simp only [logDensity] at hh
    unfold rightConstant
    have hA' : p 0*p 1=q 0*q 1 := hA
    rw [hA',h2] at hh
    rw [h2]
    linarith only [hh]
  have ht := ((log_base_tendsto_zero hp.1.1).sub (log_base_tendsto_zero hq.1.1)).const_mul (p 2-1)
  have hc : rightConstant q-rightConstant p=0 := by
    have heq : (fun z ↦ (p 2-1)*(log (base (p 0) z)-log (base (q 0) z))) =
        fun _ ↦ rightConstant q-rightConstant p := funext fun z ↦ (he z).symm
    rw [heq] at ht
    simpa using tendsto_nhds_unique tendsto_const_nhds ht
  have hlog := he 0
  rw [hc,eq_comm] at hlog
  have hbase := Real.log_injOn_pos (base_pos hp.1.1 0) (base_pos hq.1.1 0)
    (sub_eq_zero.mp ((mul_eq_zero.mp hlog).resolve_left (sub_ne_zero.mpr hp.2)))
  unfold base at hbase
  have h0 := neg_inj.mp (exp_injective (sub_right_inj.mp hbase))
  simp only [exp_zero,mul_one] at h0
  have h1 : p 1=q 1 := by
    change p 0*p 1=q 0*q 1 at hA
    rw [h0] at hA
    exact mul_left_cancel₀ hq.1.1.ne' hA
  ext i
  fin_cases i <;> assumption

theorem integrable_logDensity_positive {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain) :
    Integrable (fun y ↦ logDensity y q) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy := integrable_obs hp
  have he : Integrable exp (law p) := by simpa using integrable_exp hp (t:=1) (by linarith [hp.2.2])
  have hl : Integrable (fun z ↦ log (base (q 0) z)) (law p) := by
    apply (hy.abs.add (integrable_const (log (1+(q 0)⁻¹)))).mono'
    · exact (show Continuous (fun z ↦ log (base (q 0) z)) from by
        unfold base; fun_prop (disch := intro z; exact (base_pos hq.1 z).ne')).measurable.aestronglyMeasurable
    · exact ae_of_all _ fun z ↦ by
        rw [Real.norm_eq_abs,abs_of_nonpos (neg_nonneg.mp (log_base_bounds hq.1 z).1)]
        exact (log_base_bounds hq.1 z).2
  unfold logDensity
  exact ((((integrable_const (log (q 0)-UnivariateML.Beta.logBeta (q 1,q 2))).sub
    (he.const_mul (q 0*q 1))).add (hl.const_mul (q 2-1))).add hy)
theorem integrable_logDensity {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun y ↦ logDensity y q) (law p) := integrable_logDensity_positive hp.1 hq.1

theorem distinct_ae {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q≠p) :
    ¬ (fun y ↦ logDensity y q) =ᵐ[law p] fun y ↦ logDensity y p := by
  intro h
  have hac : (volume : Measure ℝ) ≪ law p := by
    apply withDensity_absolutelyContinuous'
      ((continuous_logDensity _).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  exact hne (identifiable hq hp (Measure.eq_of_ae_eq (hac.ae_eq h)
    (continuous_logDensity _) (continuous_logDensity _)))

theorem expected_gap {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q≠p) :
    (∫ y,logDensity y q ∂law p) < ∫ y,logDensity y p ∂law p := by
  let := law_isProbabilityMeasure hp.1
  let R := BetaPrimeCommon.rootRatio logDensity p q
  have hsq (x : ℝ) : (R x)^2 = LocalDensity.ratio logDensity p q x := by
    unfold R BetaPrimeCommon.rootRatio LocalDensity.ratio
    rw [← Real.exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun x ↦ R x^2) (law p) := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integrable regularDensity hq
  have hn : (∫ x,R x^2 ∂law p)=1 := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integral_one regularDensity hq
  have hRi : Integrable R (law p) := by
    apply (hi2.add (integrable_const 1)).mono'
      ((show Measurable R from by
        unfold R BetaPrimeCommon.rootRatio
        exact ((((continuous_logDensity _).measurable).sub
          ((continuous_logDensity _).measurable)).div_const _).exp).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0<R x from exp_pos _)]
      change R x ≤ R x^2+1
      nlinarith [sq_nonneg (R x-1)]
  have hlt := BetaPrimeCommon.rootRatio_integral_lt_one hRi hi2 hn (distinct_ae hp hq hne)
  have hbound := integral_mono (integrable_logDensity hp hq)
    ((integrable_logDensity hp hp).add ((hRi.sub (integrable_const 1)).const_mul 2))
    (fun x ↦ BetaPrimeCommon.log_le_surrogate logDensity p q x)
  change (∫ x,logDensity x q ∂law p) ≤
    ∫ x,logDensity x p+2*(R x-1) ∂law p at hbound
  have he := integral_add (integrable_logDensity hp hp) ((hRi.sub (integrable_const 1)).const_mul 2)
  change (∫ x,logDensity x p+2*(R x-1) ∂law p) = _ at he
  rw [he] at hbound
  change (∫ x,logDensity x q ∂law p) ≤
    (∫ x,logDensity x p ∂law p)+(∫ x,2*(R x-1) ∂law p) at hbound
  rw [integral_const_mul] at hbound
  have hi := integral_sub hRi (integrable_const 1)
  change (∫ x,R x-1 ∂law p) = _ at hi
  rw [hi] at hbound
  simp only [integral_const,probReal_univ,one_smul] at hbound
  exact hbound.trans_lt (by
    change (∫ x, logDensity x p ∂law p)+2*((∫ x,R x ∂law p)-1) < _
    linarith)

theorem compact_excludes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hKD : K ⊆ domain) (_ht : p∈K)
    (hA : IsCompact A) (hAK : A⊆K) (htA : p∉A) :
    ∃ δ>0, Excludes P (meanGap s logDensity p) A δ := by
  let := law_isProbabilityMeasure hp.1
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuousOn_leftUpper.mono (hKD.trans inter_subset_left))
  obtain ⟨N,hN⟩ := hK.bddAbove_image (continuousOn_rightUpper.mono (hKD.trans inter_subset_left))
  let g := fun z ↦ max M N+|z|
  have gi : Integrable g (law p) := (integrable_const _).add (integrable_obs hp.1).abs
  have hcont (z : ℝ) : ContinuousOn (logDensity z) K := fun q hq ↦
    (hasFDerivAt_logDensity (hKD hq).1 z).continuousAt.continuousWithinAt
  exact compact_excludes_of_continuous s hA hAK htA
    (continuous_logDensity p).measurable (integrable_logDensity hp hp)
    (fun q _ ↦ (continuous_logDensity q).measurable)
    (fun q hq ↦ integrable_logDensity hp (hKD hq)) hcont
    (fun q hq ↦ ⟨univ,g,isOpen_univ,mem_univ _,gi,ae_of_all _ fun z u hu ↦ by
      by_cases hz : z≤0
      · have h := (left_density_bounds (hKD hu.1).1 hz).2
        dsimp [g]
        linarith [hM (mem_image_of_mem _ hu.1),le_max_left M N,abs_nonneg z,
          mul_nonpos_of_nonneg_of_nonpos (hKD hu.1).1.2.2.le hz]
      · have h := (right_density_bounds (hKD hu.1).1 (le_of_not_ge hz)).2
        dsimp [g]
        have hr : 0<tailRate u*exp z := mul_pos (mul_pos (hKD hu.1).1.1 (hKD hu.1).1.2.1) (exp_pos z)
        linarith [hN (mem_image_of_mem _ hu.1),le_max_right M N,le_abs_self z,hr]⟩)
    (fun q hq hne ↦ expected_gap hp (hKD hq) hne)

namespace CompactSlice

open Asymptotics.Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Every fixed-scale generalized beta regular regime is a coordinate slice of
the normalized log(-log(x/scale)) law. Coefficients are not changed: the injection gives
the reported order of the free block. -/
theorem compact_slice_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 3) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : FiniteNear.NearMaximizes s
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GenBetaPowerLocal.information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0) := by
  let A := includeCoordinates e
  let t := freeTruth e p
  let φ := chart A p t
  let L := fun y z ↦ logDensity y (φ z)
  have hc : Continuous φ := by unfold φ chart; fun_prop
  have htφ : φ t=p := by simp [φ,chart]
  have hinj : Function.Injective φ := by
    intro z u he
    have hh : A (z-t)=A (u-t) := add_left_cancel he
    exact sub_left_inj.mp ((includeCoordinates_isometry e).injective hh)
  have hs : Consistent P m.estimate t := by
    apply LocalRoot.consistent_of_compact_exclusion s (interior_subset ht) _ m hf
    intro ε hε
    let C := K ∩ {z | ε ≤ dist z t}
    have hC : IsCompact C := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    obtain ⟨δ,hδ,G,hG,hbG⟩ := compact_excludes hp s
      (hK.image hc) (by rintro _ ⟨z,hz,rfl⟩; exact hKD hz)
      (by rw [← htφ]; exact mem_image_of_mem _ (interior_subset ht)) (hC.image hc)
      (image_mono inter_subset_left)
      (by rintro ⟨z,hz,hzp⟩
          have he := hinj (hzp.trans htφ.symm)
          have hh := hz.2
          change ε ≤ dist z t at hh
          simp [he,not_le.mpr hε] at hh)
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    have h := hbG n w hw (φ z) (mem_image_of_mem _ hz)
    change δ < meanGap s L t n w z
    unfold meanGap L
    rw [htφ]
    exact h
  let h := localLikelihood hp
  have hl := local_restrict h A (includeCoordinates_isometry e) t
  have hmom := scoreMoments_restrict (scoreMoments hp) A (includeCoordinates_isometry e).injective
  have hmean := mean_hessian_restrict h A (mean_hessian hp)
  have he := LocalRoot.compact_near_limit_of_consistent s
    (p := point A (LocalDensity.interior regularDensity p hp) t)
    ht hl (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmom)
    (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmean)
    m hf hs
  simpa only [point,t,A,includeCoordinates_information] using he

theorem exists_compact_slice {p : V} (hp : p ∈ domain) (e : Fin k ↪ Fin 3) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K := by
  let t := point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (t.isOpen_domain.mem_nhds t.truth_mem)
  exact ⟨Metric.closedBall t.truth (r/2),isCompact_closedBall _ _,
    (Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub,
    mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))⟩

end CompactSlice
/-- Exact fixed-scale change of data, including the parameter-independent
Jacobian. Coordinate order is (shape3,shape1,shape2). -/
theorem dossier_identity (b z : ℝ) (hb : 0<b) (p : V) :
    UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ b*exp (-exp z)) b (p 1) (p 2) (p 0) +
      (log b+z-exp z) = logDensity z p := by
  unfold UnivariateML.Endpoint2GeneralizedBeta.logLik UnivariateML.Endpoint2GeneralizedBeta.unitData
  simp only [Fin.sum_univ_one]
  rw [mul_div_cancel_left₀ _ hb.ne',
    Real.rpow_def_of_pos (exp_pos _),log_exp,log_mul hb.ne' (exp_ne_zero _),log_exp]
  unfold logDensity base
  rw [show -exp z*p 0=-(p 0*exp z) by ring]
  ring_nf


namespace HeldLower

open Asymptotics.Held
local notation "U" => EuclideanSpace ℝ (Fin 2)

def inc : Fin 2 ↪ Fin 3 :=
  ⟨fun i ↦ if i=0 then 0 else 2,by intro i j h; fin_cases i <;> fin_cases j <;> simp_all⟩

def A : U →L[ℝ] V := includeCoordinates inc

def embed (b : ℝ) (u : U) : V := WithLp.toLp 2 ![u 0,b,u 1]

theorem embed_eq (b : ℝ) (u : U) : embed b u = WithLp.toLp 2 ![0,b,0]+A u := by
  ext i
  fin_cases i <;> simp [embed,A,includeCoordinates_apply,inc,Fin.sum_univ_two]

theorem derivative_embed (b : ℝ) (u : U) : HasFDerivAt (embed b) A u := by
  have he : embed b = fun z ↦ WithLp.toLp 2 ![0,b,0]+A z := funext (embed_eq b)
  rw [he]
  exact A.hasFDerivAt.const_add _

theorem continuous_embed (b : ℝ) : Continuous (embed b) := by
  have he : embed b = fun z ↦ WithLp.toLp 2 ![0,b,0]+A z := funext (embed_eq b)
  rw [he]
  fun_prop

def domain : Set U := {u | 0<u 0 ∧ 0<u 1}

theorem isOpen_domain : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))

theorem embed_mem {b : ℝ} (hb : 0<b) {u : U} (hu : u∈domain) :
    embed b u∈positiveDomain := ⟨hu.1,hb,hu.2⟩

def L (b y : ℝ) (u : U) := logDensity y (embed b u)
def S (b y : ℝ) (u : U) := A.adjoint (score y (embed b u))
def H (b y : ℝ) (u : U) := compress A (hessian y (embed b u))
abbrev law (b : ℝ) (u : U) := LocalDensity.law (L b) u

theorem rank {b : ℝ} (hb : 0<b) {u : U} (hu : u∈domain) (v : U)
    (hv : ∃ c : ℝ, ∀ y, ⟪S b y u,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := hv
  have he (y : ℝ) : ⟪score y (embed b u),A v⟫_ℝ=c := by
    rw [← ContinuousLinearMap.adjoint_inner_left A v (score y (embed b u))]
    exact hc y
  obtain ⟨h2,hA,hB⟩ := score_relations (embed_mem hb hu) (A v) ⟨c,he⟩
  have h1 : (A v) 1=0 := by
    apply includeCoordinates_held
    rintro ⟨i,hi⟩
    fin_cases i <;> simp [inc] at hi
  have hv1 : v 1=0 := by
    have h := includeCoordinates_free inc v 1
    change (A v) 2=v 1 at h
    rw [h2] at h
    exact h.symm
  have hv0 : v 0=0 := by
    have hh := includeCoordinates_free inc v 0
    change (A v) 0=v 0 at hh
    rw [h1,hh] at hA
    change b*v 0+u 0*0=0 at hA
    exact (mul_eq_zero.mp (by simpa using hA)).resolve_left hb.ne'
  ext i
  fin_cases i <;> assumption

theorem reference_ratio_bound {b : ℝ} (hb : 0<b) {K : Set U}
    (hK : IsCompact K) (hne : K.Nonempty) (hKD : K⊆domain) :
    ∃ w∈domain,∃ C>0,∀ y u,u∈K → LocalDensity.ratio (L b) w u y≤C := by
  have hc (i : Fin 2) : Continuous (fun p : U ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨a,ha,ha'⟩ := hK.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨q,hq,hq'⟩ := hK.exists_isMinOn hne (hc 1).continuousOn
  let w : U := WithLp.toLp 2 ![a 0/2,q 1/2]
  have hw : w∈domain := ⟨half_pos (hKD ha).1,half_pos (hKD hq).2⟩
  let J := embed b '' K
  have hJ : IsCompact J := hK.image (continuous_embed b)
  have hJD : J⊆positiveDomain := by
    rintro q ⟨z,hz,rfl⟩
    exact embed_mem hb (hKD hz)
  obtain ⟨M,hM⟩ := hJ.bddAbove_image (continuousOn_leftUpper.mono hJD)
  obtain ⟨N,hN⟩ := hJ.bddAbove_image (continuousOn_rightUpper.mono hJD)
  let v := embed b w
  let C := max (M-leftConstant v+leftError v+tailRate v) (N-rightConstant v+rightError v)
  refine ⟨w,hw,exp C,exp_pos _,?_⟩
  intro y u hu
  unfold LocalDensity.ratio L
  apply exp_le_exp.mpr
  have hvalid := embed_mem hb (hKD hu)
  have hvalid' := embed_mem hb hw
  have hqa : tailRate v≤tailRate (embed b u) := by
    change (a 0/2)*b≤u 0*b
    exact mul_le_mul_of_nonneg_right ((half_lt_self (hKD ha).1).le.trans (ha' hu)) hb.le
  have hqb : v 2≤(embed b u) 2 := (half_lt_self (hKD hq).2).le.trans (hq' hu)
  by_cases hz : y≤0
  · have h1 := (left_density_bounds hvalid hz).2
    have h2 := (left_density_bounds hvalid' hz).1
    have h3 := hM (mem_image_of_mem _ (mem_image_of_mem _ hu))
    dsimp [C]
    linarith [mul_le_mul_of_nonpos_right hqb hz,
      le_max_left (M-leftConstant v+leftError v+tailRate v) (N-rightConstant v+rightError v)]
  · have h1 := (right_density_bounds hvalid (le_of_not_ge hz)).2
    have h2 := (right_density_bounds hvalid' (le_of_not_ge hz)).1
    have h3 := hN (mem_image_of_mem _ (mem_image_of_mem _ hu))
    dsimp [C]
    linarith [mul_le_mul_of_nonneg_right hqa (exp_pos y).le,
      le_max_right (M-leftConstant v+leftError v+tailRate v) (N-rightConstant v+rightError v)]

set_option maxHeartbeats 800000 in
theorem regularDensity {b : ℝ} (hb : 0<b) :
    LocalDensity.RegularDensity domain (L b) (S b) (H b) := by
  refine ⟨isOpen_domain,fun u hu ↦ law_isProbabilityMeasure (embed_mem hb hu),
    fun u ↦ continuous_logDensity (embed b u),
    fun u ↦ A.adjoint.continuous.comp (continuous_score (embed b u)),
    fun u ↦ (compress A).continuous.comp (continuous_hessian (embed b u)),?_,?_,?_,
    fun u hu v ↦ rank hb hu v,?_⟩
  · intro y
    exact (compress A).continuous.comp_continuousOn ((continuousOn_hessian y).comp
      (continuous_embed b).continuousOn (fun u hu ↦ embed_mem hb hu))
  · intro u hu y
    have h := (hasFDerivAt_logDensity (embed_mem hb hu) y).comp u (derivative_embed b u)
    apply h.congr_fderiv
    ext v
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  · intro u hu y
    exact A.adjoint.hasFDerivAt.comp u
      ((hasFDerivAt_score (embed_mem hb hu) y).comp u (derivative_embed b u))
  · intro p hp
    obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
    let ρ₀ := ρ/2
    have hρ₀ : 0<ρ₀ := half_pos hρ
    let K := Metric.closedBall p ρ₀
    have hKD : K⊆domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
    obtain ⟨q,hq,C,hC,hRatio⟩ := reference_ratio_bound hb (isCompact_closedBall p ρ₀)
      ⟨p,Metric.mem_closedBall_self hρ₀.le⟩ hKD
    let J := embed b '' K
    have hJ : IsCompact J := (isCompact_closedBall p ρ₀).image (continuous_embed b)
    have hJD : J⊆positiveDomain := by rintro z ⟨u,hu,rfl⟩; exact embed_mem hb (hKD hu)
    obtain ⟨D,hD,N,hGrowth⟩ := score_hessian_growth hJ hJD
    let B := fun y ↦ (‖A.adjoint‖+‖compress A‖)*D*(growthProfile 1 y)^N
    have hBi (u : U) (hu : u∈domain) : Integrable B (law b u) :=
      (growthProfile_pow_integrable (embed_mem hb hu) N).const_mul _
    have hB2i (u : U) (hu : u∈domain) : Integrable (fun y ↦ B y^2) (law b u) := by
      change Integrable (fun y ↦ B y^2) (GenBetaPowerLocal.law (embed b u))
      have he : (fun y ↦ B y^2) = fun y ↦
          ((‖A.adjoint‖+‖compress A‖)*D)^2*(growthProfile 1 y)^(N*2) := by
        funext y
        simp only [B,mul_pow,pow_mul]
      rw [he]
      exact (growthProfile_pow_integrable (embed_mem hb hu) (N*2)).const_mul _
    refine ⟨ρ₀,hρ₀,hKD,q,hq,C,hC,B,hBi p hp,hB2i p hp,hBi q hq,hB2i q hq,?_⟩
    intro y u hu
    have h := hGrowth y (embed b u) (mem_image_of_mem _ hu)
    have hP : 0≤D*(growthProfile 1 y)^N := mul_nonneg hD
      (pow_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) _)
    refine ⟨hRatio y u hu,?_,?_⟩
    · unfold S B
      calc
        _ ≤ ‖A.adjoint‖*(D*(growthProfile 1 y)^N) :=
          (A.adjoint.le_opNorm _).trans (mul_le_mul_of_nonneg_left h.1 (norm_nonneg _))
        _ ≤ (‖A.adjoint‖+‖compress A‖)*(D*(growthProfile 1 y)^N) :=
          mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (norm_nonneg (compress A))) hP
        _ = _ := by ring
    · unfold H B
      calc
        _ ≤ ‖compress A‖*(D*(growthProfile 1 y)^N) :=
          ((compress A).le_opNorm _).trans (mul_le_mul_of_nonneg_left h.2 (norm_nonneg _))
        _ ≤ (‖A.adjoint‖+‖compress A‖)*(D*(growthProfile 1 y)^N) :=
          mul_le_mul_of_nonneg_right (le_add_of_nonneg_left (norm_nonneg A.adjoint)) hP
        _ = _ := by ring


theorem identifiable {b : ℝ} (hb : 0<b) {p q : U} (hp : p∈domain) (hq : q∈domain)
    (h : (fun z ↦ L b z p) = fun z ↦ L b z q) : p=q := by
  obtain ⟨h1,h0⟩ := tail_identification (embed_mem hb hp) (embed_mem hb hq) h
  change p 1=q 1 at h1
  change p 0*b=q 0*b at h0
  have h0' := mul_right_cancel₀ hb.ne' h0
  ext i
  fin_cases i <;> assumption


theorem distinct_ae {b : ℝ} (hb : 0<b) {p q : U} (hp : p∈domain) (hq : q∈domain) (hne : q≠p) :
    ¬ (fun y ↦ L b y q) =ᵐ[law b p] fun y ↦ L b y p := by
  intro h
  have hac : (volume : Measure ℝ) ≪ law b p := by
    apply withDensity_absolutelyContinuous'
      ((continuous_logDensity (embed b p)).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  exact hne (identifiable hb hq hp (Measure.eq_of_ae_eq (hac.ae_eq h)
    (continuous_logDensity (embed b q)) (continuous_logDensity (embed b p))))

theorem integrable_logDensity {b : ℝ} (hb : 0<b) {p q : U} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun y ↦ L b y q) (law b p) :=
  integrable_logDensity_positive (embed_mem hb hp) (embed_mem hb hq)

theorem expected_gap {b : ℝ} (hb : 0<b) {p q : U} (hp : p∈domain) (hq : q∈domain) (hne : q≠p) :
    (∫ y,L b y q ∂law b p) < ∫ y,L b y p ∂law b p := by
  letI : IsProbabilityMeasure (law b p) := law_isProbabilityMeasure (embed_mem hb hp)
  let R := BetaPrimeCommon.rootRatio (L b) p q
  have hsq (x : ℝ) : (R x)^2 = LocalDensity.ratio (L b) p q x := by
    unfold R BetaPrimeCommon.rootRatio LocalDensity.ratio
    rw [← Real.exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun x ↦ R x^2) (law b p) := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integrable (regularDensity hb) hq
  have hn : (∫ x,R x^2 ∂law b p)=1 := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integral_one (regularDensity hb) hq
  have hRi : Integrable R (law b p) := by
    apply (hi2.add (integrable_const 1)).mono'
      ((show Measurable R from by
        unfold R BetaPrimeCommon.rootRatio
        exact (((continuous_logDensity (embed b q)).measurable.sub
          (continuous_logDensity (embed b p)).measurable).div_const _).exp).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0<R x from exp_pos _)]
      change R x≤R x^2+1
      nlinarith [sq_nonneg (R x-1)]
  have hlt := BetaPrimeCommon.rootRatio_integral_lt_one hRi hi2 hn (distinct_ae hb hp hq hne)
  have hbound := integral_mono (integrable_logDensity hb hp hq)
    ((integrable_logDensity hb hp hp).add ((hRi.sub (integrable_const 1)).const_mul 2))
    (fun x ↦ BetaPrimeCommon.log_le_surrogate (L b) p q x)
  change (∫ x,L b x q ∂law b p) ≤ ∫ x,L b x p+2*(R x-1) ∂law b p at hbound
  have he := integral_add (integrable_logDensity hb hp hp) ((hRi.sub (integrable_const 1)).const_mul 2)
  change (∫ x,L b x p+2*(R x-1) ∂law b p) = _ at he
  rw [he] at hbound
  change (∫ x,L b x q ∂law b p) ≤ (∫ x,L b x p ∂law b p)+(∫ x,2*(R x-1) ∂law b p) at hbound
  rw [integral_const_mul] at hbound
  have hi := integral_sub hRi (integrable_const 1)
  change (∫ x,R x-1 ∂law b p) = _ at hi
  rw [hi] at hbound
  simp only [integral_const,probReal_univ,one_smul] at hbound
  exact hbound.trans_lt (by
    change (∫ x,L b x p ∂law b p)+2*((∫ x,R x ∂law b p)-1)<_
    linarith)

def information (b : ℝ) (u : U) : Matrix (Fin 2) (Fin 2) ℝ :=
  LocalDensity.information (L b) (S b) u

/-- Holding the lower beta shape removes the redundancy at upper shape
one. This theorem includes that point, unlike the full-rank three-shape
chart. Free coordinates are (shape3, shape2). -/
theorem compact_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {b : ℝ} (hb : 0<b) {p : U} (hp : p∈domain) (s : IIDSample P (law b p))
    {K : Set U} (hK : IsCompact K) (hKD : K⊆domain) (ht : p∈interior K)
    (m : EstimatorSequence Ω U) (hf : FiniteNear.NearMaximizes s (L b) K m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information b p) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  letI : IsProbabilityMeasure (law b p) := law_isProbabilityMeasure (embed_mem hb hp)
  let J := embed b '' K
  have hJ : IsCompact J := hK.image (continuous_embed b)
  have hJD : J⊆positiveDomain := by
    rintro z ⟨u,hu,rfl⟩
    exact embed_mem hb (hKD hu)
  obtain ⟨M,hM⟩ := hJ.bddAbove_image (continuousOn_leftUpper.mono hJD)
  obtain ⟨N,hN⟩ := hJ.bddAbove_image (continuousOn_rightUpper.mono hJD)
  let g := fun z ↦ max M N+|z|
  have gi : Integrable g (law b p) := (integrable_const _).add (integrable_obs (embed_mem hb hp)).abs
  let R := regularDensity hb
  let t := LocalDensity.interior R p hp
  have h := LocalDensity.localLikelihood R hp
  apply LocalRoot.compact_near_limit s (p:=t) hK ht
    (fun u _ ↦ (continuous_logDensity (embed b u)).measurable)
    (fun u hu ↦ integrable_logDensity hb hp (hKD hu))
    (fun z u hu ↦ (R.derivative_log u (hKD hu) z).continuousAt.continuousWithinAt)
    _ (fun u hu hne ↦ expected_gap hb hp (hKD hu) hne)
    h (LocalDensity.scoreMoments R hp) (LocalDensity.mean_hessian R hp) m hf
  refine ⟨g,gi,ae_of_all _ fun z u hu ↦ ?_⟩
  change logDensity z (embed b u)≤g z
  have hu' := embed_mem hb (hKD hu)
  by_cases hz : z≤0
  · have h := (left_density_bounds hu' hz).2
    dsimp [g]
    linarith [hM (mem_image_of_mem _ (mem_image_of_mem _ hu)),le_max_left M N,abs_nonneg z,
      mul_nonpos_of_nonneg_of_nonpos hu'.2.2.le hz]
  · have h := (right_density_bounds hu' (le_of_not_ge hz)).2
    dsimp [g]
    have hr : 0<tailRate (embed b u)*exp z := mul_pos (mul_pos hu'.1 hu'.2.1) (exp_pos z)
    linarith [hN (mem_image_of_mem _ (mem_image_of_mem _ hu)),le_max_right M N,le_abs_self z,hr]

theorem exists_compact_neighborhood {p : U} (hp : p∈domain) :
    ∃ K : Set U, IsCompact K ∧ K⊆domain ∧ p∈interior K := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds hp)
  exact ⟨Metric.closedBall p (r/2),isCompact_closedBall _ _,
    (Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub,
    mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))⟩

end HeldLower

end
end Asymptotics.GenBetaPowerLocal
end
