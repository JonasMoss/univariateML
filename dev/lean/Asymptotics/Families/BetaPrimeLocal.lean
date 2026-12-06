module

public import Asymptotics.Families.BetaPrimeChart
public import Asymptotics.Families.LocalDensity
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Regular beta-prime likelihood in the reported coordinates -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.BetaPrime

noncomputable section

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "ψ" => TrGamma.psi

def score (y : ℝ) (p : Parameter) : Parameter :=
  let u := sigmoid (y-log (p 2))
  WithLp.toLp 2 ![ψ (p 0+p 1)-ψ (p 0)+log u,
    ψ (p 0+p 1)-ψ (p 1)+log (1-u),
    ((p 0+p 1)*u-p 0)/p 2]

def hessianMatrix (y : ℝ) (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  let u := sigmoid (y-log (p 2))
  let h := deriv ψ (p 0+p 1)
  !![h-deriv ψ (p 0),h,-(1-u)/p 2;
     h,h-deriv ψ (p 1),u/p 2;
     -(1-u)/p 2,u/p 2,
     -((p 0+p 1)*u*(1-u)+((p 0+p 1)*u-p 0))/(p 2)^2]

def hessian (y : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix y p)

theorem isOpen_domain : IsOpen domain := by
  have ho (i : Fin 3) : IsOpen {p : Parameter | 0 < p i} :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 _ i)
  exact (ho 0).inter ((ho 1).inter (ho 2))

theorem logBeta_eq {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    UnivariateML.Beta.logBeta (p,q) =
      log (Real.Gamma p)+log (Real.Gamma q)-log (Real.Gamma (p+q)) := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']

private theorem hasDerivAt_logGamma {a : ℝ} (ha : 0 < a) :
    HasDerivAt (log ∘ Real.Gamma) (ψ a) a := by
  have h := Real.hasDerivAt_Gamma_of_pos ha
  rw [TrGamma.psi,h.deriv]
  exact h.log (Gamma_pos_of_pos ha).ne'

theorem hasFDerivAt_logDensity {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have hG0 := (hasDerivAt_logGamma hp.1).comp_hasFDerivAt p h0
  have hG1 := (hasDerivAt_logGamma hp.2.1).comp_hasFDerivAt p h1
  have hGs := (hasDerivAt_logGamma (add_pos hp.1 hp.2.1)).comp_hasFDerivAt p (h0.add h1)
  have hz := (h2.log hp.2.2.ne').const_sub y
  have hu := (hasDerivAt_sigmoid (y-log (p 2))).comp_hasFDerivAt p hz
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have h := (((hG0.add hG1).sub hGs).neg.add (h0.mul hu0)).add (h1.mul hu1)
  have he : logDensity y =ᶠ[𝓝 p] (fun q ↦
      -(log (Gamma (q 0))+log (Gamma (q 1))-log (Gamma (q 0+q 1)))+
        q 0*log (sigmoid (y-log (q 2)))+q 1*log (1-sigmoid (y-log (q 2)))) := by
    filter_upwards [isOpen_domain.mem_nhds hp] with q hq
    unfold logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
    rw [logBeta_eq hq.1 hq.2.1,log_one,one_mul,zero_sub]
  refine (h.congr_of_eventuallyEq he).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score,PiLp.inner_apply,Fin.sum_univ_three,sub_apply,smul_apply]
  have hU := (sigmoid_pos (y-log (p 2))).ne'
  have hV := (sub_pos.mpr (sigmoid_lt_one (y-log (p 2)))).ne'
  field_simp [hU,hV,hp.2.2.ne']
  ring

theorem hasFDerivAt_score {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y p) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have g0 := ((TrGamma.analyticAt_psi hp.1).differentiableAt.hasDerivAt).comp_hasFDerivAt p h0
  have g1 := ((TrGamma.analyticAt_psi hp.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt p h1
  have gs := ((TrGamma.analyticAt_psi (add_pos hp.1 hp.2.1)).differentiableAt.hasDerivAt).comp_hasFDerivAt p
    (h0.add h1)
  have hz := (h2.log hp.2.2.ne').const_sub y
  have hu := (hasDerivAt_sigmoid (y-log (p 2))).comp_hasFDerivAt p hz
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have hInv := (hasDerivAt_inv hp.2.2.ne').comp_hasFDerivAt p h2
  have hop (v : Parameter) (i : Fin 3) :
      (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g0).add hu0).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 0
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    field_simp [(sigmoid_pos (y-log (p 2))).ne',hp.2.2.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g1).add hu1).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 1
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    field_simp [(sub_pos.mpr (sigmoid_lt_one (y-log (p 2)))).ne',hp.2.2.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun q : Parameter ↦ ((q 0+q 1)*sigmoid (y-log (q 2))-q 0)/q 2) _ p
    simp only [div_eq_mul_inv]
    refine ((((h0.add h1).mul hu).sub h0).mul hInv).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 2
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    field_simp [hp.2.2.ne']
    ring

theorem continuous_score (p : Parameter) : Continuous (fun y ↦ score y p) := by
  unfold score
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hu : Continuous (fun y : ℝ ↦ sigmoid (y-log (p 2))) := by fun_prop
  have hu0 := hu.log (fun y ↦ (sigmoid_pos _).ne')
  have hu1 := ((continuous_const (y := (1:ℝ))).sub hu).log
    (fun y ↦ (sub_pos.mpr (sigmoid_lt_one _)).ne')
  fin_cases i
  · exact continuous_const.add hu0
  · exact continuous_const.add hu1
  · exact ((hu.const_mul _).sub continuous_const).div_const _

theorem continuous_hessian (p : Parameter) : Continuous (fun y ↦ hessian y p) := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  fin_cases i <;> fin_cases j <;> unfold hessianMatrix <;> fun_prop

theorem continuousOn_hessian (y : ℝ) : ContinuousOn (hessian y) domain := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (i : Fin 3) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have h0 := (hc 0).continuousOn (s := domain)
  have h1 := (hc 1).continuousOn (s := domain)
  have h2 := (hc 2).continuousOn (s := domain)
  have hs := h0.add h1
  have hu := (show Continuous Real.sigmoid from by fun_prop).comp_continuousOn ((continuousOn_const (c := y)).sub
    (h2.log (fun p hp ↦ hp.2.2.ne')))
  have hv := (continuousOn_const (c := (1:ℝ))).sub hu
  have hψ (i : Fin 3) : ContinuousOn (fun p : Parameter ↦ deriv ψ (p i)) domain := by
    intro p hp
    have hpos : 0 < p i := by
      fin_cases i
      · exact hp.1
      · exact hp.2.1
      · exact hp.2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have hψs : ContinuousOn (fun p : Parameter ↦ deriv ψ (p 0+p 1)) domain := by
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos hp.1 hp.2.1)).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q 0+q 1) ((hc 0).add (hc 1)).continuousAt).continuousWithinAt
  have h02 := hv.neg.div h2 (fun p hp ↦ hp.2.2.ne')
  have h12 := hu.div h2 (fun p hp ↦ hp.2.2.ne')
  have h22 := (((hs.mul hu).mul hv).add ((hs.mul hu).sub h0)).neg.div
    (h2.pow 2) (fun p hp ↦ pow_ne_zero _ hp.2.2.ne')
  fin_cases i <;> fin_cases j
  · exact hψs.sub (hψ 0)
  · exact hψs
  · exact h02
  · exact hψs
  · exact hψs.sub (hψ 1)
  · exact h12
  · exact h02
  · exact h12
  · exact h22

theorem score_independent {p : Parameter} (hp : p ∈ domain) (v : Parameter)
    (h : ∃ c : ℝ, ∀ y, ⟪score y p,v⟫_ℝ = c) : v = 0 := by
  obtain ⟨c,h⟩ := h
  let C := (p 0+p 1)*v 2/p 2
  have hpoly (s : ℝ) (hs : s ∈ Ioo 0 1) : v 0*(1-s)-v 1*s+C*s*(1-s)=0 := by
    have hs' : s ∈ range sigmoid := by rw [range_sigmoid]; exact hs
    obtain ⟨z,hz⟩ := hs'
    let y := z+log (p 2)
    have hu := (hasDerivAt_sigmoid (y-log (p 2))).comp y
      ((hasDerivAt_id y).sub_const (log (p 2)))
    have hu0 := hu.log (sigmoid_pos _).ne'
    have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
    have h0 := (hu0.const_add (ψ (p 0+p 1)-ψ (p 0))).mul_const (v 0)
    have h1 := (hu1.const_add (ψ (p 0+p 1)-ψ (p 1))).mul_const (v 1)
    have h2 := ((((hu.const_mul (p 0+p 1)).sub_const (p 0)).div_const (p 2)).mul_const (v 2))
    have hd : HasDerivAt (fun y ↦ ⟪score y p,v⟫_ℝ)
        (v 0*(1-s)-v 1*s+C*s*(1-s)) y := by
      convert (h0.add h1).add h2 using 1
      · funext t
        simp [score,PiLp.inner_apply,Fin.sum_univ_three,Pi.add_apply]
        ring
      · have he : sigmoid (y-log (p 2)) = s := by dsimp [y]; rw [add_sub_cancel_right,hz]
        simp only [Function.comp_apply,id_eq,mul_one,he]
        dsimp [C]
        field_simp [hs.1.ne',(sub_pos.mpr hs.2).ne',hp.2.2.ne']
        ring
    have he : (fun y ↦ ⟪score y p,v⟫_ℝ) = fun _ ↦ c := funext h
    rw [he] at hd
    exact hd.unique (hasDerivAt_const y c)
  have h1 := hpoly (1/4) (by norm_num)
  have h2 := hpoly (1/2) (by norm_num)
  have h3 := hpoly (3/4) (by norm_num)
  have hC : C = 0 := by linear_combination -8*h1+16*h2-8*h3
  have hv0 : v 0 = 0 := by linarith
  have hv1 : v 1 = 0 := by linarith
  have hv2 : v 2 = 0 := by
    dsimp [C] at hC
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hC).resolve_right hp.2.2.ne')).resolve_left
      (add_pos hp.1 hp.2.1).ne'
  ext i
  fin_cases i
  · exact hv0
  · exact hv1
  · exact hv2


theorem growthProfile_pow_integrable {p : Parameter} (hp : p ∈ domain) (n : ℕ) :
    Integrable (fun y ↦ (TrGamma.growthProfile 0 y)^n) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : MemLp (fun y : ℝ ↦ y) (n:ℝ≥0∞) (law p) := by
    have h := memLp_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior (log (p 2)) one_pos hp.1 hp.2.1) (n:NNReal)
    simpa [law] using h
  have h : MemLp (TrGamma.growthProfile 0) (n:ℝ≥0∞) (law p) := by
    have he : TrGamma.growthProfile 0 = fun y ↦ 1+|y|+1 := by funext y; simp [TrGamma.growthProfile]
    rw [he]
    exact (memLp_const 1 |>.add hy.abs).add (memLp_const 1)
  refine h.integrable_norm_pow'.congr (ae_of_all _ fun y ↦ ?_)
  change ‖TrGamma.growthProfile 0 y‖^n = _
  rw [Real.norm_eq_abs,abs_of_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _))]

theorem log_sigmoid_eq (z : ℝ) : log (sigmoid z) = z-log (1+exp z) := by
  have h : 1+exp (-z)=(1+exp z)*exp (-z) := by
    rw [add_mul,one_mul,← exp_add,add_neg_cancel,exp_zero,add_comm]
  rw [sigmoid_def,log_inv,h,log_mul (by positivity) (exp_ne_zero _),log_exp]
  ring

theorem log_one_sub_sigmoid_eq (z : ℝ) : log (1-sigmoid z) = -log (1+exp z) := by
  have h : 1-sigmoid z = (1+exp z)⁻¹ := by
    rw [sigmoid_def,exp_neg]
    field_simp [exp_ne_zero]
    ring
  rw [h,log_inv]

open TrGamma (Growth growthProfile)

theorem score_hessian_growth {S : Set Parameter} (hS : IsCompact S) (hSD : S ⊆ domain) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ y p, p ∈ S →
      ‖score y p‖ ≤ C*(growthProfile 0 y)^N ∧
      ‖hessian y p‖ ≤ C*(growthProfile 0 y)^N := by
  have hc (i : Fin 3) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have g0 : Growth S 0 (fun _ p ↦ p 0) := Growth.coeff hS (hc 0).continuousOn
  have g1 : Growth S 0 (fun _ p ↦ p 1) := Growth.coeff hS (hc 1).continuousOn
  have gl : Growth S 0 (fun _ p ↦ log (p 2)) :=
    Growth.coeff hS ((hc 2).continuousOn.log (fun p hp ↦ (hSD hp).2.2.ne'))
  have gi : Growth S 0 (fun _ p ↦ (p 2)⁻¹) :=
    Growth.coeff hS ((hc 2).continuousOn.inv₀ (fun p hp ↦ (hSD hp).2.2.ne'))
  have gz := (Growth.obs (S := S) (B := 0)).sub gl
  have gu : Growth S 0 (fun y p ↦ sigmoid (y-log (p 2))) :=
    ⟨1,one_pos.le,0,fun y p hp ↦ by
      rw [pow_zero,mul_one,abs_of_pos (sigmoid_pos _)]
      exact (sigmoid_lt_one _).le⟩
  have gv := (Growth.const (S := S) (B := 0) 1).sub gu
  have gsoft : Growth S 0 (fun y p ↦ log (1+exp (y-log (p 2)))) := by
    obtain ⟨C,hC,N,hN⟩ := gz
    refine ⟨C+log 2,add_nonneg hC (log_nonneg (by norm_num)),N,?_⟩
    intro y p hp
    rw [abs_of_nonneg (softplus_bounds _).1,add_mul]
    have h := hN y p hp
    have hpow : 1 ≤ (growthProfile 0 y)^N := one_le_pow₀ (TrGamma.growthProfile_one_le _ _)
    have hl := mul_le_mul_of_nonneg_left hpow (log_nonneg (by norm_num : (1:ℝ)≤2))
    linarith [(softplus_bounds (y-log (p 2))).2]
  have glogu : Growth S 0 (fun y p ↦ log (sigmoid (y-log (p 2)))) := by
    simp_rw [log_sigmoid_eq]
    exact gz.sub gsoft
  have glogv : Growth S 0 (fun y p ↦ log (1-sigmoid (y-log (p 2)))) := by
    simp_rw [log_one_sub_sigmoid_eq]
    exact gsoft.neg
  have gψ (i : Fin 3) : Growth S 0 (fun _ p ↦ ψ (p i)) := by
    apply Growth.coeff hS
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact (hSD hp).1 | exact (hSD hp).2.1 | exact (hSD hp).2.2
    exact ((TrGamma.analyticAt_psi hpos).continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gdψ (i : Fin 3) : Growth S 0 (fun _ p ↦ deriv ψ (p i)) := by
    apply Growth.coeff hS
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact (hSD hp).1 | exact (hSD hp).2.1 | exact (hSD hp).2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gψs : Growth S 0 (fun _ p ↦ ψ (p 0+p 1)) := by
    apply Growth.coeff hS
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hSD hp).1 (hSD hp).2.1)).continuousAt.comp
      (f := fun q : Parameter ↦ q 0+q 1) ((hc 0).add (hc 1)).continuousAt).continuousWithinAt
  have gdψs : Growth S 0 (fun _ p ↦ deriv ψ (p 0+p 1)) := by
    apply Growth.coeff hS
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hSD hp).1 (hSD hp).2.1)).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q 0+q 1) ((hc 0).add (hc 1)).continuousAt).continuousWithinAt
  have gs (i : Fin 3) : Growth S 0 (fun y p ↦ score y p i) := by
    fin_cases i
    · exact (gψs.sub (gψ 0)).add glogu
    · exact (gψs.sub (gψ 1)).add glogv
    · simpa [score,div_eq_mul_inv] using (((g0.add g1).mul gu).sub g0).mul gi
  have gh (i : Fin 3 × Fin 3) : Growth S 0 (fun y p ↦ hessianMatrix y p i.1 i.2) := by
    rcases i with ⟨i,j⟩
    fin_cases i <;> fin_cases j
    · exact gdψs.sub (gdψ 0)
    · exact gdψs
    · simpa [hessianMatrix,div_eq_mul_inv] using gv.neg.mul gi
    · exact gdψs
    · exact gdψs.sub (gdψ 1)
    · simpa [hessianMatrix,div_eq_mul_inv] using gu.mul gi
    · simpa [hessianMatrix,div_eq_mul_inv] using gv.neg.mul gi
    · simpa [hessianMatrix,div_eq_mul_inv] using gu.mul gi
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow] using
        ((((g0.add g1).mul gu).mul gv).add (((g0.add g1).mul gu).sub g0)).neg.mul (gi.pow 2)
  obtain ⟨Cs,hCs,Ns,hs⟩ := TrGamma.growth_uniform_fin gs
  obtain ⟨Ch,hCh,Nh,hh⟩ := TrGamma.growth_uniform_fin gh
  refine ⟨3*Cs+9*Ch,by positivity,Ns+Nh,?_⟩
  intro y p hp
  let Z := growthProfile 0 y
  have hZ : 1 ≤ Z := TrGamma.growthProfile_one_le _ _
  have hs' : ‖score y p‖ ≤ 3*Cs*Z^Ns := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖score y p i‖^2 ≤ (Cs*Z^Ns)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      simpa [Real.norm_eq_abs] using hs i y p hp
    nlinarith only [h 0,h 1,h 2,sq_nonneg (Cs*Z^Ns)]
  -- The same dimension-three operator estimate as in the transformed-gamma
  -- module, with the matrix entries replaced by this family's entries.
  have hh' : ‖hessian y p‖ ≤ 9*(Ch*Z^Nh) := by
    apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
    intro v
    have hrow (i : Fin 3) : ‖hessian y p v i‖ ≤ 3*(Ch*Z^Nh)*‖v‖ := by
      rw [show (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      rw [Matrix.mulVec,dotProduct,Fin.sum_univ_three]
      have h (j : Fin 3) : ‖hessianMatrix y p i j*v j‖ ≤ (Ch*Z^Nh)*‖v‖ := by
        rw [norm_mul]
        exact mul_le_mul (by simpa [Real.norm_eq_abs] using hh (i,j) y p hp)
          (PiLp.norm_apply_le v j) (norm_nonneg _) (by positivity)
      have hsum := norm_add_le (hessianMatrix y p i 0*v 0) (hessianMatrix y p i 1*v 1)
      exact (norm_add_le _ _).trans (by linarith [hsum,h 0,h 1,h 2])
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖hessian y p v i‖^2 ≤ (3*(Ch*Z^Nh)*‖v‖)^2 :=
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


theorem continuousOn_logBeta : ContinuousOn
    (fun p : Parameter ↦ UnivariateML.Beta.logBeta (p 0,p 1)) domain := by
  have hc (i : Fin 3) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have h0 : ContinuousOn (fun p : Parameter ↦ log (Gamma (p 0))) domain :=
    fun p hp ↦ ((hasDerivAt_logGamma hp.1).continuousAt.comp
      (f := fun q : Parameter ↦ q 0) (hc 0).continuousAt).continuousWithinAt
  have h1 : ContinuousOn (fun p : Parameter ↦ log (Gamma (p 1))) domain :=
    fun p hp ↦ ((hasDerivAt_logGamma hp.2.1).continuousAt.comp
      (f := fun q : Parameter ↦ q 1) (hc 1).continuousAt).continuousWithinAt
  have hs : ContinuousOn (fun p : Parameter ↦ log (Gamma (p 0+p 1))) domain :=
    fun p hp ↦ ((hasDerivAt_logGamma (add_pos hp.1 hp.2.1)).continuousAt.comp
      (f := fun q : Parameter ↦ q 0+q 1) ((hc 0).add (hc 1)).continuousAt).continuousWithinAt
  exact ((h0.add h1).sub hs).congr (fun p hp ↦ (logBeta_eq hp.1 hp.2.1))

theorem reference_ratio_bound {S : Set Parameter} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ r ∈ domain, ∃ C > 0, ∀ y q, q ∈ S →
      LocalDensity.ratio logDensity r q y ≤ C := by
  have hc (i : Fin 3) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨u,hu,hu'⟩ := hS.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨v,hv,hv'⟩ := hS.exists_isMinOn hne (hc 1).continuousOn
  let m := min (u 0) (v 1)
  have hm : 0 < m := lt_min (hSD hu).1 (hSD hv).2.1
  let r : Parameter := WithLp.toLp 2 ![m/2,m/2,1]
  have hr : r ∈ domain := ⟨half_pos hm,half_pos hm,one_pos⟩
  have hl := (hc 2).continuousOn (s := domain) |>.log (fun p hp ↦ hp.2.2.ne')
  have hf : ContinuousOn (fun p : Parameter ↦ -UnivariateML.Beta.logBeta (p 0,p 1)-p 0*log (p 2)) domain :=
    continuousOn_logBeta.neg.sub ((hc 0).continuousOn.mul hl)
  have hg : ContinuousOn (fun p : Parameter ↦ -UnivariateML.Beta.logBeta (p 0,p 1)+p 1*log (p 2)) domain :=
    continuousOn_logBeta.neg.add ((hc 1).continuousOn.mul hl)
  obtain ⟨A,hA⟩ := hS.bddAbove_image (hf.mono hSD)
  obtain ⟨B,hB⟩ := hS.bddAbove_image (hg.mono hSD)
  let C := max A B+UnivariateML.Beta.logBeta (m/2,m/2)+m*log 2
  refine ⟨r,hr,exp C,exp_pos _,?_⟩
  intro y q hq
  have hq0 : 0 < q 0 := (hSD hq).1
  have hq1 : 0 < q 1 := (hSD hq).2.1
  have hqm0 : m ≤ q 0 := (min_le_left _ _).trans (hu' hq)
  have hqm1 : m ≤ q 1 := (min_le_right _ _).trans (hv' hq)
  have hlognon (z : ℝ) : 0 ≤ log (1+exp z) := (softplus_bounds z).1
  have hlogge (z : ℝ) : z ≤ log (1+exp z) := by
    nth_rw 1 [← Real.log_exp z]
    exact log_le_log (exp_pos _) (by linarith)
  have hlogsmall {z : ℝ} (hz : z ≤ 0) : log (1+exp z) ≤ log 2 :=
    log_le_log (by positivity) (by linarith [exp_le_one_iff.mpr hz])
  have hloglarge {z : ℝ} (hz : 0 ≤ z) : log (1+exp z) ≤ z+log 2 := by
    have he : 1+exp z ≤ 2*exp z := by linarith [one_le_exp_iff.mpr hz]
    have hh := log_le_log (by positivity : 0 < 1+exp z) he
    rw [log_mul two_ne_zero (exp_ne_zero _),log_exp,add_comm] at hh
    simpa only [add_comm] using hh
  unfold LocalDensity.ratio
  apply exp_le_exp.mpr
  simp only [logDensity,GB2LogLaw.logDensity_eq,one_mul,log_one,zero_sub]
  change -UnivariateML.Beta.logBeta (q 0,q 1)+q 0*(y-log (q 2))-
    (q 0+q 1)*log (1+exp (y-log (q 2))) -
    (-UnivariateML.Beta.logBeta (m/2,m/2)+(m/2)*(y-log 1)-
      (m/2+m/2)*log (1+exp (y-log 1))) ≤ C
  rw [log_one,sub_zero]
  have hA' := hA (mem_image_of_mem _ hq)
  have hB' := hB (mem_image_of_mem _ hq)
  by_cases hy : y ≤ 0
  · have h0 := mul_nonneg (add_pos hq0 hq1).le (hlognon (y-log (q 2)))
    have h1 := mul_le_mul_of_nonpos_right (show m/2 ≤ q 0 by linarith) hy
    have h2 := mul_le_mul_of_nonneg_left (hlogsmall hy) hm.le
    dsimp [C]
    nlinarith only [h0,h1,h2,hA',le_max_left A B]
  · have hy' : 0 ≤ y := le_of_not_ge hy
    have h0 := mul_le_mul_of_nonneg_left (hlogge (y-log (q 2))) (add_pos hq0 hq1).le
    have h1 := mul_le_mul_of_nonneg_right (show m/2 ≤ q 1 by linarith) hy'
    have h2 := mul_le_mul_of_nonneg_left (hloglarge hy') hm.le
    dsimp [C]
    nlinarith only [h0,h1,h2,hB',le_max_right A B]

theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian := by
  refine ⟨isOpen_domain,fun p hp ↦ law_isProbabilityMeasure hp,
    fun p ↦ GB2LogLaw.continuous_logDensity _ _ _ _,continuous_score,continuous_hessian,
    continuousOn_hessian,fun p hp y ↦ hasFDerivAt_logDensity hp y,
    fun p hp y ↦ hasFDerivAt_score hp y,fun p hp v ↦ score_independent hp v,?_⟩
  intro p hp
  obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
  let r₀ := ρ/2
  have hr₀ : 0 < r₀ := half_pos hρ
  let S := Metric.closedBall p r₀
  have hSD : S ⊆ domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
  obtain ⟨r,hr,C,hC,hRatio⟩ := reference_ratio_bound (isCompact_closedBall p r₀)
    ⟨p,Metric.mem_closedBall_self hr₀.le⟩ hSD
  obtain ⟨D,hD,N,hGrowth⟩ := score_hessian_growth (isCompact_closedBall p r₀) hSD
  let B := fun y ↦ D*(growthProfile 0 y)^N
  have hBi (q : Parameter) (hq : q ∈ domain) : Integrable B (law q) :=
    (growthProfile_pow_integrable hq N).const_mul D
  have hB2i (q : Parameter) (hq : q ∈ domain) : Integrable (fun y ↦ B y^2) (law q) := by
    simpa [B,mul_pow,pow_mul] using (growthProfile_pow_integrable hq (N*2)).const_mul (D^2)
  exact ⟨r₀,hr₀,hSD,r,hr,C,hC,B,hBi p hp,hB2i p hp,hBi r hr,hB2i r hr,
    fun y q hq ↦ ⟨hRatio y q hq,(hGrowth y q hq).1,(hGrowth y q hq).2⟩⟩

def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  LocalDensity.information logDensity score p

def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (LocalDensity.interior regularDensity p hp)
      logDensity score hessian := LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p ∂law p) = -op (information p) :=
  LocalDensity.mean_hessian regularDensity hp

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let := law_isProbabilityMeasure hp
  have hcons := consistent hp sample m hmax
  have h := scoreMoments hp
  exact ⟨hcons,((localLikelihood hp).efficient (sample := sample) m h.posDef
    (mean_hessian hp) h.measurable_score h.square_integrable h.centered h.variance
    hcons hmax.tendsto_failure_isMaxOn).2⟩

namespace Held

open Asymptotics.Held

theorem mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity y (Asymptotics.Held.chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  let := law_isProbabilityMeasure hp
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine hp sample
  apply coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) hE _ e m hm
  intro ε hε
  apply compact_excludes hp sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

end Held

end
end Asymptotics.BetaPrime
