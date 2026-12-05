module

public import Asymptotics.Families.GB2PowerConfine
public import Asymptotics.Families.BetaPrimeLocal
public import Asymptotics.Families.LocalRootCommon
public import UnivariateML.Family.GBTFellerPareto
import all Asymptotics.Families.FiniteNear
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.GB2

noncomputable section

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)
local notation "ψ" => TrGamma.psi

def score (y : ℝ) (p : Parameter) : Parameter :=
  let z := y-log (p 3)
  let u := sigmoid (p 0*z)
  let w := p 1-(p 1+p 2)*u
  WithLp.toLp 2 ![(p 0)⁻¹+z*w,ψ (p 1+p 2)-ψ (p 1)+log u,
    ψ (p 1+p 2)-ψ (p 2)+log (1-u),-(p 0)*w/(p 3)]

def hessianMatrix (y : ℝ) (p : Parameter) : Matrix (Fin 4) (Fin 4) ℝ :=
  let z := y-log (p 3)
  let u := sigmoid (p 0*z)
  let w := p 1-(p 1+p 2)*u
  let k := (p 1+p 2)*u*(1-u)
  let h := deriv ψ (p 1+p 2)
  !![-(p 0 ^ 2)⁻¹-z^2*k,z*(1-u),-z*u,(-w+p 0*z*k)/p 3;
    z*(1-u),h-deriv ψ (p 1),h,-p 0*(1-u)/p 3;
    -z*u,h,h-deriv ψ (p 2),p 0*u/p 3;
    (-w+p 0*z*k)/p 3,-p 0*(1-u)/p 3,p 0*u/p 3,
    (p 0*w-p 0^2*k)/(p 3)^2]

def hessian (y : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter := op (hessianMatrix y p)

theorem isOpen_domain : IsOpen domain := by
  have h (i : Fin 4) : IsOpen {p : Parameter | 0 < p i} :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 _ i)
  exact (h 0).inter ((h 1).inter ((h 2).inter (h 3)))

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
  have h3 := (pr 3).hasFDerivAt (x := p)
  have hG1 := (hasDerivAt_logGamma hp.2.1).comp_hasFDerivAt p h1
  have hG2 := (hasDerivAt_logGamma hp.2.2.1).comp_hasFDerivAt p h2
  have hGs := (hasDerivAt_logGamma (add_pos hp.2.1 hp.2.2.1)).comp_hasFDerivAt p (h1.add h2)
  have hz := (h3.log hp.2.2.2.ne').const_sub y
  have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp_hasFDerivAt p (h0.mul hz)
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have h := (((h0.log hp.1.ne').sub ((hG1.add hG2).sub hGs)).add (h1.mul hu0)).add (h2.mul hu1)
  have he : logDensity y =ᶠ[𝓝 p] (fun q ↦
    log (q 0)-(log (Gamma (q 1))+log (Gamma (q 2))-log (Gamma (q 1+q 2)))+
      q 1*log (sigmoid (q 0*(y-log (q 3))))+q 2*log (1-sigmoid (q 0*(y-log (q 3))))) := by
    filter_upwards [isOpen_domain.mem_nhds hp] with q hq
    unfold logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
    rw [BetaPrime.logBeta_eq hq.2.1 hq.2.2.1]
  refine (h.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [score,PiLp.inner_apply,Fin.sum_univ_four,sub_apply,smul_apply]
  have hU := (sigmoid_pos (p 0*(y-log (p 3)))).ne'
  have hV := (sub_pos.mpr (sigmoid_lt_one (p 0*(y-log (p 3))))).ne'
  field_simp [hU,hV,hp.1.ne',hp.2.2.2.ne']
  ring

theorem hasFDerivAt_score {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y p) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have h3 := (pr 3).hasFDerivAt (x := p)
  have g1 := ((TrGamma.analyticAt_psi hp.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt p h1
  have g2 := ((TrGamma.analyticAt_psi hp.2.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt p h2
  have gs := ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2.1)).differentiableAt.hasDerivAt).comp_hasFDerivAt p
    (h1.add h2)
  have hz := (h3.log hp.2.2.2.ne').const_sub y
  have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp_hasFDerivAt p (h0.mul hz)
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have hw := h1.sub ((h1.add h2).mul hu)
  have hInv0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p h0
  have hInv3 := (hasDerivAt_inv hp.2.2.2.ne').comp_hasFDerivAt p h3
  have hop (v : Parameter) (i : Fin 4) :
      (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (hInv0.add (hz.mul hw)).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 0
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    field_simp [hp.1.ne',hp.2.2.2.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g1).add hu0).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 1
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    field_simp [(sigmoid_pos (p 0*(y-log (p 3)))).ne',hp.2.2.2.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((gs.sub g2).add hu1).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 2
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    field_simp [(sub_pos.mpr (sigmoid_lt_one (p 0*(y-log (p 3))))).ne',hp.2.2.2.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun q : Parameter ↦ -(q 0)*(q 1-(q 1+q 2)*
      sigmoid (q 0*(y-log (q 3))))/q 3) _ p
    simp only [div_eq_mul_inv]
    refine ((h0.neg.mul hw).mul hInv3).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 3
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    field_simp [hp.2.2.2.ne']
    ring

theorem continuous_score (p : Parameter) : Continuous (fun y ↦ score y p) := by
  unfold score
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hz : Continuous (fun y : ℝ ↦ y-log (p 3)) := by fun_prop
  have hu : Continuous (fun y : ℝ ↦ sigmoid (p 0*(y-log (p 3)))) := by fun_prop
  have hu0 := hu.log (fun y ↦ (sigmoid_pos _).ne')
  have hu1 := (continuous_const.sub hu).log (fun y ↦ (sub_pos.mpr (sigmoid_lt_one _)).ne')
  have hw := (continuous_const (y := p 1)).sub (hu.const_mul (p 1+p 2))
  fin_cases i
  · exact continuous_const.add (hz.mul hw)
  · exact continuous_const.add hu0
  · exact continuous_const.add hu1
  · exact (hw.const_mul (-(p 0))).div_const _

theorem continuous_hessian (p : Parameter) : Continuous (fun y ↦ hessian y p) := by
  have hOp : Continuous (op : Matrix (Fin 4) (Fin 4) ℝ → _) :=
    (op : Matrix (Fin 4) (Fin 4) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  fin_cases i <;> fin_cases j <;> unfold hessianMatrix <;> fun_prop

theorem continuousOn_hessian (y : ℝ) : ContinuousOn (hessian y) domain := by
  have hOp : Continuous (op : Matrix (Fin 4) (Fin 4) ℝ → _) :=
    (op : Matrix (Fin 4) (Fin 4) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (i : Fin 4) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have h0 := (hc 0).continuousOn (s := domain)
  have h1 := (hc 1).continuousOn (s := domain)
  have h2 := (hc 2).continuousOn (s := domain)
  have h3 := (hc 3).continuousOn (s := domain)
  have h3ne (p : Parameter) (hp : p ∈ domain) : p 3 ≠ 0 := hp.2.2.2.ne'
  have h0ne (p : Parameter) (hp : p ∈ domain) : p 0 ≠ 0 := hp.1.ne'
  have hz := (continuousOn_const (c := y)).sub (h3.log h3ne)
  have hu := (show Continuous Real.sigmoid from by fun_prop).comp_continuousOn (h0.mul hz)
  have hv := (continuousOn_const (c := (1:ℝ))).sub hu
  have hw := h1.sub ((h1.add h2).mul hu)
  have hk := ((h1.add h2).mul hu).mul hv
  have hψ (i : Fin 4) : ContinuousOn (fun p : Parameter ↦ deriv ψ (p i)) domain := by
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact hp.1 | exact hp.2.1 | exact hp.2.2.1 | exact hp.2.2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have hψs : ContinuousOn (fun p : Parameter ↦ deriv ψ (p 1+p 2)) domain := by
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2.1)).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have h00 := ((h0.pow 2).inv₀ (fun p hp ↦ pow_ne_zero _ (h0ne p hp))).neg.sub ((hz.pow 2).mul hk)
  have h01 := hz.mul hv
  have h02 := hz.neg.mul hu
  have h03 := (hw.neg.add ((h0.mul hz).mul hk)).div h3 h3ne
  have h13 := (h0.neg.mul hv).div h3 h3ne
  have h23 := (h0.mul hu).div h3 h3ne
  have h33 := ((h0.mul hw).sub ((h0.pow 2).mul hk)).div (h3.pow 2)
    (fun p hp ↦ pow_ne_zero _ (h3ne p hp))
  fin_cases i <;> fin_cases j
  · exact h00
  · exact h01
  · exact h02
  · exact h03
  · exact h01
  · exact hψs.sub (hψ 1)
  · exact hψs
  · exact h13
  · exact h02
  · exact hψs
  · exact hψs.sub (hψ 2)
  · exact h23
  · exact h03
  · exact h13
  · exact h23
  · exact h33

/-- A constant linear combination of the four scores must be zero.
Differentiate in the standardized observation; four explicit sigmoid
values give a nonsingular linear system. -/
theorem score_independent {p : Parameter} (hp : p ∈ domain) (v : Parameter)
    (h : ∃ c : ℝ, ∀ y, ⟪score y p,v⟫_ℝ = c) : v = 0 := by
  obtain ⟨c,h⟩ := h
  let A := v 0*p 1+p 0*v 1
  let B := -(v 0*p 2+p 0*v 2)
  let C := v 3*p 0^2*(p 1+p 2)/p 3
  let D := v 0*(p 1+p 2)
  have hpoly (z : ℝ) :
      A*(1-sigmoid z)+B*sigmoid z+(C-D*z)*sigmoid z*(1-sigmoid z)=0 := by
    let y := z/p 0+log (p 3)
    have hzy : p 0*(y-log (p 3)) = z := by
      dsimp [y]; rw [add_sub_cancel_right]; field_simp [hp.1.ne']
    have hx := (hasDerivAt_id y).sub_const (log (p 3))
    have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp y (hx.const_mul (p 0))
    have hu0 := hu.log (sigmoid_pos _).ne'
    have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
    have hw := (hu.const_mul (-(p 1+p 2))).const_add (p 1)
    have h0 := ((hx.mul hw).const_add (p 0)⁻¹).mul_const (v 0)
    have h1 := (hu0.const_add (ψ (p 1+p 2)-ψ (p 1))).mul_const (v 1)
    have h2 := (hu1.const_add (ψ (p 1+p 2)-ψ (p 2))).mul_const (v 2)
    have h3 := (((hw.const_mul (-(p 0))).div_const (p 3)).mul_const (v 3))
    have hd : HasDerivAt (fun y ↦ ⟪score y p,v⟫_ℝ)
        (A*(1-sigmoid z)+B*sigmoid z+(C-D*z)*sigmoid z*(1-sigmoid z)) y := by
      convert ((h0.add h1).add h2).add h3 using 1
      · funext t
        simp [score,PiLp.inner_apply,Fin.sum_univ_four,Pi.add_apply]
        ring
      · simp only [Function.comp_apply,id_eq,mul_one,hzy]
        dsimp [A,B,C,D]
        have hU := (sigmoid_pos z).ne'
        have hV := (sub_pos.mpr (sigmoid_lt_one z)).ne'
        dsimp [y]
        field_simp [hU,hV,hp.1.ne',hp.2.2.2.ne']
        ring
    have he : (fun y ↦ ⟪score y p,v⟫_ℝ) = fun _ ↦ c := funext h
    rw [he] at hd
    exact hd.unique (hasDerivAt_const y c)
  have hs0 : sigmoid 0 = (1:ℝ)/2 := by norm_num [sigmoid_def]
  have hs1 : sigmoid (log 2) = (2:ℝ)/3 := by
    rw [sigmoid_def,exp_neg,exp_log (by norm_num : (0:ℝ)<2)]
    norm_num
  have hs2 : sigmoid (-log 2) = (1:ℝ)/3 := by
    rw [sigmoid_def,neg_neg,exp_log (by norm_num : (0:ℝ)<2)]
    norm_num
  have hs3 : sigmoid (2*log 2) = (4:ℝ)/5 := by
    rw [sigmoid_def,exp_neg,show (2:ℝ)*log 2=log 2+log 2 by ring,exp_add,
      exp_log (by norm_num : (0:ℝ)<2)]
    norm_num
  have e0 := hpoly 0
  have e1 := hpoly (log 2)
  have e2 := hpoly (-log 2)
  have e3 := hpoly (2*log 2)
  rw [hs0] at e0
  rw [hs1] at e1
  rw [hs2] at e2
  rw [hs3] at e3
  have hA : A = 0 := by linarith
  have hB : B = 0 := by linarith
  have hC : C = 0 := by linarith
  have hD' : D*log 2=0 := by linarith
  have hD : D=0 := (mul_eq_zero.mp hD').resolve_right (log_pos (by norm_num : (1:ℝ)<2)).ne'
  have hv0 : v 0=0 := (mul_eq_zero.mp hD).resolve_right (add_pos hp.2.1 hp.2.2.1).ne'
  have hv1 : v 1=0 := by
    dsimp [A] at hA
    rw [hv0,zero_mul,zero_add] at hA
    exact (mul_eq_zero.mp hA).resolve_left hp.1.ne'
  have hv2 : v 2=0 := by
    dsimp [B] at hB
    rw [hv0,zero_mul,zero_add,neg_eq_zero] at hB
    exact (mul_eq_zero.mp hB).resolve_left hp.1.ne'
  have hv3 : v 3=0 := by
    dsimp [C] at hC
    exact (mul_eq_zero.mp ((mul_eq_zero.mp ((div_eq_zero_iff.mp hC).resolve_right hp.2.2.2.ne')).resolve_right
      (add_pos hp.2.1 hp.2.2.1).ne')).resolve_right (pow_ne_zero _ hp.1.ne')
  ext i
  fin_cases i <;> assumption


open TrGamma (growthProfile)
def Growth (S : Set Parameter) (B : ℝ) (f : ℝ → Parameter → ℝ) : Prop :=
  ∃ C ≥ 0, ∃ n : ℕ, ∀ y q, q ∈ S → |f y q| ≤ C*(growthProfile B y)^n

namespace Growth

variable {S : Set Parameter} {B : ℝ} {f g : ℝ → Parameter → ℝ}

theorem const (c : ℝ) : Growth S B (fun _ _ ↦ c) :=
  ⟨|c|,abs_nonneg _,0,fun y q hq ↦ by simp⟩

theorem coeff {f : Parameter → ℝ} (hS : IsCompact S) (hf : ContinuousOn f S) :
    Growth S B (fun _ q ↦ f q) := by
  obtain ⟨C,hC⟩ := hS.bddAbove_image hf.abs
  exact ⟨max 0 C,le_max_left _ _,0,fun y q hq ↦ by
    simp only [pow_zero,mul_one]
    exact (hC (mem_image_of_mem _ hq)).trans (le_max_right _ _)⟩

theorem obs : Growth S B (fun y _ ↦ y) :=
  ⟨1,one_pos.le,1,fun y q hq ↦ by
    simp only [pow_one,one_mul,growthProfile]
    linarith [Real.exp_pos (B*y)]⟩

theorem add (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q+g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C+D,add_nonneg hC hD,n+m,?_⟩
  intro y q hq
  have h := TrGamma.growthProfile_one_le B y
  have h1 := pow_le_pow_right₀ h (Nat.le_add_right n m)
  have h2 := pow_le_pow_right₀ h (Nat.le_add_left m n)
  calc
    _ ≤ |f y q|+|g y q| := abs_add_le _ _
    _ ≤ C*(growthProfile B y)^n+D*(growthProfile B y)^m :=
      add_le_add (hn _ _ hq) (hm _ _ hq)
    _ ≤ _ := by
      rw [add_mul]
      exact add_le_add (mul_le_mul_of_nonneg_left h1 hC)
        (mul_le_mul_of_nonneg_left h2 hD)

theorem neg (hf : Growth S B f) : Growth S B (fun y q ↦ -f y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  exact ⟨C,hC,n,fun y q hq ↦ by simpa using hn y q hq⟩

theorem sub (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q-g y q) := by simpa [sub_eq_add_neg] using hf.add hg.neg

theorem mul (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q*g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C*D,mul_nonneg hC hD,n+m,?_⟩
  intro y q hq
  rw [abs_mul,pow_add]
  calc
    _ ≤ (C*(growthProfile B y)^n)*(D*(growthProfile B y)^m) :=
      mul_le_mul (hn _ _ hq) (hm _ _ hq) (abs_nonneg _) (by
        positivity [le_trans zero_le_one (TrGamma.growthProfile_one_le B y)])
    _ = _ := by ring

theorem pow (hf : Growth S B f) (n : ℕ) : Growth S B (fun y q ↦ (f y q)^n) := by
  induction n with
  | zero => simpa using (const (S := S) (B := B) 1)
  | succ n ih => simpa [pow_succ] using ih.mul hf


end Growth

theorem growth_uniform_fin {ι : Type*} [Fintype ι] {S : Set Parameter} {B : ℝ}
    {f : ι → ℝ → Parameter → ℝ} (h : ∀ i, Growth S B (f i)) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ i y q, q ∈ S → |f i y q| ≤ C*(growthProfile B y)^N := by
  classical
  choose C hC N hN using h
  refine ⟨∑ i,C i,Finset.sum_nonneg fun i _ ↦ hC i,∑ i,N i,?_⟩
  intro i y q hq
  have hci := Finset.single_le_sum (fun j _ ↦ hC j) (Finset.mem_univ i)
  have hni := Finset.single_le_sum (fun j _ ↦ Nat.zero_le (N j)) (Finset.mem_univ i)
  exact (hN i y q hq).trans (mul_le_mul hci
    (pow_le_pow_right₀ (TrGamma.growthProfile_one_le B y) hni)
    (by positivity [le_trans zero_le_one (TrGamma.growthProfile_one_le B y)])
    (Finset.sum_nonneg fun i _ ↦ hC i))



theorem growthProfile_pow_integrable {p : Parameter} (hp : p ∈ domain) (n : ℕ) :
    Integrable (fun y ↦ (growthProfile 0 y)^n) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : MemLp (fun y : ℝ ↦ y) (n:ℝ≥0∞) (law p) := by
    have h := memLp_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior (log (p 3)) hp.1 hp.2.1 hp.2.2.1) (n:NNReal)
    simpa [law] using h
  have h : MemLp (growthProfile 0) (n:ℝ≥0∞) (law p) := by
    have he : growthProfile 0 = fun y ↦ 1+|y|+1 := by funext y; simp [growthProfile]
    rw [he]
    exact (memLp_const 1 |>.add hy.abs).add (memLp_const 1)
  refine h.integrable_norm_pow'.congr (ae_of_all _ fun y ↦ ?_)
  change ‖growthProfile 0 y‖^n = _
  rw [Real.norm_eq_abs,abs_of_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _))]

theorem score_hessian_growth {S : Set Parameter} (hS : IsCompact S) (hSD : S ⊆ domain) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ y p, p ∈ S →
      ‖score y p‖ ≤ C*(growthProfile 0 y)^N ∧
      ‖hessian y p‖ ≤ C*(growthProfile 0 y)^N := by
  have hc (i : Fin 4) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have g (i : Fin 4) : Growth S 0 (fun _ p ↦ p i) := Growth.coeff hS (hc i).continuousOn
  have gl : Growth S 0 (fun _ p ↦ log (p 3)) :=
    Growth.coeff hS ((hc 3).continuousOn.log (fun p hp ↦ (hSD hp).2.2.2.ne'))
  have ga : Growth S 0 (fun _ p ↦ (p 0)⁻¹) :=
    Growth.coeff hS ((hc 0).continuousOn.inv₀ (fun p hp ↦ (hSD hp).1.ne'))
  have gi : Growth S 0 (fun _ p ↦ (p 3)⁻¹) :=
    Growth.coeff hS ((hc 3).continuousOn.inv₀ (fun p hp ↦ (hSD hp).2.2.2.ne'))
  have gz := (Growth.obs (S := S) (B := 0)).sub gl
  have gZ := (g 0).mul gz
  have gu : Growth S 0 (fun y p ↦ sigmoid (p 0*(y-log (p 3)))) :=
    ⟨1,one_pos.le,0,fun y p hp ↦ by
      rw [pow_zero,mul_one,abs_of_pos (sigmoid_pos _)]
      exact (sigmoid_lt_one _).le⟩
  have gv := (Growth.const (S := S) (B := 0) 1).sub gu
  have gw := (g 1).sub (((g 1).add (g 2)).mul gu)
  have gk := (((g 1).add (g 2)).mul gu).mul gv
  have gsoft : Growth S 0 (fun y p ↦ log (1+exp (p 0*(y-log (p 3))))) := by
    obtain ⟨C,hC,N,hN⟩ := gZ
    refine ⟨C+log 2,add_nonneg hC (log_nonneg (by norm_num)),N,?_⟩
    intro y p hp
    rw [abs_of_nonneg (BetaPrime.softplus_bounds _).1,add_mul]
    have h := hN y p hp
    have hpow : 1 ≤ (growthProfile 0 y)^N := one_le_pow₀ (TrGamma.growthProfile_one_le _ _)
    have hl := mul_le_mul_of_nonneg_left hpow (log_nonneg (by norm_num : (1:ℝ)≤2))
    linarith [(BetaPrime.softplus_bounds (p 0*(y-log (p 3)))).2]
  have glogu : Growth S 0 (fun y p ↦ log (sigmoid (p 0*(y-log (p 3))))) := by
    simp_rw [BetaPrime.log_sigmoid_eq]
    exact gZ.sub gsoft
  have glogv : Growth S 0 (fun y p ↦ log (1-sigmoid (p 0*(y-log (p 3))))) := by
    simp_rw [BetaPrime.log_one_sub_sigmoid_eq]
    exact gsoft.neg
  have gψ (i : Fin 4) : Growth S 0 (fun _ p ↦ ψ (p i)) := by
    apply Growth.coeff hS
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact (hSD hp).1 | exact (hSD hp).2.1 | exact (hSD hp).2.2.1 | exact (hSD hp).2.2.2
    exact ((TrGamma.analyticAt_psi hpos).continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gdψ (i : Fin 4) : Growth S 0 (fun _ p ↦ deriv ψ (p i)) := by
    apply Growth.coeff hS
    intro p hp
    have hpos : 0 < p i := by fin_cases i <;> first | exact (hSD hp).1 | exact (hSD hp).2.1 | exact (hSD hp).2.2.1 | exact (hSD hp).2.2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q i) (hc i).continuousAt).continuousWithinAt
  have gψs : Growth S 0 (fun _ p ↦ ψ (p 1+p 2)) := by
    apply Growth.coeff hS
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hSD hp).2.1 (hSD hp).2.2.1)).continuousAt.comp
      (f := fun q : Parameter ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have gdψs : Growth S 0 (fun _ p ↦ deriv ψ (p 1+p 2)) := by
    apply Growth.coeff hS
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hSD hp).2.1 (hSD hp).2.2.1)).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q 1+q 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  have gs (i : Fin 4) : Growth S 0 (fun y p ↦ score y p i) := by
    fin_cases i
    · exact ga.add (gz.mul gw)
    · exact (gψs.sub (gψ 1)).add glogu
    · exact (gψs.sub (gψ 2)).add glogv
    · simpa [score,div_eq_mul_inv] using (((g 0).neg.mul gw).mul gi)
  have g00 := (ga.pow 2).neg.sub ((gz.pow 2).mul gk)
  have g01 := gz.mul gv
  have g02 := gz.neg.mul gu
  have g03 := (gw.neg.add (((g 0).mul gz).mul gk)).mul gi
  have g13 := ((g 0).neg.mul gv).mul gi
  have g23 := ((g 0).mul gu).mul gi
  have g33 := (((g 0).mul gw).sub (((g 0).pow 2).mul gk)).mul (gi.pow 2)
  have gh (i : Fin 4 × Fin 4) : Growth S 0 (fun y p ↦ hessianMatrix y p i.1 i.2) := by
    rcases i with ⟨i,j⟩
    fin_cases i <;> fin_cases j
    · simpa [hessianMatrix,inv_pow] using g00
    · exact g01
    · exact g02
    · simpa [hessianMatrix,div_eq_mul_inv] using g03
    · exact g01
    · exact gdψs.sub (gdψ 1)
    · exact gdψs
    · simpa [hessianMatrix,div_eq_mul_inv] using g13
    · exact g02
    · exact gdψs
    · exact gdψs.sub (gdψ 2)
    · simpa [hessianMatrix,div_eq_mul_inv] using g23
    · simpa [hessianMatrix,div_eq_mul_inv] using g03
    · simpa [hessianMatrix,div_eq_mul_inv] using g13
    · simpa [hessianMatrix,div_eq_mul_inv] using g23
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow] using g33
  obtain ⟨Cs,hCs,Ns,hs⟩ := growth_uniform_fin gs
  obtain ⟨Ch,hCh,Nh,hh⟩ := growth_uniform_fin gh
  refine ⟨4*Cs+16*Ch,by positivity,Ns+Nh,?_⟩
  intro y p hp
  let Z := growthProfile 0 y
  have hZ : 1 ≤ Z := TrGamma.growthProfile_one_le _ _
  have hs' : ‖score y p‖ ≤ 4*Cs*Z^Ns := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_four]
    have h (i : Fin 4) : ‖score y p i‖^2 ≤ (Cs*Z^Ns)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      simpa [Real.norm_eq_abs] using hs i y p hp
    nlinarith only [h 0,h 1,h 2,h 3,sq_nonneg (Cs*Z^Ns)]
  have hh' : ‖hessian y p‖ ≤ 16*(Ch*Z^Nh) := by
    apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
    intro v
    have hrow (i : Fin 4) : ‖hessian y p v i‖ ≤ 4*(Ch*Z^Nh)*‖v‖ := by
      rw [show (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      rw [Matrix.mulVec,dotProduct]
      have h (j : Fin 4) : ‖hessianMatrix y p i j*v j‖ ≤ (Ch*Z^Nh)*‖v‖ := by
        rw [norm_mul]
        exact mul_le_mul (by simpa [Real.norm_eq_abs] using hh (i,j) y p hp)
          (PiLp.norm_apply_le v j) (norm_nonneg _) (by positivity)
      exact (norm_sum_le _ _).trans ((Finset.sum_le_sum fun j _ ↦ h j).trans (by simp; ring_nf; exact le_rfl))
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_four]
    have h (i : Fin 4) : ‖hessian y p v i‖^2 ≤ (4*(Ch*Z^Nh)*‖v‖)^2 :=
      pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
    nlinarith only [h 0,h 1,h 2,h 3,sq_nonneg (Ch*Z^Nh*‖v‖)]
  constructor
  · exact hs'.trans (mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_right _ _))
      (by positivity) (by positivity))
  · calc
      _ ≤ _ := hh'
      _ = 16*Ch*Z^Nh := by ring
      _ ≤ _ := mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_left _ _))
        (by positivity) (by positivity)


theorem continuousOn_logBeta : ContinuousOn
    (fun p : Parameter ↦ UnivariateML.Beta.logBeta (p 1,p 2)) domain := by
  let f (p : Parameter) : BetaPrime.Parameter := WithLp.toLp 2 ![p 1,p 2,1]
  have hf : Continuous f := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact PiLp.continuous_apply 2 _ 1
    · exact PiLp.continuous_apply 2 _ 2
    · exact continuous_const
  exact BetaPrime.continuousOn_logBeta.comp hf.continuousOn
    (fun p hp ↦ ⟨hp.2.1,hp.2.2.1,one_pos⟩)

theorem reference_ratio_bound {S : Set Parameter} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ r ∈ domain, ∃ C > 0, ∀ y q, q ∈ S →
      LocalDensity.ratio logDensity r q y ≤ C := by
  have hc (i : Fin 4) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨u,hu,hu'⟩ := hS.exists_isMinOn hne ((hc 0).mul (hc 1)).continuousOn
  obtain ⟨v,hv,hv'⟩ := hS.exists_isMinOn hne ((hc 0).mul (hc 2)).continuousOn
  let m := min (u 0*u 1) (v 0*v 2)
  have hm : 0 < m := lt_min (mul_pos (hSD hu).1 (hSD hu).2.1)
    (mul_pos (hSD hv).1 (hSD hv).2.2.1)
  let r : Parameter := WithLp.toLp 2 ![1,m/2,m/2,1]
  have hr : r ∈ domain := ⟨one_pos,half_pos hm,half_pos hm,one_pos⟩
  have hl := (hc 3).continuousOn (s := domain) |>.log (fun p hp ↦ hp.2.2.2.ne')
  have ha := (hc 0).continuousOn (s := domain) |>.log (fun p hp ↦ hp.1.ne')
  have hf : ContinuousOn
      (fun p : Parameter ↦ log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*log (p 3)) domain :=
    (ha.sub continuousOn_logBeta).sub (((hc 0).mul (hc 1)).continuousOn.mul hl)
  have hg : ContinuousOn
      (fun p : Parameter ↦ log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)+p 0*p 2*log (p 3)) domain :=
    (ha.sub continuousOn_logBeta).add (((hc 0).mul (hc 2)).continuousOn.mul hl)
  obtain ⟨A,hA⟩ := hS.bddAbove_image (hf.mono hSD)
  obtain ⟨B,hB⟩ := hS.bddAbove_image (hg.mono hSD)
  let C := max A B+UnivariateML.Beta.logBeta (m/2,m/2)+m*log 2
  refine ⟨r,hr,exp C,exp_pos _,?_⟩
  intro y q hq
  have hq0 : 0 < q 0 := (hSD hq).1
  have hq1 : 0 < q 1 := (hSD hq).2.1
  have hq2 : 0 < q 2 := (hSD hq).2.2.1
  have hqm0 : m ≤ q 0*q 1 := (min_le_left _ _).trans (hu' hq)
  have hqm1 : m ≤ q 0*q 2 := (min_le_right _ _).trans (hv' hq)
  have hlognon (z : ℝ) : 0 ≤ log (1+exp z) := (BetaPrime.softplus_bounds z).1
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
  simp only [logDensity,GB2LogLaw.logDensity_eq]
  change log (q 0)-UnivariateML.Beta.logBeta (q 1,q 2)+q 1*(q 0*(y-log (q 3)))-
    (q 1+q 2)*log (1+exp (q 0*(y-log (q 3)))) -
    (log 1-UnivariateML.Beta.logBeta (m/2,m/2)+(m/2)*(1*(y-log 1))-
      (m/2+m/2)*log (1+exp (1*(y-log 1)))) ≤ C
  simp only [log_one,sub_zero,one_mul,zero_sub]
  have hA' := hA (mem_image_of_mem _ hq)
  have hB' := hB (mem_image_of_mem _ hq)
  by_cases hy : y ≤ 0
  · have h0 := mul_nonneg (add_pos hq1 hq2).le (hlognon (q 0*(y-log (q 3))))
    have h1 := mul_le_mul_of_nonpos_right (show m/2 ≤ q 0*q 1 by linarith) hy
    have h2 := mul_le_mul_of_nonneg_left (hlogsmall hy) hm.le
    dsimp [C]
    nlinarith only [h0,h1,h2,hA',le_max_left A B]
  · have hy' : 0 ≤ y := le_of_not_ge hy
    have h0 := mul_le_mul_of_nonneg_left (hlogge (q 0*(y-log (q 3)))) (add_pos hq1 hq2).le
    have h1 := mul_le_mul_of_nonneg_right (show m/2 ≤ q 0*q 2 by linarith) hy'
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

def information (p : Parameter) : Matrix (Fin 4) (Fin 4) ℝ :=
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

/-- Log-observation derivative. Its two tail limits identify the tail
rates, and the intervening sigmoid identifies the scale and power. -/
def obsDerivative (y : ℝ) (p : Parameter) : ℝ :=
  p 0*(p 1-(p 1+p 2)*sigmoid (p 0*(y-log (p 3))))

theorem hasDerivAt_observation (y : ℝ) (p : Parameter) :
    HasDerivAt (fun x ↦ logDensity x p) (obsDerivative y p) y := by
  have hz := ((hasDerivAt_id y).sub_const (log (p 3))).const_mul (p 0)
  have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp y hz
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have h := ((hu0.const_mul (p 1)).add (hu1.const_mul (p 2))).const_add
    (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))
  convert h using 1
  · funext t
    unfold logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
    simp [Function.comp_apply,id]
    ring
  · simp [obsDerivative,Function.comp_apply,id]
    field_simp [(sigmoid_pos (p 0*(y-log (p 3)))).ne',
      (sub_pos.mpr (sigmoid_lt_one (p 0*(y-log (p 3))))).ne']
    ring

theorem obsDerivative_atBot {p : Parameter} (hp : p ∈ domain) :
    Tendsto (fun y ↦ obsDerivative y p) atBot (𝓝 (p 0*p 1)) := by
  have h := (tendsto_const_mul_atBot_of_pos hp.1).mpr
    (tendsto_atBot_add_const_right atBot (-log (p 3)) tendsto_id)
  have hu := tendsto_sigmoid_atBot.comp h
  have hh := ((tendsto_const_nhds (x := p 1)).sub ((tendsto_const_nhds (x := p 1+p 2)).mul hu)).const_mul (p 0)
  simpa [obsDerivative,Function.comp_apply,sub_eq_add_neg] using hh

theorem obsDerivative_atTop {p : Parameter} (hp : p ∈ domain) :
    Tendsto (fun y ↦ obsDerivative y p) atTop (𝓝 (-(p 0*p 2))) := by
  have h := (tendsto_const_mul_atTop_of_pos hp.1).mpr
    (tendsto_atTop_add_const_right atTop (-log (p 3)) tendsto_id)
  have hu := tendsto_sigmoid_atTop.comp h
  have hh := ((tendsto_const_nhds (x := p 1)).sub ((tendsto_const_nhds (x := p 1+p 2)).mul hu)).const_mul (p 0)
  simpa [obsDerivative,Function.comp_apply,sub_eq_add_neg,add_comm,add_left_comm,add_assoc] using hh

theorem identifiable {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (h : (fun y ↦ logDensity y p) = fun y ↦ logDensity y q) : p=q := by
  have hd (y : ℝ) : obsDerivative y p = obsDerivative y q := by
    have hh := hasDerivAt_observation y p
    rw [h] at hh
    exact hh.unique (hasDerivAt_observation y q)
  have he : (fun y ↦ obsDerivative y p) = fun y ↦ obsDerivative y q := funext hd
  have hA : p 0*p 1=q 0*q 1 := by
    have hh := obsDerivative_atBot hp
    rw [he] at hh
    exact tendsto_nhds_unique hh (obsDerivative_atBot hq)
  have hD : p 0*p 2=q 0*q 2 := by
    have hh := obsDerivative_atTop hp
    rw [he] at hh
    have hh' := tendsto_nhds_unique hh (obsDerivative_atTop hq)
    linarith
  have hs (y : ℝ) : p 0*(y-log (p 3))=q 0*(y-log (q 3)) := by
    apply sigmoid_injective
    have hh := hd y
    unfold obsDerivative at hh
    have he' : p 0*(p 1+p 2)=q 0*(q 1+q 2) := by linarith only [hA,hD]
    have hm : q 0*(q 1+q 2) *
      (sigmoid (p 0*(y-log (p 3)))-sigmoid (q 0*(y-log (q 3))))=0 := by
      nlinarith only [hh,hA,he',
        congrArg (fun x : ℝ ↦ x*sigmoid (p 0*(y-log (p 3)))) he']
    exact sub_eq_zero.mp ((mul_eq_zero.mp hm).resolve_left
      (mul_pos hq.1 (add_pos hq.2.1 hq.2.2.1)).ne')
  have ha : p 0=q 0 := by linarith only [hs 0,hs 1]
  have h1 : p 1=q 1 := by rw [ha] at hA; exact mul_left_cancel₀ hq.1.ne' hA
  have h2 : p 2=q 2 := by rw [ha] at hD; exact mul_left_cancel₀ hq.1.ne' hD
  have h3 : p 3=q 3 := by
    apply Real.log_injOn_pos hp.2.2.2 hq.2.2.2
    have hh := hs 0
    rw [ha] at hh
    have he := mul_left_cancel₀ hq.1.ne' hh
    linarith
  ext i
  fin_cases i <;> assumption

theorem distinct_ae {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q≠p) :
    ¬ (fun y ↦ logDensity y q) =ᵐ[law p] fun y ↦ logDensity y p := by
  intro h
  have hac : (volume : Measure ℝ) ≪ law p := by
    apply withDensity_absolutelyContinuous'
      ((GB2LogLaw.continuous_logDensity _ _ _ _).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  exact hne (identifiable hq hp (Measure.eq_of_ae_eq (hac.ae_eq h)
    (GB2LogLaw.continuous_logDensity _ _ _ _) (GB2LogLaw.continuous_logDensity _ _ _ _)))

theorem expected_gap {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q≠p) :
    (∫ y,logDensity y q ∂law p) < ∫ y,logDensity y p ∂law p := by
  let := law_isProbabilityMeasure hp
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
        exact (((GB2LogLaw.measurable_logDensity _ _ _ _).sub
          (GB2LogLaw.measurable_logDensity _ _ _ _)).div_const _).exp).aestronglyMeasurable)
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
    {p : Parameter} (hp : p ∈ domain) (s : IIDSample P (law p))
    {K A : Set Parameter} (hK : IsCompact K) (hKD : K ⊆ domain) (_ht : p ∈ K)
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) A δ := by
  let := law_isProbabilityMeasure hp
  have hc (i : Fin 4) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have hf : ContinuousOn (fun q : Parameter ↦ log (q 0*q 1)) domain :=
    ((hc 0).mul (hc 1)).continuousOn.log (fun q hq ↦ (mul_pos hq.1 hq.2.1).ne')
  obtain ⟨M,hM⟩ := hK.bddAbove_image (hf.mono hKD)
  have hcont (x : ℝ) : ContinuousOn (logDensity x) K :=
    fun q hq ↦ (hasFDerivAt_logDensity (hKD hq) x).continuousAt.continuousWithinAt
  exact compact_excludes_of_continuous s hA hAK htA
    (GB2LogLaw.measurable_logDensity _ _ _ _) (integrable_logDensity hp hp)
    (fun q _ ↦ GB2LogLaw.measurable_logDensity _ _ _ _)
    (fun q hq ↦ integrable_logDensity hp (hKD hq)) hcont
    (fun q hq ↦ ⟨univ,fun _ ↦ M,isOpen_univ,mem_univ _,integrable_const _,
      ae_of_all _ fun x z hz ↦ (logDensity_le_tail_rates (hKD hz.1) x).1.trans (hM (mem_image_of_mem _ hz.1))⟩)
    (fun q hq hne ↦ expected_gap hp (hKD hq) hne)


namespace CompactSlice

open Asymptotics.Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Every fixed-threshold Feller-Pareto regime is a coordinate slice of
the GB2 log-excess law. Coefficients are not changed: the injection gives
the reported order of the free block. -/
theorem compact_slice_limit {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : FiniteNear.NearMaximizes s
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GB2.information p).submatrix e e) ∧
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

theorem exists_compact_slice {p : Parameter} (hp : p ∈ domain) (e : Fin k ↪ Fin 4) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K := by
  let t := point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (t.isOpen_domain.mem_nhds t.truth_mem)
  exact ⟨Metric.closedBall t.truth (r/2),isCompact_closedBall _ _,
    (Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub,
    mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))⟩

end CompactSlice
/-- Feller-Pareto log likelihood under a fixed threshold, with all
remaining reported coordinates unchanged. Order in the chart:
(shape2, shape3, shape1, scale). -/
theorem fellerPareto_log_excess_identity {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) {p : Parameter} (hp : p ∈ domain) :
    UnivariateML.ShapeFacesFellerPareto.logLikelihood x μ (p 0) (p 3) (p 1,p 2) +
      ∑ i,log (x i-μ) = ∑ i, logDensity (log (x i-μ)) p := by
  rw [UnivariateML.GBTFellerPareto.logLik_positive_excess hx hp.2.2.2]
  exact UnivariateML.GBTGB2.logLik_log_chart
    (fun i ↦ sub_pos.mpr (hx i)) hp.2.2.2 (p 0) (p 1) (p 2)

end
end Asymptotics.GB2
end
