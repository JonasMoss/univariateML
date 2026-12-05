module

public import Asymptotics.Families.ParetoClanJointScore
public import Asymptotics.Families.ParetoClanThresholdMajorant
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 5 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable abbrev gap := ParetoClanThreshold.gap

noncomputable def tailCLM : W→L[ℝ] V :=
  (Held.includeCoordinates (Fin.succEmb 4)).adjoint

theorem tailCLM_eq (z : W) : tailCLM z=tail z := by
  ext i
  exact Held.includeCoordinates_adjoint_apply (Fin.succEmb 4) z i

theorem tail_continuous : Continuous tail := by
  have h : (fun z ↦ tailCLM z)=tail := funext tailCLM_eq
  rw [← h]
  exact tailCLM.continuous

def domain : Set W := {z | tail z∈GB2.domain ∧ 2<(tail z) 0*(tail z) 1}

theorem isOpen_domain : IsOpen domain := by
  change IsOpen (tail ⁻¹' GB2.domain ∩ {z : W | 2<(tail z) 0*(tail z) 1})
  apply (GB2.isOpen_domain.preimage tail_continuous).inter
  exact isOpen_lt continuous_const
    (((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).comp tail_continuous).mul
      ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).comp tail_continuous))

def param (z : W) : ParetoClanMoving.Param := (z 0,tail z)

theorem param_continuous : Continuous param :=
  (PiLp.continuous_apply 2 _ 0).prodMk tail_continuous

theorem param_injective : Function.Injective param := by
  intro v w h
  have h0 := congrArg Prod.fst h
  have ht := congrArg Prod.snd h
  ext i
  refine Fin.cases h0 (fun j ↦ ?_) i
  exact congrArg (fun x : V ↦ x j) ht

theorem param_domain {z : W} (hz : z∈domain) : param z∈ParetoClanMoving.domain :=
  ⟨hz.1,by simpa [param,mul_comm] using hz.2⟩

/-- The cutoff is half the true gap. On a sufficiently small fixed
parameter ball, if clipping occurs its cutoff is uniformly small. -/
noncomputable def G0 (t y m : ℝ) :=
  Frechet.smoothGap (exp y/2) (gap t y m)

noncomputable def G1 (t y m : ℝ) :=
  deriv (Frechet.smoothGap (exp y/2)) (gap t y m)

noncomputable def G2 (t y m : ℝ) :=
  deriv (deriv (Frechet.smoothGap (exp y/2))) (gap t y m)

theorem G0_pos (t y m : ℝ) : 0<G0 t y m :=
  Frechet.smoothGap_pos (half_pos (exp_pos y)) _

theorem G0_deriv (t y m : ℝ) : HasDerivAt (G0 t y) (-G1 t y m) m := by
  have h := Frechet.smoothGap_hasDerivAt (half_pos (exp_pos y)) (gap t y m)
  have H := (h.congr_deriv h.deriv.symm).comp m ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [G1,gap]

theorem G1_deriv (t y m : ℝ) : HasDerivAt (G1 t y) (-G2 t y m) m := by
  have h := Frechet.smoothGap_deriv_hasDerivAt (half_pos (exp_pos y)) (gap t y m)
  have H := (h.congr_deriv h.deriv.symm).comp m ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [G2,gap]

noncomputable def obs (t y : ℝ) (z : W) : ℝ := log (G0 t y (z 0))

noncomputable def ratio (t y : ℝ) (z : W) : ℝ := G1 t y (z 0)/G0 t y (z 0)

noncomputable def ratio2 (t y : ℝ) (z : W) : ℝ := G2 t y (z 0)/G0 t y (z 0)

noncomputable def upper (t y : ℝ) (z : W) : ℝ :=
  GB2.logDensity (obs t y z) (tail z)-obs t y z

noncomputable def upperScore (t y : ℝ) (z : W) : W :=
  WithLp.toLp 2 (Fin.cases
    ((1-GB2.obsDerivative (obs t y z) (tail z))*ratio t y z)
    (fun i ↦ GB2.score (obs t y z) (tail z) i))

noncomputable def upperHessianMatrix (t y : ℝ) (z : W) : Matrix (Fin 5) (Fin 5) ℝ :=
  let w := obs t y z
  let p := tail z
  let r := ratio t y z
  let h := (1-GB2.obsDerivative w p-ParetoClanThreshold.k w p)*r^2+
    (GB2.obsDerivative w p-1)*ratio2 t y z
  let cross (i : Fin 4) := -r*obsScore w p i
  Fin.cases (Fin.cases h cross) (fun i ↦ Fin.cases (cross i) (GB2.hessianMatrix w p i))

noncomputable def upperHessian (t y : ℝ) (z : W) : W→L[ℝ] W :=
  op (upperHessianMatrix t y z)

theorem obs_deriv (t y : ℝ) (z : W) :
    HasFDerivAt (obs t y) (-(ratio t y z) • pr 0) z := by
  have h := (G0_deriv t y (z 0)).log (G0_pos t y (z 0)).ne'
  have H := h.comp_hasFDerivAt z ((pr 0).hasFDerivAt (x:=z))
  apply H.congr_fderiv
  ext v
  simp [ratio,div_eq_mul_inv]

theorem ratio_deriv (t y : ℝ) (z : W) :
    HasFDerivAt (ratio t y) ((ratio t y z^2-ratio2 t y z) • pr 0) z := by
  have h := (G1_deriv t y (z 0)).div (G0_deriv t y (z 0)) (G0_pos t y (z 0)).ne'
  have H := h.comp_hasFDerivAt z ((pr 0).hasFDerivAt (x:=z))
  apply H.congr_fderiv
  ext v
  simp [ratio,ratio2]
  field_simp [(G0_pos t y (z 0)).ne']
  ring_nf
  simp

theorem upperScore_zero (t y : ℝ) (z : W) :
    upperScore t y z 0=(1-GB2.obsDerivative (obs t y z) (tail z))*ratio t y z := rfl

theorem upperScore_succ (t y : ℝ) (z : W) (i : Fin 4) :
    upperScore t y z i.succ=GB2.score (obs t y z) (tail z) i := rfl

private theorem logGamma_deriv {a : ℝ} (ha : 0<a) :
    HasDerivAt (log ∘ Real.Gamma) (TrGamma.psi a) a := by
  have h := Real.hasDerivAt_Gamma_of_pos ha
  rw [TrGamma.psi,h.deriv]
  exact h.log (Gamma_pos_of_pos ha).ne'

theorem upper_deriv {z : W} (hz : z∈domain) (t y : ℝ) :
    HasFDerivAt (upper t y) (innerSL ℝ (upperScore t y z)) z := by
  have hp := hz.1
  have h0 := (pr 1).hasFDerivAt (x:=z)
  have h1 := (pr 2).hasFDerivAt (x:=z)
  have h2 := (pr 3).hasFDerivAt (x:=z)
  have h3 := (pr 4).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have hG1 := (logGamma_deriv hp.2.1).comp_hasFDerivAt z h1
  have hG2 := (logGamma_deriv hp.2.2.1).comp_hasFDerivAt z h2
  have hGs := (logGamma_deriv (add_pos hp.2.1 hp.2.2.1)).comp_hasFDerivAt z (h1.add h2)
  have hZ := ho.sub (h3.log hp.2.2.2.ne')
  have hu := (hasDerivAt_sigmoid ((tail z) 0*(obs t y z-log ((tail z) 3)))).comp_hasFDerivAt z
    (h0.mul hZ)
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have H := ((((h0.log hp.1.ne').sub ((hG1.add hG2).sub hGs)).add (h1.mul hu0)).add
    (h2.mul hu1)).sub ho
  have he : upper t y =ᶠ[𝓝 z] (fun q : W ↦
    log (q 1)-(log (Gamma (q 2))+log (Gamma (q 3))-log (Gamma (q 2+q 3)))+
    q 2*log (sigmoid (q 1*(obs t y q-log (q 4))))+
    q 3*log (1-sigmoid (q 1*(obs t y q-log (q 4))))-obs t y q) := by
    filter_upwards [isOpen_domain.mem_nhds hz] with q hq
    unfold upper GB2.logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
    rw [BetaPrime.logBeta_eq hq.1.2.1 hq.1.2.2.1]
    rfl
  refine (H.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  rw [innerSL_apply_apply,PiLp.inner_apply,Fin.sum_univ_succ]
  simp [upperScore_zero,upperScore_succ,GB2.score,GB2.obsDerivative,tail,Fin.sum_univ_four,
    sub_apply,smul_apply]
  have hU := (sigmoid_pos (z 1*(obs t y z-log (z 4)))).ne'
  have hV := (sub_pos.mpr (sigmoid_lt_one (z 1*(obs t y z-log (z 4))))).ne'
  field_simp [hU,hV,hp.1.ne',hp.2.2.2.ne']
  ring


theorem hessian_row_zero (t y : ℝ) (z v : W) :
    (upperHessian t y z v) 0=
      ((1-GB2.obsDerivative (obs t y z) (tail z)-ParetoClanThreshold.k (obs t y z) (tail z))*
        (ratio t y z)^2+(GB2.obsDerivative (obs t y z) (tail z)-1)*ratio2 t y z)*v 0+
      ∑ j : Fin 4, (-ratio t y z*obsScore (obs t y z) (tail z) j)*v j.succ := by
  rw [show (upperHessian t y z v) 0=(upperHessianMatrix t y z *ᵥ v.ofLp) 0 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl

theorem hessian_row_succ (t y : ℝ) (z v : W) (i : Fin 4) :
    (upperHessian t y z v) i.succ=
      (-ratio t y z*obsScore (obs t y z) (tail z) i)*v 0+
      ∑ j : Fin 4, GB2.hessianMatrix (obs t y z) (tail z) i j*v j.succ := by
  rw [show (upperHessian t y z v) i.succ=(upperHessianMatrix t y z *ᵥ v.ofLp) i.succ from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl

theorem upperScore_deriv {z : W} (hz : z∈domain) (t y : ℝ) :
    HasFDerivAt (upperScore t y) (upperHessian t y z) z := by
  have hp := hz.1
  have hs : z 4≠0 := hp.2.2.2.ne'
  have hγ : z 1≠0 := hp.1.ne'
  have h0 := (pr 1).hasFDerivAt (x:=z)
  have h1 := (pr 2).hasFDerivAt (x:=z)
  have h2 := (pr 3).hasFDerivAt (x:=z)
  have h3 := (pr 4).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have hr := ratio_deriv t y z
  have g1 := ((TrGamma.analyticAt_psi hp.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt z h1
  have g2 := ((TrGamma.analyticAt_psi hp.2.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt z h2
  have gs := ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2.1)).differentiableAt.hasDerivAt).comp_hasFDerivAt z
    (h1.add h2)
  have hZ := ho.sub (h3.log hp.2.2.2.ne')
  have hu := (hasDerivAt_sigmoid ((tail z) 0*(obs t y z-log ((tail z) 3)))).comp_hasFDerivAt z
    (h0.mul hZ)
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have hw := h1.sub ((h1.add h2).mul hu)
  have hInv0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt z h0
  have hInv3 := (hasDerivAt_inv hp.2.2.2.ne').comp_hasFDerivAt z h3
  have hA := h0.mul hw
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hA.const_sub 1).mul hr).congr_fderiv ?_
    ext v
    change _ = (upperHessian t y z v) 0
    rw [hessian_row_zero]
    simp [Fin.sum_univ_four,obsScore,GB2.obsDerivative,ParetoClanThreshold.k,tail,sub_apply,smul_apply]
    field_simp [hs]
    ring
  · fin_cases j
    · apply HasFDerivAt.hasFDerivWithinAt
      refine (hInv0.add (hZ.mul hw)).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((0:Fin 4).succ)
      rw [hessian_row_succ]
      simp [GB2.hessianMatrix,Fin.sum_univ_four,obsScore,tail,sub_apply,smul_apply]
      field_simp [hγ,hs]
      ring
    · apply HasFDerivAt.hasFDerivWithinAt
      refine ((gs.sub g1).add hu0).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((1:Fin 4).succ)
      rw [hessian_row_succ]
      simp [GB2.hessianMatrix,Fin.sum_univ_four,obsScore,tail,sub_apply,smul_apply]
      field_simp [(sigmoid_pos (z 1*(obs t y z-log (z 4)))).ne',hs]
      ring
    · apply HasFDerivAt.hasFDerivWithinAt
      refine ((gs.sub g2).add hu1).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((2:Fin 4).succ)
      rw [hessian_row_succ]
      simp [GB2.hessianMatrix,Fin.sum_univ_four,obsScore,tail,sub_apply,smul_apply]
      field_simp [(sub_pos.mpr (sigmoid_lt_one (z 1*(obs t y z-log (z 4))))).ne',hs]
      ring
    · apply HasFDerivAt.hasFDerivWithinAt
      change HasFDerivAt (fun q : W ↦ -(q 1)*(q 2-(q 2+q 3)*
        sigmoid (q 1*(obs t y q-log (q 4))))/q 4) _ z
      simp only [div_eq_mul_inv]
      refine ((h0.neg.mul hw).mul hInv3).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((3:Fin 4).succ)
      rw [hessian_row_succ]
      simp [GB2.hessianMatrix,Fin.sum_univ_four,obsScore,tail,sub_apply,smul_apply]
      field_simp [hs]
      ring


theorem ratio_bound (t y : ℝ) (z : W) :
    |ratio t y z|≤176*exp (-y) ∧ |ratio2 t y z|≤256*exp (-2*y) := by
  obtain ⟨h1,h2⟩ := LocalRootClip.smoothGap_relative_bounds (half_pos (exp_pos y)) (gap t y (z 0))
  constructor
  · rw [ratio,abs_div,abs_of_pos (G0_pos t y (z 0)),div_le_iff₀ (G0_pos t y (z 0))]
    have he : 88/(exp y/2)=176*exp (-y) := by
      rw [exp_neg]
      field_simp
      ring
    rw [← he]
    exact h1
  · rw [ratio2,abs_div,abs_of_pos (G0_pos t y (z 0)),div_le_iff₀ (G0_pos t y (z 0))]
    have he : 64/(exp y/2)^2=256*exp (-2*y) := by
      rw [show -2*y= -(y+y) by ring,exp_neg,exp_add]
      field_simp
      ring
    rw [← he]
    exact h2

/-- The smooth comparison logarithm grows at most linearly in the
truth log-excess, uniformly on a unit physical-threshold ball. -/
theorem obs_bound (t y : ℝ) (z : W) (hm : |z 0-t|≤1) :
    |obs t y z|≤log 16+2*|y| := by
  let d := exp y
  let h := d/2
  have hd : 0<d := exp_pos _
  have hh : 0<h := half_pos hd
  have hg := Frechet.smoothGap_lower hh (gap t y (z 0))
  have hlow : exp y/16≤G0 t y (z 0) := by
    change d/16≤Frechet.smoothGap h (gap t y (z 0))
    convert hg using 1
    dsimp [h]
    ring
  have hml := abs_le.mp hm
  have hgap : -1≤gap t y (z 0) := by change -1≤t+exp y-z 0; linarith [hml.1,hml.2,exp_pos y]
  have hgap' : gap t y (z 0)≤d+1 := by change t+exp y-z 0≤exp y+1; linarith [hml.1,hml.2]
  have hG := Frechet.smoothGap_upper hh (by norm_num : 0≤(1:ℝ)) hgap
  have he : h*(1+1/h)^3=h+3+3/h+1/h^2 := by field_simp [hh.ne']; ring
  rw [he] at hG
  have hfrac : 3/h=6*exp (-y) := by
    dsimp [h,d]
    rw [exp_neg]
    field_simp
    ring
  have hfrac' : 1/h^2=4*exp (-2*y) := by
    dsimp [h,d]
    rw [show -2*y= -(y+y) by ring,exp_neg,exp_add]
    field_simp
    ring
  rw [hfrac,hfrac'] at hG
  have hG' : G0 t y (z 0)≤16*exp (2*|y|) := by
    have e1 : exp y≤exp (2*|y|) := exp_le_exp.mpr (by linarith [le_abs_self y,abs_nonneg y])
    have e2 : exp (-y)≤exp (2*|y|) := exp_le_exp.mpr (by linarith [neg_le_abs y,abs_nonneg y])
    have e3 : exp (-2*y)≤exp (2*|y|) := exp_le_exp.mpr (by linarith [neg_le_abs y])
    have e4 : 1≤exp (2*|y|) := by
      rw [← exp_zero,exp_le_exp]
      positivity
    change G0 t y (z 0)≤16*exp (2*|y|)
    change G0 t y (z 0)≤gap t y (z 0)+(h+3+6*exp (-y)+4*exp (-2*y)) at hG
    dsimp [h,d] at hG hgap'
    linarith
  have hl := log_le_log (div_pos hd (by norm_num : (0:ℝ)<16)) hlow
  rw [log_div (exp_pos y).ne' (by norm_num),log_exp] at hl
  have hu := log_le_log (G0_pos t y (z 0)) hG'
  rw [log_mul (by norm_num) (exp_pos _).ne',log_exp] at hu
  unfold obs
  exact abs_le.mpr ⟨by linarith [neg_le_abs y,abs_nonneg y],hu⟩

theorem obs_growth_bound (t y : ℝ) (z : W) (hm : |z 0-t|≤1) :
    TrGamma.growthProfile 0 (obs t y z)≤(log 16+4)*TrGamma.growthProfile 0 y := by
  have h := obs_bound t y z hm
  have hlog : 0≤log (16:ℝ) := log_nonneg (by norm_num)
  unfold TrGamma.growthProfile
  simp only [zero_mul,exp_zero]
  nlinarith only [h,hlog,abs_nonneg y,mul_nonneg hlog (abs_nonneg y)]

end Asymptotics.ParetoClanJoint
end
