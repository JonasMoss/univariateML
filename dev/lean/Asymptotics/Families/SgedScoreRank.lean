module

public import Asymptotics.Families.SgedLocalEnvelope

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace InnerProductSpace
open scoped InnerProductSpace ContDiff

namespace Asymptotics.SgedRegular

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem logDensity_unscaled (x : ℝ) {p : V} (hp : p ∈ domain) :
    logDensity x p = base p-scaledLoss (x,1) p := by
  have hv : 0 < p 2 := by linarith [hp.2.1]
  unfold logDensity SgedKernel.logDensity SgedKernel.loss base scaledLoss
  rw [SgedPower.U_eq true 0 _ hv,SgedPower.U_eq false 0 _ hv]
  simp only [pow_zero,mul_one,SgedPower.sign,ite_true,Bool.false_eq_true,ite_false,neg_one_mul,one_mul]
  have he : (arg (x,1) p).1 = x-mode p := by simp [arg]
  rw [he]
  change _ = -log (SgedKernel.width (chart p))-log (Gamma (1+1/p 2))-
    (coef true p*max (-(x-mode p)) 0^(p 2)+coef false p*max (x-mode p) 0^(p 2))
  have hl : max ((chart p).2.1-x) 0 = max (-(x-mode p)) 0 := by unfold mode; congr 1; ring
  rw [hl]
  change -log (SgedKernel.width (chart p))-log (Gamma (1+1/p 2))-
    ((max (-(x-mode p)) 0/sideWidth true p)^(p 2)+
      (max (x-mode p) 0/sideWidth false p)^(p 2)) = _
  rw [div_rpow (le_max_right _ _) (sideWidth_pos hp true).le,
    div_rpow (le_max_right _ _) (sideWidth_pos hp false).le]
  unfold coef
  rw [rpow_neg (sideWidth_pos hp true).le,rpow_neg (sideWidth_pos hp false).le]
  ring

theorem mode_deriv_coord {p : V} (hp : p ∈ domain) (h : V) :
    fderiv ℝ mode p h = (fderiv ℝ chart p h).2.1 := by
  have hd := ((chart_contDiffAt (toFull hp)).differentiableAt (by norm_num)).hasFDerivAt
  exact congrArg (fun L : V →L[ℝ] ℝ ↦ L h) hd.snd.fst.fderiv

theorem width_deriv_coord {p : V} (hp : p ∈ domain) (left : Bool) (h : V) :
    fderiv ℝ (sideWidth left) p h = SgedKernel.sideWidth left (fderiv ℝ chart p h) := by
  have hd := ((chart_contDiffAt (toFull hp)).differentiableAt (by norm_num)).hasFDerivAt
  cases left
  · exact congrArg (fun L : V →L[ℝ] ℝ ↦ L h) hd.snd.snd.snd.fderiv
  · exact congrArg (fun L : V →L[ℝ] ℝ ↦ L h) hd.snd.snd.fst.fderiv

theorem shape_deriv_coord {p : V} (hp : p ∈ domain) (h : V) :
    (fderiv ℝ chart p h).1 = h 2 := by
  have hd := ((chart_contDiffAt (toFull hp)).differentiableAt (by norm_num)).hasFDerivAt
  have he := hd.fst.unique ((pr 2).hasFDerivAt (x := p))
  exact congrArg (fun L : V →L[ℝ] ℝ ↦ L h) he

theorem coef_deriv_coord {p : V} (hp : p ∈ domain) (left : Bool) (h : V) :
    fderiv ℝ (coef left) p h =
      -(coef left p)*(h 2*log (sideWidth left p)+
        p 2*SgedKernel.sideWidth left (fderiv ℝ chart p h)/sideWidth left p) := by
  have hw := sideWidth_pos hp left
  have hd := (width_contDiffAt hp left).differentiableAt (by norm_num)
  have hlog := hd.hasFDerivAt.log hw.ne'
  have hv := (pr 2).hasFDerivAt (x := p)
  have h' := (hv.neg.mul hlog).exp
  have he : (fun q : V ↦ exp (-(q 2)*log (sideWidth left q))) =ᶠ[𝓝 p] coef left := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    unfold coef
    rw [rpow_def_of_pos (sideWidth_pos hq left),mul_comm]
  have hh := congrArg (fun L : V →L[ℝ] ℝ ↦ L h) (h'.congr_of_eventuallyEq he.symm).fderiv
  rw [← he.eq_of_nhds] at ⊢
  simp only [ContinuousLinearMap.smul_apply,ContinuousLinearMap.add_apply,ContinuousLinearMap.neg_apply,
    PiLp.proj_apply,smul_eq_mul] at hh
  rw [width_deriv_coord hp left h] at hh
  rw [hh]
  simp only [Pi.mul_apply,Pi.neg_apply,PiLp.proj_apply]
  rw [show -p 2*log (sideWidth left p) = -(log (sideWidth left p)*p 2) by ring]
  ring

theorem score_direction {p : V} (hp : p ∈ smoothDomain) (h : V) (x : ℝ) :
    ⟪score x p,h⟫ =
      fderiv ℝ base p h -
      ∑ left : Bool, (fderiv ℝ (coef left) p h*SgedPower.U left 0 (x-mode p,p 2)+
        coef left p*(-SgedPower.sign left*p 2*SgedPower.U left 0 (x-mode p,p 2-1)*
          (fderiv ℝ chart p h).2.1+SgedPower.U left 1 (x-mode p,p 2)*h 2)) := by
  have hp' := smooth_to_domain hp
  have hmode := (mode_contDiffAt hp').differentiableAt (by norm_num)
  have hv : 1 < p 2 := hp'.2.1
  have harg := ((hmode.hasFDerivAt.const_sub x).prodMk ((pr 2).hasFDerivAt (x := p)))
  have hU (left : Bool) := (SgedPower.U_deriv left (x-mode p,p 2) hv).comp p harg
  have hC (left : Bool) := (coef_contDiffAt hp' left).differentiableAt (by norm_num)
  have hA := (base_contDiffAt hp').differentiableAt (by norm_num)
  have hder := hA.hasFDerivAt.sub
    (((hC true).hasFDerivAt.mul (hU true)).add ((hC false).hasFDerivAt.mul (hU false)))
  have he : (fun q : V ↦ base q-(coef true q*SgedPower.U true 0 (x-mode q,q 2)+
      coef false q*SgedPower.U false 0 (x-mode q,q 2))) =ᶠ[𝓝 p] logDensity x := by
    filter_upwards [domain_open.mem_nhds hp'] with q hq
    rw [logDensity_unscaled x hq]
    simp [scaledLoss,arg]
  have hh := ((hder.congr_of_eventuallyEq he.symm).unique (log_deriv x hp))
  have h' := congrArg (fun L : V →L[ℝ] ℝ ↦ L h) hh
  simp [ContinuousLinearMap.comp_apply,ContinuousLinearMap.smul_apply,ContinuousLinearMap.add_apply,
    ContinuousLinearMap.sub_apply,ContinuousLinearMap.neg_apply,mode_deriv_coord hp' h] at h'
  rw [← h']
  simp [Fintype.sum_bool]
  ring

theorem halfline_independent {v a b c : ℝ} (hv : 1 < v)
    (h : ∀ t > (0:ℝ), a*t^(v-1)+b*t^v+c*(t^v*log t) = 0) :
    a = 0 ∧ b = 0 ∧ c = 0 := by
  have he (t : ℝ) (ht : 0 < t) : a+b*t+c*t*log t = 0 := by
    have hh := h t ht
    have he : t^v = t^(v-1)*t := by
      rw [rpow_sub_one ht.ne']
      field_simp [ht.ne']
    rw [he] at hh
    have hz : t^(v-1)*(a+b*t+c*t*log t) = 0 := by linear_combination hh
    exact (mul_eq_zero.mp hz).resolve_left (rpow_pos_of_pos ht _).ne'
  have h1 := he 1 one_pos
  have h2 := he 2 (by norm_num)
  have h4 := he 4 (by norm_num)
  rw [show log (4:ℝ) = 2*log 2 by rw [show (4:ℝ)=2*2 by norm_num,log_mul (by norm_num) (by norm_num)]; ring] at h4
  simp only [mul_one,log_one,mul_zero,add_zero] at h1
  have hc : c*log 2 = 0 := by linarith [h1,h2,h4]
  have hc' := (mul_eq_zero.mp hc).resolve_right (log_pos (by norm_num)).ne'
  rw [hc'] at h2
  exact ⟨by linarith,by linarith,hc'⟩

/-- Full-rank score in the public coordinates, via the two half-lines.
On the right the residual, scale and shape terms have distinct powers
and a logarithm; then the left half-line identifies the left width.
The derivative of the inverse coordinate chart transfers this rank. -/
theorem score_independent {p v : V} (hp : p ∈ smoothDomain)
    {k : ℝ} (h : ∀ x, ⟪score x p,v⟫ = k) : v = 0 := by
  have hp' := smooth_to_domain hp
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have hv1 : 0 < p 2-1 := by linarith [hp.2.1]
  let d := fderiv ℝ chart p v
  let a := fderiv ℝ base p v
  let cL := coef true p
  let cR := coef false p
  let dL := fderiv ℝ (coef true) p v
  let dR := fderiv ℝ (coef false) p v
  have hcL : 0 < cL := rpow_pos_of_pos (sideWidth_pos hp' true) _
  have hcR : 0 < cR := rpow_pos_of_pos (sideWidth_pos hp' false) _
  have hk : a = k := by
    have hh := h (mode p)
    rw [score_direction hp v,sub_self] at hh
    simp only [Fintype.sum_bool,SgedPower.U_zero _ _ hv,SgedPower.U_zero _ _ hv1,
      mul_zero,zero_mul,add_zero,sub_zero] at hh
    exact hh
  have hright (t : ℝ) (ht : 0 < t) :
      (-cR*p 2*d.2.1)*t^(p 2-1)+dR*t^(p 2)+(cR*v 2)*(t^(p 2)*log t) = 0 := by
    have hh := h (mode p+t)
    rw [score_direction hp v,add_sub_cancel_left] at hh
    simp only [Fintype.sum_bool] at hh
    simp only [SgedPower.U_eq true 0 (t,p 2) hv,SgedPower.U_eq false 0 (t,p 2) hv,
      SgedPower.U_eq true 0 (t,p 2-1) hv1,SgedPower.U_eq false 0 (t,p 2-1) hv1,
      SgedPower.U_eq true 1 (t,p 2) hv,SgedPower.U_eq false 1 (t,p 2) hv] at hh
    simp only [SgedPower.sign,ite_true,Bool.false_eq_true,ite_false,neg_one_mul,one_mul,
      max_eq_left ht.le,max_eq_right (neg_nonpos.mpr ht.le),zero_rpow hv.ne',
      zero_rpow hv1.ne',pow_zero,pow_one,mul_zero,zero_mul,add_zero,zero_add,
      abs_of_pos ht,mul_one] at hh
    change a-(dR*t^(p 2)+cR*(-p 2*t^(p 2-1)*d.2.1+t^(p 2)*log t*v 2)) = k at hh
    linear_combination hk-hh
  have hz := halfline_independent hp'.2.1 hright
  have hdmode : d.2.1 = 0 :=
    (mul_eq_zero.mp hz.1).resolve_left (mul_ne_zero (neg_ne_zero.mpr hcR.ne') hv.ne')
  have hdshape : v 2 = 0 := (mul_eq_zero.mp hz.2.2).resolve_left hcR.ne'
  have hdr : d.2.2.2 = 0 := by
    have hh := coef_deriv_coord hp' false v
    change dR = -cR*(v 2*log (sideWidth false p)+p 2*d.2.2.2/sideWidth false p) at hh
    rw [hz.2.1,hdshape,zero_mul,zero_add] at hh
    have he := (mul_eq_zero.mp hh.symm).resolve_left (neg_ne_zero.mpr hcR.ne')
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp he).resolve_right (sideWidth_pos hp' false).ne')).resolve_left hv.ne'
  have hdl : d.2.2.1 = 0 := by
    have hh := h (mode p-1)
    rw [score_direction hp v,show mode p-1-mode p = (-1:ℝ) by ring] at hh
    simp only [Fintype.sum_bool] at hh
    simp only [SgedPower.U_eq true 0 ((-1:ℝ),p 2) hv,SgedPower.U_eq false 0 ((-1:ℝ),p 2) hv,
      SgedPower.U_eq true 0 ((-1:ℝ),p 2-1) hv1,SgedPower.U_eq false 0 ((-1:ℝ),p 2-1) hv1,
      SgedPower.U_eq true 1 ((-1:ℝ),p 2) hv,SgedPower.U_eq false 1 ((-1:ℝ),p 2) hv] at hh
    have hdm : (fderiv ℝ chart p v).2.1 = 0 := hdmode
    norm_num [SgedPower.sign,zero_rpow hv.ne',zero_rpow hv1.ne',hdm,hdshape] at hh
    change a-dL = k at hh
    have hdL : dL = 0 := by linarith
    have h' := coef_deriv_coord hp' true v
    change dL = -cL*(v 2*log (sideWidth true p)+p 2*d.2.2.1/sideWidth true p) at h'
    rw [hdL,hdshape,zero_mul,zero_add] at h'
    have he := (mul_eq_zero.mp h'.symm).resolve_left (neg_ne_zero.mpr hcL.ne')
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp he).resolve_right (sideWidth_pos hp' true).ne')).resolve_left hv.ne'
  have hd1 : d.1 = 0 := (shape_deriv_coord hp' v).trans hdshape
  have hd : d = 0 := Prod.ext hd1 (Prod.ext hdmode (Prod.ext hdl hdr))
  apply chart_fderiv_injective hp'
  rw [map_zero]
  exact hd

end Asymptotics.SgedRegular
end
