module

public import UnivariateML.Family.Shape3GenGamma

/-! The uniform upper comparison for the outlier branch. A mixture replaces
a fraction of the bulk sample with a single log observation. The comparison
is in centered log-likelihood units. -/

@[expose] public section

namespace UnivariateML.CT1GammaMixture

open Real Set

private noncomputable def B (k : ℝ) : ℝ :=
  k*log k-k-log (Gamma k)

private theorem gamma_step {k : ℝ} (hk : 0 < k) :
    log (Gamma (k+1)) = log k+log (Gamma k) := by
  rw [Gamma_add_one hk.ne',log_mul hk.ne' (Gamma_pos_of_pos hk).ne']

private theorem shape_scaling {k w : ℝ} (hk : 0 < k) (hw : 0 < w) (hw' : w ≤ 1) :
    B k ≤ B (w*k)-log w := by
  let H := fun k : ℝ ↦ k*log k-k-log (Gamma (k+1))
  have hDeriv (x : ℝ) (hx : 0 < x) :
      HasDerivAt H (log x-deriv (log ∘ Gamma) (x+1)) x := by
    have hx' : 0 < x+1 := by positivity
    have hg := (hasDerivAt_Gamma_of_pos hx').log (Gamma_pos_of_pos hx').ne'
    have hg' := hg.deriv ▸ hg
    have h := (((hasDerivAt_id x).mul (hasDerivAt_log hx.ne')).sub (hasDerivAt_id x)).sub
      (hg'.comp x ((hasDerivAt_id x).add_const 1))
    convert h using 1
    · funext y
      dsimp [H,Function.comp_def,Pi.sub_apply]
    · simp only [Function.comp_def,id_eq,mul_one]
      field_simp [hx.ne']
      <;> ring
  have hmono : AntitoneOn H (Ioi 0) := by
    apply antitoneOn_of_deriv_nonpos (convex_Ioi 0) (fun x hx ↦
      (hDeriv x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hDeriv x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    intro x hx
    rw [interior_Ioi] at hx
    rw [(hDeriv x hx).deriv,sub_nonpos]
    have hx₀ : 0 < x := hx
    have hx' : 0 < x+1 := by positivity
    have hd := ((hasDerivAt_Gamma_of_pos hx').log (Gamma_pos_of_pos hx').ne').differentiableAt
    have h := convexOn_log_Gamma.slope_le_deriv hx hx' (lt_add_one _) hd
    simpa only [slope_def_field,Function.comp_apply,gamma_step hx,
      show x+1-x=1 by ring,div_one,add_sub_cancel_right] using h
  have he := hmono (mul_pos hw hk) hk (by
    simpa using mul_le_mul_of_nonneg_right hw' hk.le)
  simp only [H,gamma_step hk,gamma_step (mul_pos hw hk),log_mul hw.ne' hk.ne'] at he
  simp only [B,log_mul hw.ne' hk.ne']
  linarith only [he]

/-- For any finite power and shape, the centered mixture profile is
bounded by the bulk profile at the same power and a rescaled shape plus
`-log w`, where `w` is the fraction of bulk observations. `A` is the
bulk raw exponential moment and `m` its mean before centering. -/
theorem mixture_upper {w A m z p k : ℝ}
    (hw : 0 < w) (hw' : w ≤ 1) (hA : 0 < A) (hk : 0 < k) :
    let K := log A-p*m
    let Kmix := log (w*A+(1-w)*exp (p*z))-p*(w*m+(1-w)*z)
    log p+(k*log k-k-log (Gamma k))-k*Kmix ≤
      log p+((w*k)*log (w*k)-(w*k)-log (Gamma (w*k)))-(w*k)*K-log w := by
  intro K Kmix
  have hj := strictConcaveOn_log_Ioi.concaveOn.2 (show A ∈ Ioi 0 from hA)
    (show exp (p*z) ∈ Ioi 0 from exp_pos _) hw.le (sub_nonneg.mpr hw')
    (show w+(1-w)=1 by ring)
  simp only [smul_eq_mul,log_exp] at hj
  have he : w*K ≤ Kmix := by
    dsimp [K,Kmix]
    linarith only [hj]
  have hp := mul_le_mul_of_nonneg_left he hk.le
  have hs := shape_scaling hk hw hw'
  unfold B at hs
  nlinarith only [hp,hs]

end UnivariateML.CT1GammaMixture

end
