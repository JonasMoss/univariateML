module

public import UnivariateML.Family.SS3Normal
public import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

/-! Monotonicity of the Student normalizer in ordinary-width units.
The proof uses the digamma recurrence and finite convexity bounds. -/

@[expose] public section

namespace UnivariateML.AF3StudentGamma

open Real Set Filter MeasureTheory
open scoped Topology

noncomputable section

private def psi (x : ℝ) : ℝ := deriv (log ∘ Gamma) x

private theorem log_gamma_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt (log ∘ Gamma) (psi x) x :=
  ((hasDerivAt_Gamma_of_pos hx).log (Gamma_pos_of_pos hx).ne').differentiableAt.hasDerivAt

private theorem psi_mono : MonotoneOn psi (Ioi (0 : ℝ)) :=
  convexOn_log_Gamma.monotoneOn_deriv
    (fun _ h ↦ (log_gamma_deriv h).differentiableAt)

private theorem psi_succ {x : ℝ} (hx : 0 < x) : psi (x+1) = psi x+x⁻¹ := by
  have hl := (log_gamma_deriv (show 0 < x+1 by positivity)).comp x
    ((hasDerivAt_id x).add_const 1)
  have hr := (log_gamma_deriv hx).add (hasDerivAt_log hx.ne')
  have he : (fun t ↦ (log ∘ Gamma) t+log t) =ᶠ[𝓝 x]
      (log ∘ Gamma) ∘ (fun t ↦ t+1) := by
    filter_upwards [Ioi_mem_nhds hx] with t ht
    change log (Gamma t)+log t = log (Gamma (t+1))
    rw [Gamma_add_one (ne_of_gt ht),log_mul (ne_of_gt ht) (Gamma_pos_of_pos ht).ne',add_comm]
  simpa using hl.unique (hr.congr_of_eventuallyEq he.symm)

private def gammaKernel (q u : ℝ) : ℝ := exp (-q*u)/(1+exp (-u))

private theorem gamma_kernel_integrable {q : ℝ} (hq : 0 < q) :
    IntegrableOn (gammaKernel q) (Ioi 0) := by
  have hc : Continuous (gammaKernel q) := by
    unfold gammaKernel
    apply Continuous.div (by fun_prop) (by fun_prop)
    intro u
    positivity
  refine (integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hq) 0).mono'
    hc.aestronglyMeasurable ?_
  exact .of_forall fun x ↦ by
    rw [Real.norm_of_nonneg (by unfold gammaKernel; positivity)]
    unfold gammaKernel
    exact div_le_self (exp_pos _).le (by linarith [exp_pos (-x)])

private theorem gamma_kernel_step {q : ℝ} (hq : 0 < q) :
    (∫ u in Ioi (0 : ℝ), gammaKernel q u) -
      (∫ u in Ioi (0 : ℝ), gammaKernel (q+2) u) = q⁻¹-(q+1)⁻¹ := by
  have he (u : ℝ) : gammaKernel q u-gammaKernel (q+2) u =
      exp (-q*u)-exp (-(q+1)*u) := by
    unfold gammaKernel
    rw [show -(q+2)*u=-q*u+(-u)+(-u) by ring,
      show -(q+1)*u=-q*u+(-u) by ring]
    simp only [exp_add]
    have hp : 0 < 1+exp (-u) := by positivity
    field_simp [hp.ne']
    ring
  rw [← integral_sub (gamma_kernel_integrable hq)
    (gamma_kernel_integrable (by positivity)),show (fun u ↦ gammaKernel q u -
      gammaKernel (q+2) u) = _ from funext he,
    integral_sub (integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hq) 0)
      (integrableOn_exp_mul_Ioi (by linarith : -(q+1) < 0) 0),
    integral_exp_mul_Ioi (neg_lt_zero.mpr hq),integral_exp_mul_Ioi (by linarith : -(q+1) < 0)]
  simp only [mul_zero,exp_zero,neg_div_neg_eq,one_div]

private theorem gamma_kernel_bounds {q : ℝ} (hq : 0 < q) :
    (∫ u in Ioi (0 : ℝ), gammaKernel q u) ∈ Icc (0 : ℝ) q⁻¹ := by
  refine ⟨integral_nonneg fun u ↦ by unfold gammaKernel; positivity,?_⟩
  calc
    _ ≤ ∫ u in Ioi (0 : ℝ), exp (-q*u) :=
      integral_mono (gamma_kernel_integrable hq) (integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hq) 0)
        (fun u ↦ div_le_self (exp_pos _).le (by linarith [exp_pos (-u)]))
    _ = q⁻¹ := by rw [integral_exp_mul_Ioi (neg_lt_zero.mpr hq)]; simp [one_div]

private theorem psi_integral {q : ℝ} (hq : 0 < q) :
    (psi ((q+1)/2)-psi (q/2))/2 = ∫ u in Ioi (0 : ℝ), gammaKernel q u := by
  let F (a : ℝ) := (psi ((a+1)/2)-psi (a/2))/2
  let I (a : ℝ) := ∫ u in Ioi (0 : ℝ), gammaKernel a u
  have hF (a : ℝ) (ha : 0 < a) : F a ∈ Icc (0 : ℝ) a⁻¹ := by
    have ha₁ : 0 < a/2 := by positivity
    have ha₂ : 0 < (a+1)/2 := by positivity
    have ha₃ : 0 < a/2+1 := by positivity
    have h₁ := psi_mono ha₁ ha₂ (by linarith)
    have h₂ := psi_mono ha₂ ha₃ (by linarith)
    rw [psi_succ (show 0 < a/2 by positivity),show (a/2)⁻¹=2*a⁻¹ by field_simp] at h₂
    exact ⟨by dsimp [F]; linarith,by dsimp [F]; linarith⟩
  have hs (a : ℝ) (ha : 0 < a) : F (a+2)-I (a+2)=F a-I a := by
    have h := gamma_kernel_step ha
    change I a-I (a+2)=a⁻¹-(a+1)⁻¹ at h
    dsimp [F]
    rw [show (a+2+1)/2=(a+1)/2+1 by ring,show (a+2)/2=a/2+1 by ring,
      psi_succ (show 0 < (a+1)/2 by positivity),psi_succ (show 0 < a/2 by positivity),
      show ((a+1)/2)⁻¹=2*(a+1)⁻¹ by field_simp,
      show (a/2)⁻¹=2*a⁻¹ by field_simp]
    linarith only [h]
  have hN (n : ℕ) : F (q+2*n)-I (q+2*n)=F q-I q := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [Nat.cast_succ,show q+2*((n : ℝ)+1)=q+2*n+2 by ring]
      exact (hs _ (by positivity)).trans ih
  have ht : Tendsto (fun n : ℕ ↦ (q+2*(n : ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_left _ q
      ((tendsto_const_mul_atTop_of_pos (by norm_num : (0 : ℝ) < 2)).mpr tendsto_natCast_atTop_atTop))
  have h₁ : F q-I q ≤ 0 := ge_of_tendsto ht (.of_forall fun n ↦ by
    rw [← hN n]
    exact sub_le_self _ (gamma_kernel_bounds (by positivity : 0 < q+2*(n : ℝ))).1 |>.trans
      (hF _ (by positivity)).2)
  have h₂ : -(F q-I q) ≤ 0 := ge_of_tendsto ht (.of_forall fun n ↦ by
    rw [← hN n,neg_sub]
    exact sub_le_self _ (hF _ (by positivity)).1 |>.trans
      (gamma_kernel_bounds (by positivity : 0 < q+2*(n : ℝ))).2)
  change F q = I q
  linarith only [h₁,h₂]

/-- The derivative of the Student log peak in denominator-width
units is its positive Laplace integral. -/
theorem denominator_peak_derivative {q : ℝ} (hq : 0 < q) :
    HasDerivAt TwoPieceStudent.logPeak
      (∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u))) q := by
  have h₁ := (log_gamma_deriv (show 0 < (q+1)/2 by positivity)).comp q
    (((hasDerivAt_id q).add_const 1).div_const 2)
  have h₂ := (log_gamma_deriv (show 0 < q/2 by positivity)).comp q
    ((hasDerivAt_id q).div_const 2)
  have h := ((h₁.sub h₂).sub_const (log π/2)).const_add (log 2)
  change HasDerivAt _ (∫ u in Ioi (0 : ℝ), gammaKernel q u) q
  rw [← psi_integral hq]
  have hd : HasDerivAt (fun a : ℝ ↦
      log (Gamma ((a+1)/2))-log (Gamma (a/2))-log π/2+log 2)
      ((psi ((q+1)/2)-psi (q/2))/2) q := by
    convert h using 1
    · funext x
      simp only [Function.comp_apply,Pi.sub_apply,id_eq]
      ring
    · ring
  apply hd.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hq] with a ha
  unfold TwoPieceStudent.logPeak TDist.logNormalizer
  rw [log_mul (ne_of_gt ha) pi_ne_zero]
  ring


/-- In ordinary-width units the Student peak increases with degrees of
freedom and is bounded above by the normal peak. -/
theorem normalizer_mono_bound :
    MonotoneOn TDist.logNormalizer (Ioi (0 : ℝ)) ∧
      ∀ q > 0, TDist.logNormalizer q ≤ -(log (2*π)/2) := by
  have hD (q : ℝ) (hq : 0 < q) :
      HasDerivAt TDist.logNormalizer
        ((∫ u in Ioi (0 : ℝ), gammaKernel q u)-q⁻¹/2) q := by
    have h := ((denominator_peak_derivative hq).sub_const (log 2)).sub
      ((hasDerivAt_log hq.ne').div_const 2)
    apply h.congr_of_eventuallyEq
    exact .of_forall fun p ↦ by
      change TDist.logNormalizer p = TwoPieceStudent.logPeak p-log 2-log p/2
      unfold TwoPieceStudent.logPeak
      ring
  have hm : MonotoneOn TDist.logNormalizer (Ioi (0 : ℝ)) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ioi _)
    · exact fun _ h ↦ (hD _ h).continuousAt.continuousWithinAt
    · rw [interior_Ioi]
      exact fun _ h ↦ (hD _ h).differentiableAt.differentiableWithinAt
    · rw [interior_Ioi]
      intro q hq
      rw [(hD q hq).deriv, sub_nonneg]
      have hq' : 0 < q := hq
      have h := integral_mono_ae
        ((integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hq') 0).const_mul (1/2))
        (gamma_kernel_integrable hq') (μ := volume.restrict (Ioi 0)) (by
          apply (ae_restrict_iff' measurableSet_Ioi).mpr
          apply Eventually.of_forall
          intro u hu
          have hU : 0 < u := hu
          have he := exp_le_one_iff.mpr (neg_nonpos.mpr hU.le)
          unfold gammaKernel
          exact (le_div_iff₀ (by positivity)).mpr (by
            have hp := mul_le_mul_of_nonneg_left
              (show (1/2 : ℝ)*(1+exp (-u)) ≤ 1 by linarith) (exp_pos (-q*u)).le
            linarith only [hp]))
      rw [integral_const_mul,integral_exp_mul_Ioi (neg_lt_zero.mpr hq')] at h
      simpa [one_div,div_eq_mul_inv,mul_comm] using h
  refine ⟨hm,fun q hq ↦ ?_⟩
  exact ge_of_tendsto SS3Normal.normalizer_limit
    ((eventually_ge_atTop q).mono fun p hqp ↦ hm hq (hq.trans_le hqp) hqp)


end
end UnivariateML.AF3StudentGamma
end
