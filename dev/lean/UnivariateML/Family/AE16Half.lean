module

public import UnivariateML.Family.AE7Student
public import UnivariateML.Generic.AE16Laplace

import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-! Shape-score collars for the positive-shape half-t at held endpoint
and scale. The Laplace identity is the single-observation calculation of
`Student2Half`, summed without imposing a common residual magnitude. -/

@[expose] public section

namespace UnivariateML.AE16Half

open Real Set Filter MeasureTheory AE16Laplace
open scoped Topology

noncomputable section

private def logisticTransform (v : ℝ) :=
  ∫ t in Ioi (0 : ℝ), exp (-v*t)/(1+exp (-t))

private theorem logistic_integrable {v : ℝ} (hv : 0 < v) :
    IntegrableOn (fun t ↦ exp (-v*t)/(1+exp (-t))) (Ioi (0 : ℝ)) := by
  apply Integrable.mono (integrableOn_exp_mul_Ioi (neg_neg_of_pos hv) (0 : ℝ))
  · exact ((by fun_prop : Continuous (fun t : ℝ ↦ exp (-v*t))).div
      (by fun_prop) (fun _ ↦ by positivity)).aestronglyMeasurable
  · exact ae_of_all _ fun t ↦ by
      simp only [Real.norm_eq_abs, abs_div, abs_of_pos (exp_pos _),
        abs_of_pos (show 0 < 1+exp (-t) by positivity)]
      exact div_le_self (exp_pos _).le (by linarith [exp_pos (-t)])

private theorem log_normalizer_derivative {v : ℝ} (hv : 0 < v) :
    HasDerivAt TDist.logNormalizer (logisticTransform v-1/v/2) v := by
  have hpi : HasDerivAt (fun u : ℝ ↦ log (u*π)/2) (1/v/2) v := by
    have hp' : 0 < v*π := mul_pos hv pi_pos
    have h := ((Real.hasDerivAt_log hp'.ne').comp v ((hasDerivAt_id v).mul_const π)).div_const 2
    convert h using 1 <;> simp <;> field_simp [hv.ne',pi_ne_zero]
  change HasDerivAt TDist.logNormalizer
    ((∫ t in Ioi (0 : ℝ), exp (-v*t)/(1+exp (-t)))-1/v/2) v
  convert (Student2Half.log_gamma_half_step_derivative hv).sub hpi using 1 <;> rfl

private theorem log_laplace {v Q : ℝ} (hv : 0 < v) (hQ : 0 ≤ Q) :
    IntegrableOn (fun t ↦ exp (-v*t) * ∫ u in Icc 0 Q, exp (-u*t)) (Ioi 0) ∧
    (∫ t in Ioi (0 : ℝ), exp (-v*t) * ∫ u in Icc 0 Q, exp (-u*t)) =
      log (1+Q/v) := by
  let μ := volume.restrict (Ioi (0 : ℝ))
  let ν := volume.restrict (Icc (0 : ℝ) Q)
  let f := fun t u : ℝ ↦ exp (-(v+u)*t)
  have hbase : Integrable (fun p : ℝ × ℝ ↦ exp (-v*p.1) * (1 : ℝ)) (μ.prod ν) :=
    (integrableOn_exp_mul_Ioi (neg_neg_of_pos hv) 0).mul_prod
      (integrableOn_const (s := Icc (0 : ℝ) Q) (by simp [Real.volume_Icc]))
  have hi : Integrable (Function.uncurry f) (μ.prod ν) := by
    apply hbase.mono
    · unfold Function.uncurry f
      exact (by fun_prop : Continuous fun p : ℝ × ℝ ↦ exp (-(v+p.2)*p.1)).aestronglyMeasurable
    · have ht : ∀ᵐ t ∂μ, t ∈ Ioi (0 : ℝ) := ae_restrict_mem measurableSet_Ioi
      have hu : ∀ᵐ u ∂ν, u ∈ Icc (0 : ℝ) Q := ae_restrict_mem measurableSet_Icc
      have hae : ∀ᵐ p ∂μ.prod ν, p ∈ Ioi (0 : ℝ) ×ˢ Icc (0 : ℝ) Q :=
        (Measure.ae_prod_mem_iff_ae_ae_mem (measurableSet_Ioi.prod measurableSet_Icc)).mpr
          (ht.mono fun t ht ↦ hu.mono fun u hu ↦ ⟨ht,hu⟩)
      filter_upwards [hae] with p hp
      have ht' : 0 < p.1 := hp.1
      have hu' : 0 ≤ p.2 := hp.2.1
      simp only [Function.uncurry, f, mul_one, Real.norm_eq_abs, abs_of_pos (exp_pos _)]
      exact exp_le_exp.mpr (by nlinarith [mul_nonneg ht'.le hu'])
  have hleft (t : ℝ) : exp (-v*t) * (∫ u, exp (-u*t) ∂ν) = ∫ u, f t u ∂ν := by
    rw [← integral_const_mul]
    apply integral_congr_ae (ae_of_all _ fun u ↦ ?_)
    dsimp [f]
    rw [← exp_add]
    congr 1
    ring
  have hI : Integrable (fun t ↦ ∫ u, f t u ∂ν) μ := hi.integral_prod_left
  constructor
  · change Integrable (fun t ↦ exp (-v*t)*(∫ u, exp (-u*t) ∂ν)) μ
    simp_rw [hleft]
    exact hI
  change (∫ t, exp (-v*t) * (∫ u, exp (-u*t) ∂ν) ∂μ) = _
  simp_rw [hleft]
  rw [integral_integral_swap hi]
  have hright (u : ℝ) (hu : u ∈ Icc 0 Q) : (∫ t, f t u ∂μ) = 1/(v+u) := by
    have hu' : 0 ≤ u := hu.1
    unfold f μ
    rw [integral_exp_mul_Ioi (by linarith : -(v+u) < 0)]
    simp only [mul_zero, exp_zero, neg_div_neg_eq]
  calc
    (∫ u, ∫ t, f t u ∂μ ∂ν) = ∫ u in Icc 0 Q, 1/(v+u) := by
      exact setIntegral_congr_fun measurableSet_Icc hright
    _ = ∫ u in (0:ℝ)..Q, 1/(v+u) := by
      rw [intervalIntegral.integral_of_le hQ, integral_Icc_eq_integral_Ioc]
    _ = log (1+Q/v) := by
      rw [show (fun u : ℝ ↦ 1/(v+u)) = (fun u : ℝ ↦ 1/(u+v)) by
        ext u; rw [add_comm]]
      rw [intervalIntegral.integral_comp_add_right (f := fun u : ℝ ↦ 1/u)]
      rw [zero_add, integral_one_div_of_pos hv (by linarith)]
      congr 1
      field_simp <;> ring



private theorem kernel_integral {v r : ℝ} (hv : 0 < v) (hr : 0 ≤ r) :
    IntegrableOn (fun t ↦ exp (-v*t)*shapeKernel r t) (Ioi 0) ∧
    (∫ t in Ioi (0 : ℝ), exp (-v*t)*shapeKernel r t) =
      2*logisticTransform v+(r-1)/(v+r)-log (1+r/v) := by
  let F := fun t : ℝ ↦ exp (-v*t)/(1+exp (-t))
  have hp : 0 < v+r := by linarith
  have hF : IntegrableOn F (Ioi 0) := logistic_integrable hv
  have hR := (integrableOn_exp_mul_Ioi (neg_neg_of_pos hp) (0 : ℝ)).const_mul (r-1)
  have hL := log_laplace hv hr
  have hEq : ∀ᵐ t : ℝ ∂volume.restrict (Ioi 0),
      exp (-v*t)*shapeKernel r t =
        2*F t + (r-1)*exp (-(v+r)*t) - exp (-v*t)*(∫ u in Icc 0 r, exp (-u*t)) := by
    apply (ae_restrict_iff' measurableSet_Ioi).2
    refine ae_of_all _ fun t ht ↦ ?_
    have ht0 : 0 < t := ht
    have hJ : (∫ u in Icc (0:ℝ) r, exp (-u*t)) = (1-exp (-r*t))/t := by
      rw [integral_Icc_eq_integral_Ioc, ← intervalIntegral.integral_of_le hr]
      have hd (u : ℝ) : HasDerivAt (fun x : ℝ ↦ -(exp (-x*t))/t) (exp (-u*t)) u := by
        have hh := ((((hasDerivAt_id u).neg.mul_const t).exp).neg).div_const t
        convert hh using 1
        · rfl
        · simp only [Pi.neg_apply,id_eq,neg_mul,one_mul]
          field_simp [ht0.ne']
      rw [intervalIntegral.integral_eq_sub_of_hasDerivAt
        (fun u _ ↦ hd u) ((by fun_prop : Continuous (fun u : ℝ ↦ exp (-u*t))).intervalIntegrable 0 r)]
      simp <;> ring
    rw [shapeKernel_eq ht0.ne',hJ, show -(v+r)*t = -v*t + -r*t by ring, exp_add]
    dsimp [F]
    ring
  have hi := ((hF.const_mul (2:ℝ)).add hR).sub hL.1
  have he : (fun t ↦ exp (-v*t)*shapeKernel r t) =ᵐ[volume.restrict (Ioi 0)]
      (fun t ↦ 2*F t + (r-1)*exp (-(v+r)*t) - exp (-v*t)*(∫ u in Icc 0 r, exp (-u*t))) := hEq
  refine ⟨hi.congr he.symm, ?_⟩
  rw [integral_congr_ae hEq]
  exact calc
    _ = 2*logisticTransform v + (r-1)*(∫ t in Ioi (0:ℝ), exp (-(v+r)*t)) -
        log (1+r/v) := by
      change _ = 2*(∫ t in Ioi (0 : ℝ), F t) + _ - _
      have hSub := integral_sub ((hF.const_mul 2).add hR) hL.1
      have hAdd := integral_add (hF.const_mul 2) hR
      simp only [Pi.sub_apply,Pi.add_apply] at hSub hAdd
      rw [hSub,hAdd,integral_const_mul,integral_const_mul,hL.2]
    _ = _ := by
      rw [integral_exp_mul_Ioi (neg_neg_of_pos hp)]
      simp only [mul_zero,exp_zero,neg_div_neg_eq]
      ring

private def shapeLog (r v : ℝ) := TDist.logNormalizer v-(v+1)/2*log (1+r/v)

private theorem shapeLog_derivative {v r : ℝ} (hv : 0 < v) (hr : 0 ≤ r) :
    HasDerivAt (shapeLog r)
      ((∫ t in Ioi (0 : ℝ), exp (-v*t)*shapeKernel r t)/2) v := by
  have hp : 0 < v+r := by linarith
  have hh : HasDerivAt (fun u : ℝ ↦ log (1+r/u)) (1/(v+r)-1/v) v := by
    have hvlog := (Real.hasDerivAt_log hv.ne')
    have hqlog := (Real.hasDerivAt_log hp.ne').comp v ((hasDerivAt_id v).add_const r)
    have hB : (fun u : ℝ ↦ log (1+r/u)) =ᶠ[𝓝 v] (fun u ↦ log (u+r)-log u) := by
      filter_upwards [Ioi_mem_nhds hv] with u hu
      have hu' : 0 < u := hu
      rw [← log_div (by linarith : u+r ≠ 0) hu'.ne']
      congr 1
      field_simp
    have h' : HasDerivAt (fun u : ℝ ↦ log (u+r)-log u) (1/(v+r)-1/v) v := by
      convert hqlog.sub hvlog using 1 <;> simp [Function.comp_def,one_div] <;> rfl
    exact h'.congr_of_eventuallyEq hB
  have hd := (log_normalizer_derivative hv).sub
    ((((hasDerivAt_id v).add_const 1).div_const 2).mul hh)
  rw [(kernel_integral hv hr).2]
  convert hd using 1
  · rfl
  · simp only [id_eq]
    field_simp [hv.ne',hp.ne'] <;> ring


private theorem logistic_lower {v : ℝ} (hv : 0 < v) :
    1/v - 1/(v+1) ≤ logisticTransform v := by
  let F := fun t : ℝ ↦ exp (-v*t)/(1+exp (-t))
  have hp : 0 < v+1 := by positivity
  have hE := integrableOn_exp_mul_Ioi (neg_neg_of_pos hv) (0 : ℝ)
  have hE' := integrableOn_exp_mul_Ioi (neg_neg_of_pos hp) (0 : ℝ)
  have hF : IntegrableOn F (Ioi 0) := logistic_integrable hv
  have hPoint (t : ℝ) : exp (-v*t)-exp (-(v+1)*t) ≤ F t := by
    rw [show -(v+1)*t = -v*t + -t by ring, exp_add]
    dsimp [F]
    rw [← mul_one_sub]
    apply (le_div_iff₀ (by positivity)).2
    nlinarith [mul_nonneg (exp_pos (-v*t)).le (sq_nonneg (exp (-t)))]
  have h := integral_mono_ae (hE.sub hE') hF (ae_of_all _ hPoint)
  simp only [Pi.sub_apply] at h
  rw [integral_sub hE hE', integral_exp_mul_Ioi (neg_neg_of_pos hv),
    integral_exp_mul_Ioi (neg_neg_of_pos hp)] at h
  simp only [mul_zero,exp_zero,neg_div_neg_eq] at h
  exact h

private theorem small_transform_positive (r : ℝ) (hr : 0 ≤ r) :
    ∀ᶠ v in 𝓝[>] (0 : ℝ), 0 < ∫ t in Ioi (0 : ℝ), exp (-v*t)*shapeKernel r t := by
  have hL : Tendsto (fun v : ℝ ↦ v*log (1+r/v)) (𝓝[>] (0 : ℝ)) (𝓝 0) := by
    rcases hr.eq_or_lt with h | h
    · subst r
      simp
    have h₁ : Tendsto (fun v : ℝ ↦ log v * v) (𝓝[>] (0 : ℝ)) (𝓝 0) := by
      simpa only [rpow_one] using tendsto_log_mul_rpow_nhdsGT_zero (r := 1) one_pos
    have h₂ : Tendsto (fun v : ℝ ↦ v * log (v+r)) (𝓝[>] (0 : ℝ)) (𝓝 0) := by
      have hC : ContinuousAt (fun v : ℝ ↦ log (v+r)) 0 :=
        (continuousAt_id.add continuousAt_const).log (by simpa using h.ne')
      have hId : Tendsto (fun v : ℝ ↦ v) (𝓝[>] (0 : ℝ)) (𝓝 0) :=
        tendsto_id.mono_left nhdsWithin_le_nhds
      simpa only [zero_mul] using hId.mul (hC.tendsto.mono_left nhdsWithin_le_nhds)
    apply (by simpa only [sub_zero] using h₂.sub h₁ :
      Tendsto (fun v : ℝ ↦ v*log (v+r)-log v*v) (𝓝[>] (0 : ℝ)) (𝓝 0)).congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with v hv
    have hv₀ : 0 < v := hv
    have hvR : 0 < v+r := by positivity
    calc
      v*log (v+r)-log v*v = v*(log (v+r)-log v) := by ring
      _ = v*log (1+r/v) := by
        rw [← log_div hvR.ne' hv₀.ne']
        congr 2
        field_simp
  have hSmall : ∀ᶠ v in 𝓝[>] (0 : ℝ), v < 1/4 :=
    nhdsWithin_le_nhds (Iio_mem_nhds (by norm_num))
  filter_upwards [hSmall, hL.eventually_lt_const (show (0:ℝ) < 1/2 by norm_num),
    self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with v hV hLog hv
  have hv₀ : 0 < v := hv
  have hp : 0 < v+r := by positivity
  have h₁ : -1/v ≤ (r-1)/(v+r) := by
    apply (div_le_div_iff₀ hv₀ hp).2
    nlinarith [mul_nonneg hr hv₀.le]
  have h₂ : 2*v/(v+1) < 1/2 := by
    apply (div_lt_iff₀ (by positivity)).2
    linarith
  have hG := logistic_lower hv₀
  rw [(kernel_integral hv₀ hr).2]
  have h₃ : 0 < 1/v - 2/(v+1) - log (1+r/v) := by
    apply (mul_pos_iff_of_pos_left hv₀).mp
    rw [show v*(1/v - 2/(v+1) - log (1+r/v)) =
      1 - 2*v/(v+1) - v*log (1+r/v) by field_simp]
    linarith
  simp only [neg_div] at h₁
  have he : 1/v - 2/(v+1) - log (1+r/v) =
      2*(1/v - 1/(v+1)) + -(1/v) - log (1+r/v) := by ring
  rw [he] at h₃
  exact h₃.trans_le (sub_le_sub_right
    (add_le_add (mul_le_mul_of_nonneg_left hG (by norm_num)) h₁) _)

private theorem held_scale_derivative {N : ℕ} (y : Fin N → ℝ) (b s : ℝ)
    {v : ℝ} (hv : 0 < v) :
    let r := fun i ↦ (y i-b)^2/s^2
    let L := fun q ↦ SkewLSHalfT.likelihood y b q s
    HasDerivAt L (L v * ((∫ t in Ioi (0:ℝ), exp (-v*t) * ∑ i, shapeKernel (r i) t)/2)) v := by
  dsimp only
  let r := fun i ↦ (y i-b)^2/s^2
  have hr (i : Fin N) : 0 ≤ r i := by dsimp [r]; positivity
  have hd := HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦
    (shapeLog_derivative hv (hr i)).sub_const (log s)
  have hSum : (∑ i, (∫ t in Ioi (0 : ℝ), exp (-v*t)*shapeKernel (r i) t)/2) =
      (∫ t in Ioi (0 : ℝ), exp (-v*t)* ∑ i, shapeKernel (r i) t)/2 := by
    rw [← Finset.sum_div]
    simp_rw [Finset.mul_sum]
    rw [integral_finsetSum _ (fun i _ ↦ (kernel_integral hv (hr i)).1)]
  rw [hSum] at hd
  have hc := hd.exp.const_mul ((2:ℝ)^N)
  have hEq (q : ℝ) : (∑ i, (shapeLog (r i) q - log s)) = TDist.logLik y b q s := by
    unfold TDist.logLik
    apply Finset.sum_congr rfl
    intro i _
    unfold shapeLog
    rw [show r i/q = (y i-b)^2/(q*s^2) by dsimp [r]; simp [div_div,mul_comm]]
    ring
  simp_rw [hEq] at hc
  convert hc using 1
  · rfl
  · unfold SkewLSHalfT.likelihood TDist.likelihood
    ring

private theorem stationary_finite_of_collars {L : ℝ → ℝ}
    (hC : ∀ a c : ℝ, 0 < a → Set.Finite {v ∈ Icc a c | deriv L v = 0})
    (h₀ : ∀ᶠ v in 𝓝[>] (0 : ℝ), deriv L v ≠ 0)
    (hTop : ∀ᶠ v in atTop, deriv L v ≠ 0) :
    Set.Finite {v ∈ Ioi (0 : ℝ) | deriv L v = 0} := by
  obtain ⟨a,ha,hSmall⟩ := (nhdsGT_basis (0 : ℝ)).eventually_iff.mp h₀
  obtain ⟨c,hLarge⟩ := eventually_atTop.mp hTop
  apply (hC a c ha).subset
  rintro v ⟨hv,hD⟩
  exact ⟨⟨le_of_not_gt fun h ↦ hSmall ⟨hv,h⟩ hD,
    le_of_not_gt fun h ↦ hLarge v h.le hD⟩, hD⟩

private theorem held_scale_collars {N : ℕ} (hN : 0 < N) (y : Fin N → ℝ) (b s : ℝ) :
    let L := fun q ↦ SkewLSHalfT.likelihood y b q s
    (∀ᶠ v in 𝓝[>] (0 : ℝ), deriv L v ≠ 0) ∧ (∀ᶠ v in atTop, deriv L v ≠ 0) := by
  dsimp only
  let r := fun i ↦ (y i-b)^2/s^2
  let K := fun t ↦ ∑ i, shapeKernel (r i) t
  let T := fun v ↦ ∫ t in Ioi (0:ℝ), exp (-v*t)*K t
  let L := fun q ↦ SkewLSHalfT.likelihood y b q s
  have hr (i : Fin N) : 0 ≤ r i := by dsimp [r]; positivity
  have hA := (analytic_nontrivial_sum hN r hr).1
  have hK : Continuous K := continuous_iff_continuousAt.mpr fun t ↦ (hA t).continuousAt
  have hI : IntegrableOn (fun t ↦ exp (-(1:ℝ)*t)*K t) (Ioi 0) := by
    dsimp [K]
    simp_rw [Finset.mul_sum]
    exact integrable_finsetSum _ fun i _ ↦ (kernel_integral one_pos (hr i)).1
  have hD (v : ℝ) (hv : 0 < v) (h : T v ≠ 0) : deriv L v ≠ 0 := by
    rw [(held_scale_derivative y b s hv).deriv]
    exact mul_ne_zero (by unfold SkewLSHalfT.likelihood TDist.likelihood; positivity)
      (div_ne_zero h (by norm_num))
  constructor
  · have hp := eventually_all.mpr (fun i : Fin N ↦ small_transform_positive (r i) (hr i))
    filter_upwards [hp, self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with v hv hv'
    apply hD v hv'
    apply ne_of_gt
    dsimp [T,K]
    simp_rw [Finset.mul_sum]
    rw [integral_finsetSum _ (fun i _ ↦ (kernel_integral hv' (hr i)).1)]
    exact Finset.sum_pos (fun i _ ↦ hv i) ⟨⟨0,hN⟩, Finset.mem_univ _⟩
  · have hT : ∀ᶠ v in atTop, T v ≠ 0 := by
      rcases eventually_signed_sum hN r hr with hPos | hNeg
      · obtain ⟨c,hc,h⟩ := (nhdsGT_basis (0 : ℝ)).eventually_iff.mp hPos
        exact (eventually_positive_transform hK hc (fun t ht ↦ h ht) hI).mono
          fun _ hh ↦ hh.ne'
      · obtain ⟨c,hc,h⟩ := (nhdsGT_basis (0 : ℝ)).eventually_iff.mp hNeg
        have hi : IntegrableOn (fun t ↦ exp (-(1:ℝ)*t)*(-K t)) (Ioi 0) := by
          simp only [mul_neg]
          exact hI.neg
        apply (eventually_positive_transform hK.neg hc (fun t ht ↦ neg_pos.mpr (h ht)) hi).mono
        intro v hh hzero
        simp only [Pi.neg_apply,mul_neg,integral_neg] at hh
        change 0 < -T v at hh
        simp [hzero] at hh
    filter_upwards [hT, eventually_gt_atTop (0 : ℝ)] with v hv hv'
    exact hD v hv' hv


/-- At fixed endpoint and scale, the full positive-shape stationary list
is finite. The same theorem retains the exact one-magnitude decision,
the normal comparison, and the fixed-count almost-everywhere result. -/
theorem ht_mu_sigma {n : ℕ} (b : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let L := fun v ↦ SkewLSHalfT.likelihood (AE7Student.withCenter w x b k) b v s
      (∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) →
      (∃! v, v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v) ∧
      ∀ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v →
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b s (AE7Student.withCenter w x b k i)) < L v) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.withCenter w x b k
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      let G := ∏ i, 2 * SkewLSGaussian.φ ((y i-b)/s)/s
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔
        ∃ v > 0, HasDerivAt L 0 v ∧ G ≤ L v) ∧
      Set.Finite {v ∈ Ioi (0 : ℝ) | deriv L v = 0}) ∧
    (∀ x : Fin n → ℝ, ∀ d : ℝ, (∀ i, x i = b ∨ x i = b+d) →
      let y := AE7Student.withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun i ↦ y i ≠ b)).card : ℝ)/N
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      Set.Subsingleton {v ∈ Ioi 0 | IsMaxOn L (Ioi 0) v} ∧
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔ 1 < W*(Q^2-2*Q))) := by
  obtain ⟨hAE,hExact,hOne⟩ := AE7Student.ht_mu_sigma b k hs w hw hn
  refine ⟨hAE,fun x ↦ ?_,hOne⟩
  obtain ⟨hAttain,hCompact⟩ := hExact x
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
    have h := Fintype.card_pos_iff.mpr
      (show Nonempty (Σ i, Fin (w i)) from ⟨⟨⟨0,hn⟩,⟨0,hw ⟨0,hn⟩⟩⟩⟩)
    omega
  obtain ⟨h₀,hTop⟩ := held_scale_collars hN (AE7Student.withCenter w x b k) b s
  exact ⟨hAttain,stationary_finite_of_collars hCompact h₀ hTop⟩

end

end UnivariateML.AE16Half

end
