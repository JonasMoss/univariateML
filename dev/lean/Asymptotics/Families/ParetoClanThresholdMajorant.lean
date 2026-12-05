module

public import Asymptotics.Families.ParetoClanThresholdScore
public import Asymptotics.Families.LocalRootClip
public import Asymptotics.Families.ParetoClanMovingConsistency
public import Asymptotics.Families.LocalRootObservedStep
import all Asymptotics.Families.LocalRootClip
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanThreshold

local notation "V" => GB2.Parameter
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0

noncomputable def logKernel (p : V) (d : ℝ) : ℝ :=
  GB2.logDensity (log d) p-log d

theorem kernel_eq {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    logKernel p d = LocalRootClip.paretoKernel
      (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 1*p 0*log (p 3))
      (p 1*p 0-1) (p 1+p 2) ((p 3)^(-p 0)) (p 0) d := by
  unfold logKernel GB2.logDensity LocalRootClip.paretoKernel
  rw [GB2LogLaw.logDensity_eq]
  have he : exp (p 0*(log d-log (p 3))) = (p 3)^(-p 0)*d^(p 0) := by
    rw [← Real.log_div hd.ne' hp.2.2.2.ne',mul_comm (p 0),
      ← Real.rpow_def_of_pos (div_pos hd hp.2.2.2),
      Real.div_rpow hd.le hp.2.2.2.le,Real.rpow_neg hp.2.2.2.le,div_eq_mul_inv,mul_comm]
  rw [he]
  ring

theorem kernel_deriv (p : V) {d : ℝ} (hd : 0<d) :
    HasDerivAt (logKernel p) ((GB2.obsDerivative (log d) p-1)/d) d := by
  have h := (hasDerivAt_id d).log hd.ne'
  have H := ((GB2.hasDerivAt_observation (log d) p).comp d h).sub h
  convert H using 1
  · rfl
  · simp [id_eq,div_eq_mul_inv]
    ring

theorem exists_cutoff {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    ∃ R>0, MonotoneOn (logKernel p) (Ioc 0 R) := by
  let C := (p 1+p 2)*(p 3)^(-p 0)*p 0
  have hm : 0<p 1*p 0-1 := by linarith [hreg]
  have hC : 0≤C := mul_nonneg
    (mul_nonneg (add_nonneg hp.2.1.le hp.2.2.1.le)
      (Real.rpow_nonneg hp.2.2.2.le _)) hp.1.le
  obtain ⟨R,hR,_,hbound⟩ := LocalRootClip.uniform_cutoff hm hp.1 hC
  refine ⟨R,hR,?_⟩
  intro x hx y hy hxy
  rw [kernel_eq hp hx.1,kernel_eq hp hy.1]
  apply LocalRootClip.paretoKernel_monotone (add_nonneg hp.2.1.le hp.2.2.1.le)
    (Real.rpow_nonneg hp.2.2.2.le _) hp.1.le
    (hbound _ _ _ _ le_rfl le_rfl hC le_rfl) hx hy hxy

noncomputable def cutoff (R y : ℝ) : ℝ := min (exp y/2) R

theorem cutoff_pos {R : ℝ} (hR : 0<R) (y : ℝ) : 0<cutoff R y :=
  lt_min (half_pos (exp_pos y)) hR

noncomputable def gap (t y m : ℝ) := t+exp y-m

noncomputable def g0 (R t y m : ℝ) :=
  Frechet.smoothGap (cutoff R y) (gap t y m)

noncomputable def g1 (R t y m : ℝ) :=
  deriv (Frechet.smoothGap (cutoff R y)) (gap t y m)

noncomputable def g2 (R t y m : ℝ) :=
  deriv (deriv (Frechet.smoothGap (cutoff R y))) (gap t y m)

noncomputable def upperScalar (R t : ℝ) (p : V) (y m : ℝ) :=
  logKernel p (g0 R t y m)

noncomputable def upperScoreScalar (R t : ℝ) (p : V) (y m : ℝ) :=
  (1-GB2.obsDerivative (log (g0 R t y m)) p)*(g1 R t y m/g0 R t y m)

noncomputable def upperHessianScalar (R t : ℝ) (p : V) (y m : ℝ) :=
  (1-GB2.obsDerivative (log (g0 R t y m)) p-k (log (g0 R t y m)) p)*
      (g1 R t y m/g0 R t y m)^2+
    (GB2.obsDerivative (log (g0 R t y m)) p-1)*(g2 R t y m/g0 R t y m)

theorem g0_pos {R : ℝ} (hR : 0<R) (t y m : ℝ) : 0<g0 R t y m :=
  Frechet.smoothGap_pos (cutoff_pos hR y) _

theorem g0_deriv {R : ℝ} (hR : 0<R) (t y m : ℝ) :
    HasDerivAt (g0 R t y) (-g1 R t y m) m := by
  have H := ((Frechet.smoothGap_hasDerivAt (cutoff_pos hR y) (gap t y m)).congr_deriv
    (Eq.symm (Frechet.smoothGap_hasDerivAt (cutoff_pos hR y) (gap t y m)).deriv)).comp m
      ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [g1,gap]

theorem g1_deriv {R : ℝ} (hR : 0<R) (t y m : ℝ) :
    HasDerivAt (g1 R t y) (-g2 R t y m) m := by
  have h := Frechet.smoothGap_deriv_hasDerivAt (cutoff_pos hR y) (gap t y m)
  have H := (h.congr_deriv h.deriv.symm).comp m ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [g2,gap]

theorem upperScalar_deriv {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y m : ℝ) :
    HasDerivAt (upperScalar R t p y) (upperScoreScalar R t p y m) m := by
  have H := (kernel_deriv p (g0_pos hR t y m)).comp m (g0_deriv hR t y m)
  convert H using 1
  · rfl
  · unfold upperScoreScalar
    ring

theorem upperScoreScalar_deriv {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y m : ℝ) :
    HasDerivAt (upperScoreScalar R t p y) (upperHessianScalar R t p y m) m := by
  have hg := g0_deriv hR t y m
  have hl := hg.log (g0_pos hR t y m).ne'
  have ha := (obsDerivative_deriv (log (g0 R t y m)) p).comp m hl
  have hr := (g1_deriv hR t y m).div hg (g0_pos hR t y m).ne'
  have H := (ha.const_sub 1).mul hr
  convert H using 1
  · rfl
  · unfold upperHessianScalar
    simp only [Function.comp_apply,Pi.div_apply]
    field_simp [(g0_pos hR t y m).ne']
    ring

/-- The scalar and vector local likelihoods use physical threshold
coordinates; observations are truth log-excesses. -/
noncomputable def upper (R t : ℝ) (p : V) (y : ℝ) (m : U) :=
  upperScalar R t p y (m 0)

noncomputable def upperScore (R t : ℝ) (p : V) (y : ℝ) (m : U) : U :=
  WithLp.toLp 2 ![upperScoreScalar R t p y (m 0)]

noncomputable def upperHessian (R t : ℝ) (p : V) (y : ℝ) (m : U) : U →L[ℝ] U :=
  upperHessianScalar R t p y (m 0) • ContinuousLinearMap.id ℝ U

theorem upper_deriv {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y : ℝ) (m : U) :
    HasFDerivAt (upper R t p y) (innerSL ℝ (upperScore R t p y m)) m := by
  have H := (upperScalar_deriv hR t p y (m 0)).comp_hasFDerivAt m ((pr).hasFDerivAt (x:=m))
  apply H.congr_fderiv
  ext v
  simp [upperScore,PiLp.inner_apply,mul_comm]

theorem upperScore_deriv {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y : ℝ) (m : U) :
    HasFDerivAt (upperScore R t p y) (upperHessian R t p y m) m := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  have H := (upperScoreScalar_deriv hR t p y (m 0)).comp_hasFDerivAt m ((pr).hasFDerivAt (x:=m))
  apply H.congr_fderiv
  ext v
  simp [upperHessian,smul_eq_mul]


theorem gap_continuous (t : ℝ) : Continuous (fun z : ℝ×ℝ ↦ gap t z.1 z.2) := by
  unfold gap
  fun_prop

theorem cutoff_continuous (R : ℝ) : Continuous (cutoff R) :=
  (continuous_exp.div_const 2).min continuous_const

theorem g0_continuous {R : ℝ} (hR : 0<R) (t : ℝ) :
    Continuous (fun z : ℝ×ℝ ↦ g0 R t z.1 z.2) := by
  have hc : Continuous (fun z : ℝ×ℝ ↦ cutoff R z.1) := (cutoff_continuous R).comp continuous_fst
  have hd := gap_continuous t
  have hz : Continuous (fun z : ℝ×ℝ ↦ 1-gap t z.1 z.2/cutoff R z.1) :=
    continuous_const.sub (hd.div hc (fun z ↦ (cutoff_pos hR z.1).ne'))
  unfold g0 Frechet.smoothGap
  exact hd.add (hc.mul ((Real.continuous_rpow_const (by norm_num : 0≤(5/2:ℝ))).comp hz))

theorem g1_continuous {R : ℝ} (hR : 0<R) (t : ℝ) :
    Continuous (fun z : ℝ×ℝ ↦ g1 R t z.1 z.2) := by
  have hc : Continuous (fun z : ℝ×ℝ ↦ cutoff R z.1) := (cutoff_continuous R).comp continuous_fst
  have hd := gap_continuous t
  have hz : Continuous (fun z : ℝ×ℝ ↦ 1-gap t z.1 z.2/cutoff R z.1) :=
    continuous_const.sub (hd.div hc (fun z ↦ (cutoff_pos hR z.1).ne'))
  have he (z : ℝ×ℝ) : g1 R t z.1 z.2 =
      1-(5/2)*(1-gap t z.1 z.2/cutoff R z.1)^(3/2:ℝ) :=
    (Frechet.smoothGap_hasDerivAt (cutoff_pos hR z.1) _).deriv
  simp_rw [he]
  exact continuous_const.sub (continuous_const.mul
    ((Real.continuous_rpow_const (by norm_num : 0≤(3/2:ℝ))).comp hz))

theorem g2_continuous {R : ℝ} (hR : 0<R) (t : ℝ) :
    Continuous (fun z : ℝ×ℝ ↦ g2 R t z.1 z.2) := by
  have hc : Continuous (fun z : ℝ×ℝ ↦ cutoff R z.1) := (cutoff_continuous R).comp continuous_fst
  have hd := gap_continuous t
  have hz : Continuous (fun z : ℝ×ℝ ↦ 1-gap t z.1 z.2/cutoff R z.1) :=
    continuous_const.sub (hd.div hc (fun z ↦ (cutoff_pos hR z.1).ne'))
  have he (z : ℝ×ℝ) : g2 R t z.1 z.2 =
      (15/4)/cutoff R z.1*(1-gap t z.1 z.2/cutoff R z.1)^(1/2:ℝ) :=
    (Frechet.smoothGap_deriv_hasDerivAt (cutoff_pos hR z.1) _).deriv
  simp_rw [he]
  exact (continuous_const.div hc (fun z ↦ (cutoff_pos hR z.1).ne')).mul
    ((Real.continuous_rpow_const (by norm_num : 0≤(1/2:ℝ))).comp hz)

theorem upperScoreScalar_continuous {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) :
    Continuous (fun z : ℝ×ℝ ↦ upperScoreScalar R t p z.1 z.2) := by
  have hg := g0_continuous hR t
  have hlog := hg.log (fun z ↦ (g0_pos hR t z.1 z.2).ne')
  have hA : Continuous (fun y ↦ GB2.obsDerivative y p) := by
    unfold GB2.obsDerivative
    fun_prop
  unfold upperScoreScalar
  exact (continuous_const.sub (hA.comp hlog)).mul
    ((g1_continuous hR t).div hg (fun z ↦ (g0_pos hR t z.1 z.2).ne'))

theorem upperHessianScalar_continuous {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) :
    Continuous (fun z : ℝ×ℝ ↦ upperHessianScalar R t p z.1 z.2) := by
  have hg := g0_continuous hR t
  have hlog := hg.log (fun z ↦ (g0_pos hR t z.1 z.2).ne')
  have hA : Continuous (fun y ↦ GB2.obsDerivative y p) := by
    unfold GB2.obsDerivative
    fun_prop
  have hk : Continuous (fun y ↦ k y p) := by unfold k; fun_prop
  unfold upperHessianScalar
  have h1 := (g1_continuous hR t).div hg (fun z ↦ (g0_pos hR t z.1 z.2).ne')
  have h2 := (g2_continuous hR t).div hg (fun z ↦ (g0_pos hR t z.1 z.2).ne')
  exact (((continuous_const.sub (hA.comp hlog)).sub (hk.comp hlog)).mul (h1.pow 2)).add
    (((hA.comp hlog).sub continuous_const).mul h2)

theorem upperHessianScalar_bound {p : V} (hp : p∈GB2.domain)
    {R : ℝ} (hR : 0<R) (t y m : ℝ) :
    |upperHessianScalar R t p y m| ≤
      ((1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2))*88^2+
        (1+p 0*(p 1+p 2))*64)/(cutoff R y)^2 := by
  let h := cutoff R y
  let G := g0 R t y m
  let a := log G
  have hh := cutoff_pos hR y
  have hG := g0_pos hR t y m
  obtain ⟨h1,h2⟩ := LocalRootClip.smoothGap_relative_bounds hh (gap t y m)
  have hr1 : |g1 R t y m/G|≤88/h := by
    rw [abs_div,abs_of_pos hG,div_le_iff₀ hG]
    exact h1
  have hr2 : |g2 R t y m/G|≤64/h^2 := by
    rw [abs_div,abs_of_pos hG,div_le_iff₀ hG]
    exact h2
  have hcoef : |1-GB2.obsDerivative a p-k a p|≤1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2) := by
    calc
      _ ≤ |1-GB2.obsDerivative a p|+|k a p| := abs_sub _ _
      _ ≤ _ := by rw [abs_of_nonneg (k_bound hp a).1]; linarith only [coefficient_bound hp a,(k_bound hp a).2]
  have hcoef' : |GB2.obsDerivative a p-1|≤1+p 0*(p 1+p 2) := by
    rw [abs_sub_comm]
    exact coefficient_bound hp a
  have hR1 := pow_le_pow_left₀ (abs_nonneg _) hr1 2
  rw [sq_abs] at hR1
  have hcoefpos : 0≤1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2) :=
    (abs_nonneg _).trans hcoef
  have hcoefpos' : 0≤1+p 0*(p 1+p 2) := (abs_nonneg _).trans hcoef'
  unfold upperHessianScalar
  change |(1-GB2.obsDerivative a p-k a p)*(g1 R t y m/G)^2+
    (GB2.obsDerivative a p-1)*(g2 R t y m/G)|≤_
  calc
    _ ≤ |(1-GB2.obsDerivative a p-k a p)*(g1 R t y m/G)^2|+
      |(GB2.obsDerivative a p-1)*(g2 R t y m/G)| := abs_add_le _ _
    _ ≤ (1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2))*(88/h)^2+
        (1+p 0*(p 1+p 2))*(64/h^2) := by
      simp only [abs_mul,abs_pow,sq_abs]
      exact add_le_add (mul_le_mul hcoef hR1 (sq_nonneg _) hcoefpos)
        (mul_le_mul hcoef' hr2 (abs_nonneg _) hcoefpos')
    _ = _ := by
      change _ = ((1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2))*88^2+
        (1+p 0*(p 1+p 2))*64)/h^2
      field_simp [hh.ne']

noncomputable def boundConstant (p : V) : ℝ :=
  (1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2))*88^2+(1+p 0*(p 1+p 2))*64

noncomputable def envelope (R : ℝ) (p : V) (y : ℝ) : ℝ :=
  boundConstant p*(4*exp (-2*y)+R⁻¹^2)

theorem boundConstant_nonneg {p : V} (hp : p∈GB2.domain) : 0≤boundConstant p := by
  have h := mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le)
  have h' := mul_nonneg (sq_nonneg (p 0)) (add_nonneg hp.2.1.le hp.2.2.1.le)
  unfold boundConstant
  positivity

theorem envelope_integrable {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (R : ℝ) :
    Integrable (envelope R p) (GB2.law p) := by
  let := GB2.law_isProbabilityMeasure hp
  exact (((exp_integrable hp (t:= -2) (by linarith)
    (by have hh := mul_pos hp.1 hp.2.2.1; linarith)).const_mul 4).add
      (integrable_const (R⁻¹^2))).const_mul (boundConstant p)

theorem hessian_bound {p : V} (hp : p∈GB2.domain) {R : ℝ} (hR : 0<R)
    (t y : ℝ) (m : U) : ‖upperHessian R t p y m‖≤envelope R p y := by
  rw [upperHessian,norm_smul,Real.norm_eq_abs,ContinuousLinearMap.norm_id,mul_one]
  apply (upperHessianScalar_bound hp hR t y (m 0)).trans
  change boundConstant p/(cutoff R y)^2≤envelope R p y
  unfold envelope
  rw [div_eq_mul_inv,← inv_pow]
  apply mul_le_mul_of_nonneg_left _ (boundConstant_nonneg hp)
  unfold cutoff
  by_cases h : exp y/2≤R
  · rw [min_eq_left h,inv_div,div_eq_mul_inv,← exp_neg,mul_pow,← exp_nat_mul]
    norm_num
    positivity
  · rw [min_eq_right (le_of_not_ge h)]
    linarith [exp_pos (-2*y)]

noncomputable def truth (t : ℝ) : InteriorPoint U :=
  ⟨univ,isOpen_univ,WithLp.toLp 2 ![t],mem_univ _⟩

noncomputable def localLikelihood {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {R : ℝ} (hR : 0<R) (t : ℝ) :
    LocalLikelihood (ν:=GB2.law p) (truth t) (upper R t p)
      (upperScore R t p) (upperHessian R t p) where
  radius := 1
  radius_pos := one_pos
  ball_subset := subset_univ _
  deriv_log := fun y m _ ↦ upper_deriv hR t p y m
  deriv_gradient := fun y m _ ↦ upperScore_deriv hR t p y m
  continuous_hessian := fun y ↦ by
    have hmap : Continuous (fun m : U ↦ (y,m 0)) :=
      continuous_const.prodMk (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0)
    have hc := (upperHessianScalar_continuous hR t p).comp hmap
    exact (hc.smul (continuous_const : Continuous (fun _ : U ↦ ContinuousLinearMap.id ℝ U))).continuousOn
  measurable_hessian := fun m _ ↦ by
    have hmap : Continuous (fun y : ℝ ↦ (y,m 0)) := continuous_id.prodMk continuous_const
    have hc := (upperHessianScalar_continuous hR t p).comp hmap
    exact (hc.smul (continuous_const : Continuous (fun _ : ℝ ↦ ContinuousLinearMap.id ℝ U))).measurable
  envelope := envelope R p
  integrable_envelope := envelope_integrable hp hreg R
  bound := fun y m _ ↦ hessian_bound hp hR t y m

theorem upperScore_measurable {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (m : U) :
    Measurable (fun y ↦ upperScore R t p y m) := by
  apply (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i
  exact ((upperScoreScalar_continuous hR t p).comp
    (continuous_id.prodMk continuous_const)).measurable


theorem truth_coord (t : ℝ) : (truth t).truth 0=t := rfl

theorem gap_truth (t y : ℝ) : gap t y ((truth t).truth 0)=exp y := by
  rw [truth_coord,gap]
  ring

theorem cutoff_lt_exp {R : ℝ} (hR : 0<R) (y : ℝ) : cutoff R y<exp y :=
  (min_le_left _ _).trans_lt (half_lt_self (exp_pos y))

theorem g0_truth {R : ℝ} (hR : 0<R) (t y : ℝ) :
    g0 R t y ((truth t).truth 0)=exp y := by
  unfold g0
  rw [gap_truth,Frechet.smoothGap_eq (cutoff_pos hR y) (cutoff_lt_exp hR y).le]

theorem g1_truth {R : ℝ} (hR : 0<R) (t y : ℝ) :
    g1 R t y ((truth t).truth 0)=1 := by
  unfold g1
  rw [gap_truth,(Frechet.smoothGap_hasDerivAt (cutoff_pos hR y) _).deriv]
  have h : 1-exp y/cutoff R y<0 := by
    rw [sub_neg,lt_div_iff₀ (cutoff_pos hR y),one_mul]
    exact cutoff_lt_exp hR y
  rw [Frechet.threeHalf_neg h,mul_zero,sub_zero]

theorem g2_truth {R : ℝ} (hR : 0<R) (t y : ℝ) :
    g2 R t y ((truth t).truth 0)=0 := by
  unfold g2
  rw [gap_truth,(Frechet.smoothGap_deriv_hasDerivAt (cutoff_pos hR y) _).deriv]
  have h : 1-exp y/cutoff R y<0 := by
    rw [sub_neg,lt_div_iff₀ (cutoff_pos hR y),one_mul]
    exact cutoff_lt_exp hR y
  rw [Frechet.oneHalf_neg h,mul_zero]

theorem upperScore_truth {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y : ℝ) :
    upperScore R t p y (truth t).truth=vectorScore y p := by
  unfold upperScore vectorScore upperScoreScalar score
  rw [g0_truth hR,g1_truth hR,log_exp,one_div,← exp_neg]

theorem upperHessian_truth {R : ℝ} (hR : 0<R) (t : ℝ) (p : V) (y : ℝ) :
    upperHessian R t p y (truth t).truth=hessian y p • ContinuousLinearMap.id ℝ U := by
  unfold upperHessian upperHessianScalar hessian
  rw [g0_truth hR,g1_truth hR,g2_truth hR,log_exp,one_div,← exp_neg,
    ← exp_nat_mul]
  norm_num

theorem upperScoreMoments {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {R : ℝ} (hR : 0<R) (t : ℝ) :
    ScoreMoments (GB2.law p) (fun y ↦ upperScore R t p y (truth t).truth) (information p) := by
  simp_rw [upperScore_truth hR]
  exact scoreMoments hp hreg

theorem upperMeanHessian {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {R : ℝ} (hR : 0<R) (t : ℝ) :
    (∫ y,upperHessian R t p y (truth t).truth ∂GB2.law p) =
      -Matrix.toEuclideanCLM (𝕜:=ℝ) (information p) := by
  simp_rw [upperHessian_truth hR]
  rw [integral_smul_const,mean_hessian hp hreg]
  ext v i
  fin_cases i
  simp [information,informationScalar,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct]

end Asymptotics.ParetoClanThreshold
end
