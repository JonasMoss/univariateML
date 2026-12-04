module

public import Asymptotics.Families.StudentSmallDfConfine
public import UnivariateML.Family.Student2Slash
import all UnivariateML.Family.Student2Slash
import all UnivariateML.Family.StudentSlash
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.SlashRegular

abbrev V := EuclideanSpace ℝ (Fin 2)
noncomputable def c : ℝ := 1/sqrt (2*π)
theorem c_pos : 0 < c := by unfold c; positivity

noncomputable def base (x : ℝ) : ℝ := UnivariateML.SkewLSSlash.density x 1

noncomputable def shape : ℝ → ℝ := dslope (fun t : ℝ ↦ 1-exp (-t)) 0

theorem shape_zero : shape 0 = 1 := by
  have hD : HasDerivAt (fun t : ℝ ↦ 1-exp (-t)) 1 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).neg.exp).const_sub (1:ℝ))
  simp [shape,dslope_same,hD.deriv]

theorem shape_off {t : ℝ} (ht : t ≠ 0) : shape t = (1-exp (-t))/t := by
  simp [shape,dslope_of_ne _ ht,slope_def_field]

theorem base_eq (x : ℝ) : base x = c/2*shape (x^2/2) := by
  by_cases h : x = 0
  · simp [base,c,UnivariateML.SkewLSSlash.density,h,shape_zero]
  · rw [shape_off (by positivity)]
    simp [base,UnivariateML.SkewLSSlash.density,h,c]
    field_simp [h]

theorem base_pos (x : ℝ) : 0 < base x :=
  UnivariateML.StudentSlash.density_positive x one_pos

theorem base_analytic (x : ℝ) : AnalyticAt ℝ base x := by
  have h : AnalyticAt ℝ shape (x^2/2) :=
    (by fun_prop : AnalyticAt ℝ (fun t : ℝ ↦ 1-exp (-t)) (x^2/2)).dslope 0
  have harg : AnalyticAt ℝ (fun z : ℝ ↦ z^2/2) x := by fun_prop
  have hconst : AnalyticAt ℝ (fun _ : ℝ ↦ c/2) x := analyticAt_const
  have he := hconst.mul (h.comp (f := fun z : ℝ ↦ z^2/2) harg)
  have hEq : (fun z : ℝ ↦ c/2*shape (z^2/2)) = base := funext (fun z ↦ (base_eq z).symm)
  rw [← hEq]
  exact he

theorem base_even (x : ℝ) : base (-x) = base x := by rw [base_eq,base_eq,neg_sq]

/-- Slash is the Gaussian-uniform scale mixture. -/
theorem base_mixture (x : ℝ) :
    base x = ∫ u in Set.Ioc (0:ℝ) 1, c*u*exp (-(u*x)^2/2) := by
  rw [← intervalIntegral.integral_of_le zero_le_one]
  by_cases hx : x = 0
  · subst x
    have hd (u : ℝ) : HasDerivAt (fun u : ℝ ↦ c*u^2/2) (c*u) u := by
      convert (((hasDerivAt_id u).pow 2).const_mul c).div_const 2 using 1 <;> first | rfl | (simp [id_eq]; ring)
    have h := intervalIntegral.integral_eq_sub_of_hasDerivAt (a := 0) (b := 1) (fun u _ ↦ hd u)
      ((by fun_prop : Continuous (fun u : ℝ ↦ c*u)).intervalIntegrable _ _)
    simp [base,UnivariateML.SkewLSSlash.density,c] at h ⊢
    exact h.symm
  · have hd (u : ℝ) : HasDerivAt (fun u : ℝ ↦ -c/x^2*exp (-(u*x)^2/2))
        (c*u*exp (-(u*x)^2/2)) u := by
      have h := ((((hasDerivAt_id u).mul_const x).pow 2).neg.div_const 2).exp.const_mul (-c/x^2)
      convert h using 1
      · funext v
        simp only [Pi.neg_apply,Pi.pow_apply,id_eq] <;> ring
      · simp only [Pi.neg_apply,Pi.pow_apply,id_eq]
        field_simp [hx]
        ring
    rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun u _ ↦ hd u)
      ((by fun_prop : Continuous (fun u : ℝ ↦ c*u*exp (-(u*x)^2/2))).intervalIntegrable _ _)]
    simp [base,UnivariateML.SkewLSSlash.density,hx,c]
    ring

theorem mixture_integral {u : ℝ} (hu : 0 < u) :
    (∫ x : ℝ, c*u*exp (-(u*x)^2/2)) = 1 := by
  have hi : (∫ x : ℝ, exp (-(u*x)^2/2)) = sqrt (2*π)/u := by
    have h := Measure.integral_comp_mul_left (fun x : ℝ ↦ exp (-x^2/2)) u
    rw [show (fun x : ℝ ↦ exp (-x^2/2)) = fun x ↦ exp (-(1/2)*x^2) by funext x; ring_nf] at h
    rw [integral_gaussian] at h
    simpa [abs_of_pos hu,smul_eq_mul,div_eq_mul_inv,mul_comm,show π/(1/2)=2*π by ring] using h
  rw [integral_const_mul,hi]
  unfold c
  field_simp [hu.ne', (sqrt_pos.mpr (by positivity : 0 < 2*π)).ne']

/-- Normalization uses Tonelli/Fubini of the nonnegative Gaussian mixture;
no moment of the slash distribution is assumed. -/
theorem base_integral : (∫ x, base x) = 1 := by
  let S := Ioc (0:ℝ) 1
  let ν := volume.restrict S
  let f (z : ℝ×ℝ) := c*z.1*exp (-(z.1*z.2)^2/2)
  have hf : Continuous f := by unfold f; fun_prop
  have hs : ∀ᵐ u ∂ν, 0 < u := by
    exact (ae_restrict_iff' measurableSet_Ioc).mpr (ae_of_all _ fun u hu ↦ hu.1)
  have hslice : ∀ᵐ u ∂ν, Integrable (fun x ↦ f (u,x)) := by
    filter_upwards [hs] with u hu
    exact Integrable.of_integral_ne_zero ((mixture_integral hu).trans_ne one_ne_zero)
  have hmean : ∀ᵐ u ∂ν, (∫ x, ‖f (u,x)‖) = 1 := by
    filter_upwards [hs] with u hu
    have he (x : ℝ) : ‖f (u,x)‖ = f (u,x) := Real.norm_of_nonneg (by unfold f; positivity [c_pos])
    simp_rw [he]
    exact mixture_integral hu
  have hAE : (fun u ↦ ∫ x, ‖f (u,x)‖) =ᵐ[ν] fun _ ↦ (1:ℝ) := hmean
  have hfi : Integrable f (ν.prod volume) := (integrable_prod_iff hf.aestronglyMeasurable).mpr
    ⟨hslice,(integrable_const (1:ℝ)).congr hAE.symm⟩
  have h₁ := integral_prod f hfi
  have h₂ := integral_prod_symm f hfi
  rw [h₁] at h₂
  have hleft : (∫ u, ∫ x, f (u,x) ∂volume ∂ν) = 1 := by
    rw [integral_congr_ae (hs.mono fun u hu ↦ mixture_integral hu),integral_const]
    simp [ν,S,Measure.real]
  rw [hleft] at h₂
  have hright (x : ℝ) : (∫ u, f (u,x) ∂ν) = base x := (base_mixture x).symm
  simp_rw [hright] at h₂
  exact h₂.symm


noncomputable def g (z : ℝ) := log (base z)

theorem g_analytic (z : ℝ) : AnalyticAt ℝ g z := (base_analytic z).log (base_pos z)
theorem g_even (z : ℝ) : g (-z) = g z := by unfold g; rw [base_even]
theorem g_deriv_continuous : Continuous (deriv g) :=
  continuous_iff_continuousAt.mpr fun x ↦ (g_analytic x).deriv.continuousAt
theorem g_second_continuous : Continuous (deriv (deriv g)) :=
  continuous_iff_continuousAt.mpr fun x ↦ (g_analytic x).deriv.deriv.continuousAt

noncomputable def tailExp (z : ℝ) := exp (-(z^2/2))
theorem tailExp_pos (z : ℝ) : 0 < tailExp z := exp_pos _
theorem tailExp_lt_one {z : ℝ} (hz : z ≠ 0) : tailExp z < 1 :=
  exp_lt_one_iff.mpr (by nlinarith [sq_pos_of_ne_zero hz])

theorem g_formula {z : ℝ} (hz : z ≠ 0) :
    g z = log c - log (z^2)+log (1-tailExp z) := by
  unfold g base
  rw [UnivariateML.SkewLSSlash.density,ite_eq_right hz]
  norm_num only [one_pow, mul_one]
  change log (c/z^2*(1-tailExp z)) = _
  rw [log_mul (div_ne_zero c_pos.ne' (pow_ne_zero _ hz)) (sub_pos.mpr (tailExp_lt_one hz)).ne',
    log_div c_pos.ne' (pow_ne_zero _ hz)]

theorem tailExp_deriv (z : ℝ) : HasDerivAt tailExp (-z*tailExp z) z := by
  convert (((hasDerivAt_id z).pow 2).div_const 2).neg.exp using 1
  · funext x; rfl
  · simp [tailExp]; ring

theorem g_deriv_off {z : ℝ} (hz : z ≠ 0) :
    deriv g z = z*tailExp z/(1-tailExp z)-2/z := by
  have h := (((hasDerivAt_id z).pow 2).log (pow_ne_zero _ hz)).const_sub (log c)
  have h2 := ((tailExp_deriv z).const_sub 1).log (sub_pos.mpr (tailExp_lt_one hz)).ne'
  have hh := h.add h2
  have he : g =ᶠ[𝓝 z] fun x ↦ log c-log (x^2)+log (1-tailExp x) := by
    filter_upwards [isOpen_compl_singleton.mem_nhds (show z ∈ ({0}:Set ℝ)ᶜ from hz)] with x hx
    exact g_formula hx
  rw [(hh.congr_of_eventuallyEq he).deriv]
  simp only [Pi.pow_apply,id_eq]
  field_simp [hz,(sub_pos.mpr (tailExp_lt_one hz)).ne'] <;> ring

theorem g_second_off {z : ℝ} (hz : z ≠ 0) :
    deriv (deriv g) z = tailExp z/(1-tailExp z) -
      z^2*tailExp z/(1-tailExp z)^2 + 2/z^2 := by
  have h := (((hasDerivAt_id z).mul (tailExp_deriv z)).div
    ((tailExp_deriv z).const_sub 1) (sub_pos.mpr (tailExp_lt_one hz)).ne').sub
    (((hasDerivAt_inv hz).const_mul 2))
  have he : deriv g =ᶠ[𝓝 z] fun x ↦ x*tailExp x/(1-tailExp x)-2/x := by
    filter_upwards [isOpen_compl_singleton.mem_nhds (show z ∈ ({0}:Set ℝ)ᶜ from hz)] with x hx
    exact g_deriv_off hx
  have he' : (fun x : ℝ ↦ x*tailExp x/(1-tailExp x)-2/x) =
      ((id * tailExp / fun x ↦ 1-tailExp x)-fun y ↦ 2*y⁻¹) := by
    funext x
    simp [div_eq_mul_inv]
  rw [he'] at he
  rw [(h.congr_of_eventuallyEq he).deriv]
  simp only [Pi.mul_apply,id_eq]
  field_simp [hz,(sub_pos.mpr (tailExp_lt_one hz)).ne'] <;> ring

noncomputable def tailScore (t : ℝ) := 2*t*exp (-t)/(1-exp (-t))-2
noncomputable def tailCurvature (t : ℝ) :=
  2*t*exp (-t)/(1-exp (-t))-4*t^2*exp (-t)/(1-exp (-t))^2+2

theorem tailScore_limit : Tendsto tailScore atTop (𝓝 (-2)) := by
  have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).const_mul 2
  have hd := tendsto_exp_neg_atTop_nhds_zero.const_sub 1
  have hh := (h.div hd (by norm_num)).sub_const 2
  change Tendsto (fun t : ℝ ↦ 2*t*exp (-t)/(1-exp (-t))-2) atTop (𝓝 (-2))
  simpa [Function.comp_def,← mul_assoc] using hh

theorem tailCurvature_limit : Tendsto tailCurvature atTop (𝓝 2) := by
  have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).const_mul 2
  have h2 := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 2).const_mul 4
  have hd := tendsto_exp_neg_atTop_nhds_zero.const_sub 1
  have hh := ((h.div hd (by norm_num)).sub (h2.div (hd.pow 2) (by norm_num))).const_add 2
  change Tendsto (fun t : ℝ ↦ 2*t*exp (-t)/(1-exp (-t))-4*t^2*exp (-t)/(1-exp (-t))^2+2) atTop (𝓝 2)
  simpa [Function.comp_def,← mul_assoc,add_comm] using hh

theorem weighted_score_eq {z : ℝ} (hz : z ≠ 0) :
    z*deriv g z = tailScore (z^2/2) := by
  rw [g_deriv_off hz]
  unfold tailScore tailExp
  field_simp [hz,(sub_pos.mpr (tailExp_lt_one hz)).ne'] <;> ring

theorem weighted_curvature_eq {z : ℝ} (hz : z ≠ 0) :
    z^2*deriv (deriv g) z = tailCurvature (z^2/2) := by
  rw [g_second_off hz]
  unfold tailCurvature tailExp
  field_simp [hz,(sub_pos.mpr (tailExp_lt_one hz)).ne'] <;> ring

theorem derivative_bounds : ∃ C ≥ (1:ℝ), ∀ z : ℝ,
    |deriv g z| ≤ C ∧ |z*deriv g z| ≤ C ∧
    |deriv (deriv g) z| ≤ C ∧ |z*deriv (deriv g) z| ≤ C ∧
    |z^2*deriv (deriv g) z| ≤ C := by
  obtain ⟨T,hT⟩ := eventually_atTop.mp (tailScore_limit.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1)))
  obtain ⟨U,hU⟩ := eventually_atTop.mp (tailCurvature_limit.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1)))
  let R := 1+sqrt (2*max 0 (max T U))
  have hR : 1 ≤ R := by dsimp [R]; linarith [sqrt_nonneg (2*max 0 (max T U))]
  have hR2 : 2*max T U ≤ R^2 := by
    have hh := sq_sqrt (show 0 ≤ 2*max 0 (max T U) by positivity)
    dsimp [R]
    nlinarith only [hh,sqrt_nonneg (2*max 0 (max T U)),le_max_right 0 (max T U)]
  let f (z : ℝ) := |deriv g z|+|z*deriv g z|+|deriv (deriv g) z|+
    |z*deriv (deriv g) z|+|z^2*deriv (deriv g) z|
  have hf : Continuous f := by
    unfold f
    exact ((((g_deriv_continuous.abs.add (continuous_id.mul g_deriv_continuous).abs).add
      g_second_continuous.abs).add (continuous_id.mul g_second_continuous).abs).add
      ((continuous_id.pow 2).mul g_second_continuous).abs)
  obtain ⟨C,hC⟩ := (isCompact_Icc.image_of_continuousOn (s := Icc (-R) R) hf.continuousOn).isBounded.exists_norm_le
  let A := |C|+3
  refine ⟨A,by dsimp [A]; linarith [abs_nonneg C],?_⟩
  intro z
  by_cases hz : |z| ≤ R
  · have h := hC (f z) ⟨z,abs_le.mp hz,rfl⟩
    rw [Real.norm_eq_abs,abs_of_nonneg (by unfold f; positivity)] at h
    dsimp [f] at h
    dsimp [A]
    refine ⟨?_,?_,?_,?_,?_⟩ <;> linarith [le_abs_self C,abs_nonneg (deriv g z),
      abs_nonneg (z*deriv g z),abs_nonneg (deriv (deriv g) z),abs_nonneg (z*deriv (deriv g) z),
      abs_nonneg (z^2*deriv (deriv g) z)]
  · have hz1 : 1 ≤ |z| := hR.trans (le_of_not_ge hz)
    have hzne : z ≠ 0 := by intro h; norm_num [h] at hz1
    have hzs : R^2 ≤ z^2 := by
      simpa [sq_abs] using pow_le_pow_left₀ (by linarith : 0≤R) (le_of_not_ge hz) 2
    have hT' : T ≤ z^2/2 := by linarith [le_max_left T U]
    have hU' : U ≤ z^2/2 := by linarith [le_max_right T U]
    have h1 := hT _ hT'
    have h2 := hU _ hU'
    rw [Real.dist_eq] at h1 h2
    have hscore : |z*deriv g z| ≤ 3 := by
      rw [weighted_score_eq hzne]
      apply abs_le.mpr
      constructor <;> linarith [(abs_le.mp (le_of_lt h1)).1,(abs_le.mp (le_of_lt h1)).2]
    have hcurv : |z^2*deriv (deriv g) z| ≤ 3 := by
      rw [weighted_curvature_eq hzne]
      apply abs_le.mpr
      constructor <;> linarith [(abs_le.mp (le_of_lt h2)).1,(abs_le.mp (le_of_lt h2)).2]
    have hz2 : 1 ≤ z^2 := by simpa [sq_abs] using pow_le_pow_left₀ zero_le_one hz1 2
    have hsc : |deriv g z| ≤ 3 := by
      rw [abs_mul] at hscore
      exact (le_mul_of_one_le_left (abs_nonneg _) hz1).trans hscore
    have hc : |deriv (deriv g) z| ≤ 3 := by
      rw [abs_mul,abs_pow,sq_abs] at hcurv
      exact (le_mul_of_one_le_left (abs_nonneg _) hz2).trans hcurv
    have hc1 : |z*deriv (deriv g) z| ≤ 3 := by
      rw [abs_mul,abs_pow] at hcurv
      rw [abs_mul]
      have hh : |z| ≤ |z|^2 := by nlinarith
      exact (mul_le_mul_of_nonneg_right hh (abs_nonneg _)).trans hcurv
    have hA : 3 ≤ A := by dsimp [A]; linarith [abs_nonneg C]
    exact ⟨hsc.trans hA,hscore.trans hA,hc.trans hA,hc1.trans hA,hcurv.trans hA⟩

theorem base_peak (x : ℝ) : base x ≤ c/2 := by
  simpa [base,c,UnivariateML.StudentSlash.c] using
    UnivariateML.StudentSlash.density_peak x one_pos

theorem base_strict_peak {x : ℝ} (hx : x ≠ 0) : base x < base 0 := by
  rw [base_eq,base_eq]
  apply mul_lt_mul_of_pos_left _ (by positivity [c_pos])
  norm_num only [zero_pow (by decide : (2:ℕ) ≠ 0),zero_div]
  change UnivariateML.Student2Slash.slashShape (x^2/2) < UnivariateML.Student2Slash.slashShape 0
  exact UnivariateML.Student2Slash.slashShape_strictAnti (by simp : 0 ∈ Ici (0:ℝ))
    (show x^2/2 ∈ Ici (0:ℝ) from by change 0 ≤ x^2/2; positivity) (by positivity)

theorem base_upper (x : ℝ) : base x ≤ 2*c/(1+x^2) := by
  have hd : 0 < 1+x^2 := by positivity
  by_cases hx : x^2 ≤ 1
  · apply (le_div_iff₀ hd).mpr
    calc
      base x*(1+x^2) ≤ (c/2)*(1+x^2) :=
        mul_le_mul_of_nonneg_right (base_peak x) hd.le
      _ ≤ 2*c := by nlinarith [c_pos,mul_nonneg c_pos.le (sub_nonneg.mpr hx)]
  · have hx' : x ≠ 0 := by intro h; simp [h] at hx
    have ho : base x ≤ c/x^2 := by
      simpa [base,c,UnivariateML.StudentSlash.c] using
        UnivariateML.StudentSlash.off_bound hx' one_pos
    apply (le_div_iff₀ hd).mpr
    calc
      base x*(1+x^2) ≤ (c/x^2)*(1+x^2) := mul_le_mul_of_nonneg_right ho hd.le
      _ ≤ 2*c := by
        have h : c/x^2*(1+x^2) = c+c/x^2 := by field_simp; ring
        rw [h]
        have h' : c/x^2 ≤ c := (div_le_iff₀ (sq_pos_of_ne_zero hx')).mpr
          (le_mul_of_one_le_right c_pos.le (le_of_not_ge hx))
        linarith

theorem base_lower : ∃ A > (0:ℝ), ∀ x, A/(1+x^2) ≤ base x := by
  have hc : Continuous base := continuous_iff_continuousAt.mpr fun x ↦ (base_analytic x).continuousAt
  obtain ⟨y,hy,hmin⟩ := isCompact_Icc.exists_isMinOn
    (show (Icc (-1:ℝ) 1).Nonempty from ⟨0,by norm_num⟩) hc.continuousOn
  let A := min (base y) (c*(1-exp (-1/2)))
  have hA : 0 < A := lt_min (base_pos y) (mul_pos c_pos (sub_pos.mpr (exp_lt_one_iff.mpr (by norm_num))))
  refine ⟨A,hA,fun x ↦ ?_⟩
  by_cases hx : x ∈ Icc (-1:ℝ) 1
  · exact ((div_le_self hA.le (by linarith [sq_nonneg x])).trans (min_le_left _ _)).trans (hmin hx)
  · have hxs : 1 ≤ x^2 := by
      by_contra! h
      apply hx
      exact ⟨by nlinarith,by nlinarith⟩
    have hxx : x ≠ 0 := by intro h; norm_num [h] at hxs
    have he : exp (-(x^2/2)) ≤ exp (-1/2) := exp_le_exp.mpr (by linarith)
    have hB : c*(1-exp (-1/2))/x^2 ≤ base x := by
      unfold base
      rw [UnivariateML.SkewLSSlash.density,ite_eq_right hxx]
      norm_num only [one_pow,mul_one]
      rw [show -(1/2:ℝ)=(-1)/2 by ring, ← show c=1/sqrt (2*π) from rfl]
      change c*(1-exp (-1/2))/x^2 ≤ c/x^2*(1-exp (-(x^2/2)))
      rw [show c*(1-exp (-1/2))/x^2 = c/x^2*(1-exp (-1/2)) by ring]
      exact mul_le_mul_of_nonneg_left (sub_le_sub_left he _) (by positivity [c_pos])
    exact ((div_le_div_of_nonneg_left hA.le (sq_pos_of_ne_zero hxx) (by linarith)).trans
      (div_le_div_of_nonneg_right (min_le_right _ _) (sq_nonneg _))).trans hB

def domain : Set V := {p | 0 < p 1}
theorem domain_open : IsOpen domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)

noncomputable def z (x : ℝ) (p : V) : ℝ := (x-p 0)/p 1
noncomputable def density (x : ℝ) (p : V) : ℝ := (p 1)⁻¹*base (z x p)
noncomputable def logDensity (x : ℝ) (p : V) : ℝ := -log (p 1)+g (z x p)

theorem density_pos (x : ℝ) {p : V} (hp : p ∈ domain) : 0 < density x p :=
  mul_pos (inv_pos.mpr hp) (base_pos _)

theorem density_eq (x : ℝ) {p : V} (hp : p ∈ domain) :
    density x p = UnivariateML.SkewLSSlash.density (x-p 0) (p 1) := by
  rw [UnivariateML.Student2Slash.density_shape _ hp]
  unfold density
  rw [base_eq]
  change (p 1)⁻¹*(c/2*shape (z x p^2/2)) = c/(2*p 1)*shape ((x-p 0)^2/(2*p 1^2))
  rw [show z x p^2/2=(x-p 0)^2/(2*p 1^2) by unfold z; ring]
  ring

theorem logDensity_eq (x : ℝ) {p : V} (hp : p ∈ domain) :
    logDensity x p = log (density x p) := by
  unfold logDensity density g
  rw [log_mul (inv_ne_zero (show 0 < p 1 from hp).ne') (base_pos _).ne',log_inv]

theorem density_integral {p : V} (hp : p ∈ domain) : (∫ x, density x p)=1 := by
  unfold density z
  rw [integral_const_mul,integral_sub_right_eq_self (fun x ↦ base (x/p 1)),
    Measure.integral_comp_div,abs_of_pos (show 0 < p 1 from hp),smul_eq_mul,base_integral]
  field_simp [(show 0 < p 1 from hp).ne']

theorem density_continuous (p : V) : Continuous (fun x ↦ density x p) :=
  continuous_const.mul ((continuous_iff_continuousAt.mpr fun x ↦ (base_analytic x).continuousAt).comp
    ((continuous_id.sub continuous_const).div_const _))

theorem density_measurable (p : V) : Measurable (fun x ↦ density x p) := (density_continuous p).measurable

theorem logDensity_continuous (p : V) : Continuous (fun x ↦ logDensity x p) :=
  continuous_const.add ((continuous_iff_continuousAt.mpr fun x ↦ (g_analytic x).continuousAt).comp
    ((continuous_id.sub continuous_const).div_const _))

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain := by
  have hc (i : Fin 2) := PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i
  exact ((hc 1).continuousOn.log (fun p hp ↦ (show 0 < p 1 from hp).ne')).neg.add
    ((continuous_iff_continuousAt.mpr fun x ↦ (g_analytic x).continuousAt).comp_continuousOn
      ((continuous_const.sub (hc 0)).continuousOn.div (hc 1).continuousOn
        (fun p hp ↦ (show 0 < p 1 from hp).ne')))

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p ∈ domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x hp).le),density_integral hp,ENNReal.ofReal_one]

theorem identifiable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain)
    (he : ∀ x, density x p = density x q) : p=q := by
  have hpeak (r : V) (hr : r ∈ domain) {x : ℝ} (hx : x ≠ r 0) :
      density x r < density (r 0) r := by
    unfold density z
    rw [sub_self,zero_div]
    exact mul_lt_mul_of_pos_left (base_strict_peak (div_ne_zero (sub_ne_zero.mpr hx)
      (show 0 < r 1 from hr).ne')) (inv_pos.mpr hr)
  have hm : p 0=q 0 := by
    by_contra h
    have h1 := hpeak p hp (Ne.symm h)
    have h2 := hpeak q hq h
    rw [he (q 0),he (p 0)] at h1
    exact (not_lt_of_ge h2.le) h1
  have hs : p 1=q 1 := by
    have h := he (p 0)
    unfold density z at h
    rw [sub_self,zero_div,hm,sub_self,zero_div] at h
    have hh := mul_right_cancel₀ (base_pos 0).ne' h
    exact inv_injective hh
  ext i
  fin_cases i
  · exact hm
  · exact hs

end Asymptotics.SlashRegular
