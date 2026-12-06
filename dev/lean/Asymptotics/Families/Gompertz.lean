module

public import Asymptotics.Convex.Likelihood
public import Asymptotics.Convex.Gaussian
public import Asymptotics.Confine.Basic
public import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.MeasureTheory.Measure.OpenPos
public import UnivariateML.Family.Misc
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Gompertz joint concavity in log-initial-hazard coordinates -/

public section

open Set MeasureTheory intervalIntegral Filter Topology
open scoped ENNReal

namespace Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- (log initial hazard, growth coefficient). -/
@[expose] def domain : Set V := {q | 0 < q 1}

@[expose] noncomputable def logDensity (x : ℝ) (q : V) : ℝ :=
  q 0 + q 1*x - ∫ t in (0:ℝ)..x, Real.exp (q 0+q 1*t)

theorem domain_convex : Convex ℝ domain := by
  intro q hq r hr a b ha hb hab
  change 0 < a*q 1+b*r 1
  have hq' : 0 < q 1 := hq
  have hr' : 0 < r 1 := hr
  rcases ha.eq_or_lt with h|h
  · have hb' : b=1 := by linarith
    simp [← h,hb',hr']
  · exact add_pos_of_pos_of_nonneg (mul_pos h hq') (mul_nonneg hb hr'.le)

/-- This is stronger than separate concavity in the reported parameters.
It works on the full fit domain, including arbitrarily small positive
growth coefficients. -/
theorem logDensity_concave {x : ℝ} (hx : 0 ≤ x) :
    ConcaveOn ℝ domain (logDensity x) := by
  refine ⟨domain_convex,?_⟩
  intro q hq r hr a b ha hb hab
  let F (t : ℝ) := Real.exp (q 0+q 1*t)
  let G (t : ℝ) := Real.exp (r 0+r 1*t)
  let H (t : ℝ) := Real.exp ((a • q+b • r) 0+(a • q+b • r) 1*t)
  have hF : IntervalIntegrable F volume 0 x := (by unfold F; fun_prop : Continuous F).intervalIntegrable _ _
  have hG : IntervalIntegrable G volume 0 x := (by unfold G; fun_prop : Continuous G).intervalIntegrable _ _
  have hH : IntervalIntegrable H volume 0 x := (by unfold H; fun_prop : Continuous H).intervalIntegrable _ _
  have hpt (t : ℝ) : H t ≤ a*F t+b*G t := by
    have hh := convexOn_exp.2 (mem_univ (q 0+q 1*t)) (mem_univ (r 0+r 1*t)) ha hb hab
    simp only [smul_eq_mul] at hh
    change Real.exp (a*q 0+b*r 0+(a*q 1+b*r 1)*t) ≤ _
    convert hh using 1 <;> ring
  have hint := intervalIntegral.integral_mono_on hx hH ((hF.const_mul a).add (hG.const_mul b))
    (fun t _ ↦ hpt t)
  rw [intervalIntegral.integral_add (hF.const_mul a) (hG.const_mul b),
    intervalIntegral.integral_const_mul,intervalIntegral.integral_const_mul] at hint
  change a*(q 0+q 1*x-∫ t in (0:ℝ)..x,F t)+b*(r 0+r 1*x-∫ t in (0:ℝ)..x,G t) ≤
    (a*q 0+b*r 0)+(a*q 1+b*r 1)*x-∫ t in (0:ℝ)..x,H t
  linarith

/-- The transformed log density sums to exactly the existing finite-data
likelihood. -/
theorem fin_logLikelihood_eq {n : ℕ} (x : Fin n → ℝ) (q : V) :
    finLogLikelihood logDensity x q =
      UnivariateML.Gompertz.logLik x (Real.exp (q 0)) (q 1) := by
  unfold finLogLikelihood logDensity UnivariateML.Gompertz.logLik
    UnivariateML.Gompertz.sampleSum UnivariateML.Gompertz.integrated UnivariateML.Gompertz.moment
  simp_rw [Real.exp_add,intervalIntegral.integral_const_mul,pow_zero,one_mul]
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,← Finset.sum_mul,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Real.log_exp]

/-- The exposure-integral chart is the conventional Gompertz density. -/
theorem logDensity_eq {p : V} (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = p 0+p 1*x-Real.exp (p 0)*(Real.exp (p 1*x)-1)/p 1 := by
  have h := UnivariateML.Gompertz.integrated_eq (fun _ : Fin 1 ↦ x)
    (b:=p 1) (show p 1 ≠ 0 from (show 0 < p 1 from hp).ne')
  simp [UnivariateML.Gompertz.integrated,UnivariateML.Gompertz.moment] at h
  unfold logDensity
  simp_rw [Real.exp_add,intervalIntegral.integral_const_mul]
  rw [h]
  ring

theorem logDensity_contDiffAt {p : V} (hp : p ∈ domain) (x : ℝ) :
    ContDiffAt ℝ 2 (logDensity x) p := by
  let F : V → ℝ := fun q ↦ q 0+q 1*x-Real.exp (q 0)*(Real.exp (q 1*x)-1)/q 1
  have h : ContDiffAt ℝ 2 F p := by
    have hp' : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
    let pr (i : Fin 2) : V →L[ℝ] ℝ := PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i
    have h0 : ContDiffAt ℝ 2 (fun q : V ↦ q 0) p := (pr 0).contDiff.contDiffAt
    have h1 : ContDiffAt ℝ 2 (fun q : V ↦ q 1) p := (pr 1).contDiff.contDiffAt
    unfold F
    fun_prop (disch := assumption)
  apply h.congr_of_eventuallyEq
  have ho : IsOpen domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)
  filter_upwards [ho.mem_nhds hp] with q hq
  exact logDensity_eq hq x

@[expose] noncomputable def survival (p : V) (x : ℝ) : ℝ :=
  Real.exp (- (Real.exp (p 0)*(Real.exp (p 1*x)-1)/p 1))

theorem survival_derivative {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasDerivAt (survival p) (-Real.exp (logDensity x p)) x := by
  have hb : 0 < p 1 := hp
  have h := (((((hasDerivAt_id x).const_mul (p 1)).exp.sub_const 1).const_mul
    (Real.exp (p 0))).div_const (p 1)).neg.exp
  convert h using 1
  · rfl
  · rw [logDensity_eq hp,Real.exp_sub,Real.exp_add]
    simp only [id_eq,mul_one,Pi.neg_apply]
    rw [div_eq_mul_inv,← Real.exp_neg]
    field_simp [hb.ne']

theorem density_integral {p : V} (hp : p ∈ domain) :
    (∫ x in Ioi (0:ℝ), Real.exp (logDensity x p)) = 1 := by
  have hb : 0 < p 1 := hp
  have ht : Tendsto (fun x : ℝ ↦ Real.exp (p 1*x)) atTop atTop :=
    Real.tendsto_exp_atTop.comp (tendsto_id.const_mul_atTop hb)
  have hh : Tendsto (fun x : ℝ ↦ Real.exp (p 0)*(Real.exp (p 1*x)-1)/p 1) atTop atTop :=
    ((tendsto_atTop_add_const_right _ (-1:ℝ) ht).const_mul_atTop (Real.exp_pos _)).atTop_div_const hb
  have hlim : Tendsto (fun x ↦ 1-survival p x) atTop (𝓝 1) := by
    have he := Real.tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hh)
    simpa [survival,Function.comp_def] using (tendsto_const_nhds (x:=(1:ℝ))).sub he
  have h := integral_Ioi_of_hasDerivAt_of_nonneg'
    (a:=0) (fun x _ ↦ ((survival_derivative hp x).const_sub 1).congr_deriv (neg_neg _))
    (fun x _ ↦ (Real.exp_pos _).le) hlim
  simpa [survival] using h

/-- Probability law on the fixed nonnegative support. -/
@[expose] noncomputable def law (p : V) : Measure ℝ :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p)))

theorem measurable_logDensity {p : V} (hp : p ∈ domain) :
    Measurable (fun x ↦ logDensity x p) := by
  simp_rw [logDensity_eq hp]
  fun_prop

theorem law_probability {p : V} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  have hi : IntegrableOn (fun x ↦ Real.exp (logDensity x p)) (Ioi (0:ℝ)) :=
    Integrable.of_integral_ne_zero (show (∫ x in Ioi (0:ℝ),Real.exp (logDensity x p)) ≠ 0 by
      rw [density_integral hp]; norm_num)
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    density_integral hp,ENNReal.ofReal_one]

theorem law_ae_pos (p : V) : ∀ᵐ x ∂law p, 0 < x :=
  (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)

/-- A global tail bound, obtained by the second exponential-series term.
Every finite exponential tilt and every polynomial moment is integrable. -/
theorem weighted_bound {p : V} (hp : p ∈ domain) (R x : ℝ) (hx : 0 ≤ x) :
    Real.exp (logDensity x p + R*x) ≤
      Real.exp (p 0+Real.exp (p 0)/p 1+(p 1+R+1)^2/(2*Real.exp (p 0)*p 1))*Real.exp (-x) := by
  have hb : 0 < p 1 := hp
  have ha := Real.exp_pos (p 0)
  have hex := Real.pow_div_factorial_le_exp ((p 1)*x) (mul_nonneg hb.le hx) 2
  norm_num at hex
  rw [← Real.exp_add,Real.exp_le_exp,logDensity_eq hp]
  have h1 : Real.exp (p 0)*p 1*x^2/2 ≤ Real.exp (p 0)/p 1*Real.exp (p 1*x) := by
    calc
      _ = (Real.exp (p 0)/p 1)*((p 1*x)^2/2) := by field_simp [hb.ne']
      _ ≤ _ := mul_le_mul_of_nonneg_left hex (div_nonneg ha.le hb.le)
  have h2 : (p 1+R+1)*x - Real.exp (p 0)*p 1*x^2/2 ≤
      (p 1+R+1)^2/(2*Real.exp (p 0)*p 1) := by
    apply (le_div_iff₀ (show 0 < 2*Real.exp (p 0)*p 1 by positivity)).mpr
    nlinarith [sq_nonneg (Real.exp (p 0)*p 1*x-(p 1+R+1))]
  have he : Real.exp (p 0)*(Real.exp (p 1*x)-1)/p 1 =
      Real.exp (p 0)/p 1 * Real.exp (p 1*x)-Real.exp (p 0)/p 1 := by ring
  rw [he]
  linarith

theorem exp_tilt_integrable {p : V} (hp : p ∈ domain) (R : ℝ) :
    Integrable (fun x ↦ Real.exp (R*x)) (law p) := by
  let C := Real.exp (p 0+Real.exp (p 0)/p 1+(p 1+R+1)^2/(2*Real.exp (p 0)*p 1))
  have hi := (integrableOn_exp_neg_Ioi (0:ℝ)).const_mul C
  rw [law,integrable_withDensity_iff_integrable_smul'
    ((measurable_logDensity hp).exp.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine hi.mono' (by
    exact ((measurable_logDensity hp).exp.ennreal_ofReal.ennreal_toReal.smul
      (by fun_prop : Measurable (fun x : ℝ ↦ Real.exp (R*x)))).aestronglyMeasurable) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  change 0 < x at hx
  simp only [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul,
    Real.norm_of_nonneg (mul_nonneg (Real.exp_pos _).le (Real.exp_pos _).le)]
  rw [← Real.exp_add]
  exact weighted_bound hp R x hx.le

theorem logDensity_integrable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  have hb : 0 < q 1 := hq
  have ha := Real.exp_pos (q 0)
  let C := |q 0|+q 1+Real.exp (q 0)/q 1
  have hC : 0 ≤ C := by dsimp [C]; positivity
  let R := max 1 (q 1)
  refine ((exp_tilt_integrable hp R).const_mul C).mono' (measurable_logDensity hq).aestronglyMeasurable ?_
  filter_upwards [law_ae_pos p] with x hx
  rw [Real.norm_eq_abs,logDensity_eq hq]
  have he : 1 ≤ Real.exp (R*x) := Real.one_le_exp (by
    exact mul_nonneg ((zero_le_one : (0:ℝ) ≤ 1).trans (le_max_left _ _)) hx.le)
  have hxE : x ≤ Real.exp (R*x) := by
    have hx' := Real.add_one_le_exp x
    have hle : Real.exp x ≤ Real.exp (R*x) := Real.exp_le_exp.mpr (by
      have h := mul_le_mul_of_nonneg_right (le_max_left (1:ℝ) (q 1)) hx.le
      linarith)
    linarith
  have hE : Real.exp (q 1*x) ≤ Real.exp (R*x) :=
    Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_right (le_max_right _ _) hx.le)
  have hzero : 0 ≤ Real.exp (q 1*x)-1 := sub_nonneg.mpr (Real.one_le_exp (mul_nonneg hb.le hx.le))
  have hsplit : |q 0+q 1*x-Real.exp (q 0)*(Real.exp (q 1*x)-1)/q 1| ≤
      |q 0|+q 1*x+Real.exp (q 0)/q 1*(Real.exp (q 1*x)-1) := by
    refine (abs_sub _ _).trans ?_
    rw [abs_of_nonneg (div_nonneg (mul_nonneg ha.le hzero) hb.le)]
    have ht := abs_add_le (q 0) (q 1*x)
    rw [abs_of_nonneg (mul_nonneg hb.le hx.le)] at ht
    rw [show Real.exp (q 0)*(Real.exp (q 1*x)-1)/q 1 =
      Real.exp (q 0)/q 1*(Real.exp (q 1*x)-1) by ring]
    linarith only [ht]
  apply hsplit.trans
  dsimp [C]
  have h1 := mul_le_mul_of_nonneg_left he (abs_nonneg (q 0))
  have h2 := mul_le_mul_of_nonneg_left hxE hb.le
  have h3 := mul_le_mul_of_nonneg_left hE (div_nonneg ha.le hb.le)
  nlinarith only [h1,h2,h3,div_nonneg ha.le hb.le]

theorem logDensity_x_derivative {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasDerivAt (fun y ↦ logDensity y p) (p 1-Real.exp (p 0+p 1*x)) x := by
  have hb : 0 < p 1 := hp
  have h := (((hasDerivAt_id x).const_mul (p 1)).const_add (p 0)).sub
    (((((hasDerivAt_id x).const_mul (p 1)).exp.sub_const 1).const_mul
      (Real.exp (p 0))).div_const (p 1))
  convert h using 1
  · funext y
    rw [logDensity_eq hp]
    rfl
  · simp only [id_eq,mul_one,Real.exp_add]
    field_simp [hb.ne']

theorem logDensity_x_continuous {p : V} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) :=
  continuous_iff_continuousAt.mpr fun x ↦ (logDensity_x_derivative hp x).continuousAt

theorem logDensity_identifiable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain)
    (h : EqOn (fun x ↦ logDensity x p) (fun x ↦ logDensity x q) (Ioi (0:ℝ))) : p=q := by
  have h0 := h.closure (logDensity_x_continuous hp) (logDensity_x_continuous hq)
  rw [closure_Ioi] at h0
  have he := h0 (show (0:ℝ) ∈ Ici 0 from le_rfl)
  simp [logDensity_eq hp,logDensity_eq hq] at he
  have hd : EqOn (fun x ↦ p 1-Real.exp (p 0+p 1*x))
      (fun x ↦ q 1-Real.exp (q 0+q 1*x)) (Ioi (0:ℝ)) := by
    intro x hx
    have ha := logDensity_x_derivative hp x
    have hb := logDensity_x_derivative hq x
    have hEq : (fun y ↦ logDensity y p) =ᶠ[𝓝 x] (fun y ↦ logDensity y q) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      exact h hy
    exact (ha.congr_of_eventuallyEq hEq.symm).unique hb
  have hd0 := hd.closure (by fun_prop) (by fun_prop)
  rw [closure_Ioi] at hd0
  have hd' := hd0 (show (0:ℝ) ∈ Ici 0 from le_rfl)
  simp [he] at hd'
  have h1 : p 1=q 1 := by linarith
  ext i
  have hi : i=0 ∨ i=1 := by omega
  rcases hi with h|h <;> simp [h,he,h1]

theorem likelihood_ratio_integral {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ Real.exp (logDensity x q-logDensity x p)) (law p) ∧
      (∫ x,Real.exp (logDensity x q-logDensity x p) ∂law p) = 1 := by
  have hm := (measurable_logDensity hp).exp.ennreal_ofReal
  have hmul : (fun x ↦ (ENNReal.ofReal (Real.exp (logDensity x p))).toReal •
      Real.exp (logDensity x q-logDensity x p)) =
        fun x ↦ Real.exp (logDensity x q) := by
    funext x
    rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul,← Real.exp_add]
    congr 1
    ring
  constructor
  · rw [law,integrable_withDensity_iff_integrable_smul' hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul]
    exact Integrable.of_integral_ne_zero (by rw [density_integral hq]; norm_num)
  · rw [law,integral_withDensity_eq_integral_toReal_smul hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul,density_integral hq]

/-- Strict population likelihood separation in the log hazard chart. -/
theorem expected_logDensity_lt {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x,logDensity x q ∂law p) < ∫ x,logDensity x p ∂law p := by
  let := law_probability hp
  let L (x : ℝ) := logDensity x q-logDensity x p
  let U (x : ℝ) := Real.exp (L x)-1-L x
  have hL : Integrable L (law p) := (logDensity_integrable hp hq).sub (logDensity_integrable hp hp)
  have hr := likelihood_ratio_integral hp hq
  have hU : Integrable U (law p) := (hr.1.sub (integrable_const _)).sub hL
  have hUnn (x : ℝ) : 0 ≤ U x := by
    have h := Real.log_le_sub_one_of_pos (Real.exp_pos (L x))
    rw [Real.log_exp] at h
    dsimp [U]; linarith
  have hUint : (∫ x,U x ∂law p) =
      (∫ x,logDensity x p ∂law p) - ∫ x,logDensity x q ∂law p := by
    have hA : Integrable (fun x ↦ Real.exp (L x)-1) (law p) :=
      hr.1.sub (integrable_const (1:ℝ))
    calc
      (∫ x,U x ∂law p) = (∫ x,Real.exp (L x)-1 ∂law p) - ∫ x,L x ∂law p :=
        integral_sub hA hL
      _ = _ := by
        have he : (∫ x,Real.exp (L x)-1 ∂law p) =
            (∫ x,Real.exp (L x) ∂law p) - ∫ _ : ℝ,(1:ℝ) ∂law p :=
          integral_sub hr.1 (integrable_const (1:ℝ))
        have hl : (∫ x,L x ∂law p) =
            (∫ x,logDensity x q ∂law p) - ∫ x,logDensity x p ∂law p :=
          integral_sub (logDensity_integrable hp hq) (logDensity_integrable hp hp)
        rw [he,hl]
        change (∫ x,Real.exp (logDensity x q-logDensity x p) ∂law p) - _ - _ = _
        simp [hr.2]
  have hpos : 0 < ∫ x,U x ∂law p := by
    apply lt_of_le_of_ne' (integral_nonneg hUnn)
    intro hzero
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hUnn) hU).mp hzero
    have hEq : (fun x ↦ logDensity x q) =ᵐ[law p] (fun x ↦ logDensity x p) := by
      filter_upwards [hae] with x hx
      by_contra hne'
      have hz : L x ≠ 0 := sub_ne_zero.mpr hne'
      have he : Real.exp (L x) ≠ 1 := by simpa using hz
      have hh := Real.log_lt_sub_one_of_pos (Real.exp_pos (L x)) he
      rw [Real.log_exp] at hh
      change U x = 0 at hx
      dsimp [U] at hx
      linarith
    have hac : volume.restrict (Ioi (0:ℝ)) ≪ law p := by
      unfold law
      apply withDensity_absolutelyContinuous' (measurable_logDensity hp).exp.ennreal_ofReal.aemeasurable
      exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
    have he := Measure.eqOn_open_of_ae_eq (hac.ae_eq hEq) isOpen_Ioi
      (logDensity_x_continuous hq).continuousOn (logDensity_x_continuous hp).continuousOn
    exact hne (logDensity_identifiable hq hp he)
  rw [hUint] at hpos
  linarith

/-- A version defined for every real observation, identical almost
everywhere under the true law, so the concavity interface is pointwise. -/
@[expose] noncomputable def clippedLog (x : ℝ) (q : V) : ℝ :=
  logDensity (max x 0) q

theorem clippedLog_concave (x : ℝ) : ConcaveOn ℝ domain (clippedLog x) :=
  logDensity_concave (le_max_right x 0)

theorem clippedLog_ae_eq {p : V} (q : V) :
    (fun x ↦ clippedLog x q) =ᵐ[law p] (fun x ↦ logDensity x q) := by
  filter_upwards [law_ae_pos p] with x hx
  simp [clippedLog,max_eq_left hx.le]

theorem sphere_excludes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {r : ℝ} (hr : 0 < r)
    (hrp : r < p 1) :
    ∃ δ > 0, Excludes P (meanGap s clippedLog p) (Metric.sphere p r) δ := by
  let := law_probability hp
  let K := Metric.closedBall p r
  have hcoord (q : V) (hq : q ∈ K) (i : Fin 2) : |q i-p i| ≤ r := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hK : K ⊆ domain := by
    intro q hq
    have h := (abs_le.mp (hcoord q hq 1)).1
    change 0 < q 1
    linarith
  have hm (q : V) (hq : q ∈ K) : Measurable (fun x ↦ clippedLog x q) :=
    (measurable_logDensity (hK hq)).comp (by fun_prop)
  have hi (q : V) (hq : q ∈ K) : Integrable (fun x ↦ clippedLog x q) (law p) :=
    (logDensity_integrable hp (hK hq)).congr (clippedLog_ae_eq q).symm
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  apply compact_excludes_of_continuous s (K:=K) (isCompact_sphere p r)
    Metric.sphere_subset_closedBall (by simp [hr.ne])
    (hm p hpK) (hi p hpK) hm hi ?_ ?_ ?_
  · intro x q hq
    exact (logDensity_contDiffAt (hK hq) (max x 0)).continuousAt.continuousWithinAt
  · intro z hz
    let C := |p 0|+r+p 1+r
    let upper (x : ℝ) := C*Real.exp x
    refine ⟨univ,upper,isOpen_univ,mem_univ _,(exp_tilt_integrable hp 1).const_mul C |>.congr ?_,?_⟩
    · exact ae_of_all _ fun x ↦ by simp [upper]
    · filter_upwards [law_ae_pos p] with x hx q hq
      have hq0 := (abs_le.mp (hcoord q hq.1 0)).2
      have hq1 := (abs_le.mp (hcoord q hq.1 1)).2
      have hb : 0 < q 1 := hK hq.1
      rw [clippedLog,max_eq_left hx.le,logDensity_eq (hK hq.1)]
      have hpen := div_nonneg (mul_nonneg (Real.exp_pos (q 0)).le
        (sub_nonneg.mpr (Real.one_le_exp (mul_nonneg hb.le hx.le)))) hb.le
      have he := Real.one_le_exp hx.le
      have hxE := Real.add_one_le_exp x
      have H1 := mul_le_mul_of_nonneg_right hq1 hx.le
      have H2 := mul_le_mul_of_nonneg_left he (show 0 ≤ |p 0|+r by positivity)
      have H3 := mul_le_mul_of_nonneg_left (show x ≤ Real.exp x by linarith) (show 0 ≤ p 1+r by
        have hp' : 0 < p 1 := hp; positivity)
      dsimp [upper,C]
      nlinarith [le_abs_self (p 0)]
  · intro q hq hne
    rw [integral_congr_ae (clippedLog_ae_eq q),integral_congr_ae (clippedLog_ae_eq p)]
    exact expected_logDensity_lt hp (hK hq) hne

end Asymptotics.Gompertz

end
