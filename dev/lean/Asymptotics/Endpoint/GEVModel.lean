module

public import Asymptotics.Endpoint.GEVEdge

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

/-!
# GEV model in endpoint distances

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses.
-/


public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Full fitted parameter space in location, scale, shape coordinates.
Observations are reflected distances from true endpoint zero. -/
abbrev Param := ℝ × ℝ × ℝ

@[expose] def fitDomain : Set Param :=
  {p | 0 < p.2.1 ∧ -1 ≤ p.2.2 ∧ p.2.2 ≤ 1}

@[expose] noncomputable def density (d : ℝ) (p : Param) : ℝ :=
  let z := (-d-p.1)/p.2.1
  if p.2.2 = 0 then Real.exp (-z-Real.exp (-z))/p.2.1
  else
    let b := 1+p.2.2*z
    if 0 < b then b^(-1-1/p.2.2)*Real.exp (-b^(-1/p.2.2))/p.2.1
    else if p.2.2 = -1 ∧ b = 0 then p.2.1⁻¹ else 0

@[expose] noncomputable def chart (p : Param) : Param :=
  (p.1-p.2.1/p.2.2, -p.2.1/p.2.2, -1/p.2.2)

@[expose] noncomputable def unchart (q : Param) : Param :=
  (q.1-q.2.1,q.2.1/q.2.2,-1/q.2.2)

/-- Uniform standardized-density bound on the fitted shape range. -/
theorem standardized_density_bound {t ξ : ℝ} (ht : 0 < t)
    (hξ₁ : -1 ≤ ξ) (hξ₂ : ξ ≤ 1) :
    t^(1+ξ)*Real.exp (-t) ≤ 2 := by
  by_cases h : t ≤ 1
  · have hp : t^(1+ξ) ≤ 1 := by
      simpa using Real.rpow_le_rpow_of_exponent_ge ht h (show 0 ≤ 1+ξ by linarith)
    have he : Real.exp (-t) ≤ 1 := by
      simpa using Real.exp_le_exp.mpr (show -t ≤ 0 by linarith)
    calc
      _ ≤ 1*1 := mul_le_mul hp he (Real.exp_pos _).le zero_le_one
      _ ≤ _ := by norm_num
  · have hp : t^(1+ξ) ≤ t^2 := by
      rw [← Real.rpow_natCast]
      exact Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) (by push_cast; linarith)
    have he := Real.pow_div_factorial_le_exp t ht.le 2
    norm_num at he
    rw [Real.exp_neg]
    calc
      _ ≤ t^2*(Real.exp t)⁻¹ := mul_le_mul_of_nonneg_right hp (by positivity)
      _ ≤ 2 := by
        rw [← div_eq_mul_inv, div_le_iff₀ (Real.exp_pos _)]
        linarith

/-- Uniform shape control from convexity of sinh on the positive ray. -/
theorem sinh_scale_bound (x u : ℝ) (hu : |u| ≤ 1) :
    |Real.sinh (u*x)| ≤ |u| * |Real.sinh x| := by
  have hc : ConvexOn ℝ (Ici (0:ℝ)) Real.sinh := by
    apply convexOn_of_deriv2_nonneg' (convex_Ici _) Real.differentiable_sinh.differentiableOn
      (by rw [Real.deriv_sinh]; exact Real.differentiable_cosh.differentiableOn)
    intro z hz
    change 0 ≤ deriv (deriv Real.sinh) z
    rw [Real.deriv_sinh,Real.deriv_cosh]
    exact Real.sinh_nonneg_iff.mpr hz
  have habs (z : ℝ) : |Real.sinh z| = Real.sinh |z| := by
    by_cases hz : 0 ≤ z
    · rw [abs_of_nonneg hz,abs_of_nonneg (Real.sinh_nonneg_iff.mpr hz)]
    · rw [abs_of_neg (lt_of_not_ge hz),Real.sinh_neg,
        abs_of_neg (Real.sinh_neg_iff.mpr (lt_of_not_ge hz))]
  rw [habs,habs,abs_mul]
  have h := hc.2 (show |x| ∈ Ici 0 from abs_nonneg _) (show (0:ℝ) ∈ Ici 0 from le_rfl)
    (abs_nonneg u) (sub_nonneg.mpr hu) (by ring : |u|+(1-|u|)=1)
  simpa [smul_eq_mul] using h

/-- A sharper, uniform tail envelope: z² qξ(z) ≤ (1-t)² exp(-t).
Here t is the standard exponential transform. -/
theorem standardized_tail_bound {t ξ : ℝ} (ht : 0 < t)
    (hξ₁ : -1 ≤ ξ) (hξ₂ : ξ ≤ 1) (hξ : ξ ≠ 0) :
    ((t^(-ξ)-1)/ξ)^2 * (t^(1+ξ)*Real.exp (-t)) ≤ (1-t)^2*Real.exp (-t) := by
  have h := sinh_scale_bound (Real.log t/2) ξ (abs_le.mpr ⟨hξ₁,hξ₂⟩)
  have hs : |t^(ξ/2)-t^(-ξ/2)| ≤ |ξ| * |t^(1/2:ℝ)-t^(-1/2:ℝ)| := by
    rw [Real.sinh_eq,Real.sinh_eq,abs_div,abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)] at h
    have hl : Real.exp (ξ*(Real.log t/2)) = t^(ξ/2) := by
      rw [Real.rpow_def_of_pos ht]
      congr 1
      ring
    have hr : Real.exp (-(ξ*(Real.log t/2))) = t^(-ξ/2) := by
      rw [Real.rpow_def_of_pos ht]
      congr 1
      ring
    have hl' : Real.exp (Real.log t/2) = t^(1/2:ℝ) := by
      rw [Real.rpow_def_of_pos ht]
      congr 1
      ring
    have hr' : Real.exp (-(Real.log t/2)) = t^(-1/2:ℝ) := by
      rw [Real.rpow_def_of_pos ht]
      congr 1
      ring
    rw [hl,hr,hl',hr'] at h
    linarith
  have hq := pow_le_pow_left₀ (abs_nonneg _) hs 2
  rw [sq_abs,mul_pow,sq_abs,sq_abs] at hq
  have hL : ((t^(-ξ)-1)/ξ)^2*t^(1+ξ) =
      t*((t^(ξ/2)-t^(-ξ/2))^2/ξ^2) := by
    have h1 : t^(-ξ)*t^(ξ/2)=t^(-ξ/2) := by
      rw [← Real.rpow_add ht]; congr 1; ring
    have h2 : (t^(ξ/2))^2=t^ξ := by
      rw [← Real.rpow_natCast,← Real.rpow_mul ht.le]; congr 1; norm_num
    rw [Real.rpow_add ht,Real.rpow_one,← h2,div_pow]
    have he : (t^(-ξ)-1)*t^(ξ/2) = -(t^(ξ/2)-t^(-ξ/2)) := by rw [sub_mul,one_mul,h1]; ring
    calc
      _ = t*(((t^(-ξ)-1)*t^(ξ/2))^2/ξ^2) := by ring
      _ = _ := by rw [he,neg_sq]
  have hR : t*(t^(1/2:ℝ)-t^(-1/2:ℝ))^2=(1-t)^2 := by
    have h1 : t^(1/2:ℝ)*t^(-1/2:ℝ)=1 := by rw [← Real.rpow_add ht]; norm_num
    have h2 : (t^(1/2:ℝ))^2=t := by rw [← Real.rpow_natCast,← Real.rpow_mul ht.le]; norm_num
    calc
      _ = (t^(1/2:ℝ)*(t^(1/2:ℝ)-t^(-1/2:ℝ)))^2 := by rw [mul_pow,h2]
      _ = _ := by rw [mul_sub,← pow_two,h1,h2]; ring
  have hh : (t^(ξ/2)-t^(-ξ/2))^2/ξ^2 ≤ (t^(1/2:ℝ)-t^(-1/2:ℝ))^2 :=
    (div_le_iff₀ (sq_pos_of_ne_zero hξ)).mpr (by simpa only [mul_comm (ξ^2) _] using hq)
  rw [← mul_assoc,hL,← hR]
  exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hh ht.le) (Real.exp_pos _).le

theorem standardized_gumbel_tail_bound (z : ℝ) :
    z^2*(Real.exp (-z)*Real.exp (-Real.exp (-z))) ≤
      (1-Real.exp (-z))^2*Real.exp (-Real.exp (-z)) := by
  have h : |z/2| ≤ |Real.sinh (z/2)| := by
    by_cases hz : 0 ≤ z/2
    · rw [abs_of_nonneg hz,abs_of_nonneg (Real.sinh_nonneg_iff.mpr hz)]
      exact Real.self_le_sinh_iff.mpr hz
    · rw [abs_of_neg (lt_of_not_ge hz),abs_of_neg (Real.sinh_neg_iff.mpr (lt_of_not_ge hz))]
      linarith [Real.sinh_le_self_iff.mpr (le_of_not_ge hz)]
  rw [Real.sinh_eq,abs_div,abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)] at h
  have hh : |z| ≤ |Real.exp (z/2)-Real.exp (-(z/2))| := by linarith
  have hs := pow_le_pow_left₀ (abs_nonneg _) hh 2
  rw [sq_abs,sq_abs] at hs
  have he : Real.exp (-z)*(Real.exp (z/2)-Real.exp (-(z/2)))^2 =
      (1-Real.exp (-z))^2 := by
    have h1 : Real.exp (-(z/2))*Real.exp (z/2)=1 := by rw [← Real.exp_add]; ring_nf; simp
    have h2 : (Real.exp (-(z/2)))^2 = Real.exp (-z) := by rw [pow_two,← Real.exp_add]; congr 1; ring
    calc
      _ = (Real.exp (-(z/2))*(Real.exp (z/2)-Real.exp (-(z/2))))^2 := by rw [mul_pow,h2]
      _ = _ := by rw [mul_sub,h1,← pow_two,h2]
  rw [← he,← mul_assoc]
  exact mul_le_mul_of_nonneg_right (by nlinarith [mul_le_mul_of_nonneg_left hs (Real.exp_pos (-z)).le])
    (Real.exp_pos _).le

theorem exponential_tail_bound {t : ℝ} (ht : 0 ≤ t) :
    (1-t)^2*Real.exp (-t) ≤ 3 := by
  have he := Real.pow_div_factorial_le_exp t ht 2
  norm_num at he
  have h1 : Real.exp (-t) ≤ 1 := by simpa using Real.exp_le_exp.mpr (neg_nonpos.mpr ht)
  have h2 : t^2*Real.exp (-t) ≤ 2 := by
    rw [Real.exp_neg,← div_eq_mul_inv,div_le_iff₀ (Real.exp_pos _)]
    linarith
  have h3 := mul_le_mul_of_nonneg_right (show (1-t)^2 ≤ 1+t^2 by nlinarith) (Real.exp_pos (-t)).le
  nlinarith

/-- The bound holds in original coordinates, including admitted contact. -/
theorem density_bound {d : ℝ} {p : Param} (hp : p ∈ fitDomain) :
    density d p ≤ 2/p.2.1 := by
  have hs : 0 < p.2.1 := hp.1
  have hξ₁ : -1 ≤ p.2.2 := hp.2.1
  have hξ₂ : p.2.2 ≤ 1 := hp.2.2
  unfold density
  dsimp only
  split
  · rename_i he
    apply div_le_div_of_nonneg_right _ hs.le
    rw [Real.exp_sub, div_eq_mul_inv, ← Real.exp_neg]
    have hh := standardized_density_bound (ξ := 0) (Real.exp_pos (-((-d-p.1)/p.2.1)))
      (by norm_num) (by norm_num)
    simpa using hh
  · rename_i hn
    split
    · rename_i hb
      apply div_le_div_of_nonneg_right _ hs.le
      let b := 1+p.2.2*((-d-p.1)/p.2.1)
      have hb' : 0 < b := hb
      have ht : 0 < b^(-1/p.2.2) := Real.rpow_pos_of_pos hb' _
      have hh := standardized_density_bound ht hξ₁ hξ₂
      rw [← Real.rpow_mul hb'.le] at hh
      have he : (-1/p.2.2)*(1+p.2.2) = -1-1/p.2.2 := by field_simp; ring
      rw [he] at hh
      exact hh
    · split
      · rw [← one_div]
        exact div_le_div_of_nonneg_right (by norm_num) hs.le
      · positivity

theorem density_tail_bound {d : ℝ} {p : Param} (hp : p ∈ fitDomain) :
    ((-d-p.1)^2)*density d p ≤ 3*p.2.1 := by
  have hs : 0 < p.2.1 := hp.1
  have hξ₁ : -1 ≤ p.2.2 := hp.2.1
  have hξ₂ : p.2.2 ≤ 1 := hp.2.2
  let z := (-d-p.1)/p.2.1
  have he : -d-p.1 = z*p.2.1 := by dsimp [z]; field_simp
  rw [he,mul_pow]
  have hh : z^2*(p.2.1*density d p) ≤ 3 := by
    unfold density
    dsimp only
    change z^2*(p.2.1*(if p.2.2 = 0 then Real.exp (-z-Real.exp (-z))/p.2.1 else
      if 0 < 1+p.2.2*z then (1+p.2.2*z)^(-1-1/p.2.2)*Real.exp (-(1+p.2.2*z)^(-1/p.2.2))/p.2.1
      else if p.2.2 = -1 ∧ 1+p.2.2*z = 0 then p.2.1⁻¹ else 0)) ≤ 3
    split
    · rw [mul_div_cancel₀ _ hs.ne',Real.exp_sub,div_eq_mul_inv,← Real.exp_neg]
      exact (standardized_gumbel_tail_bound z).trans (exponential_tail_bound (Real.exp_pos _).le)
    · rename_i hξ
      split
      · rename_i hb
        let b := 1+p.2.2*z
        let t := b^(-1/p.2.2)
        have ht : 0 < t := Real.rpow_pos_of_pos hb _
        have hb' : 0 < b := hb
        have hz : (t^(-p.2.2)-1)/p.2.2 = z := by
          unfold t
          rw [← Real.rpow_mul hb'.le,show (-1/p.2.2)*(-p.2.2)=1 by field_simp,Real.rpow_one]
          dsimp [b]
          field_simp <;> ring
        have htq : t^(1+p.2.2)=b^(-1-1/p.2.2) := by
          unfold t
          rw [← Real.rpow_mul hb'.le]
          congr 1
          field_simp
          ring
        have h := (standardized_tail_bound ht hξ₁ hξ₂ hξ).trans (exponential_tail_bound ht.le)
        rw [hz,htq] at h
        rw [mul_div_cancel₀ _ hs.ne']
        exact h
      · split
        · rename_i hcontact
          have hz : z = 1 := by have hh := hcontact.2; rw [hcontact.1] at hh; linarith
          rw [hz,mul_inv_cancel₀ hs.ne']
          norm_num
        · simp
  have h := mul_le_mul_of_nonneg_right hh hs.le
  nlinarith

theorem density_tail_envelope {d : ℝ} {p : Param} (hp : p ∈ fitDomain)
    (h : -d ≠ p.1) :
    density d p ≤ 3*p.2.1/(-d-p.1)^2 :=
  (le_div_iff₀ (sq_pos_of_ne_zero (sub_ne_zero.mpr h))).mpr (by
    rw [mul_comm]; exact density_tail_bound hp)

theorem density_nonnegative_on_domain {d : ℝ} {p : Param} (hp : p ∈ fitDomain) :
    0 ≤ density d p := by
  have hs : 0 < p.2.1 := hp.1
  unfold density
  dsimp only
  split
  · positivity
  · split
    · positivity
    · split <;> positivity

private theorem density_std_eq {d : ℝ} {p : Param} (hp : p ∈ fitDomain) :
    density d p = p.2.1⁻¹ *
      UnivariateML.JoinsGEV.stdDensity (p.2.2,(-d-p.1)/p.2.1) := by
  by_cases hξ : p.2.2=0
  · simp [density,UnivariateML.JoinsGEV.stdDensity,UnivariateML.JoinsGEV.arg,hξ,
      UnivariateML.JoinsGEV.rate_zero,UnivariateML.JoinsGEV.kernel,Real.exp_sub,div_eq_mul_inv,Real.exp_neg]
    ring
  · by_cases hb : 0 < 1+p.2.2*((-d-p.1)/p.2.1)
    · have hr := UnivariateML.JoinsGEV.rate_eq_rpow
        (p := (p.2.2,(-d-p.1)/p.2.1)) hb hξ
      simp only [density,hξ,ite_false,UnivariateML.JoinsGEV.stdDensity,UnivariateML.JoinsGEV.arg,
        hb,ite_true,hr,UnivariateML.JoinsGEV.kernel]
      change _ = p.2.1⁻¹*((((1+p.2.2*((-d-p.1)/p.2.1))^(-1/p.2.2))^(1+p.2.2))*
        Real.exp (-(1+p.2.2*((-d-p.1)/p.2.1))^(-1/p.2.2)))
      rw [← Real.rpow_mul hb.le,show (-1/p.2.2)*(1+p.2.2)=-1-1/p.2.2 by field_simp; ring]
      ring
    · simp only [density,hξ,ite_false,UnivariateML.JoinsGEV.stdDensity,UnivariateML.JoinsGEV.arg,hb]
      by_cases hc : p.2.2 = -1 ∧ 1+p.2.2*((-d-p.1)/p.2.1)=0
      · split <;> simp_all
      · simp only [hc,ite_false,mul_zero]

/-- Joint upper semicontinuity including the support and shape-zero seams. -/
theorem density_usc : UpperSemicontinuousOn
    (fun w : ℝ × Param ↦ density w.1 w.2) (univ ×ˢ fitDomain) := by
  let D : Set (ℝ × Param) := univ ×ˢ fitDomain
  let f (w : ℝ × Param) : ℝ × ℝ := (w.2.2.2,(-w.1-w.2.1)/w.2.2.1)
  let g (w : ℝ × Param) := w.2.2.1⁻¹
  have hf : ContinuousOn f D := by
    intro w hw
    have hs : 0 < w.2.2.1 := hw.2.1
    exact (continuousAt_snd.snd.snd.prodMk
      ((continuousAt_fst.neg.sub continuousAt_snd.fst).div continuousAt_snd.snd.fst hs.ne')).continuousWithinAt
  have hg : ContinuousOn g D := by
    intro w hw
    exact (continuousAt_snd.snd.fst.inv₀ (show 0 < w.2.2.1 from hw.2.1).ne').continuousWithinAt
  have hm : MapsTo f D {p : ℝ × ℝ | p.1 ∈ Icc (-1:ℝ) 1} :=
    fun _ hw ↦ hw.2.2
  have hu : UpperSemicontinuousOn (fun w ↦ UnivariateML.JoinsGEV.stdDensity (f w)) D := by
    intro w hw b hb
    exact (UnivariateML.JoinsGEV.density_upperSemicontinuous _ (hm hw) b hb).filter_mono
      ((hf w hw).tendsto_nhdsWithin hm)
  have hx := UnivariateML.EVGEV.usc_mul hg.upperSemicontinuousOn hu
    (fun w hw ↦ inv_nonneg.mpr (show 0 < w.2.2.1 from hw.2.1).le)
    (fun w _ ↦ UnivariateML.JoinsGEV.density_nonneg (f w))
  intro w hw b hb
  change density w.1 w.2 < b at hb
  rw [density_std_eq hw.2] at hb
  filter_upwards [hx w hw b hb,self_mem_nhdsWithin] with q hq hqd
  change density q.1 q.2 < b
  rwa [density_std_eq hqd.2]

@[expose] noncomputable def transformedDistance (p : Param) (t : ℝ) : ℝ :=
  if p.2.2 = 0 then -p.1+p.2.1*Real.log t
  else -p.1-p.2.1*(t^(-p.2.2)-1)/p.2.2

theorem transformedDistance_derivative {p : Param} (hp : p ∈ fitDomain) {t : ℝ} (ht : 0 < t) :
    HasDerivAt (transformedDistance p) (p.2.1*t^(-p.2.2-1)) t := by
  by_cases hξ : p.2.2 = 0
  · rw [show transformedDistance p = fun t ↦ -p.1+p.2.1*Real.log t by funext t; simp [transformedDistance,hξ]]
    rw [hξ,neg_zero,zero_sub,Real.rpow_neg_one]
    simpa [one_div] using ((Real.hasDerivAt_log ht.ne').const_mul p.2.1).const_add (-p.1)
  · rw [show transformedDistance p = fun t ↦ -p.1-p.2.1*(t^(-p.2.2)-1)/p.2.2 by funext t; simp [transformedDistance,hξ]]
    have h := ((Real.hasDerivAt_rpow_const (x := t) (p := -p.2.2) (Or.inl ht.ne')).sub_const 1).const_mul p.2.1 |>.div_const p.2.2
    convert h.const_sub (-p.1) using 1
    field_simp [hξ]

theorem transformedDistance_strictMono {p : Param} (hp : p ∈ fitDomain) :
    StrictMonoOn (transformedDistance p) (Ioi 0) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioi _)
  · intro t ht
    exact (transformedDistance_derivative hp ht).continuousAt.continuousWithinAt
  · intro t ht
    rw [interior_Ioi] at ht
    rw [(transformedDistance_derivative hp ht).deriv]
    exact mul_pos hp.1 (Real.rpow_pos_of_pos ht _)

@[expose] def strictSupport (p : Param) : Set ℝ :=
  {d | 0 < 1+p.2.2*((-d-p.1)/p.2.1)}

theorem transformedDistance_image {p : Param} (hp : p ∈ fitDomain) :
    transformedDistance p '' Ioi 0 = strictSupport p := by
  have hs : 0 < p.2.1 := hp.1
  ext d
  by_cases hξ : p.2.2=0
  · constructor
    · intro _
      simp [strictSupport,hξ]
    · intro _
      refine ⟨Real.exp ((d+p.1)/p.2.1),Real.exp_pos _,?_⟩
      rw [transformedDistance,ite_eq_left hξ,Real.log_exp]
      field_simp
      ring
  · constructor
    · rintro ⟨t,ht,rfl⟩
      change 0 < t at ht
      have he : 1+p.2.2*((-transformedDistance p t-p.1)/p.2.1) = t^(-p.2.2) := by
        rw [transformedDistance,ite_eq_right hξ]
        field_simp
        ring
      change 0 < 1+p.2.2*((-transformedDistance p t-p.1)/p.2.1)
      rw [he]
      exact Real.rpow_pos_of_pos ht _
    · intro hd
      let b := 1+p.2.2*((-d-p.1)/p.2.1)
      have hb : 0 < b := hd
      refine ⟨b^(-1/p.2.2),Real.rpow_pos_of_pos hb _,?_⟩
      rw [transformedDistance,ite_eq_right hξ,← Real.rpow_mul hb.le,
        show (-1/p.2.2)*(-p.2.2)=1 by field_simp,Real.rpow_one]
      unfold b
      field_simp
      ring

theorem transformedDistance_density {p : Param} (hp : p ∈ fitDomain) {t : ℝ} (ht : 0 < t) :
    (p.2.1*t^(-p.2.2-1))*density (transformedDistance p t) p = Real.exp (-t) := by
  have hs : 0 < p.2.1 := hp.1
  by_cases hξ : p.2.2=0
  · have he : (-transformedDistance p t-p.1)/p.2.1 = -Real.log t := by
      rw [transformedDistance,ite_eq_left hξ]
      field_simp
      ring
    unfold density
    rw [ite_eq_left hξ,he,neg_neg,Real.exp_log ht,Real.exp_sub,Real.exp_log ht,
      hξ,neg_zero,zero_sub,Real.rpow_neg_one,Real.exp_neg]
    field_simp [ht.ne',Real.exp_ne_zero]
  · have he : 1+p.2.2*((-transformedDistance p t-p.1)/p.2.1) = t^(-p.2.2) := by
      rw [transformedDistance,ite_eq_right hξ]
      field_simp
      ring
    unfold density
    dsimp only
    rw [ite_eq_right hξ,he,ite_eq_left (Real.rpow_pos_of_pos ht _),← Real.rpow_mul ht.le,
      show -p.2.2*(-1-1/p.2.2)=1+p.2.2 by field_simp <;> ring,
      ← Real.rpow_mul ht.le,show -p.2.2*(-1/p.2.2)=1 by field_simp,Real.rpow_one]
    calc
      _ = t^(-p.2.2-1)*t^(1+p.2.2)*Real.exp (-t) := by field_simp
      _ = _ := by rw [← Real.rpow_add ht,show -p.2.2-1+(1+p.2.2)=0 by ring,Real.rpow_zero,one_mul]

theorem density_integral {p : Param} (hp : p ∈ fitDomain) :
    (∫ d,density d p)=1 := by
  have hs : 0 < p.2.1 := hp.1
  have hme : MeasurableSet (strictSupport p) := by
    unfold strictSupport
    exact (isOpen_lt continuous_const (by fun_prop)).measurableSet
  have he : (fun d ↦ density d p) =ᵐ[volume] (strictSupport p).indicator (fun d ↦ density d p) := by
    by_cases hξ : p.2.2 = 0
    · exact ae_of_all _ fun d ↦ by simp [strictSupport,hξ]
    · filter_upwards [(volume : Measure ℝ).ae_ne (-p.1+p.2.1/p.2.2)] with d hd
      by_cases hb : d ∈ strictSupport p
      · rw [Set.indicator_of_mem hb]
      · have hne : 1+p.2.2*((-d-p.1)/p.2.1) ≠ 0 := by
          intro hh
          apply hd
          have he := (div_eq_iff hs.ne').mp (show (-d-p.1)/p.2.1 = -1/p.2.2 by
            apply (eq_div_iff hξ).mpr
            linarith)
          field_simp [hξ] at he ⊢
          linarith
        rw [Set.indicator_of_notMem hb]
        change ¬0 < 1+p.2.2*((-d-p.1)/p.2.1) at hb
        simp [density,hξ,hb,hne]
  rw [integral_congr_ae he,integral_indicator hme,← transformedDistance_image hp,
    integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi
      (fun t ht ↦ (transformedDistance_derivative hp ht).hasDerivWithinAt)
      (transformedDistance_strictMono hp).injOn]
  calc
    _ = ∫ t in Ioi (0:ℝ), Real.exp (-t) := by
      apply setIntegral_congr_fun measurableSet_Ioi
      intro t ht
      dsimp only
      rw [abs_of_pos (mul_pos hs (Real.rpow_pos_of_pos ht _)),smul_eq_mul,transformedDistance_density hp ht]
    _ = 1 := integral_exp_neg_Ioi_zero

/-- The reflected GEV law is the image of a unit exponential under
the increasing inverse transform, including the zero-shape member. -/
theorem density_law_map {p : Param} (hp : p ∈ fitDomain) :
    (expMeasure 1).map (transformedDistance p) =
      volume.withDensity (fun d ↦ ENNReal.ofReal (density d p)) := by
  have hs : 0 < p.2.1 := hp.1
  have htm : Measurable (transformedDistance p) := by
    unfold transformedDistance
    split <;> fun_prop
  have hzero : ∀ᵐ d ∂volume, d ∉ strictSupport p → density d p = 0 := by
    by_cases hξ : p.2.2=0
    · exact ae_of_all _ fun d hd ↦ by simp [strictSupport,hξ] at hd
    · filter_upwards [(volume : Measure ℝ).ae_ne (-p.1+p.2.1/p.2.2)] with d hd hb
      have hne : 1+p.2.2*((-d-p.1)/p.2.1) ≠ 0 := by
        intro hh
        apply hd
        have he := (div_eq_iff hs.ne').mp (show (-d-p.1)/p.2.1 = -1/p.2.2 by
          apply (eq_div_iff hξ).mpr
          linarith)
        field_simp [hξ] at he ⊢
        linarith
      change ¬0 < 1+p.2.2*((-d-p.1)/p.2.1) at hb
      simp [density,hξ,hb,hne]
  apply Measure.ext
  intro S hS
  rw [Measure.map_apply htm hS,expMeasure,gammaMeasure,withDensity_apply _ (htm hS),
    withDensity_apply _ hS]
  let A := transformedDistance p ⁻¹' S ∩ Ioi 0
  have hA : MeasurableSet A := (htm hS).inter measurableSet_Ioi
  have hleft : (∫⁻ t in transformedDistance p ⁻¹' S, gammaPDF 1 1 t) =
      ∫⁻ t in A, ENNReal.ofReal (Real.exp (-t)) := by
    rw [← lintegral_indicator (htm hS),← lintegral_indicator hA]
    apply lintegral_congr_ae
    filter_upwards [(volume : Measure ℝ).ae_ne (0:ℝ)] with t ht
    by_cases hts : transformedDistance p t ∈ S
    · by_cases htp : 0 < t
      · rw [Set.indicator_of_mem (show t ∈ transformedDistance p ⁻¹' S from hts),Set.indicator_of_mem (show t ∈ A from ⟨hts,htp⟩)]
        simp [gammaPDF,gammaPDFReal,htp.le,Real.Gamma_one]
      · rw [Set.indicator_of_mem (show t ∈ transformedDistance p ⁻¹' S from hts),Set.indicator_of_notMem (fun h : t ∈ A ↦ htp h.2)]
        exact gammaPDF_of_neg (lt_of_le_of_ne (le_of_not_gt htp) ht)
    · rw [Set.indicator_of_notMem (show t ∉ transformedDistance p ⁻¹' S from hts),Set.indicator_of_notMem (fun h : t ∈ A ↦ hts h.1)]
  have hsup : MeasurableSet (strictSupport p) := (isOpen_lt continuous_const (by
    change Continuous (fun d : ℝ ↦ 1+p.2.2*((-d-p.1)/p.2.1)); fun_prop)).measurableSet
  have himage : transformedDistance p '' A = S ∩ strictSupport p := by
    rw [show A = Ioi 0 ∩ transformedDistance p ⁻¹' S by exact inter_comm _ _,
      Set.image_inter_preimage,transformedDistance_image hp,inter_comm]
  have hright : (∫⁻ d in S, ENNReal.ofReal (density d p)) =
      ∫⁻ d in S ∩ strictSupport p, ENNReal.ofReal (density d p) := by
    rw [← lintegral_indicator hS,← lintegral_indicator (hS.inter hsup)]
    apply lintegral_congr_ae
    filter_upwards [hzero] with d hd
    by_cases hdS : d ∈ S <;> by_cases hdP : d ∈ strictSupport p <;>
      simp [Set.indicator,hdS,hdP,hd]
  rw [hleft,hright,← himage,
    lintegral_image_eq_lintegral_abs_deriv_mul hA
      (fun t ht ↦ (transformedDistance_derivative hp ht.2).hasDerivWithinAt)
      ((transformedDistance_strictMono hp).injOn.mono inter_subset_right)]
  apply lintegral_congr_ae
  filter_upwards [ae_restrict_mem hA] with t ht
  rw [abs_of_pos (mul_pos hs (Real.rpow_pos_of_pos ht.2 _)),
    ← ENNReal.ofReal_mul (mul_nonneg hs.le (Real.rpow_pos_of_pos ht.2 _).le),
    transformedDistance_density hp ht.2]

theorem transformedDistance_cdf {p : Param} (hp : p ∈ fitDomain) {t : ℝ} (ht : 0 < t) :
    ((expMeasure 1).map (transformedDistance p)).real (Iic (transformedDistance p t)) =
      1-Real.exp (-t) := by
  let := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hme : Measurable (transformedDistance p) := by unfold transformedDistance; split <;> fun_prop
  have hpos : ∀ᵐ x ∂expMeasure 1, 0 < x := by
    rw [ae_iff]
    have h : (expMeasure 1).real (Iic 0)=0 := by
      rw [← cdf_eq_real,cdf_expMeasure_eq one_pos]
      norm_num
    rw [measureReal_def,ENNReal.toReal_eq_zero_iff] at h
    have hz := h.resolve_right (measure_ne_top _ _)
    rw [show {x : ℝ | ¬0<x}=Iic 0 by ext x; simp]
    exact hz
  rw [measureReal_def,Measure.map_apply hme measurableSet_Iic]
  have he : transformedDistance p ⁻¹' Iic (transformedDistance p t) =ᵐ[expMeasure 1] Iic t := by
    filter_upwards [hpos] with x hx
    change transformedDistance p x ≤ transformedDistance p t ↔ x ≤ t
    exact (transformedDistance_strictMono hp).le_iff_le hx ht
  rw [measure_congr he,← measureReal_def,← cdf_eq_real,cdf_expMeasure_eq one_pos,ite_eq_left ht.le,one_mul]

theorem transformedDistance_identical {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (h : (expMeasure 1).map (transformedDistance p) = (expMeasure 1).map (transformedDistance q)) :
    ∀ t > 0, transformedDistance p t = transformedDistance q t := by
  have aux {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
      (h : (expMeasure 1).map (transformedDistance p) = (expMeasure 1).map (transformedDistance q))
      (t : ℝ) (ht : 0 < t) : transformedDistance p t ≤ transformedDistance q t := by
    by_contra! hn
    have hc := (transformedDistance_derivative hp ht).continuousAt
    have he := hc (Ioi_mem_nhds hn)
    obtain ⟨ε,hε,hsub⟩ := Metric.mem_nhds_iff.mp he
    let s := t-min ε t/2
    have hs : 0 < s := by dsimp [s]; linarith [min_le_right ε t]
    have hst : s < t := by dsimp [s]; linarith [lt_min hε ht]
    have hsp : s ∈ Metric.ball t ε := by
      rw [Metric.mem_ball,Real.dist_eq,abs_of_neg (sub_neg.mpr hst)]
      dsimp [s]
      linarith [min_le_left ε t]
    have hlt : transformedDistance q t < transformedDistance p s := hsub hsp
    let := isProbabilityMeasure_expMeasure (r := 1) one_pos
    let : IsProbabilityMeasure ((expMeasure 1).map (transformedDistance p)) :=
      (Measure.isProbabilityMeasure_map_iff (show AEMeasurable (transformedDistance p) (expMeasure 1) by
        apply Measurable.aemeasurable; unfold transformedDistance; split <;> fun_prop)).mpr inferInstance
    have hh := measureReal_mono (μ := (expMeasure 1).map (transformedDistance p))
      (Iic_subset_Iic.mpr hlt.le)
    rw [transformedDistance_cdf hp hs] at hh
    have hh' : 1-Real.exp (-t) ≤ 1-Real.exp (-s) := by
      rw [← transformedDistance_cdf hq ht,← h]
      exact hh
    have hneg := Real.exp_lt_exp.mpr (neg_lt_neg hst)
    linarith
  intro t ht
  exact le_antisymm (aux hp hq h t ht) (aux hq hp h.symm t ht)

theorem density_identifiable {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (h : volume.withDensity (fun d ↦ ENNReal.ofReal (density d p)) =
      volume.withDensity (fun d ↦ ENNReal.ofReal (density d q))) : p = q := by
  rw [← density_law_map hp,← density_law_map hq] at h
  have he := transformedDistance_identical hp hq h
  have hl := he 1 one_pos
  have hloc (r : Param) : transformedDistance r 1 = -r.1 := by
    unfold transformedDistance
    split <;> simp
  rw [hloc,hloc] at hl
  have hder (t : ℝ) (ht : 0 < t) :
      p.2.1*t^(-p.2.2-1) = q.2.1*t^(-q.2.2-1) := by
    have hEq : transformedDistance p =ᶠ[𝓝 t] transformedDistance q := by
      filter_upwards [Ioi_mem_nhds ht] with x hx
      exact he x hx
    exact ((transformedDistance_derivative hp ht).congr_of_eventuallyEq hEq.symm).unique
      (transformedDistance_derivative hq ht)
  have hs := hder 1 one_pos
  simp only [Real.one_rpow,mul_one] at hs
  have hh := hder 2 (by norm_num)
  rw [← hs] at hh
  have hh' := mul_left_cancel₀ (show p.2.1 ≠ 0 from hp.1.ne') hh
  have hx := congrArg Real.log hh'
  rw [Real.log_rpow (by norm_num : 0 < (2:ℝ)),Real.log_rpow (by norm_num : 0 < (2:ℝ))] at hx
  have hx' := mul_right_cancel₀ (Real.log_pos (by norm_num : 1 < (2:ℝ))).ne' hx
  exact Prod.ext (neg_injective hl) (Prod.ext hs (by linarith))

theorem chart_roundtrip {q : Param} (h : q.2.2 ≠ 0) :
    chart (unchart q) = q := by
  rcases q with ⟨e,a,α⟩
  simp only [chart, unchart] at *
  congr 1 <;> field_simp <;> ring

theorem truth_mem {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    unchart (0,a,α) ∈ fitDomain := by
  refine ⟨div_pos ha (by linarith), ?_, ?_⟩
  · change -1 ≤ -1 / α
    rw [le_div_iff₀ (by linarith : 0 < α)]
    linarith
  · change -1 / α ≤ 1
    rw [div_le_iff₀ (by linarith : 0 < α)]
    linarith

theorem density_chart {e a α d : ℝ} (ha : 0 < a) (hα : 1 < α) (hd : 0 < e+d) :
    density d (unchart (e,a,α)) = distanceDensity a α (e+d) := by
  have hα0 : α ≠ 0 := by linarith
  have hb : 1 + (-1/α)*((-d-(e-a))/(a/α)) = a⁻¹*(e+d) := by
    field_simp [ha.ne',hα0]
    ring
  have he : -1 / (-1 / α) = α := by field_simp
  have he' : -1-1/(-1/α) = α-1 := by
    field_simp
    ring
  unfold density unchart distanceDensity
  dsimp only
  rw [ite_eq_right (show -1/α ≠ 0 by positivity), hb,
    ite_eq_left (mul_pos (inv_pos.mpr ha) hd), he, he', ite_eq_left hd,
    Real.mul_rpow (inv_nonneg.mpr ha.le) hd.le]
  unfold coefficient
  have hp : (a⁻¹)^(α-1)*a⁻¹ = (a⁻¹)^α := by
    calc
      _ = (a⁻¹)^(α-1)*(a⁻¹)^(1:ℝ) := by rw [Real.rpow_one]
      _ = _ := by rw [← Real.rpow_add (inv_pos.mpr ha)]; congr 1; ring
  rw [div_div_eq_mul_div]
  -- cancel the physical scale factor against the power coefficient
  calc
    _ = (a⁻¹)^(α-1)*a⁻¹*α*(e+d)^(α-1)*Real.exp (-(a⁻¹*(e+d))^α) := by
      field_simp [ha.ne'] <;> ring
    _ = _ := by rw [hp]

@[expose] noncomputable def fitLikelihood {n : ℕ} (d : Fin n → ℝ) (p : Param) : ℝ :=
  ∏ i, density (d i) p

@[expose] def GlobalFits {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)

@[expose] noncomputable def logDensity (d : ℝ) (p : Param) : EReal :=
  if 0 < density d p then (Real.log (density d p) : EReal) else ⊥


end Asymptotics.Endpoint.GEV

end
