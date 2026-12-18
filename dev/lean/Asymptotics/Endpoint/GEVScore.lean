module

public import Asymptotics.Endpoint.GEVModel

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
# GEV endpoint and fixed-endpoint scores

## Deviations

The lemmas ending in `_one_le` include unit shape. The singular endpoint
arguments that require strict inequality retain their original hypotheses.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Nuisance score in physical scale and shape, at known endpoint. -/
abbrev Nuisance := EuclideanSpace ℝ (Fin 2)

@[expose] noncomputable def nuisanceScore (a α d : ℝ) : Nuisance :=
  let t := (d/a)^α
  WithLp.toLp 2 ![α/a*(t-1), α⁻¹+(1-t)*Real.log (d/a)]

@[expose] noncomputable def information (a α : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ ∫ d, nuisanceScore a α d i * nuisanceScore a α d j ∂distanceLaw a α

@[expose] noncomputable def nuisance (q : Param) : Nuisance :=
  WithLp.toLp 2 ![q.2.1,q.2.2]

@[expose] noncomputable def endpointLog (d : ℝ) (q : Param) : ℝ :=
  Real.log q.2.2 - q.2.2 * Real.log q.2.1 +
    (q.2.2-1)*Real.log (q.1+d) - ((q.1+d)/q.2.1)^q.2.2

/-- The smooth power term in the endpoint score. -/
@[expose] noncomputable def powerScore (a α d : ℝ) : ℝ :=
  α*(a⁻¹)^α*d^(α-1)

theorem endpointScore_derivative {e a α d : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hd : 0 < e+d) :
    HasDerivAt (fun z ↦ endpointLog d (z,a,α))
      ((α-1)/(e+d)-powerScore a α (e+d)) e := by
  have hh : HasDerivAt (fun z : ℝ ↦ z+d) 1 e := (hasDerivAt_id e).add_const d
  have hl := (hh.log hd.ne').const_mul (α-1)
  have hp := ((hh.div_const a).rpow_const (Or.inr hα.le))
  have hc := (hasDerivAt_const e (Real.log α-α*Real.log a)).add hl |>.sub hp
  convert hc using 1
  · unfold endpointLog
    rfl
  · unfold powerScore
    simp only [div_eq_mul_inv, one_mul, Real.mul_rpow hd.le (inv_nonneg.mpr ha.le)]
    have hpow : (a⁻¹)^(α-1)*a⁻¹ = (a⁻¹)^α := by
      calc
        _ = (a⁻¹)^(α-1)*(a⁻¹)^(1:ℝ) := by rw [Real.rpow_one]
        _ = _ := by rw [← Real.rpow_add (inv_pos.mpr ha)]; congr 1; ring
    rw [← hpow]
    ring

/-- The actual known-nuisance score decreases strictly throughout the feasible ray. -/
theorem endpointScore_strictAnti {a α d : ℝ} (ha : 0 < a) (hα : 1 < α) :
    StrictAntiOn (fun e ↦ (α-1)/(e+d)-powerScore a α (e+d)) (Ioi (-d)) := by
  intro u hu v hv huv
  have hu' : 0 < u+d := by
    have h : -d < u := hu
    linarith
  have hv' : 0 < v+d := by linarith
  have hl : (α-1)/(v+d) < (α-1)/(u+d) :=
    div_lt_div_of_pos_left (by linarith) hu' (by linarith)
  have hp : (u+d)^(α-1) < (v+d)^(α-1) :=
    Real.rpow_lt_rpow hu'.le (by linarith) (by linarith)
  have hcoeff : 0 < α*(a⁻¹)^α := by positivity
  have hh := mul_lt_mul_of_pos_left hp hcoeff
  unfold powerScore
  linarith

theorem log_distanceDensity_one_le {e a α d : ℝ} (ha : 0 < a) (hα : 1 ≤ α)
    (hd : 0 < e+d) :
    Real.log (distanceDensity a α (e+d)) = endpointLog d (e,a,α) := by
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) α
  have hh : 0 < α := by linarith
  have hp : 0 < (e+d)^(α-1) := Real.rpow_pos_of_pos hd _
  rw [distanceDensity, ite_eq_left hd, Real.log_mul (mul_ne_zero (mul_ne_zero hc.ne' hh.ne') hp.ne')
    (Real.exp_ne_zero _), Real.log_exp, Real.log_mul (mul_ne_zero hc.ne' hh.ne') hp.ne',
    Real.log_mul hc.ne' hh.ne', Real.log_rpow hd]
  unfold coefficient endpointLog
  rw [Real.log_rpow (inv_pos.mpr ha), Real.log_inv, div_eq_mul_inv, mul_comm (e+d) a⁻¹]
  ring

theorem log_distanceDensity {e a α d : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hd : 0 < e+d) :
    Real.log (distanceDensity a α (e+d)) = endpointLog d (e,a,α) :=
  log_distanceDensity_one_le ha hα.le hd

/-- An exact finite-data oracle is feasible and its normalized score has
the correct root-tail equivalence without any asymptotic hypothesis. -/
theorem endpointOracle_root_tail {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) (hd : ∀ i, 0 < d i)
    {b : ℝ} (hb : IsMaxOn (fun e ↦ ∏ i, distanceDensity a α (e+d i)) univ b) (v : ℝ) :
    v < b ↔ (¬ ∀ i, 0 < v+d i) ∨
      0 < ∑ i, ((α-1)/(v+d i)-powerScore a α (v+d i)) := by
  let F : Set ℝ := {e | ∀ i, 0 < e+d i}
  let S (e : ℝ) := ∑ i, ((α-1)/(e+d i)-powerScore a α (e+d i))
  have h0 : 0 < ∏ i, distanceDensity a α (0+d i) := by
    apply Finset.prod_pos
    intro i _
    simp only [zero_add, distanceDensity, ite_eq_left (hd i), coefficient]
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith)) (Real.rpow_pos_of_pos (hd i) _)) (Real.exp_pos _)
  have hpos := h0.trans_le (hb (mem_univ 0))
  have hf : b ∈ F := by
    intro i
    by_contra! h
    have hz : distanceDensity a α (b+d i) = 0 := by simp [distanceDensity,not_lt.mpr h]
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  have hdf (e : ℝ) (he : e ∈ F) (i : Fin n) : 0 < distanceDensity a α (e+d i) := by
    rw [distanceDensity, ite_eq_left (he i)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith)) (Real.rpow_pos_of_pos (he i) _)) (Real.exp_pos _)
  have hFopen : IsOpen F := by
    rw [show F = ⋂ i : Fin n, {e : ℝ | 0 < e+d i} by ext e; simp [F]]
    exact isOpen_iInter_of_finite (fun i ↦ isOpen_lt continuous_const (continuous_id.add continuous_const))
  have hloc : IsLocalMax (fun e ↦ ∑ i, endpointLog (d i) (e,a,α)) b := by
    filter_upwards [hFopen.mem_nhds hf] with e he
    have hpe : 0 < ∏ i, distanceDensity a α (e+d i) :=
      Finset.prod_pos fun i _ ↦ hdf e he i
    have hm := Real.strictMonoOn_log.monotoneOn hpe hpos (hb (mem_univ e))
    rw [Real.log_prod (fun i _ ↦ (hdf e he i).ne'), Real.log_prod (fun i _ ↦ (hdf b hf i).ne')] at hm
    simpa only [log_distanceDensity ha hα (he _), log_distanceDensity ha hα (hf _)] using hm
  have hs : HasDerivAt (fun e ↦ ∑ i, endpointLog (d i) (e,a,α)) (S b) b :=
    HasDerivAt.fun_sum (fun i _ ↦ endpointScore_derivative ha hα (hf i))
  have hzero := hloc.hasDerivAt_eq_zero hs
  have hanti : StrictAntiOn S F := by
    intro x hx y hy hxy
    apply Finset.sum_lt_sum
    · intro i _
      exact (endpointScore_strictAnti (d := d i) ha hα
        (by change -d i < x; linarith [hx i]) (by change -d i < y; linarith [hy i]) hxy).le
    · refine ⟨⟨0,hn⟩,Finset.mem_univ _,?_⟩
      exact endpointScore_strictAnti ha hα
        (by change -d ⟨0,hn⟩ < x; linarith [hx ⟨0,hn⟩])
        (by change -d ⟨0,hn⟩ < y; linarith [hy ⟨0,hn⟩]) hxy
  exact Monotone.root_tail (T := univ)
    (fun x hx y _ hxy i ↦ by have := hx i; linarith)
    hanti hf hzero (mem_univ v)

/-- Exact moment formula, including the negative first moment. -/
theorem distance_moment {a α β : ℝ} (ha : 0 < a) (h1 : 1 < α) (hβ : -α < β) :
    (∫ d, d^β ∂distanceLaw a α) =
      (coefficient a α)^(-β / α) * Real.Gamma ((β+α)/α) := by
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) α
  rw [distance_density ha h1, integral_withDensity_eq_integral_toReal_smul
    (density_measurable a α).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hn (d : ℝ) := density_nonnegative ha (show 0 < α by linarith) d
  simp only [ENNReal.toReal_ofReal (hn _), smul_eq_mul]
  have he : (fun d : ℝ ↦ distanceDensity a α d * d^β) =
      (Ioi (0:ℝ)).indicator (fun d ↦ coefficient a α*α*(d^(β+α-1)*Real.exp (-(coefficient a α*d^α)))) := by
    funext d
    by_cases hd : 0 < d
    · rw [distanceDensity, ite_eq_left hd, Set.indicator_of_mem hd,
        Real.mul_rpow (inv_nonneg.mpr ha.le) hd.le]
      rw [show β+α-1 = (α-1)+β by ring, Real.rpow_add hd]
      unfold coefficient
      ring
    · simp [distanceDensity,hd]
  rw [he, integral_indicator measurableSet_Ioi, integral_const_mul]
  simp only [← neg_mul]
  rw [
    integral_rpow_mul_exp_neg_mul_rpow (by linarith : 0 < α) (by linarith : -1 < β+α-1) hc]
  have h : -(β+α-1+1)/α = -β/α-1 := by field_simp; ring
  rw [h, Real.rpow_sub hc, Real.rpow_one]
  have hα : α ≠ 0 := by linarith
  rw [show (β+α-1+1)/α = (β+α)/α by ring]
  field_simp [hc.ne',hα]

theorem distance_power_integrable {a α β : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (hβ : -α < β) : Integrable (fun d ↦ d^β) (distanceLaw a α) := by
  apply Integrable.of_integral_ne_zero
  rw [distance_moment ha h1 hβ]
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) α
  exact (mul_pos (Real.rpow_pos_of_pos hc _) (Real.Gamma_pos_of_pos (div_pos (by linarith)
    (by linarith)))).ne'

theorem powerScore_square_integrable {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    Integrable (fun d ↦ (powerScore a α d)^2) (distanceLaw a α) := by
  have h := (distance_power_integrable (β := 2*(α-1)) ha h1 (by linarith)).const_mul
    ((α*(a⁻¹)^α)^2)
  apply h.congr
  filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd
  unfold powerScore
  rw [mul_pow]
  have he : (d^(α-1))^2 = d^(2*(α-1)) := by
    rw [← Real.rpow_natCast, ← Real.rpow_mul hd.le]
    congr 1
    push_cast
    ring
  simp only [mul_pow, he]

theorem endpoint_mean {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    (∫ d, powerScore a α d ∂distanceLaw a α) =
      (α-1)*(∫ d, d⁻¹ ∂distanceLaw a α) := by
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) α
  have hh : (fun d : ℝ ↦ d⁻¹) = fun d ↦ d^(-1:ℝ) := by
    funext d
    rw [Real.rpow_neg_one]
  rw [hh, distance_moment ha h1 (by linarith : -α < (-1:ℝ))]
  unfold powerScore
  rw [integral_const_mul, distance_moment ha h1 (by linarith : -α < α-1)]
  have he : (α-1+α)/α = (-1+α)/α+1 := by field_simp; ring
  have he' : -(α-1)/α = -(-1:ℝ)/α-1 := by field_simp; ring
  rw [he, Real.Gamma_add_one (show (-1+α)/α ≠ 0 from div_ne_zero (by linarith) (by linarith)), he',
    Real.rpow_sub hc, Real.rpow_one]
  change α*coefficient a α*(_ / coefficient a α * _) = _
  field_simp [hc.ne',show α ≠ 0 by linarith] <;> ring

/-- Uniform power increment bound; valid even if the test endpoint is infeasible.
For q in (0,1), a displacement is controlled by the integrable d^(q-1)
rather than by the nonintegrable inverse-square edge curvature. -/
theorem power_increment_bound {d h q : ℝ} (hd : 0 < d)
    (hq : 0 < q) (hq1 : q < 1) :
    |(d+h)^q-d^q| ≤ 2 * |h| * d^(q-1) := by
  let t := h/d
  have ht : d+h = d*(1+t) := by dsimp [t]; field_simp <;> ring
  have hscale : |(1+t)^q-1| ≤ 2*|t| := by
    by_cases ht0 : 0 ≤ 1+t
    · have hu : (1+t)^q ≤ 1+q*t :=
        rpow_one_add_le_one_add_mul_self (by linarith) hq.le hq1.le
      by_cases htn : 0 ≤ t
      · have hl : 1 ≤ (1+t)^q := Real.one_le_rpow (by linarith) hq.le
        rw [abs_of_nonneg (sub_nonneg.mpr hl), abs_of_nonneg htn]
        nlinarith
      · have hl : 1+t ≤ (1+t)^q := by
          nth_rw 1 [← Real.rpow_one (1+t)]
          exact Real.rpow_le_rpow_of_exponent_ge' ht0 (by linarith) hq.le hq1.le
        have hle : (1+t)^q ≤ 1 := Real.rpow_le_one ht0 (by linarith) hq.le
        rw [abs_of_nonpos (sub_nonpos.mpr hle), abs_of_nonpos (le_of_not_ge htn)]
        linarith
    · have htn : t < -1 := by linarith
      have hbound : |(1+t)^q| ≤ -t := by
        refine (Real.abs_rpow_le_abs_rpow _ _).trans ?_
        rw [abs_of_neg (by linarith : 1+t < 0)]
        by_cases hsmall : -(1+t) ≤ 1
        · exact (Real.rpow_le_one (by linarith) hsmall hq.le).trans (by linarith)
        · have hh : (-(1+t))^q ≤ -(1+t) := by
            nth_rw 2 [← Real.rpow_one (-(1+t))]
            exact Real.rpow_le_rpow_of_exponent_le (le_of_not_ge hsmall) hq1.le
          exact hh.trans (by linarith)
      rw [abs_of_neg (by linarith : t < 0)]
      calc
        _ ≤ |(1+t)^q| + |(1:ℝ)| := abs_sub _ _
        _ ≤ _ := by rw [abs_one]; linarith
  have hp : 0 < d^q := Real.rpow_pos_of_pos hd _
  have hmul : (d*(1+t))^q = d^q*(1+t)^q := by
    by_cases hh : 0 ≤ 1+t
    · exact Real.mul_rpow hd.le hh
    · rw [Real.rpow_def_of_neg (mul_neg_of_pos_of_neg hd (lt_of_not_ge hh)),
        Real.rpow_def_of_pos hd, Real.rpow_def_of_neg (lt_of_not_ge hh),
        Real.log_mul hd.ne' (by linarith), add_mul, Real.exp_add]
      ring
  rw [ht, hmul, show d^q*(1+t)^q-d^q = d^q*((1+t)^q-1) by ring, abs_mul, abs_of_pos hp]
  calc
    _ ≤ d^q*(2*|t|) := mul_le_mul_of_nonneg_left hscale hp.le
    _ = _ := by
      dsimp [t]
      rw [abs_div, abs_of_pos hd, Real.rpow_sub hd, Real.rpow_one]
      ring

theorem fractional_rate_ratio {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(Edge.scale (coefficient a α) α n)^2) atTop (𝓝 0) := by
  have hp : 0 < 2*α⁻¹-1 := by
    have hα : 0 < α := by linarith
    rw [← div_eq_mul_inv, lt_sub_iff_add_lt]
    simpa using (lt_div_iff₀ hα).mpr (by linarith : 1*α < 2)
  have hh := ((tendsto_rpow_neg_atTop hp).comp tendsto_natCast_atTop_atTop).const_mul (a^2)
  simp only [mul_zero] at hh
  refine hh.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  rw [scale_eq ha (show 0 < α by linarith), div_pow]
  have he : ((n:ℝ)^α⁻¹)^2 = (n:ℝ)^(2*α⁻¹) := by
    rw [← Real.rpow_natCast, ← Real.rpow_mul hn'.le]
    congr 1
    push_cast
    ring
  rw [he, neg_sub]
  simp only [Function.comp_apply]
  rw [Real.rpow_sub hn', Real.rpow_one]
  rw [div_div_eq_mul_div]; ring

theorem power_remainder {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n, powerScore a α
        (s.obs i ω+v/Edge.scale (coefficient a α) α n))-
        (n:ℝ)*(∫ d, powerScore a α d ∂distanceLaw a α)) /
        Edge.scale (coefficient a α) α n) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α := α) ha
  let r := Edge.scale (coefficient a α) α
  let f := powerScore a α
  let X (i : ℕ) (ω : Ω) := f (s.obs i ω)
  let W (n : ℕ) (ω : Ω) := (∑ i ∈ Finset.range n, X i ω)/r n
  let S (n : ℕ) (ω : Ω) := ((∑ i ∈ Finset.range n, f (s.obs i ω+v/r n))-
    ∑ i ∈ Finset.range n, X i ω)/r n
  have hfm : Measurable f := by unfold f powerScore; fun_prop
  have hfp : MemLp f 2 (distanceLaw a α) :=
    (memLp_two_iff_integrable_sq hfm.aestronglyMeasurable).mpr (powerScore_square_integrable ha h1)
  have hX (i : ℕ) : MemLp (X i) 2 P := (s.law i).memLp_fun_comp hfp
  have hXm (i : ℕ) : (∫ ω,X i ω ∂P) = ∫ d, f d ∂distanceLaw a α :=
    (s.law i).integral_comp hfm.aestronglyMeasurable
  have hXs (i : ℕ) : (∫ ω,(X i ω)^2 ∂P) = ∫ d,(f d)^2 ∂distanceLaw a α :=
    (s.law i).integral_comp (hfm.pow_const 2).aestronglyMeasurable
  have hind : iIndepFun X P := s.independent.comp (fun _ ↦ f) (fun _ ↦ hfm)
  have hW (n : ℕ) : MemLp (W n) 2 P := by
    change MemLp (fun ω ↦ (∑ i ∈ Finset.range n, X i ω)/r n) 2 P
    simpa only [div_eq_mul_inv,mul_comm,Finset.sum_apply] using
      (memLp_finsetSum' (Finset.range n) (fun i _ ↦ hX i)).const_mul ((r n)⁻¹)
  have hmean (n : ℕ) : (∫ ω,W n ω ∂P) = (n:ℝ)*(∫ d,f d ∂distanceLaw a α)/r n := by
    unfold W
    rw [integral_div,integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hXm,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hvar : Tendsto (fun n ↦ variance (W n) P) atTop (𝓝 0) := by
    have hh := (fractional_rate_ratio ha h1 h2).mul_const (∫ d,(f d)^2 ∂distanceLaw a α)
    rw [zero_mul] at hh
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    · exact Eventually.of_forall fun _ ↦ variance_nonneg _ _
    · refine Eventually.of_forall fun n ↦ ?_
      have he : W n = fun ω ↦ (r n)⁻¹ * (∑ i ∈ Finset.range n, X i ω) := by
        funext ω; simp [W,div_eq_mul_inv,mul_comm]
      rw [he,variance_const_mul,show (fun ω ↦ ∑ i ∈ Finset.range n, X i ω) =
        ∑ i ∈ Finset.range n,X i by funext ω; simp [Finset.sum_apply],
        IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
      calc
        _ ≤ (r n)⁻¹^2 * ∑ i ∈ Finset.range n, ∫ ω,(X i ω)^2 ∂P := by
          apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
          apply Finset.sum_le_sum
          intro i _
          rw [variance_eq_sub (hX i)]
          exact sub_le_self _ (sq_nonneg _)
        _ = _ := by
          simp_rw [hXs,Finset.sum_const,Finset.card_range,nsmul_eq_mul,inv_pow,div_eq_mul_inv]
          ring
  have hcenter : TendstoInMeasure P (fun n ω ↦ W n ω-(n:ℝ)*(∫ d,f d ∂distanceLaw a α)/r n)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hh := hvar.div_const (ε^2)
    rw [zero_div] at hh
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
    · refine Eventually.of_forall fun n ↦ ?_
      simp only [sub_zero,Real.norm_eq_abs,← hmean]
      exact (ENNReal.toReal_mono ENNReal.ofReal_lt_top.ne
        (meas_ge_le_variance_div_sq (hW n) hε)).trans_eq
        (ENNReal.toReal_ofReal (div_nonneg (variance_nonneg _ _) (sq_nonneg _)))
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hS : TendstoInMeasure P S atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      unfold S X
      have hm (i : ℕ) := (s.law i).aemeasurable
      exact (by fun_prop : AEMeasurable _ P).aestronglyMeasurable
    · filter_upwards [hsupport,s.empiricalMean_tendsto_ae
        (f := fun d ↦ d^(α-2)) (by fun_prop)
        (distance_power_integrable ha h1 (by linarith))] with ω hw hlln
      let C := α*(a⁻¹)^α * 2 * |v|
      have hc : 0 ≤ C := by dsimp [C]; positivity
      have hlim := ((fractional_rate_ratio ha h1 h2).mul hlln).const_mul C
      simp only [zero_mul,mul_zero] at hlim
      apply squeeze_zero_norm' ?_ hlim
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      have hr : 0 < r n := Edge.scale_pos (edgeLaw ha (by linarith)) hn
      have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
      unfold S X empiricalMean
      rw [Real.norm_eq_abs,abs_div,abs_of_pos hr,← Finset.sum_sub_distrib]
      have hsum := Finset.abs_sum_le_sum_abs (s := Finset.range n)
        (f := fun i ↦ f (s.obs i ω+v/r n)-f (s.obs i ω))
      apply (div_le_div_of_nonneg_right hsum hr.le).trans
      simp only [smul_eq_mul]
      have hbound (i : ℕ) : |f (s.obs i ω+v/r n)-f (s.obs i ω)| ≤
          C/r n * (s.obs i ω)^(α-2) := by
        unfold f powerScore C
        rw [← mul_sub,abs_mul,abs_of_nonneg (by positivity : 0 ≤ α*(a⁻¹)^α)]
        have hh := power_increment_bound (h := v/r n) (q := α-1) (hw i)
          (by linarith) (by linarith)
        rw [abs_div,abs_of_pos hr,show α-1-1 = α-2 by ring] at hh
        apply (mul_le_mul_of_nonneg_left hh (by positivity)).trans_eq
        ring
      calc
        _ ≤ (∑ i ∈ Finset.range n, C/r n*(s.obs i ω)^(α-2))/r n :=
          div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ hbound i) hr.le
        _ = _ := by
          rw [← Finset.mul_sum]
          change (C/r n*∑ i ∈ Finset.range n, (s.obs i ω)^(α-2))/r n = C*((n:ℝ)/(r n)^2*((n:ℝ)⁻¹*∑ i ∈ Finset.range n,(s.obs i ω)^(α-2)))
          field_simp [hr.ne',hn'.ne']
  rw [tendstoInMeasure_iff_norm] at hS hcenter ⊢
  intro ε hε
  have hh := (hS (ε/2) (by linarith)).add (hcenter (ε/2) (by linarith))
  rw [zero_add] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t := _ ∪ _) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra! hn
  simp only [mem_union, mem_setOf_eq, not_or, not_le, sub_zero] at hn
  simp only [mem_setOf_eq,sub_zero] at hw
  have he : ((∑ i ∈ Finset.range n, f (s.obs i ω+v/r n))-
        (n:ℝ)*(∫ d,f d ∂distanceLaw a α))/r n =
        S n ω+(W n ω-(n:ℝ)*(∫ d,f d ∂distanceLaw a α)/r n) := by
    unfold S W X
    ring
  change ε ≤ ‖((∑ i ∈ Finset.range n, f (s.obs i ω+v/r n))-
        (n:ℝ)*(∫ d,f d ∂distanceLaw a α))/r n‖ at hw
  rw [he] at hw
  linarith [norm_add_le (S n ω) (W n ω-(n:ℝ)*(∫ d,f d ∂distanceLaw a α)/r n)]

/-- Known-endpoint GEV is exactly the Weibull log-location-scale law. -/
theorem weibull_law_eq_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    (LogLocScale.Weibull.law (!₂[α,a] : Nuisance)).map
      (fun y : LogLocScale.Positive ↦ (y : ℝ)) = distanceLaw a α := by
  let r : Nuisance := !₂[α,a]
  have hr : r ∈ LogLocScale.shapeScaleDomain := ⟨by change 0 < α; linarith,ha⟩
  change (LogLocScale.law Gumbel.loss true (LogLocScale.toLatent true r)).map _ = _
  rw [LogLocScale.law_map_coe_eq_withDensity, distance_density_one_le ha hα]
  apply Measure.ext
  intro S hS
  rw [withDensity_apply _ hS, Measure.restrict_restrict hS,withDensity_apply _ hS]
  rw [← lintegral_indicator hS, ← lintegral_indicator (hS.inter measurableSet_Ioi)]
  apply lintegral_congr
  intro d
  by_cases hd : 0 < d
  · by_cases hs : d ∈ S
    · rw [Set.indicator_of_mem (show d ∈ S ∩ Ioi 0 from ⟨hs,hd⟩),Set.indicator_of_mem hs]
      have he := LogLocScale.Weibull.logDensity_eq (y := ⟨d,hd⟩) hr
      have he' : LogLocScale.Weibull.logDensity ⟨d,hd⟩ r =
          Real.log (distanceDensity a α d) := by
        rw [he]
        have hl := log_distanceDensity_one_le (e := 0) (d := d) ha hα (by simpa using hd)
        rw [zero_add] at hl
        rw [hl]
        change Real.log α - Real.log d + α*Real.log (d/a) - (d/a)^α =
          Real.log α-α*Real.log a+(α-1)*Real.log (0+d)-((0+d)/a)^α
        rw [Real.log_div hd.ne' ha.ne',zero_add]
        ring
      have hpos : 0 < distanceDensity a α d := by
        rw [distanceDensity,ite_eq_left hd]
        unfold coefficient
        positivity
      have hx : LogLocScale.logDensity Gumbel.loss true ⟨d,hd⟩ (LogLocScale.toLatent true r) =
          LocScale.logDensity Gumbel.loss (LogLocScale.sign true * Real.log d) (LogLocScale.toLatent true r) - Real.log d := by
        rw [LogLocScale.logDensity,LogLocScale.symm_dataEquiv]
      rw [← hx,show LogLocScale.logDensity Gumbel.loss true ⟨d,hd⟩ (LogLocScale.toLatent true r) =
        LogLocScale.Weibull.logDensity ⟨d,hd⟩ r by rfl,he',Real.exp_log hpos]
    · rw [Set.indicator_of_notMem (fun h : d ∈ S ∩ Ioi 0 ↦ hs h.1),Set.indicator_of_notMem hs]
  · rw [Set.indicator_of_notMem (fun h : d ∈ S ∩ Ioi 0 ↦ hd h.2)]
    by_cases hs : d ∈ S
    · simp [Set.indicator_of_mem hs,distanceDensity,hd]
    · rw [Set.indicator_of_notMem hs]

theorem weibull_law_eq {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    (LogLocScale.Weibull.law (!₂[α,a] : Nuisance)).map
      (fun y : LogLocScale.Positive ↦ (y : ℝ)) = distanceLaw a α :=
  weibull_law_eq_one_le ha hα.le

/-- Latent maximum-Gumbel truth corresponding to the Weibull distance law. -/
@[expose] noncomputable def latentTruth (a α : ℝ) : Nuisance :=
  LogLocScale.toLatent true !₂[α,a]

theorem latentTruth_mem_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    latentTruth a α ∈ LocScale.domain :=
  (LogLocScale.toLatent_mem true _).mpr ⟨by change 0 < α; linarith,ha⟩

theorem latentTruth_mem {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    latentTruth a α ∈ LocScale.domain :=
  latentTruth_mem_one_le ha hα.le

theorem latentTruth_eq_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    latentTruth a α = !₂[-Real.log a,α⁻¹] := by
  unfold latentTruth LogLocScale.toLatent
  simp [show (0:ℝ) < α by linarith,ha,LogLocScale.sign]

theorem latentTruth_eq {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    latentTruth a α = !₂[-Real.log a,α⁻¹] :=
  latentTruth_eq_one_le ha hα.le

theorem latent_map_eq_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    (LocScale.law Gumbel.loss (latentTruth a α)).map (fun x ↦ Real.exp (-x)) =
      distanceLaw a α := by
  have h := weibull_law_eq_one_le ha hα
  change ((LocScale.law Gumbel.loss (latentTruth a α)).map
    (LogLocScale.dataEquiv true)).map (fun y : LogLocScale.Positive ↦ (y : ℝ)) = _ at h
  rw [Measure.map_map measurable_subtype_coe (LogLocScale.dataEquiv true).measurable] at h
  convert h using 2
  funext x
  simp [LogLocScale.coe_dataEquiv,LogLocScale.sign]

theorem latent_map_eq {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    (LocScale.law Gumbel.loss (latentTruth a α)).map (fun x ↦ Real.exp (-x)) =
      distanceLaw a α :=
  latent_map_eq_one_le ha hα.le

theorem latent_score_moments_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    ScoreMoments (LocScale.law Gumbel.loss (latentTruth a α))
      (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)))
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) :=
  (LocScale.scoreMoments_and_curvature Gumbel.contDiff_loss (latentTruth_mem_one_le ha hα)
    Gumbel.integrable_score_weight (fun z ↦ by rw [Gumbel.second_deriv]; positivity)
    (by rw [Gumbel.second_deriv]; positivity)).1

theorem latent_score_moments {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    ScoreMoments (LocScale.law Gumbel.loss (latentTruth a α))
      (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)))
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) :=
  latent_score_moments_one_le ha hα.le

/-- The projection of the physical-scale/shape score is an invertible
linear transform of the Gumbel source score. -/
theorem nuisance_projection_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α)
    (x : ℝ) (v : Nuisance) :
    ⟪nuisanceScore a α (Real.exp (-x)),v⟫ =
      ⟪LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)) x,
        (!₂[v 1,-α/a*v 0-Real.log a*v 1] : Nuisance)⟫ := by
  rw [latentTruth_eq_one_le ha hα]
  simp only [nuisanceScore,LocScale.sourceScore,LocScale.toSource,PiLp.inner_apply,
    Fin.sum_univ_two,RCLike.inner_apply,Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,
    inv_inv,Gumbel.deriv_loss,Real.log_div (Real.exp_ne_zero _) ha.ne',Real.log_exp]
  have he : (Real.exp (-x)/a)^α = Real.exp (-(α*x-(-Real.log a)/α⁻¹)) := by
    rw [Real.rpow_def_of_pos (div_pos (Real.exp_pos _) ha),Real.log_div (Real.exp_ne_zero _) ha.ne',
      Real.log_exp,div_inv_eq_mul]
    congr 1
    ring
  rw [he]
  simp only [starRingEnd_apply,star_trivial]; ring

theorem nuisance_projection {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (x : ℝ) (v : Nuisance) :
    ⟪nuisanceScore a α (Real.exp (-x)),v⟫ =
      ⟪LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)) x,
        (!₂[v 1,-α/a*v 0-Real.log a*v 1] : Nuisance)⟫ :=
  nuisance_projection_one_le ha hα.le x v

theorem nuisance_score_moments_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    ScoreMoments (distanceLaw a α) (nuisanceScore a α) (information a α) := by
  let Y := nuisanceScore a α
  let ν := distanceLaw a α
  let L := LocScale.law Gumbel.loss (latentTruth a α)
  let T (v : Nuisance) : Nuisance := !₂[v 1,-α/a*v 0-Real.log a*v 1]
  have hY : Measurable Y := by unfold Y nuisanceScore; fun_prop
  have hs := latent_score_moments_one_le ha hα
  have hmap : L.map (fun x ↦ Real.exp (-x)) = ν := latent_map_eq_one_le ha hα
  have hproj (v : Nuisance) : MemLp (fun d ↦ ⟪Y d,v⟫) 2 ν := by
    rw [← hmap, memLp_map_measure_iff (hY.inner measurable_const).aestronglyMeasurable (by fun_prop)]
    have hh : MemLp (fun x ↦ ⟪LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)) x,T v⟫) 2 L := hs.square_integrable (T v)
    exact (memLp_congr_ae (ae_of_all _ fun x ↦ (nuisance_projection_one_le ha hα x v).symm)).mp hh
  have hc (v : Nuisance) : (∫ d, ⟪Y d,v⟫ ∂ν) = 0 := by
    rw [← hmap,integral_map (by fun_prop) (hY.inner measurable_const).aestronglyMeasurable]
    simp_rw [Y,nuisance_projection_one_le ha hα]
    exact hs.centered (T v)
  have hcoord (i : Fin 2) : MemLp (fun d ↦ Y d i) 2 ν := by
    convert hproj (EuclideanSpace.single i 1) using 1
    funext d
    simp [EuclideanSpace.inner_single_right]
  have hquad (v : Nuisance) : ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α) v,v⟫ =
      ∫ d, ⟪Y d,v⟫^2 ∂ν := by
    have hi (i j : Fin 2) : Integrable (fun d ↦ Y d i * Y d j) ν :=
      memLp_one_iff_integrable.mp ((hcoord i).fun_mul (hcoord j))
    have hsum (i : Fin 2) : Integrable (fun d ↦ ∑ j, (Y d i*Y d j)*v j) ν :=
      integrable_finsetSum _ fun j _ ↦ (hi i j).mul_const _
    simp only [PiLp.inner_apply,RCLike.inner_apply,conj_trivial]
    have hop (i : Fin 2) : (Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α) v) i =
        ∑ j, (∫ d,Y d i*Y d j ∂ν)*v j :=
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i
    simp_rw [hop,← integral_mul_const,← integral_finsetSum _ (fun j _ ↦ (hi _ j).mul_const _),
      ← integral_const_mul,← integral_finsetSum _ (fun i _ ↦ (hsum i).const_mul _)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by simp [Fin.sum_univ_two]; ring
  have heq (v : Nuisance) : (∫ d, ⟪Y d,v⟫^2 ∂ν) =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) (T v),T v⟫ := by
    rw [← hmap,integral_map (by fun_prop) ((hY.inner measurable_const).pow_const 2).aestronglyMeasurable]
    simp_rw [Y,nuisance_projection_one_le ha hα]
    rw [← hs.variance,variance_eq_integral (hs.measurable_score.inner measurable_const).aemeasurable,hs.centered]
    simp only [sub_zero]
    rfl
  refine ⟨?_,hY,hproj,hc,?_⟩
  · rw [Matrix.posDef_iff_dotProduct_mulVec]
    refine ⟨?_,?_⟩
    · ext i j
      simp [information,Matrix.conjTranspose_apply,mul_comm]
    · intro w hw
      let v : Nuisance := WithLp.toLp 2 w
      have he : star w ⬝ᵥ (information a α *ᵥ w) =
          ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α) v,v⟫ := by
        simp only [PiLp.inner_apply,RCLike.inner_apply,dotProduct,conj_trivial,star_trivial]
        apply Finset.sum_congr rfl
        intro i _
        rw [show (Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α) v) i = _ from
          congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
      rw [he,hquad,heq]
      have ht : (T v).ofLp ≠ 0 := by
        intro h
        have h0 := congrFun h 0
        have h1 := congrFun h 1
        change v 1 = 0 at h0
        change -α/a*v 0-Real.log a*v 1 = 0 at h1
        rw [h0,mul_zero,sub_zero] at h1
        have hv0 := (mul_eq_zero.mp h1).resolve_left (div_ne_zero (neg_ne_zero.mpr (by linarith : α ≠ 0)) ha.ne')
        apply hw
        funext i
        fin_cases i
        · exact hv0
        · exact h0
      have hpos := (Matrix.posDef_iff_dotProduct_mulVec.mp hs.posDef).2 ht
      convert hpos using 1
      simp only [PiLp.inner_apply,RCLike.inner_apply,dotProduct,conj_trivial,star_trivial]
      apply Finset.sum_congr rfl
      intro i _
      rw [show (Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) (T v)) i = _ from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  · intro v
    change Var[fun d ↦ ⟪Y d,v⟫;ν] = _
    rw [variance_eq_integral (hY.inner measurable_const).aemeasurable,hc,hquad]
    simp only [sub_zero]

theorem nuisance_score_moments {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    ScoreMoments (distanceLaw a α) (nuisanceScore a α) (information a α) :=
  nuisance_score_moments_one_le ha hα.le

theorem nuisance_moments_one_le {a α : ℝ} (ha : 0 < a) (h1 : 1 ≤ α) :
    MemLp (nuisanceScore a α) 2 (distanceLaw a α) ∧
    (∫ d, nuisanceScore a α d ∂distanceLaw a α) = 0 ∧
    (information a α).PosDef := by
  have hs := nuisance_score_moments_one_le ha h1
  have hcoord (i : Fin 2) : MemLp (fun d ↦ nuisanceScore a α d i) 2 (distanceLaw a α) := by
    convert hs.square_integrable (EuclideanSpace.single i 1) using 1
    funext d
    simp [EuclideanSpace.inner_single_right]
  let := distanceLaw_probability (α := α) ha
  refine ⟨MemLp.of_eval_piLp hcoord,?_,hs.posDef⟩
  ext i
  rw [eval_integral_piLp (fun j ↦ (hcoord j).integrable one_le_two)]
  simpa [EuclideanSpace.inner_single_right] using hs.centered (EuclideanSpace.single i 1)

theorem nuisance_moments {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    MemLp (nuisanceScore a α) 2 (distanceLaw a α) ∧
    (∫ d, nuisanceScore a α d ∂distanceLaw a α) = 0 ∧
    (information a α).PosDef :=
  nuisance_moments_one_le ha h1.le

/-- The actual two-dimensional inverse-information score has the desired
Gaussian limit, with no moment assumptions left. -/
theorem nuisance_score_clt {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    TendstoInDistribution
      (fun n ω ↦ Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information a α)⁻¹) :=
  (nuisance_score_moments ha h1).inverse_information_clt s

/-- Exact score decomposition; the only non-edge remainder is the centered
power score. The expectation identity is isolated below. -/
theorem endpointScore_decomposition {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (n : ℕ) (ω : Ω) (v : ℝ) {r : ℝ} (hr : 0 < r)
    (hmean : (∫ d, powerScore a α d ∂distanceLaw a α) =
      (α-1)*(∫ d, d⁻¹ ∂distanceLaw a α)) :
    (∑ i ∈ Finset.range n,
      ((α-1)/(s.obs i ω+v/r)-powerScore a α (s.obs i ω+v/r)))/r =
      Edge.score (distanceLaw a α) α r n (fun i ↦ s.obs i ω) v -
      ((∑ i ∈ Finset.range n, powerScore a α (s.obs i ω+v/r))-
        (n:ℝ)*(∫ d, powerScore a α d ∂distanceLaw a α))/r := by
  unfold Edge.score
  rw [Finset.sum_sub_distrib, sub_div, hmean]
  have h (i : ℕ) :
      (α-1)/(s.obs i ω+v/r)/r = (α-1)*(r*s.obs i ω+v)⁻¹ := by
    have he : (s.obs i ω+v/r)*r = r*s.obs i ω+v := by field_simp <;> ring
    rw [div_div, he, div_eq_mul_inv]
  have hs : (∑ i ∈ Finset.range n, (α-1)/(s.obs i ω+v/r))/r =
      (α-1)*∑ i ∈ Finset.range n, (r*s.obs i ω+v)⁻¹ := by
    rw [Finset.sum_div, Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦ h i
  rw [hs]
  ring


end Asymptotics.Endpoint.GEV

end
