module

public import Asymptotics.Singular.SkewNormalExpectation
public import Asymptotics.Wald.BlocksEnvelope

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Chaining Asymptotics
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot)
open scoped ENNReal NNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

@[expose] noncomputable def logConstant : ℝ := log 2-log (sqrt (2*π))

theorem directLogDensity_formula (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    directLogDensity x p = logConstant-log (p 1)-((x-p 0)/p 1)^2/2+
      log (Φ (p 2*((x-p 0)/p 1))) := by
  have hσ : 0 < p 1 := hp
  let z := (x-p 0)/p 1
  have hnorm : 0 < sqrt (2*π) := sqrt_pos.mpr (by positivity)
  change log (2/p 1 * φ z * Φ (p 2*z)) = _
  rw [log_mul (mul_ne_zero (div_ne_zero two_ne_zero hσ.ne') (phi_pos _).ne') (cdf_pos _).ne',
    log_mul (div_ne_zero two_ne_zero hσ.ne') (phi_pos _).ne',log_div two_ne_zero hσ.ne',
    phi_formula,log_mul (div_ne_zero one_ne_zero hnorm.ne') (exp_ne_zero _),
    log_div one_ne_zero hnorm.ne',log_exp,log_one]
  unfold logConstant z
  ring

theorem directLogDensity_upper (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    directLogDensity x p ≤ logConstant-log (p 1)-((x-p 0)/p 1)^2/2 := by
  rw [directLogDensity_formula x hp]
  exact add_le_of_nonpos_right (log_nonpos (cdf_pos _).le (cdf_lt_one _).le)

theorem directLogDensity_measurable (p : V) : Measurable (fun x ↦ directLogDensity x p) := by
  unfold directLogDensity density
  have hz : Continuous (fun x : ℝ ↦ (x-p 0)/p 1) :=
    (continuous_id.sub continuous_const).div_const _
  exact (((continuous_const (y := 2/p 1)).mul (phi_continuous.comp hz)).mul
    (cdf_continuous.comp ((continuous_const (y := p 2)).mul hz))).measurable.log

theorem directLogDensity_continuousOn (x : ℝ) : ContinuousOn (directLogDensity x) directDomain := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  have hz : ContinuousOn (fun p : V ↦ (x-p 0)/p 1) directDomain :=
    (continuous_const.sub (hc 0)).continuousOn.div (hc 1).continuousOn
      (fun p hp ↦ (show 0 < p 1 from hp).ne')
  have hd : ContinuousOn (density x) directDomain := by
    unfold density
    exact ((continuousOn_const.div (hc 1).continuousOn
      (fun p hp ↦ (show 0 < p 1 from hp).ne')).mul (phi_continuous.comp_continuousOn hz)).mul
      (cdf_continuous.comp_continuousOn ((hc 2).continuousOn.mul hz))
  exact hd.log (fun p hp ↦ (density_pos x hp).ne')

/-- The Mills bound yields a quadratic absolute log-CDF envelope. -/
theorem logCDF_abs_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ u, |log (Φ u)| ≤ C*(1+|u|)^2 := by
  obtain ⟨A,hA,hM⟩ := millsRatio_linear_bound
  let C := A+|log (Φ 0)|
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro u
  have hd (v : ℝ) : HasDerivAt (fun v ↦ log (Φ v)) (millsRatio v) v :=
    (cdf_hasDerivAt v).log (cdf_pos v).ne'
  have hB (v : ℝ) (hv : v ∈ uIcc 0 u) : ‖deriv (fun v ↦ log (Φ v)) v‖ ≤ A*(1+|u|) := by
    rw [(hd v).deriv,Real.norm_eq_abs]
    have h := abs_sub_left_of_mem_uIcc hv
    have h' : |v| ≤ |u| := by simpa using h
    exact (hM v).trans (mul_le_mul_of_nonneg_left (by linarith) hA.le)
  have hh := (convex_uIcc 0 u).norm_image_sub_le_of_norm_deriv_le
    (fun v _ ↦ (hd v).differentiableAt) hB left_mem_uIcc right_mem_uIcc
  rw [Real.norm_eq_abs,Real.norm_eq_abs,sub_zero] at hh
  have hF : 1 ≤ (1+|u|) := le_add_of_nonneg_right (abs_nonneg _)
  have hF2 : 1 ≤ (1+|u|)^2 := one_le_pow₀ hF
  calc
    _ ≤ |log (Φ u)-log (Φ 0)|+|log (Φ 0)| := by
      have he := abs_add_le (log (Φ u)-log (Φ 0)) (log (Φ 0))
      rwa [sub_add_cancel] at he
    _ ≤ A*(1+|u|)*|u| + |log (Φ 0)| := add_le_add hh le_rfl
    _ ≤ C*(1+|u|)^2 := by
      have h1 := mul_le_mul_of_nonneg_left (show |u| ≤ 1+|u| by linarith) (show 0 ≤ A*(1+|u|) by positivity)
      have h2 := mul_le_mul_of_nonneg_left hF2 (abs_nonneg (log (Φ 0)))
      dsimp [C]; nlinarith only [h1,h2]

theorem directLogDensity_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ directLogDensity x p) N0 := by
  obtain ⟨C,hC,hlog⟩ := logCDF_abs_bound
  let z (x : ℝ) := (x-p 0)/p 1
  let u (x : ℝ) := p 2*z x
  have hz : MemLp z 2 N0 := by
    simpa only [z,div_eq_mul_inv,Pi.sub_apply,id_eq] using
      ((IsGaussian.memLp_two_id (μ := N0)).sub (memLp_const (p 0))).mul_const (p 1)⁻¹
  have hu : MemLp u 2 N0 := by
    convert hz.const_smul (p 2) using 1
  have hz2 := (memLp_two_iff_integrable_sq hz.aestronglyMeasurable).mp hz
  have hu' : MemLp (fun x ↦ 1+|u x|) 2 N0 := (memLp_const (1:ℝ)).add hu.norm
  have hu2 := (memLp_two_iff_integrable_sq hu'.aestronglyMeasurable).mp hu'
  have hI : Integrable (fun x ↦ |logConstant-log (p 1)| + z x^2/2 + C*(1+|u x|)^2) N0 :=
    ((integrable_const _).add (hz2.div_const 2)).add (hu2.const_mul C)
  refine hI.mono' (directLogDensity_measurable p).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_eq_abs,directLogDensity_formula x hp]
  change |logConstant-log (p 1)-z x^2/2+log (Φ (u x))| ≤ _
  calc
    _ ≤ (|logConstant-log (p 1)|+|z x^2/2|)+|log (Φ (u x))| :=
      (abs_add_le _ _).trans (add_le_add (abs_sub _ _) le_rfl)
    _ ≤ _ := by
      rw [abs_of_nonneg (by positivity : 0 ≤ z x^2/2)]
      exact add_le_add le_rfl (hlog _)

private theorem bounded_quad_coeffs {a d e C : ℝ}
    (h : ∀ t : ℝ, 0 ≤ t → |a*t^2+d*t+e| ≤ C) : a = 0 ∧ d = 0 := by
  have ha (t : ℝ) (ht : 0 ≤ t) : |2*a| * t^2 ≤ 4*C := by
    have he : 2*a*t^2 = (a*(2*t)^2+d*(2*t)+e)-2*(a*t^2+d*t+e)+(a*0^2+d*0+e) := by ring
    have hh : |2*a*t^2| ≤ 4*C := by
      rw [he]
      calc
        _ ≤ |(a*(2*t)^2+d*(2*t)+e)-2*(a*t^2+d*t+e)| + |a*0^2+d*0+e| := abs_add_le _ _
        _ ≤ |a*(2*t)^2+d*(2*t)+e| + |2*(a*t^2+d*t+e)| + |a*0^2+d*0+e| :=
          add_le_add (abs_sub _ _) le_rfl
        _ ≤ _ := by
          rw [abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
          linarith [h (2*t) (by positivity),h t ht,h 0 le_rfl]
    simpa [abs_mul,abs_of_nonneg (sq_nonneg t)] using hh
  have hA : a = 0 := by
    by_contra ha0
    have hapos : 0 < |2*a| := abs_pos.mpr (mul_ne_zero two_ne_zero ha0)
    obtain ⟨t,ht⟩ := exists_gt (max 1 (4*C/|2*a|))
    have ht1 : 1 < t := (le_max_left _ _).trans_lt ht
    have ht2 : 4*C/|2*a| < t := (le_max_right _ _).trans_lt ht
    have hbig := (div_lt_iff₀ hapos).mp ht2
    have hs : t ≤ t^2 := by nlinarith
    have hmul := mul_le_mul_of_nonneg_left hs hapos.le
    have hbound := ha t (by linarith)
    nlinarith
  refine ⟨hA,?_⟩
  by_contra hd
  have hdpos : 0 < |d| := abs_pos.mpr hd
  obtain ⟨t,ht⟩ := exists_gt (max 0 (2*C/|d|))
  have ht0 : 0 < t := (le_max_left _ _).trans_lt ht
  have ht2 : 2*C/|d| < t := (le_max_right _ _).trans_lt ht
  have hbig := (div_lt_iff₀ hdpos).mp ht2
  have h1 := h t ht0.le
  have h0 := h 0 le_rfl
  simp [hA] at h1 h0
  have hh : |d*t| ≤ |d*t+e|+|e| := by
    simpa using abs_sub (d*t+e) e
  rw [abs_mul,abs_of_pos ht0] at hh
  nlinarith

/-- Identifiability at normal truth. On the favourable half-line the
CDF factor lies between 1/2 and 1, so the Gaussian quadratic must have
zero linear and quadratic coefficients. -/
theorem density_identifiable {p : V} (hp : p ∈ directDomain)
    (he : ∀ x, density x p = φ x) : p = truth := by
  let ξ := p 0
  let ω := p 1
  let α := p 2
  have hω : 0 < ω := hp
  have heq (z : ℝ) : log (2*Φ (α*z)) =
      log ω+z^2/2-(ξ+ω*z)^2/2 := by
    have h := congrArg log (he (ξ+ω*z))
    change directLogDensity (ξ+ω*z) p = log (φ (ξ+ω*z)) at h
    rw [directLogDensity_formula _ hp,phi_formula,
      log_mul (div_ne_zero one_ne_zero (sqrt_pos.mpr (by positivity)).ne') (exp_ne_zero _),
      log_div one_ne_zero (sqrt_pos.mpr (by positivity)).ne',log_one,log_exp] at h
    have hz : (ξ+ω*z-p 0)/p 1 = z := by
      change (ξ+ω*z-ξ)/ω = z
      field_simp [hω.ne']
      ring
    rw [hz] at h
    rw [log_mul two_ne_zero (cdf_pos _).ne']
    unfold logConstant at h
    linarith
  let s : ℝ := if 0 ≤ α then 1 else -1
  have hs : s^2 = 1 := by by_cases h : 0 ≤ α <;> simp [s,h]
  have hαs : 0 ≤ α*s := by by_cases h : 0 ≤ α <;> simp [s,h] <;> linarith
  have hbound (t : ℝ) (ht : 0 ≤ t) :
      |((1-ω^2)/2)*t^2+(-ξ*ω*s)*t+(log ω-ξ^2/2)| ≤ log 2 := by
    have hz : 0 ≤ α*(s*t) := by rw [← mul_assoc]; positivity
    have hΦ : 1/2 ≤ Φ (α*(s*t)) := cdf_zero ▸ cdf_strictMono.monotone hz
    have h1 : 0 ≤ log (2*Φ (α*(s*t))) := log_nonneg (by linarith)
    have h2 : log (2*Φ (α*(s*t))) ≤ log 2 :=
      log_le_log (by positivity [cdf_pos]) (by linarith [(cdf_lt_one (α*(s*t))).le])
    have hh := heq (s*t)
    have hpoly : ((1-ω^2)/2)*t^2+(-ξ*ω*s)*t+(log ω-ξ^2/2) =
        log ω+(s*t)^2/2-(ξ+ω*(s*t))^2/2 := by
      ring_nf
      rw [hs]
      ring
    rw [hpoly,← hh,abs_of_nonneg h1]
    exact h2
  obtain ⟨hA,hB⟩ := bounded_quad_coeffs hbound
  have hω1 : ω = 1 := by nlinarith
  have hsne : s ≠ 0 := by intro h; simp [h] at hs
  have hξ : ξ = 0 := by
    rw [hω1,mul_one,mul_eq_zero] at hB
    exact neg_eq_zero.mp (hB.resolve_right hsne)
  have ha : α = 0 := by
    have hh := heq 1
    rw [hω1,hξ] at hh
    have hh0 : log (2*Φ α) = 0 := by
      simpa only [mul_one,log_one,one_pow,zero_add,sub_self] using hh
    have h := congrArg exp hh0
    rw [exp_log (mul_pos two_pos (cdf_pos _)),exp_zero] at h
    have hp : Φ α = Φ 0 := by rw [cdf_zero]; linarith
    exact cdf_strictMono.injective hp
  ext i
  fin_cases i
  · exact hξ
  · exact hω1
  · exact ha


theorem normal_positive_open {U : Set ℝ} (ho : IsOpen U) (hn : U.Nonempty) :
    0 < N0 U := by
  by_contra h
  have hz : N0 U = 0 := le_zero_iff.mp (le_of_not_gt h)
  have hv : volume U = 0 := gaussianReal_absolutelyContinuous' 0 one_ne_zero hz
  exact (ho.measure_pos volume hn).ne' hv

theorem directLogDensity_truth (x : ℝ) : directLogDensity x truth = log (φ x) := by
  rw [directLogDensity,directDensity_truth]

theorem directLogDensity_truth_formula (x : ℝ) :
    directLogDensity x truth = -log (sqrt (2*π))-x^2/2 := by
  rw [directLogDensity_truth,phi_formula,log_mul (div_ne_zero one_ne_zero
    (sqrt_pos.mpr (by positivity)).ne') (exp_ne_zero _),
    log_div one_ne_zero (sqrt_pos.mpr (by positivity)).ne',log_one,log_exp]
  ring

theorem direct_truth_mem : truth ∈ directDomain := by simp [truth,directDomain]

/-- Strict population separation at normal truth, using actual density
normalization and identifiability. -/
theorem direct_expected_gap {p : V} (hp : p ∈ directDomain) (hne : p ≠ truth) :
    (∫ x, directLogDensity x p ∂N0) < ∫ x, directLogDensity x truth ∂N0 := by
  let r (x : ℝ) := density x p/φ x
  let l (x : ℝ) := directLogDensity x p-directLogDensity x truth
  let D (x : ℝ) := r x-1-l x
  have hrpos (x : ℝ) : 0 < r x := div_pos (density_pos x hp) (phi_pos x)
  have hl (x : ℝ) : l x = log (r x) := by
    unfold l r
    rw [directLogDensity_truth,directLogDensity,log_div (density_pos x hp).ne' (phi_pos x).ne']
  have hR : (∫ x, r x ∂N0) = 1 := by
    rw [integral_gaussianReal_eq_integral_smul one_ne_zero]
    have he (x : ℝ) : gaussianPDFReal 0 1 x • r x = density x p := by
      change φ x*(density x p/φ x) = _
      field_simp [(phi_pos x).ne']
    simp_rw [he]
    exact density_integral hp
  have hRi : Integrable r N0 := by
    by_contra h
    rw [integral_undef h] at hR
    norm_num at hR
  have hli : Integrable l N0 :=
    (directLogDensity_integrable hp).sub (directLogDensity_integrable direct_truth_mem)
  have hDi : Integrable D N0 := (hRi.sub (integrable_const _)).sub hli
  have hDnon (x : ℝ) : 0 ≤ D x := by
    dsimp [D]
    rw [hl]
    linarith [log_le_sub_one_of_pos (hrpos x)]
  have hx : ∃ x, r x ≠ 1 := by
    by_contra hn
    push Not at hn
    apply hne
    apply density_identifiable hp
    intro x
    exact (div_eq_iff (phi_pos x).ne').mp (hn x) |>.trans (one_mul _)
  obtain ⟨x,hx⟩ := hx
  have hDx : 0 < D x := by
    dsimp [D]
    rw [hl]
    linarith [log_lt_sub_one_of_pos (hrpos x) hx]
  have hdc : Continuous (fun x ↦ density x p) := by
    unfold density
    have hz : Continuous (fun x : ℝ ↦ (x-p 0)/p 1) :=
      (continuous_id.sub continuous_const).div_const _
    exact ((continuous_const (y := 2/p 1)).mul (phi_continuous.comp hz)).mul
      (cdf_continuous.comp ((continuous_const (y := p 2)).mul hz))
  have hrc : Continuous r := hdc.div phi_continuous (fun x ↦ (phi_pos x).ne')
  have hDc : Continuous D := by
    have hlog : Continuous l := by
      have he : l = fun x ↦ log (r x) := funext hl
      rw [he]
      exact hrc.log (fun x ↦ (hrpos x).ne')
    exact (hrc.sub continuous_const).sub hlog
  let U : Set ℝ := {x | 0 < D x}
  have hU := normal_positive_open (U := U) (isOpen_lt continuous_const hDc) ⟨x,hDx⟩
  have hs : U ⊆ Function.support D := fun x hx ↦ ne_of_gt hx
  have hpos := (integral_pos_iff_support_of_nonneg hDnon hDi).mpr (hU.trans_le (measure_mono hs))
  change 0 < ∫ x, r x-1-l x ∂N0 at hpos
  have h1 : Integrable (fun x ↦ r x-1) N0 := hRi.sub (integrable_const _)
  rw [integral_sub h1 hli,integral_sub hRi (integrable_const (1:ℝ)),hR,integral_const] at hpos
  simp [Measure.real] at hpos
  change (∫ x, directLogDensity x p-directLogDensity x truth ∂N0) < 0 at hpos
  rw [integral_sub (directLogDensity_integrable hp) (directLogDensity_integrable direct_truth_mem)] at hpos
  linarith


section Empirical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P N0)

private theorem avg_add (f g : ℝ → ℝ) (n : ℕ) (w : Ω) :
    empiricalMean sample (fun x ↦ f x+g x) n w =
      empiricalMean sample f n w+empiricalMean sample g n w := by
  simp [empiricalMean,Finset.sum_add_distrib,smul_eq_mul,mul_add]

private theorem avg_const_mul (a : ℝ) (f : ℝ → ℝ) (n : ℕ) (w : Ω) :
    empiricalMean sample (fun x ↦ a*f x) n w = a*empiricalMean sample f n w := by
  simp [empiricalMean,← Finset.mul_sum,smul_eq_mul]
  ring

private theorem avg_const (a : ℝ) {n : ℕ} (hn : 0 < n) (w : Ω) :
    empiricalMean sample (fun _ : ℝ ↦ a) n w = a := by
  simp [empiricalMean,smul_eq_mul,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']

private theorem avg_mono (f g : ℝ → ℝ) (n : ℕ) (w : Ω) (h : ∀ x, f x ≤ g x) :
    empiricalMean sample f n w ≤ empiricalMean sample g n w :=
  smul_le_smul_of_nonneg_left (Finset.sum_le_sum fun _ _ ↦ h _) (by positivity : 0 ≤ (n:ℝ)⁻¹)

@[expose] noncomputable def averageLog (n : ℕ) (w : Ω) (p : V) : ℝ :=
  empiricalMean sample (fun x ↦ directLogDensity x p) n w

private theorem averageLog_formula {n : ℕ} (hn : 0 < n) (w : Ω) {p : V}
    (hp : p ∈ directDomain) :
    let m := empiricalMean sample id n w
    let q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
    averageLog sample n w p = logConstant-log (p 1) -
      (q-m^2+(m-p 0)^2)/(2*(p 1)^2) +
      empiricalMean sample (fun x ↦ log (Φ (p 2*((x-p 0)/p 1)))) n w := by
  let ξ := p 0
  let ω := p 1
  have hω : 0 < ω := hp
  let M := empiricalMean sample id n w
  let Q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  let L (x : ℝ) := log (Φ (p 2*((x-p 0)/p 1)))
  have he (x : ℝ) : directLogDensity x p =
      (logConstant-log ω-ξ^2/(2*ω^2)) + (-(1/(2*ω^2))*x^2 + (ξ/ω^2*x + L x)) := by
    rw [directLogDensity_formula x hp]
    dsimp [ξ,ω,L]
    field_simp [hω.ne']
    ring
  unfold averageLog
  simp_rw [he,avg_add,avg_const sample _ hn,avg_const_mul]
  have hlin : empiricalMean sample (fun x : ℝ ↦ ξ/ω^2*x) n w = (ξ/ω^2)*M :=
    avg_const_mul sample (ξ/ω^2) id n w
  rw [hlin]
  change logConstant-log ω-ξ^2/(2*ω^2) + (-(1/(2*ω^2))*Q + ((ξ/ω^2)*M + empiricalMean sample L n w)) =
    logConstant-log ω-(Q-M^2+(M-ξ)^2)/(2*ω^2)+empiricalMean sample L n w
  ring

private theorem averageLog_truth {n : ℕ} (hn : 0 < n) (w : Ω) :
    averageLog sample n w truth =
      -log (sqrt (2*π)) - empiricalMean sample (fun x : ℝ ↦ x^2) n w/2 := by
  have he (x : ℝ) : directLogDensity x truth = -log (sqrt (2*π)) + (-1/2:ℝ)*x^2 := by
    rw [directLogDensity_truth_formula]; ring
  unfold averageLog
  simp_rw [he,avg_add,avg_const sample _ hn,avg_const_mul]
  ring

@[expose] noncomputable def meanEvent (n : ℕ) (w : Ω) : Prop :=
  |empiricalMean sample id n w| ≤ 1/2 ∧
    3/4 ≤ empiricalMean sample (fun x : ℝ ↦ x^2) n w ∧
    empiricalMean sample (fun x : ℝ ↦ x^2) n w ≤ 2

end Empirical

@[expose] noncomputable def confC : ℝ := log 2+1
@[expose] noncomputable def confa : ℝ := (8+confC)⁻¹
@[expose] noncomputable def confA : ℝ := exp confC
@[expose] noncomputable def confL : ℝ := 2+2*confA^2*(confC-log confa)

theorem confC_pos : 0 < confC := by unfold confC; linarith [log_pos (by norm_num : (1:ℝ) < 2)]
theorem confa_pos : 0 < confa := by unfold confa; positivity [confC_pos]
theorem confA_pos : 0 < confA := exp_pos _
theorem confa_le_one : confa ≤ 1 := by
  unfold confa
  rw [inv_le_one₀ (by positivity [confC_pos])]
  linarith [confC_pos]
theorem one_le_confA : 1 ≤ confA := one_le_exp_iff.mpr confC_pos.le
theorem confL_pos : 0 < confL := by
  unfold confL
  have h := log_nonpos confa_pos.le confa_le_one
  positivity [confC_pos,show 0 < confC-log confa by linarith]

/-- Deterministic nuisance confinement of the competitive set, from the
Gaussian quadratic envelope and the sample mean and variance. -/
theorem nuisance_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P N0) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hdata : meanEvent sample n w) {p : V} (hp : p ∈ directDomain)
    (hcomp : averageLog sample n w truth ≤ averageLog sample n w p) :
    confa ≤ p 1 ∧ p 1 ≤ confA ∧ |p 0| ≤ confL := by
  let m := empiricalMean sample id n w
  let q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  let ξ := p 0
  let ω := p 1
  have hω : 0 < ω := hp
  have hm : |m| ≤ 1/2 := hdata.1
  have hq : 3/4 ≤ q := hdata.2.1
  have hq' : q ≤ 2 := hdata.2.2
  have hm2 : m^2 ≤ 1/4 := by
    have hh := pow_le_pow_left₀ (abs_nonneg _) hm 2
    rw [sq_abs] at hh
    nlinarith
  have hv : 1/2 ≤ q-m^2 := by linarith
  have hlog : empiricalMean sample (fun x ↦ log (Φ (p 2*((x-p 0)/p 1)))) n w ≤ 0 := by
    have h := avg_mono sample (fun x ↦ log (Φ (p 2*((x-p 0)/p 1)))) (fun _ ↦ (0:ℝ)) n w
      (fun x ↦ log_nonpos (cdf_pos _).le (cdf_lt_one _).le)
    rwa [avg_const sample 0 hn w] at h
  rw [averageLog_truth sample hn w,averageLog_formula sample hn w hp] at hcomp
  dsimp only at hcomp
  change -log (sqrt (2*π))-q/2 ≤
    logConstant-log ω-(q-m^2+(m-ξ)^2)/(2*ω^2)+_ at hcomp
  have hbase : log ω+(q-m^2+(m-ξ)^2)/(2*ω^2) ≤ confC := by
    unfold logConstant at hcomp
    unfold confC
    linarith
  have hden : 0 < 2*ω^2 := by positivity
  have hqquad : 0 ≤ (q-m^2+(m-ξ)^2)/(2*ω^2) :=
    div_nonneg (by linarith [sq_nonneg (m-ξ)]) hden.le
  have hωA : ω ≤ confA := by
    unfold confA
    rw [← exp_log hω]
    exact exp_le_exp.mpr (by linarith)
  have hωa : confa ≤ ω := by
    by_contra h
    have h' : ω < confa := lt_of_not_ge h
    have hu : 8+confC < ω⁻¹ := by
      unfold confa at h'
      rw [← one_div] at h' ⊢
      apply (lt_div_iff₀ hω).mpr
      simpa [mul_comm] using (lt_div_iff₀ (by positivity [confC_pos] : 0 < 8+confC)).mp h'
    have h1 : (1/2:ℝ)/(2*ω^2) ≤ (q-m^2+(m-ξ)^2)/(2*ω^2) :=
      div_le_div_of_nonneg_right (by linarith [sq_nonneg (m-ξ)]) hden.le
    have h2 : log ω + (1/2:ℝ)/(2*ω^2) ≤ confC := by linarith
    have h3 := log_le_sub_one_of_pos (inv_pos.mpr hω)
    rw [log_inv] at h3
    have he : (1/2:ℝ)/(2*ω^2) = (ω⁻¹)^2/4 := by ring
    rw [he] at h2
    have h4 : 8 ≤ ω⁻¹ := by linarith [confC_pos]
    have h5 := mul_le_mul_of_nonneg_right h4 (inv_pos.mpr hω).le
    nlinarith
  have hl : log confa ≤ log ω := log_le_log confa_pos hωa
  have hgap : 0 ≤ confC-log confa := by
    linarith [confC_pos,log_nonpos confa_pos.le confa_le_one]
  have hqbound : (m-ξ)^2/(2*ω^2) ≤ confC-log confa := by
    have hh : (m-ξ)^2/(2*ω^2) ≤ (q-m^2+(m-ξ)^2)/(2*ω^2) :=
      div_le_div_of_nonneg_right (by linarith) hden.le
    linarith
  have hsq := (div_le_iff₀ hden).mp hqbound
  have hω2 := pow_le_pow_left₀ hω.le hωA 2
  have hmul := mul_le_mul_of_nonneg_left hω2 (show 0 ≤ 2*(confC-log confa) by positivity)
  have hξsq : (m-ξ)^2 ≤ 2*confA^2*(confC-log confa) := by nlinarith
  refine ⟨hωa,hωA,?_⟩
  unfold confL
  have htriangle : |ξ| ≤ |m| + |m-ξ| := by
    have h := abs_sub m (m-ξ)
    rw [show m-(m-ξ) = ξ by ring] at h
    exact h
  have hξ : |m-ξ| ≤ 1+(m-ξ)^2 := by nlinarith [sq_abs (m-ξ),sq_nonneg (|m-ξ|-1/2)]
  linarith


@[expose] noncomputable def leftTail : ℝ → ℝ := (Iio (-confL-1)).indicator (fun _ ↦ 1)
@[expose] noncomputable def rightTail : ℝ → ℝ := (Ioi (confL+1)).indicator (fun _ ↦ 1)
@[expose] noncomputable def tailMass : ℝ :=
  min (∫ x, leftTail x ∂N0) (∫ x, rightTail x ∂N0)/2

theorem leftTail_measurable : Measurable leftTail := measurable_const.indicator measurableSet_Iio
theorem rightTail_measurable : Measurable rightTail := measurable_const.indicator measurableSet_Ioi
theorem leftTail_integrable : Integrable leftTail N0 := (integrable_const _).indicator measurableSet_Iio
theorem rightTail_integrable : Integrable rightTail N0 := (integrable_const _).indicator measurableSet_Ioi

theorem leftTail_pos : 0 < ∫ x, leftTail x ∂N0 := by
  unfold leftTail
  rw [integral_indicator measurableSet_Iio,integral_const,smul_eq_mul,mul_one]
  change 0 < (((N0).restrict (Iio (-confL-1))) Set.univ).toReal
  rw [Measure.restrict_apply_univ]
  exact ENNReal.toReal_pos (normal_positive_open isOpen_Iio nonempty_Iio).ne' (by simp)
theorem rightTail_pos : 0 < ∫ x, rightTail x ∂N0 := by
  unfold rightTail
  rw [integral_indicator measurableSet_Ioi,integral_const,smul_eq_mul,mul_one]
  change 0 < (((N0).restrict (Ioi (confL+1))) Set.univ).toReal
  rw [Measure.restrict_apply_univ]
  exact ENNReal.toReal_pos (normal_positive_open isOpen_Ioi nonempty_Ioi).ne' (by simp)
theorem tailMass_pos : 0 < tailMass := by unfold tailMass; positivity [leftTail_pos,rightTail_pos]

theorem shape_cutoff :
    ∃ M > (0:ℝ), ∀ a > M, tailMass*log (Φ (-a/confA)) < log confa-confC := by
  let D := (log confa-confC)/tailMass
  have hlim : Tendsto (fun a : ℝ ↦ Φ (-a/confA)) atTop (𝓝 0) := by
    have ha : Tendsto (fun a : ℝ ↦ a/confA) atTop atTop := by
      simpa [div_eq_mul_inv] using (tendsto_id.atTop_mul_const (inv_pos.mpr confA_pos))
    have hb : Tendsto (fun a : ℝ ↦ -(a/confA)) atTop atBot := tendsto_neg_atTop_atBot.comp ha
    exact cdf_atBot.comp (by simpa [neg_div] using hb)
  obtain ⟨r,hr⟩ := eventually_atTop.mp (hlim.eventually (Iio_mem_nhds (exp_pos D)))
  refine ⟨max 1 r,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro a ha
  have hΦ := hr a (ha.le.trans' (le_max_right _ _))
  have hlog : log (Φ (-a/confA)) < D := by
    rw [← log_exp D]
    exact log_lt_log (cdf_pos _) hΦ
  have hh := mul_lt_mul_of_pos_left hlog tailMass_pos
  dsimp [D] at hh
  rwa [mul_div_cancel₀ _ tailMass_pos.ne'] at hh

/-- The two empirical wrong-side tail fractions exclude both large
shapes, after the nuisance rectangle has been obtained. -/
theorem shape_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P N0) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hdata : meanEvent sample n w)
    (hleft : tailMass ≤ empiricalMean sample leftTail n w)
    (hright : tailMass ≤ empiricalMean sample rightTail n w)
    {p : V} (hp : p ∈ directDomain)
    (hcomp : averageLog sample n w truth ≤ averageLog sample n w p)
    {M : ℝ} (hM : ∀ a > M, tailMass*log (Φ (-a/confA)) < log confa-confC) :
    |p 2| ≤ M := by
  have ⟨ha,hA,hL⟩ := nuisance_confinement sample hn w hdata hp hcomp
  let f (x : ℝ) := log (Φ (p 2*((x-p 0)/p 1)))
  let c := log (Φ (- |p 2| /confA))
  have hc : c ≤ 0 := log_nonpos (cdf_pos _).le (cdf_lt_one _).le
  have hω : 0 < p 1 := hp
  have hpoint (x : ℝ) : f x ≤ c * (if 0 ≤ p 2 then leftTail x else rightTail x) := by
    by_cases hsign : 0 ≤ p 2
    · rw [ite_eq_left hsign]
      by_cases hx : x ∈ Iio (-confL-1)
      · have hx' : x < -confL-1 := hx
        have hξ : -confL ≤ p 0 := (abs_le.mp hL).1
        have hz : (x-p 0)/p 1 ≤ -1/confA := by
          apply (div_le_iff₀ hω).mpr
          have h' : p 1/confA ≤ 1 := (div_le_iff₀ confA_pos).mpr (by simpa using hA)
          rw [neg_div]
          linarith [show -(1/confA)*p 1 = -(p 1/confA) by ring]
        have hu : p 2*((x-p 0)/p 1) ≤ - |p 2| /confA := by
          rw [abs_of_nonneg hsign]
          have h := mul_le_mul_of_nonneg_left hz hsign
          convert h using 1 <;> ring
        simp only [leftTail,indicator_of_mem hx,mul_one]
        exact log_le_log (cdf_pos _) (cdf_strictMono.monotone hu)
      · simp only [leftTail,indicator_of_notMem hx,mul_zero]
        exact log_nonpos (cdf_pos _).le (cdf_lt_one _).le
    · rw [ite_eq_right hsign]
      have hsign' : p 2 ≤ 0 := le_of_lt (lt_of_not_ge hsign)
      by_cases hx : x ∈ Ioi (confL+1)
      · have hx' : confL+1 < x := hx
        have hξ : p 0 ≤ confL := (abs_le.mp hL).2
        have hz : 1/confA ≤ (x-p 0)/p 1 := by
          apply (le_div_iff₀ hω).mpr
          have h' : p 1/confA ≤ 1 := (div_le_iff₀ confA_pos).mpr (by simpa using hA)
          linarith [show (1/confA)*p 1 = p 1/confA by ring]
        have hu : p 2*((x-p 0)/p 1) ≤ - |p 2| /confA := by
          rw [abs_of_nonpos hsign',neg_neg]
          have h := mul_le_mul_of_nonpos_left hz hsign'
          convert h using 1 <;> ring
        simp only [rightTail,indicator_of_mem hx,mul_one]
        exact log_le_log (cdf_pos _) (cdf_strictMono.monotone hu)
      · simp only [rightTail,indicator_of_notMem hx,mul_zero]
        exact log_nonpos (cdf_pos _).le (cdf_lt_one _).le
  have havg : empiricalMean sample f n w ≤ tailMass*c := by
    have h := avg_mono sample f (fun x ↦ c * (if 0 ≤ p 2 then leftTail x else rightTail x)) n w hpoint
    rw [avg_const_mul] at h
    by_cases hsign : 0 ≤ p 2
    · simp only [hsign,ite_true] at h
      exact h.trans (by rw [mul_comm tailMass c]; exact mul_le_mul_of_nonpos_left hleft hc)
    · simp only [hsign,ite_false] at h
      exact h.trans (by rw [mul_comm tailMass c]; exact mul_le_mul_of_nonpos_left hright hc)
  let m := empiricalMean sample id n w
  let q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  have hm : m^2 ≤ 1/4 := by
    have hh := pow_le_pow_left₀ (abs_nonneg _) hdata.1 2
    change |m| ^ 2 ≤ _ at hh
    rw [sq_abs] at hh
    nlinarith
  have hq : 3/4 ≤ q := hdata.2.1
  have hq' : q ≤ 2 := hdata.2.2
  have hn : 0 ≤ (q-m^2+(m-p 0)^2)/(2*(p 1)^2) := by
    apply div_nonneg (by linarith [sq_nonneg (m-p 0)]) (by positivity)
  rw [averageLog_truth sample (by assumption) w,averageLog_formula sample (by assumption) w hp] at hcomp
  dsimp only at hcomp
  change -log (sqrt (2*π))-q/2 ≤ logConstant-log (p 1)-
    (q-m^2+(m-p 0)^2)/(2*(p 1)^2)+empiricalMean sample f n w at hcomp
  have hl := log_le_log confa_pos ha
  by_contra hbad
  have hb := hM (|p 2|) (lt_of_not_ge hbad)
  change tailMass*c < log confa-confC at hb
  unfold confC logConstant at *
  linarith


@[expose] noncomputable def rectangle (M : ℝ) : Set V :=
  {p | confa ≤ p 1 ∧ p 1 ≤ confA ∧ |p 0| ≤ confL ∧ |p 2| ≤ M}

theorem rectangle_subset (M : ℝ) : rectangle M ⊆ directDomain :=
  fun p hp ↦ confa_pos.trans_le hp.1

theorem rectangle_compact {M : ℝ} (hM : 0 < M) : IsCompact (rectangle M) := by
  apply Metric.isCompact_iff_isClosed_bounded.mpr
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  refine ⟨(isClosed_le continuous_const (hc 1)).inter
    ((isClosed_le (hc 1) continuous_const).inter
      ((isClosed_le (hc 0).abs continuous_const).inter (isClosed_le (hc 2).abs continuous_const))),?_⟩
  apply (Metric.isBounded_iff_subset_closedBall (0:V)).mpr
  refine ⟨confL+confA+M,?_⟩
  intro p hp
  have h1 : |p 1| ≤ confA := by rw [abs_of_nonneg (confa_pos.le.trans hp.1)]; exact hp.2.1
  have h0sq := pow_le_pow_left₀ (abs_nonneg _) hp.2.2.1 2
  have h1sq := pow_le_pow_left₀ (abs_nonneg _) h1 2
  have h2sq := pow_le_pow_left₀ (abs_nonneg _) hp.2.2.2 2
  simp only [sq_abs] at h0sq h1sq h2sq
  rw [Metric.mem_closedBall,dist_zero_right]
  apply (pow_le_pow_iff_left₀ (norm_nonneg _) (by positivity [confL_pos,confA_pos])
    (by decide : (2:ℕ) ≠ 0)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  nlinarith [mul_nonneg confL_pos.le confA_pos.le,mul_nonneg confL_pos.le hM.le,
    mul_nonneg confA_pos.le hM.le]

private theorem avg_aemeasurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P N0) {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    AEMeasurable (empiricalMean sample f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹

private theorem nullEvent_tendsto {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsFiniteMeasure P] {G : ℕ → Set Ω} (hm : ∀ n, NullMeasurableSet (G n) P)
    (hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
  have hb := tendsto_measure_compl_of_ae_eventually (P := P)
    (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
      have hEq : ∀ᵐ w ∂P, ∀ n, (w ∈ toMeasurable P (G n)ᶜ) ↔ w ∈ (G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hm n).compl.toMeasurable_ae_eq
      filter_upwards [hev,hEq] with w hw heq
      filter_upwards [hw] with n hn
      exact fun hbad ↦ (heq n).mp hbad hn)
  simpa only [compl_compl,measure_toMeasurable] using hb

/-- Competitive-set confinement in a deterministic compact interior
rectangle, with probability tending to one. -/
theorem competitive_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) :
    ∃ M > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p ∈ directDomain,
        averageLog sample n w truth ≤ averageLog sample n w p → p ∈ rectangle M := by
  obtain ⟨M,hM,hcut⟩ := shape_cutoff
  let G (n : ℕ) : Set Ω := {w | 0 < n ∧ meanEvent sample n w ∧
    tailMass ≤ empiricalMean sample leftTail n w ∧ tailMass ≤ empiricalMean sample rightTail n w}
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    by_cases hn : 0 < n
    · have h1 := avg_aemeasurable sample measurable_id n
      have h2 := avg_aemeasurable sample (measurable_id.pow_const 2) n
      have hl := avg_aemeasurable sample leftTail_measurable n
      have hr := avg_aemeasurable sample rightTail_measurable n
      have hG : G n = {w | |empiricalMean sample id n w| ≤ 1/2} ∩
          ({w | 3/4 ≤ empiricalMean sample (fun x : ℝ ↦ x^2) n w} ∩
            ({w | empiricalMean sample (fun x : ℝ ↦ x^2) n w ≤ 2} ∩
              ({w | tailMass ≤ empiricalMean sample leftTail n w} ∩
                {w | tailMass ≤ empiricalMean sample rightTail n w}))) := by
        ext w; simp [G,meanEvent,hn,and_assoc]
      rw [hG]
      exact (nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable h1) aemeasurable_const).inter
        ((nullMeasurableSet_le aemeasurable_const h2).inter
          ((nullMeasurableSet_le h2 aemeasurable_const).inter
            ((nullMeasurableSet_le aemeasurable_const hl).inter
              (nullMeasurableSet_le aemeasurable_const hr))))
    · have he : G n = ∅ := by ext w; simp [G,hn]
      rw [he]
      exact MeasurableSet.empty.nullMeasurableSet
  have hleft : tailMass < ∫ x, leftTail x ∂N0 := by
    unfold tailMass
    have h := min_le_left (∫ x, leftTail x ∂N0) (∫ x, rightTail x ∂N0)
    linarith [leftTail_pos]
  have hright : tailMass < ∫ x, rightTail x ∂N0 := by
    unfold tailMass
    have h := min_le_right (∫ x, leftTail x ∂N0) (∫ x, rightTail x ∂N0)
    linarith [rightTail_pos]
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    have h1 := sample.empiricalMean_tendsto_ae measurable_id IsGaussian.integrable_id
    have h2 := sample.empiricalMean_tendsto_ae (measurable_id.pow_const 2)
      (Asymptotics.Face.StudentT.gaussian_power_integrable 2)
    have hl := sample.empiricalMean_tendsto_ae leftTail_measurable leftTail_integrable
    have hr := sample.empiricalMean_tendsto_ae rightTail_measurable rightTail_integrable
    filter_upwards [h1,h2,hl,hr] with w hw1 hw2 hwl hwr
    have h0 : Tendsto (fun n ↦ empiricalMean sample id n w) atTop (𝓝 0) := by
      simpa only [id_eq,integral_id_gaussianReal] using hw1
    have hq : Tendsto (fun n ↦ empiricalMean sample (fun x : ℝ ↦ x^2) n w) atTop (𝓝 1) := by
      simpa only [id_eq,Asymptotics.Face.StudentT.gaussian_even_moments.1] using hw2
    have hq₁ := hq.eventually (Ioi_mem_nhds (by norm_num : (3/4:ℝ) < 1))
    have hq₂ := hq.eventually (Iio_mem_nhds (by norm_num : (1:ℝ) < 2))
    have hm := h0.abs.eventually (Iio_mem_nhds (by norm_num : |(0:ℝ)| < 1/2))
    have hl' := hwl.eventually (Ioi_mem_nhds hleft)
    have hr' := hwr.eventually (Ioi_mem_nhds hright)
    filter_upwards [eventually_gt_atTop (0:ℕ),hm,hq₁,hq₂,hl',hr'] with n hn hm hq₁ hq₂ hl hr
    exact ⟨hn,⟨hm.le,hq₁.le,hq₂.le⟩,hl.le,hr.le⟩
  refine ⟨M,hM,G,nullEvent_tendsto hmG hev,?_⟩
  intro n w hw p hp hc
  have ⟨hn,hm,hl,hr⟩ := hw
  have ⟨ha,hA,hL⟩ := nuisance_confinement sample hn w hm hp hc
  exact ⟨ha,hA,hL,shape_confinement sample hn w hm hl hr hp hc hcut⟩


/-- Compact Wald separation on any compact part of the confining
rectangle that omits the normal truth. This reuses the general
neighbourhood-envelope constructor and a finite subcover. -/
theorem compact_wald_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) {M : ℝ} {A : Set V}
    (hA : IsCompact A) (hsub : A ⊆ rectangle M) (htruth : truth ∉ A) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p ∈ A, averageLog sample n w p < averageLog sample n w truth := by
  classical
  let K := rectangle M
  let upper : ℝ → ℝ := fun _ ↦ logConstant-log confa
  let L := directLogDensity
  have hK : K ⊆ directDomain := rectangle_subset M
  have hupper (x : ℝ) (p : V) (hp : p ∈ K) : L x p ≤ upper x := by
    have hu := directLogDensity_upper x (hK hp)
    have hs := log_le_log confa_pos hp.1
    dsimp [upper]
    linarith [sq_nonneg ((x-p 0)/p 1),div_nonneg (sq_nonneg ((x-p 0)/p 1)) (by norm_num : (0:ℝ) ≤ 2)]
  have hsep (z : A) :
      ∃ (U : Set V) (g : ℝ → ℝ), IsOpen U ∧ (z : V) ∈ U ∧ Measurable g ∧ Integrable g N0 ∧
        (∀ᵐ x ∂N0, ∀ p ∈ K ∩ U, L x p ≤ g x) ∧
        (∫ x, g x ∂N0) < ∫ x, L x truth ∂N0 := by
    have hzK : (z:V) ∈ K := hsub z.property
    have hz : (z:V) ∈ directDomain := hK hzK
    have hne : (z:V) ≠ truth := fun he ↦ htruth (he ▸ z.property)
    have hgap := direct_expected_gap hz hne
    exact exists_integrable_neighborhood_envelope (z := (z:V)) (domain := K)
      (embed := id) (L := L) (floor := fun x ↦ L x z) (upper := upper)
      (fun p _ ↦ directLogDensity_measurable p)
      (fun x ↦ (directLogDensity_continuousOn x).mono hK)
      (directLogDensity_measurable z) (directLogDensity_integrable hz) (integrable_const _)
      (ae_of_all _ fun x p hp ↦ hupper x p hp)
      (ae_of_all _ fun x ε he ↦ by
        have hc := (directLogDensity_continuousOn x).continuousAt (directDomain_open.mem_nhds hz)
        have hnear : {p : V | L x p < L x z+ε} ∈ 𝓝 (z:V) :=
          hc (Iio_mem_nhds (by linarith : L x z < L x z+ε))
        exact ⟨_,hnear,fun p hp ↦ (show L x p < L x z+ε from hp.2).le⟩)
      hgap
  choose U g ho hz hm hi hb hg using hsep
  obtain ⟨T,hT⟩ := hA.elim_finite_subcover U ho
    (fun p hp ↦ mem_iUnion.mpr ⟨⟨p,hp⟩,hz _⟩)
  let H (n : ℕ) : Set Ω := {w | ∀ i : T, empiricalMean sample (g i) n w < averageLog sample n w truth}
  have hHm (n : ℕ) : NullMeasurableSet (H n) P := by
    have he : H n = ⋂ i : T, {w | empiricalMean sample (g i) n w < averageLog sample n w truth} := by
      ext w; simp [H]
    rw [he]
    exact NullMeasurableSet.iInter fun i ↦ nullMeasurableSet_lt
      (avg_aemeasurable sample (hm i) n) (avg_aemeasurable sample (directLogDensity_measurable truth) n)
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ H n := by
    have hall : ∀ᵐ w ∂P, ∀ i : T, Tendsto (fun n ↦ empiricalMean sample (g i) n w) atTop
        (𝓝 (∫ x, g i x ∂N0)) :=
      ae_all_iff.mpr fun i ↦ sample.empiricalMean_tendsto_ae (hm i) (hi i)
    filter_upwards [hall,sample.empiricalMean_tendsto_ae (directLogDensity_measurable truth)
      (directLogDensity_integrable direct_truth_mem)] with w hw ht
    have h (i : T) : ∀ᶠ n in atTop, empiricalMean sample (g i) n w < averageLog sample n w truth :=
      (hw i).eventually_lt ht (hg i)
    exact eventually_all.mpr h
  have htail := nullEvent_tendsto hHm hev
  let E : Set Ω := {w | ∀ (i : T) (j : ℕ) (p : V), p ∈ K ∩ U i →
    L (sample.obs j w) p ≤ g i (sample.obs j w)}
  have hae : ∀ᵐ w ∂P, w ∈ E := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    have hh := hb i
    rw [← (sample.law j).map_eq] at hh
    exact ae_of_ae_map (sample.law j).aemeasurable hh
  have hEnull : P Eᶜ = 0 := by
    change E ∈ ae P at hae
    exact mem_ae_iff.mp hae
  let G (n : ℕ) := H n ∩ E
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htail
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    rw [compl_inter]
    exact (measure_union_le _ _).trans_eq (by rw [hEnull,add_zero])
  refine ⟨G,hG,?_⟩
  intro n w hw p hp
  have hKp := hsub hp
  obtain ⟨i,hiU⟩ := mem_iUnion.mp (hT hp)
  obtain ⟨hi,hiU⟩ := mem_iUnion.mp hiU
  let j : T := ⟨i,hi⟩
  have hh : averageLog sample n w p ≤ empiricalMean sample (g j) n w :=
    smul_le_smul_of_nonneg_left
      (Finset.sum_le_sum fun k _ ↦ hw.2 j k p ⟨hKp,hiU⟩) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  exact hh.trans_lt (hw.1 j)

theorem toCentered_truth : toCentered truth = truth := by
  ext i
  fin_cases i <;> simp [toCentered,truth,tOfAlpha,gammaOfT]

/-- Global consistency for every measurable maximizing sequence in the
actual centred open model. No finite-sample uniqueness is required. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate truth := by
  obtain ⟨M,hM,G,hG,hconf⟩ := competitive_confinement sample
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε he
  let A := rectangle M ∩ {p : V | ε ≤ dist (toCentered p) truth}
  have hA : IsCompact A := (rectangle_compact hM).inter_right
    (isClosed_le continuous_const (continuous_toCentered.dist continuous_const))
  have ht : truth ∉ A := by
    intro h
    have hh := h.2
    change ε ≤ dist (toCentered truth) truth at hh
    rw [toCentered_truth,dist_self] at hh
    linarith
  obtain ⟨H,hH,hsep⟩ := compact_wald_separation sample hA inter_subset_left ht
  let F (n : ℕ) : Set Ω := {w | ¬ (m.estimate n w ∈ centeredDomain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) centeredDomain (m.estimate n w))}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hmax
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hH).add hF)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  have hsub : {w | ε ≤ dist (m.estimate n w) truth} ⊆ ((G n)ᶜ ∪ (H n)ᶜ) ∪ F n := by
    intro w hw
    by_contra hb
    have hg : w ∈ G n := not_not.mp fun h ↦ hb (Or.inl (Or.inl h))
    have hh : w ∈ H n := not_not.mp fun h ↦ hb (Or.inl (Or.inr h))
    have hfit : m.estimate n w ∈ centeredDomain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n w) centeredDomain (m.estimate n w) :=
      not_not.mp fun h ↦ hb (Or.inr h)
    let p := toDirect (m.estimate n w)
    have hp : p ∈ directDomain := toDirect_mem hfit.1
    have hc : averageLog sample n w truth ≤ averageLog sample n w p := by
      have h := hfit.2 truth_mem
      change sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
      have he : sampleLogLikelihood sample logDensity n w truth =
          sampleLogLikelihood sample directLogDensity n w truth := by
        unfold sampleLogLikelihood
        simp [logDensity,toDirect_truth]
      rw [he] at h
      exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)
    have hK := hconf n w hg p hp hc
    have hA' : p ∈ A := by
      refine ⟨hK,?_⟩
      change ε ≤ dist (toCentered p) truth
      rw [show toCentered p = m.estimate n w from toCentered_toDirect hfit.1]
      exact hw
    exact (not_lt_of_ge hc) (hsep n w hh p hA')
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) le_rfl))

/-- All-free centred asymptotic linearity and efficiency at normal
symmetry, with consistency now proved rather than assumed. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1)⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate truth ∧ Efficient P m.estimate truth (information 1) :=
  mle_limit_of_consistent sample m (consistent sample m hmax) hmax

end Asymptotics.Singular.SkewNormal
end
