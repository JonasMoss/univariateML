module

public import Asymptotics.Face.StudentTUnconditional
public import Asymptotics.Confine.Blocks
public import UnivariateML.Family.TDist
public import Asymptotics.Local.Gaussian
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # Student location-scale family: interior truth in the closed shape chart

The chart is location, log ordinary scale, inverse degrees of freedom.
The normal seam is included for confinement and population comparison.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.StudentCommon

open Real
open Asymptotics.Face.StudentT (logDensity domain)

abbrev V := EuclideanSpace ℝ (Fin 3)

noncomputable def density (p : V) (x : ℝ) : ℝ := exp (logDensity x p)

noncomputable def law (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density p x))

theorem measurable_logDensity (p : V) : Measurable (fun x ↦ logDensity x p) :=
  Face.StudentT.logDensity_measurable.comp (measurable_id.prodMk measurable_const)

theorem measurable_density (p : V) : Measurable (density p) :=
  continuous_exp.measurable.comp (measurable_logDensity p)

theorem continuous_logDensity (p : V) (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) :=
  continuous_iff_continuousAt.mpr fun x ↦
    (Face.StudentT.observationScore_deriv x hp).continuousAt

theorem density_integrable (hp : p ∈ domain) : Integrable (density p) :=
  Integrable.of_integral_ne_zero ((Face.StudentT.density_integral hp).trans_ne one_ne_zero)

theorem law_isProbabilityMeasure (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (exp_pos _).le)]
  exact congrArg ENNReal.ofReal (Face.StudentT.density_integral hp) |>.trans ENNReal.ofReal_one

theorem law_null_iff (p : V) (A : Set ℝ) :
    law p A = 0 ↔ volume A = 0 := by
  rw [law,withDensity_apply_eq_zero (measurable_density p).ennreal_ofReal]
  have h : {x : ℝ | ENNReal.ofReal (density p x) ≠ 0} = univ := by
    ext x
    simp [density,exp_pos]
  rw [h,univ_inter]

theorem law_noAtoms (p : V) : NullSingletonClass (law p) :=
  ⟨fun x ↦ (law_null_iff p _).mpr (measure_singleton x)⟩

theorem integral_law (p : V) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, density p x * f x := by
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]

theorem integrable_law_iff (p : V) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density p x * f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul'
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]

theorem density_bounded (p : V) (hp : p ∈ domain) :
    ∃ C > (0 : ℝ), ∀ x, density p x ≤ C := by
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  refine ⟨exp (B-p 1),exp_pos _,fun x ↦ ?_⟩
  apply exp_le_exp.mpr
  have h := hB x p hp
  have hn : 0 ≤ log (1+((x-p 0)*exp (-p 1))^2/2) :=
    log_nonneg (by nlinarith [sq_nonneg ((x-p 0)*exp (-p 1))])
  linarith

/-- Finite-shape density as a positive multiple of an integrable Student kernel. -/
theorem density_eq_kernel {p : V} (ht : 0 < p 2) :
    density p = fun x ↦
      exp (-p 1 - log (2*Real.pi)/2 + log (Gamma (((p 2)⁻¹+1)/2)) -
        log (Gamma ((p 2)⁻¹/2)) - log ((p 2)⁻¹/2)/2) *
      (1+(p 2*exp (-p 1)^2)*(x-p 0)^2)^(-(((p 2)⁻¹+1)/2)) := by
  funext x
  unfold density logDensity
  simp only [ht.ne',ite_false]
  rw [exp_sub, rpow_def_of_pos (by positivity)]
  rw [div_eq_mul_inv, ← exp_neg]
  congr 1
  congr 1
  rw [show p 2 * ((x-p 0)*exp (-p 1))^2 =
    (p 2*exp (-p 1)^2)*(x-p 0)^2 by ring]
  ring

theorem kernel_integrable_shift {a t m : ℝ} (ha : 1/2 < a) (ht : 0 < t) :
    Integrable (fun x : ℝ ↦ (1+t*(x-m)^2)^(-a)) := by
  have h : Integrable (fun x : ℝ ↦ (1+t*x^2)^(-a)) := by
    apply Integrable.of_integral_ne_zero
    rw [Face.StudentT.student_kernel_integral ha ht]
    have hg₁ := Gamma_pos_of_pos (show 0 < a-1/2 by linarith)
    have hg₂ := Gamma_pos_of_pos (show 0 < a by linarith)
    positivity
  exact h.comp_sub_right m

/-- The finite-variance subfamily (inverse degrees of freedom below one half)
has an integrable square. -/
theorem square_integrable {p : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2) :
    Integrable (fun x : ℝ ↦ x^2) (law p) := by
  let a := ((p 2)⁻¹+1)/2
  let t := p 2*exp (-p 1)^2
  let C := exp (-p 1-log (2*Real.pi)/2+log (Gamma (((p 2)⁻¹+1)/2))-
    log (Gamma ((p 2)⁻¹/2))-log ((p 2)⁻¹/2)/2)
  have ht' : 0 < t := by dsimp [t]; positivity
  have hν : 2 < (p 2)⁻¹ := by
    rw [← one_div]
    exact (lt_div_iff₀ ht).mpr (by linarith)
  have ha : 1/2 < a-1 := by dsimp [a]; linarith
  let K := C*2*(t⁻¹+(p 0)^2)
  have hK : 0 ≤ K := by dsimp [K,C]; positivity
  have hdom := (kernel_integrable_shift (m := p 0) ha ht').const_mul K
  rw [integrable_law_iff]
  apply hdom.mono' ((measurable_density p).mul (continuous_id.pow 2).measurable).aestronglyMeasurable
  filter_upwards [] with x
  let u := 1+t*(x-p 0)^2
  have hu : 0 < u := by dsimp [u]; positivity
  have hu' : 1 ≤ u := by dsimp [u]; nlinarith [mul_nonneg ht'.le (sq_nonneg (x-p 0))]
  have hxs : x^2 ≤ 2*(t⁻¹+(p 0)^2)*u := by
    have h1 : (x-p 0)^2 ≤ t⁻¹*u := by dsimp [u]; field_simp; nlinarith
    have h2 := mul_le_mul_of_nonneg_left hu' (sq_nonneg (p 0))
    nlinarith [sq_nonneg (x-2*p 0)]
  rw [density_eq_kernel ht]
  simp only [Pi.mul_apply,Pi.pow_apply,id_eq]
  change ‖C*u^(-a)*x^2‖ ≤ K*u^(-(a-1))
  have hC : 0 < C := exp_pos _
  have hur : 0 ≤ u^(-a) := rpow_nonneg hu.le _
  rw [Real.norm_of_nonneg (mul_nonneg (mul_nonneg hC.le hur) (sq_nonneg _))]
  have hexp : u^(-(a-1)) = u^(-a)*u := by rw [show -(a-1) = -a+1 by ring,rpow_add hu,rpow_one]
  rw [hexp]
  dsimp [K]
  nlinarith [mul_le_mul_of_nonneg_left hxs (mul_nonneg hC.le hur)]

theorem logarithm_integrable {p q : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2)
    (hq : q ∈ domain) : Integrable (fun x ↦ logDensity x q) (law p) := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨ht.le, by linarith⟩)
  obtain ⟨C,_,hC⟩ := Face.StudentT.compact_logDensity_envelope ‖q‖ (norm_nonneg _)
  exact (((integrable_const 1).add (square_integrable ht ht2)).const_mul C).mono'
    (measurable_logDensity q).aestronglyMeasurable
    (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs,Pi.add_apply] using hC x q hq le_rfl)

noncomputable def observationScore (x : ℝ) (p : V) : ℝ :=
  -(1+p 2)*(x-p 0)*Real.exp (-p 1)^2/
    (1+p 2*((x-p 0)*Real.exp (-p 1))^2)

theorem observationScore_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasDerivAt (fun u ↦ logDensity u p) (observationScore x p) x := by
  let z (u : ℝ) := (u-p 0)*Real.exp (-p 1)
  have hz : HasDerivAt z (Real.exp (-p 1)) x := by
    simpa using ((hasDerivAt_id x).sub_const (p 0)).mul_const (Real.exp (-p 1))
  by_cases ht : p 2 = 0
  · have h := ((hz.pow 2).div_const 2).const_sub (-p 1-Real.log (2*Real.pi)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦ -p 1-Real.log (2*Real.pi)/2-z u^2/2 := by
      funext u
      simp [logDensity, ht, z]
    rw [he]
    apply h.congr_deriv
    simp [observationScore, ht,z]
    ring
  · have hpos : 0 < 1+p 2*(z x)^2 :=
      lt_of_lt_of_le (by norm_num) (le_add_of_nonneg_right (mul_nonneg hp.1 (sq_nonneg _)))
    have h := ((((hz.pow 2).const_mul (p 2)).const_add 1).log hpos.ne').const_mul
      ((p 2)⁻¹+1)
    have h' := (h.div_const 2).const_sub
      (-p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦
      -p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2 -
        ((p 2)⁻¹+1)*Real.log (1+p 2*z u^2)/2 := by
      funext u
      simp [logDensity, ht,z]
    rw [he]
    apply h'.congr_deriv
    unfold observationScore
    change _ = -(1+p 2)*(x-p 0)*Real.exp (-p 1)^2/(1+p 2*(z x)^2)
    simp only [Pi.pow_apply]
    field_simp [hpos.ne',ht]
    unfold z
    ring


/-- Identification holds on the entire closed shape interval, including the
normal seam and the Cauchy endpoint. -/
theorem identifiable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain)
    (he : ∀ x, logDensity x p = logDensity x q) : p = q := by
  have hf : (fun x ↦ logDensity x p) = fun x ↦ logDensity x q := funext he
  have hd (x : ℝ) : observationScore x p = observationScore x q := by
    rw [← (observationScore_deriv x hp).deriv,hf,
      (observationScore_deriv x hq).deriv]
  let a := exp (-p 1)^2
  let b := exp (-q 1)^2
  have ha : 0 < a := sq_pos_of_pos (exp_pos _)
  have hb : 0 < b := sq_pos_of_pos (exp_pos _)
  have hP : 0 ≤ p 2 := hp.1
  have hQ : 0 ≤ q 2 := hq.1
  have hm : p 0 = q 0 := by
    have h := hd (p 0)
    simp [observationScore] at h
    have hdq : 0 < 1+q 2*((p 0-q 0)*exp (-q 1))^2 := by positivity
    have heq := (div_eq_zero_iff.mp h.symm).resolve_right hdq.ne'
    have hq' : 0 < 1+q 2 := by linarith
    have hb' : exp (-q 1)^2 ≠ 0 := (sq_pos_of_pos (exp_pos _)).ne'
    have hm' : p 0-q 0 = 0 := by
      rcases mul_eq_zero.mp heq with hz|hz
      · rcases mul_eq_zero.mp hz with hz|hz
        · linarith
        · exact hz
      · exact (hb' hz).elim
    linarith
  have h1 := hd (p 0+1)
  have h2 := hd (p 0+2)
  simp only [observationScore,← hm,add_sub_cancel_left,one_mul,
    mul_pow,one_pow,mul_one] at h1 h2
  change -(1+p 2)*a/(1+p 2*a) = -(1+q 2)*b/(1+q 2*b) at h1
  change -(1+p 2)*2*a/(1+p 2*(2^2*a)) = -(1+q 2)*2*b/(1+q 2*(2^2*b)) at h2
  have hd1 : 0 < 1+p 2*a := by positivity
  have hd2 : 0 < 1+q 2*b := by positivity
  have hd3 : 0 < 1+p 2*(2^2*a) := by positivity
  have hd4 : 0 < 1+q 2*(2^2*b) := by positivity
  have hA := (div_eq_div_iff hd1.ne' hd2.ne').mp h1
  have hB := (div_eq_div_iff hd3.ne' hd4.ne').mp h2
  have heA : (1+p 2)*a = (1+q 2)*b := by linarith only [hA,hB]
  have heT : p 2*a = q 2*b := by
    have hh : (1+p 2)*a*(p 2*a-q 2*b) = 0 := by
      calc
        _ = (1+q 2)*b*(p 2*a)-(1+p 2)*a*(q 2*b) := by rw [← heA]; ring
        _ = 0 := by nlinarith [hA,heA]
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left (by positivity))
  have hab : a = b := by linarith only [heA,heT]
  have ht : p 2 = q 2 := mul_right_cancel₀ ha.ne' (by simpa [hab] using heT)
  have hs : p 1 = q 1 := by
    have he' : exp (-p 1-p 1) = exp (-q 1-q 1) := by
      simpa only [a,b,sub_eq_add_neg,exp_add,pow_two] using hab
    linarith [exp_injective he']
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

/-- Strict population separation for finite-variance Student truth, against
every competitor in the closed model. -/
theorem population_strict {p q : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2)
    (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x, logDensity x q ∂law p) < ∫ x, logDensity x p ∂law p := by
  have hp : p ∈ domain := ⟨ht.le,by linarith⟩
  letI := law_isProbabilityMeasure hp
  let f (x : ℝ) := logDensity x q-logDensity x p
  let g (x : ℝ) := exp (f x)-1-f x
  have hr : Integrable (fun x ↦ exp (f x)) (law p) := by
    rw [integrable_law_iff]
    apply (density_integrable hq).congr
    filter_upwards [] with x
    simp [density,f,exp_sub,(exp_pos (logDensity x p)).ne'] <;> field_simp [(exp_pos (logDensity x p)).ne']
  have hr1 : (∫ x, exp (f x) ∂law p) = 1 := by
    rw [integral_law]
    have he : (fun x ↦ density p x*exp (f x)) = density q := by
      funext x
      simp [density,f,exp_sub,(exp_pos (logDensity x p)).ne'] <;> field_simp [(exp_pos (logDensity x p)).ne']
    rw [he]
    exact Face.StudentT.density_integral hq
  have hf : Integrable f (law p) := (logarithm_integrable ht ht2 hq).sub
    (logarithm_integrable ht ht2 hp)
  have hg : Integrable g (law p) := (hr.sub (integrable_const 1)).sub hf
  have hpos (x : ℝ) : 0 ≤ g x := by dsimp [g]; linarith [add_one_le_exp (f x)]
  have hstrict : 0 < ∫ x, g x ∂law p := by
    by_contra! h0
    have hz : (∫ x, g x ∂law p) = 0 := le_antisymm h0 (integral_nonneg hpos)
    have hAE := (integral_eq_zero_iff_of_nonneg hpos hg).mp hz
    have hf0 : f =ᵐ[law p] 0 := by
      filter_upwards [hAE] with x hx
      change f x = 0
      by_contra hn
      have hh := add_one_lt_exp hn
      change g x = 0 at hx
      dsimp [g] at hx
      linarith
    have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
    have hfcont : Continuous f := (continuous_logDensity q hq).sub (continuous_logDensity p hp)
    have heq := (hfcont.ae_eq_iff_eq (μ := volume) continuous_zero).mp (hac.ae_eq hf0)
    apply hne
    apply identifiable hq hp
    intro x
    have hh := congrFun heq x
    change logDensity x q-logDensity x p = 0 at hh
    linarith
  have he : (∫ x,g x ∂law p) =
      (∫ x,exp (f x) ∂law p)-1-(∫ x,f x ∂law p) := by
    have h₁ := integral_sub (hr.sub (integrable_const (1:ℝ))) hf
    have h₂ := integral_sub hr (integrable_const (1:ℝ))
    simp only [Pi.sub_apply] at h₁
    unfold g
    rw [h₁,h₂]
    simp
  rw [he,hr1,show (∫ x,f x ∂law p) =
    (∫ x,logDensity x q ∂law p)-(∫ x,logDensity x p ∂law p) from
      integral_sub (logarithm_integrable ht ht2 hq) (logarithm_integrable ht ht2 hp)] at hstrict
  linarith

noncomputable def bulkWeight (M x : ℝ) : ℝ := max 0 (1-x^2/M^2)

noncomputable def awayWeight (d m x : ℝ) : ℝ :=
  max 0 (min 1 (|x-m|/d-1))

private theorem bulkWeight_bounds (M x : ℝ) : 0 ≤ bulkWeight M x ∧ bulkWeight M x ≤ 1 := by
  unfold bulkWeight
  exact ⟨le_max_left _ _, max_le zero_le_one (by linarith [div_nonneg (sq_nonneg x) (sq_nonneg M)])⟩

private theorem awayWeight_bounds (d m x : ℝ) : 0 ≤ awayWeight d m x ∧ awayWeight d m x ≤ 1 := by
  unfold awayWeight
  exact ⟨le_max_left _ _, max_le zero_le_one (min_le_left _ _)⟩

private theorem bulkWeight_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] (M : ℝ) :
    Integrable (bulkWeight M) ν :=
  (integrable_const (1 : ℝ)).mono' (by unfold bulkWeight; fun_prop)
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (bulkWeight_bounds M x).1]; exact (bulkWeight_bounds M x).2)

private theorem awayWeight_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] (d m : ℝ) :
    Integrable (awayWeight d m) ν :=
  (integrable_const (1 : ℝ)).mono' (by unfold awayWeight; fun_prop)
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (awayWeight_bounds d m x).1]; exact (awayWeight_bounds d m x).2)

private theorem empirical_mono {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    (sample : IIDSample P ν) (n : ℕ) (w : Ω) {f g : ℝ → ℝ}
    (h : ∀ x, f x ≤ g x) :
    empiricalMean sample f n w ≤ empiricalMean sample g n w :=
  mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ h _) (by positivity)

private theorem empirical_weight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    (sample : IIDSample P ν) (n : ℕ) (w : Ω) (f : ℝ → ℝ) (a : ℝ) :
    empiricalMean sample (fun x ↦ a*f x) n w = a*empiricalMean sample f n w := by
  simp only [empiricalMean, smul_eq_mul, Finset.mul_sum]
  ring

private theorem empirical_const_sub {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (f : ℝ → ℝ) (a : ℝ) :
    empiricalMean sample (fun x ↦ a-f x) n w = a-empiricalMean sample f n w := by
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp [empiricalMean, Finset.sum_sub_distrib, smul_eq_mul, mul_sub, hn']

private noncomputable def tailPenalty (x : ℝ) (p : V) : ℝ :=
  Real.log (1 + ((x-p 0)*Real.exp (-p 1))^2/2)

private theorem penalty_nonneg (x : ℝ) (p : V) : 0 ≤ tailPenalty x p :=
  Real.log_nonneg (by nlinarith [sq_nonneg ((x-p 0)*Real.exp (-p 1))])

private theorem weighted_scale_bound (p : V) (q : ℝ → ℝ)
    {d : ℝ} (hd : 0 < d) (hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1)
    (hfar : ∀ x, 0 < q x → d ≤ |x-p 0|) (x : ℝ) :
    (Real.log (d^2/2)-2*p 1)*q x ≤ tailPenalty x p := by
  by_cases hq0 : q x = 0
  · simp [hq0, penalty_nonneg]
  have h := Face.StudentT.tail_penalty_lower (η := p 1) hd
    (hfar x (lt_of_le_of_ne (hq x).1 (Ne.symm hq0)))
  exact (mul_le_mul_of_nonneg_right h (hq x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (hq x).2)

private theorem weighted_location_bound (p : V) {M : ℝ} (hM : 0 < M) (x : ℝ) :
    Real.log (1 + (max 0 (|p 0|-M)*Real.exp (-p 1))^2/2)*bulkWeight M x ≤ tailPenalty x p := by
  by_cases hq0 : bulkWeight M x = 0
  · simp [hq0, penalty_nonneg]
  have hx : |x| ≤ M := by
    have h : 0 < bulkWeight M x := lt_of_le_of_ne (bulkWeight_bounds M x).1 (Ne.symm hq0)
    unfold bulkWeight at h
    rw [lt_max_iff] at h
    have h' := h.resolve_left (lt_irrefl _)
    have hs : x^2 ≤ M^2 := by
      have hh := (sub_pos.mp h').le
      have hM2 : 0 < M^2 := by positivity
      have := (div_le_iff₀ hM2).mp hh
      linarith
    exact (sq_le_sq₀ (abs_nonneg x) hM.le).mp (by simpa only [sq_abs] using hs)
  have ha : |p 0|-M ≤ |x-p 0| := by
    have h := abs_sub_abs_le_abs_sub (p 0) x
    rw [abs_sub_comm] at h
    linarith
  have hv : max 0 (|p 0|-M) ≤ |x-p 0| := max_le (abs_nonneg _) ha
  have hm := mul_le_mul_of_nonneg_right hv (Real.exp_pos (-p 1)).le
  have hsq := pow_le_pow_left₀ (mul_nonneg (le_max_left _ _) (Real.exp_pos _).le) hm 2
  have hlog : Real.log (1+(max 0 (|p 0|-M)*Real.exp (-p 1))^2/2) ≤ tailPenalty x p := by
    unfold tailPenalty
    apply Real.log_le_log (by positivity)
    simp only [mul_pow, sq_abs] at hsq
    rw [mul_pow]
    linarith
  exact (mul_le_mul_of_nonneg_right hlog (bulkWeight_bounds M x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (bulkWeight_bounds M x).2)

theorem compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) (truth : V)
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    {M0 d : ℝ} (hM0 : 0 < M0) (hd : 0 < d)
    (hbulk : (3/4:ℝ) ≤ ∫ x, bulkWeight M0 x ∂ν)
    (haway : ∀ m, (3/4:ℝ) ≤ ∫ x, awayWeight d m x ∂ν) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity truth)
      (domain \ Metric.closedBall 0 R) 1 := by
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  let L := (∫ x, logDensity x truth ∂ν)-2
  let c : ℝ := 2/3
  let lo := (L-B+c*Real.log (d^2/2))/(2*c-1)
  let M := M0+Real.sqrt (2*Real.exp ((B-L-lo)/c))*Real.exp (B-L)
  let H := |lo|+|B-L|
  let R := Real.sqrt (M^2+H^2+1)
  have hM : 0 ≤ M := by dsimp [M]; positivity
  have hH : 0 ≤ H := by dsimp [H]; positivity
  let K := Icc (-(M0+d)) (M0+d)
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  let : Nonempty K := ⟨⟨0,by dsimp [K]; constructor <;> linarith⟩⟩
  let v (x : ℝ) : C(K,ℝ) := ⟨fun m ↦ awayWeight d m.val x, by unfold awayWeight; fun_prop⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr (fun m ↦ by
    change Measurable (awayWeight d m.val)
    unfold awayWeight
    fun_prop)
  have hvi : Integrable v ν :=
    (integrable_const (1:ℝ)).mono' hv.aestronglyMeasurable (ae_of_all _ fun x ↦
      (ContinuousMap.norm_le (v x) zero_le_one).mpr fun m ↦ by
        change ‖awayWeight d m.val x‖ ≤ 1
        rw [Real.norm_of_nonneg (awayWeight_bounds d _ _).1]
        exact (awayWeight_bounds d _ _).2)
  have hb : Measurable (bulkWeight M0) := by unfold bulkWeight; fun_prop
  have ht : Measurable (fun x ↦ logDensity x truth) :=
    Face.StudentT.logDensity_measurable.comp (measurable_id.prodMk measurable_const)
  let G (n : ℕ) : Set Ω :=
    {w | 0 < n} ∩ {w | c ≤ empiricalMean sample (bulkWeight M0) n w} ∩
      {w | ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < 1/12} ∩
      {w | L+1 ≤ empiricalMean sample (fun x ↦ logDensity x truth) n w}
  have mm {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
      [BorelSpace F] [SecondCountableTopology F] {f : ℝ → F}
      (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0 < n} := by
      by_cases hn : 0 < n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm hb n))).inter
      (nullMeasurableSet_lt ((mm hv n).sub_const _).norm aemeasurable_const)).inter
      (nullMeasurableSet_le aemeasurable_const (mm ht n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hb (bulkWeight_integrable M0),
      sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae ht hi] with w hwB hwV hwT
    have hbc : c < ∫ x, bulkWeight M0 x ∂ν := by dsimp [c]; linarith [hbulk]
    have htc : L+1 < ∫ x, logDensity x truth ∂ν := by dsimp [L]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ), hwB.eventually_const_lt hbc,
      Metric.tendsto_nhds.mp hwV (1/12) (by norm_num), hwT.eventually_const_lt htc] with n hn hbn hvn htn
    exact ⟨⟨⟨hn,hbn.le⟩,by simpa [dist_eq_norm] using hvn⟩,htn.le⟩
  refine ⟨R,Real.sqrt_nonneg _,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw p hp
  by_contra! hcomp
  have hn := hw.1.1.1
  have hbmean := hw.1.1.2
  have htruth := hw.2
  let A := empiricalMean sample (fun x ↦ tailPenalty x p) n w
  have hA : 0 ≤ A := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun i _ ↦ penalty_nonneg _ p)
  have hupper := empirical_mono sample n w (fun x ↦ hB x p hp.1)
  change empiricalMean sample (fun x ↦ logDensity x p) n w ≤
    empiricalMean sample (fun x ↦ B-p 1-tailPenalty x p) n w at hupper
  rw [empirical_const_sub sample hn] at hupper
  have hcomp' : L ≤ B-p 1-A := by
    change meanGap sample logDensity truth n w p ≤ 1 at hcomp
    unfold meanGap at hcomp
    change L+1 ≤ empiricalMean sample (fun x ↦ logDensity x truth) n w at htruth
    change _ ≤ B-p 1-A at hupper
    linarith
  have hscale : c*(Real.log (d^2/2)-2*p 1) ≤ A := by
    let q : ℝ → ℝ := if p 0 ∈ K then awayWeight d (p 0) else bulkWeight M0
    have hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1 := by
      intro x
      by_cases h : p 0 ∈ K <;> simp [q,h,awayWeight_bounds,bulkWeight_bounds]
    have hfar : ∀ x, 0 < q x → d ≤ |x-p 0| := by
      intro x hx
      by_cases h : p 0 ∈ K
      · simp only [q,ite_eq_left h,awayWeight,lt_max_iff,lt_irrefl, false_or] at hx
        have ht := (lt_min_iff.mp hx).2
        have hh : 1 ≤ |x-p 0|/d := by linarith
        simpa using (le_div_iff₀ hd).mp hh
      · simp only [q,ite_eq_right h,bulkWeight,lt_max_iff,lt_irrefl,false_or] at hx
        have hxx : |x| ≤ M0 := by
          have hh := (sub_pos.mp hx).le
          have hM2 : 0 < M0^2 := by positivity
          have := (div_le_iff₀ hM2).mp hh
          exact (sq_le_sq₀ (abs_nonneg x) hM0.le).mp (by simpa only [sq_abs,one_mul] using this)
        have hm : M0+d ≤ |p 0| := by
          by_contra! hlt
          exact h ⟨by linarith [(abs_lt.mp hlt).1],by linarith [(abs_lt.mp hlt).2]⟩
        have ha := abs_sub_abs_le_abs_sub (p 0) x
        rw [abs_sub_comm] at ha
        linarith
    have hqmean : c ≤ empiricalMean sample q n w := by
      by_cases h : p 0 ∈ K
      · let m : K := ⟨p 0,h⟩
        let E : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ m
        have he : E (∫ x, v x ∂ν) = ∫ x, awayWeight d (p 0) x ∂ν :=
          (E.integral_comp_comm hvi).symm
        have hvn : ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < 1/12 := hw.1.2
        have hv' := (ContinuousMap.norm_coe_le_norm
          (empiricalMean sample v n w - ∫ x, v x ∂ν) m).trans_lt hvn
        have he' : E (empiricalMean sample v n w - ∫ x, v x ∂ν) =
            empiricalMean sample (awayWeight d (p 0)) n w - ∫ x, awayWeight d (p 0) x ∂ν := by
          rw [empiricalMean,map_sub,he,map_smul,map_sum]
          rfl
        have hvE : ‖E (empiricalMean sample v n w - ∫ x, v x ∂ν)‖ < 1/12 := hv'
        rw [he',Real.norm_eq_abs] at hvE
        simp only [q,ite_eq_left h]
        dsimp [c]
        linarith [(abs_lt.mp hvE).1,haway (p 0)]
      · simpa [q,h] using hbmean
    let a := Real.log (d^2/2)-2*p 1
    by_cases ha : 0 ≤ a
    · have h := empirical_mono sample n w (weighted_scale_bound p q hd hq hfar)
      rw [empirical_weight] at h
      simpa only [mul_comm a c] using (mul_le_mul_of_nonneg_left hqmean ha).trans h
    · exact (mul_nonpos_of_nonneg_of_nonpos (by norm_num [c]) (le_of_not_ge ha)).trans hA
  have hloc : c*Real.log (1+(max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2) ≤ A := by
    have h := empirical_mono sample n w (weighted_location_bound p hM0)
    rw [empirical_weight] at h
    have hz := (mul_le_mul_of_nonneg_left hbmean (Real.log_nonneg (by nlinarith [sq_nonneg (max 0 (|p 0|-M0)*Real.exp (-p 1))]))).trans h
    linarith only [hz, mul_comm c (Real.log (1 + (max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2))]
  obtain ⟨hhi,hlo,hm⟩ := Face.StudentT.confinement_from_penalties (by norm_num : 1/2 < c) hA hcomp' hscale hloc
  have hp0 : |p 0| ≤ M := hm
  have hp1 : |p 1| ≤ H := by
    change lo ≤ p 1 at hlo
    rw [abs_le]
    constructor <;> dsimp [H] <;> linarith [le_abs_self (B-L),neg_abs_le lo,abs_nonneg lo,abs_nonneg (B-L)]
  have hp2 : |p 2| ≤ 1 := by rw [abs_of_nonneg hp.1.1]; exact hp.1.2
  have hnorm : ‖p‖ ≤ R := by
    apply (Real.le_sqrt (norm_nonneg _) (by positivity : 0 ≤ M^2+H^2+1)).mpr
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hp0 2
    have h1 := pow_le_pow_left₀ (abs_nonneg _) hp1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg _) hp2 2
    simp only [sq_abs] at h0 h1 h2
    nlinarith
  exact hp.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm)


private theorem bulkWeight_mean {p : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2) :
    ∃ M > (0:ℝ), (3/4:ℝ) ≤ ∫ x, bulkWeight M x ∂law p := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨ht.le,by linarith⟩)
  let E := ∫ x : ℝ, x^2 ∂law p
  have hE : 0 ≤ E := integral_nonneg fun _ ↦ sq_nonneg _
  let M := sqrt (4*(E+1))
  have hM : 0 < M := sqrt_pos_of_pos (by linarith)
  have hM2 : M^2 = 4*(E+1) := sq_sqrt (by linarith)
  refine ⟨M,hM,?_⟩
  have hi := (integrable_const (1:ℝ)).sub ((square_integrable ht ht2).div_const (M^2))
  have h := integral_mono hi (bulkWeight_integrable M) (fun x ↦ le_max_right 0 (1-x^2/M^2))
  simp only [Pi.sub_apply] at h
  have he : (∫ x, 1-x^2/M^2 ∂law p) = 1-E/M^2 := by
    rw [integral_sub (integrable_const _) ((square_integrable ht ht2).div_const _),integral_div]
    simp [E]
  rw [he] at h
  have hquot : E/M^2 ≤ 1/4 := (div_le_iff₀ (sq_pos_of_pos hM)).mpr (by rw [hM2]; linarith)
  linarith

private theorem interval_bound {p : V} (hp : p ∈ domain) {C : ℝ}
    (hC : ∀ x, density p x ≤ C) (m d : ℝ) (hd : 0 < d) :
    (law p).real (Icc (m-2*d) (m+2*d)) ≤ C*(4*d) := by
  let S := Icc (m-2*d) (m+2*d)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hiv : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hnon : 0 ≤ᵐ[volume.restrict S] density p := ae_of_all _ fun x ↦ (exp_pos _).le
  change (law p S).toReal ≤ _
  rw [law,withDensity_apply _ hmeas,← ofReal_integral_eq_lintegral_ofReal hi hnon,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hnon)]
  calc
    _ ≤ ∫ x in S, C := integral_mono hi (integrable_const C) hC
    _ = _ := by
      simp [S,Real.volume_Icc,show m+2*d-(m-2*d) = 4*d by ring,hd.le,mul_comm] <;> ring <;> simp

private theorem awayWeight_mean {p : V} (hp : p ∈ domain) :
    ∃ d > (0:ℝ), ∀ m, (3/4:ℝ) ≤ ∫ x, awayWeight d m x ∂law p := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨C,hC,hbound⟩ := density_bounded p hp
  let d := 1/(16*C)
  have hd : 0 < d := by dsimp [d]; positivity
  refine ⟨d,hd,fun m ↦ ?_⟩
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hle (x : ℝ) : 1-awayWeight d m x ≤ S.indicator (fun _ ↦ (1:ℝ)) x := by
    by_cases hx : x ∈ S
    · rw [Set.indicator_of_mem hx]
      linarith [(awayWeight_bounds d m x).1]
    · rw [Set.indicator_of_notMem hx]
      have ha : 2*d ≤ |x-m| := by
        by_contra! h
        apply hx
        exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
      have hq : 2 ≤ |x-m|/d := (le_div_iff₀ hd).mpr ha
      unfold awayWeight
      rw [min_eq_left (by linarith),max_eq_right zero_le_one]
      norm_num
  have hi := (integrable_const (μ := law p) (1:ℝ)).sub (awayWeight_integrable d m)
  have h := integral_mono hi ((integrable_const (1:ℝ)).indicator hmeas) hle
  rw [integral_sub' (integrable_const 1) (awayWeight_integrable d m), integral_indicator hmeas] at h
  simp only [integral_const,measure_univ,ENNReal.toReal_one,smul_eq_mul,mul_one,
    Measure.restrict_apply_univ,measureReal_def] at h
  have hS := interval_bound hp hbound m d hd
  have he : C*(4*d) = 1/4 := by dsimp [d]; field_simp; norm_num
  change (law p S).toReal ≤ C*(4*d) at hS
  rw [he] at hS
  linarith

/-- Unconditional compact exclusion at every t truth of finite variance. -/
theorem compact_exclusion_at_truth {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2)
    (sample : IIDSample P (law p)) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall 0 R) 1 := by
  have hp : p ∈ domain := ⟨ht.le,by linarith⟩
  letI := law_isProbabilityMeasure hp
  obtain ⟨M,hM,hbulk⟩ := bulkWeight_mean ht ht2
  obtain ⟨d,hd,haway⟩ := awayWeight_mean hp
  exact compact_exclusion sample p (logarithm_integrable ht ht2 hp) hM hd hbulk haway

/-- Every measurable sequence with vanishing average-likelihood slack
is consistent at finite-variance Student truth, even if it may fit the
normal seam or any inverse-df in the closed unit interval. -/
theorem consistent_near {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (ht : 0 < p 2) (ht2 : p 2 < 1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  have hp : p ∈ domain := ⟨ht.le,by linarith⟩
  letI := law_isProbabilityMeasure hp
  obtain ⟨R,hR,hE⟩ := compact_exclusion_at_truth ht ht2 sample
  let K := domain ∩ Metric.closedBall (0 : V) R
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left Face.StudentT.domain_closed
  have hKD : K ⊆ domain := inter_subset_left
  apply consistent_of_positive_excludes m (K := K) _ _ hs hfit
  · refine ⟨1,one_pos,hE.mono ?_ le_rfl⟩
    intro q hq
    exact ⟨hq.1, fun h ↦ hq.2 ⟨hq.1,h⟩⟩
  · intro ε hε
    let A := K ∩ {q : V | ε ≤ dist q p}
    have hA : IsCompact A := hK.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : p ∉ A := by
      intro h
      have h' : ε ≤ dist p p := h.2
      simp at h'
      linarith
    apply compact_excludes_of_continuous sample hA inter_subset_left hpA
      (measurable_logDensity p) (logarithm_integrable ht ht2 hp)
      (fun q _ ↦ measurable_logDensity q) (fun q hq ↦ logarithm_integrable ht ht2 (hKD hq))
      (fun x ↦ (Face.StudentT.logDensity_continuousOn x).mono hKD) _
      (fun q hq hn ↦ population_strict ht ht2 (hKD hq) hn)
    intro q hq
    obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
    refine ⟨univ,fun _ ↦ B+R,isOpen_univ,mem_univ q,integrable_const _,?_⟩
    filter_upwards [] with x
    intro u hu
    have hh := hB x u (hKD hu.1)
    have hN : ‖u‖ ≤ R := by simpa [Metric.mem_closedBall] using hu.1.2
    have h1 := (PiLp.norm_apply_le u 1).trans hN
    have hn := penalty_nonneg x u
    change 0 ≤ log (1+((x-u 0)*exp (-u 1))^2/2) at hn
    linarith [(abs_le.mp h1).1]

/-- Finite-shape normalizing term in inverse-df coordinates, without scale. -/
noncomputable def normalizer (t : ℝ) : ℝ :=
  -log (2*Real.pi)/2 + log (Gamma ((t⁻¹+1)/2)) -
    log (Gamma (t⁻¹/2)) - log (t⁻¹/2)/2

theorem analytic_normalizer {t : ℝ} (ht : 0 < t) : AnalyticAt ℝ normalizer t := by
  have hi : AnalyticAt ℝ (fun t : ℝ ↦ t⁻¹) t := analyticAt_id.inv ht.ne'
  have h1 : AnalyticAt ℝ (fun t : ℝ ↦ (t⁻¹+1)/2) t :=
    (hi.add analyticAt_const).div_const
  have h2 : AnalyticAt ℝ (fun t : ℝ ↦ t⁻¹/2) t := hi.div_const
  have hGa := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < (t⁻¹+1)/2 by positivity)).comp (f := fun u : ℝ ↦ (u⁻¹+1)/2) h1
  have hGb := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < t⁻¹/2 by positivity)).comp (f := fun u : ℝ ↦ u⁻¹/2) h2
  have hlog : AnalyticAt ℝ (fun u : ℝ ↦ log (u⁻¹/2)/2) t :=
    (h2.log (by positivity : 0 < t⁻¹/2)).div_const
  change AnalyticAt ℝ (fun u : ℝ ↦ -log (2*Real.pi)/2 + log (Gamma ((u⁻¹+1)/2)) - log (Gamma (u⁻¹/2)) - log (u⁻¹/2)/2) t
  exact ((analyticAt_const.add hGa).sub hGb).sub hlog

noncomputable def finiteLogDensity (x : ℝ) (p : V) : ℝ :=
  let t := p 2
  let z := (x-p 0)*exp (-p 1)
  normalizer t - p 1 - (t⁻¹+1)/2 * log (1+t*z^2)

theorem finiteLogDensity_eq (x : ℝ) {p : V} (ht : 0 < p 2) :
    finiteLogDensity x p = logDensity x p := by
  unfold finiteLogDensity normalizer logDensity
  simp only [ht.ne',ite_false]
  ring

theorem analytic_finiteLogDensity (x : ℝ) {p : V} (ht : 0 < p 2) :
    AnalyticAt ℝ (finiteLogDensity x) p := by
  have hc (i : Fin 3) : AnalyticAt ℝ (fun q : V ↦ q i) p :=
    ((Face.StudentT.coordCLM i).analyticAt p).congr
      (Eventually.of_forall fun q ↦ Face.StudentT.axis_inner i q)
  have hz : AnalyticAt ℝ (fun q : V ↦ (x-q 0)*exp (-q 1)) p :=
    (analyticAt_const.sub (hc 0)).mul ((hc 1).neg.rexp)
  have hprod := (hc 2).mul (hz.pow 2)
  have harg : AnalyticAt ℝ (fun q : V ↦ 1+q 2*((x-q 0)*exp (-q 1))^2) p :=
    analyticAt_const.add hprod
  have hpos : 0 < 1+p 2*((x-p 0)*exp (-p 1))^2 := by positivity
  have hlog0 : AnalyticAt ℝ Real.log (1+p 2*((x-p 0)*exp (-p 1))^2) :=
    analyticAt_id.log hpos
  have hlog := hlog0.comp (f := fun q : V ↦ 1+q 2*((x-q 0)*exp (-q 1))^2) harg
  have hN := (analytic_normalizer ht).comp (f := fun q : V ↦ q 2) (hc 2)
  have hcoef : AnalyticAt ℝ (fun q : V ↦ ((q 2)⁻¹+1)/2) p :=
    (((hc 2).inv ht.ne').add analyticAt_const).div_const
  exact (hN.sub (hc 1)).sub (hcoef.mul hlog)

theorem analytic_logDensity (x : ℝ) {p : V} (ht : 0 < p 2) :
    AnalyticAt ℝ (logDensity x) p := by
  apply (analytic_finiteLogDensity x ht).congr
  filter_upwards [(PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt
    (Ioi_mem_nhds ht)] with q hq
  exact finiteLogDensity_eq x hq

noncomputable def residual (x : ℝ) (p : V) : ℝ := (x-p 0)*exp (-p 1)
noncomputable def denominator (x : ℝ) (p : V) : ℝ := 1+p 2*(residual x p)^2

theorem denominator_pos (x : ℝ) {p : V} (ht : 0 < p 2) :
    0 < denominator x p := by unfold denominator; positivity

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  let z := residual x p
  let D := denominator x p
  let t := p 2
  ![(1+t)*z*exp (-p 1)/D,
    -1+(1+t)*z^2/D,
    deriv normalizer t + log D/(2*t^2) - (1+t)/(2*t)*z^2/D] i

noncomputable def gradient (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 (fun i ↦ scoreCoord x p i)

private theorem coord_apply (i : Fin 3) (w : V) :
    Face.StudentT.coordCLM i w = w i := Face.StudentT.axis_inner i w

private theorem coord_deriv (i : Fin 3) (p : V) :
    HasFDerivAt (fun w : V ↦ w i) (Face.StudentT.coordCLM i) p := by
  rw [← show (⇑(Face.StudentT.coordCLM i)) = (fun w : V ↦ w i) from funext (coord_apply i)]
  exact (Face.StudentT.coordCLM i).hasFDerivAt

private theorem residual_deriv (x : ℝ) (p : V) :
    HasFDerivAt (residual x) (-(exp (-p 1)) • Face.StudentT.coordCLM 0 -
      residual x p • Face.StudentT.coordCLM 1) p := by
  have h := ((coord_deriv 0 p).const_sub x).mul ((coord_deriv 1 p).neg.exp)
  convert h using 1 <;> first | rfl | (ext w; simp [residual,coord_apply]; ring)

private theorem denominator_deriv (x : ℝ) (p : V) :
    HasFDerivAt (denominator x)
      ((residual x p)^2 • Face.StudentT.coordCLM 2 +
        (2*p 2*residual x p) • (-(exp (-p 1)) • Face.StudentT.coordCLM 0 -
          residual x p • Face.StudentT.coordCLM 1)) p := by
  have h := ((coord_deriv 2 p).mul ((residual_deriv x p).pow 2)).const_add 1
  convert h using 1 <;> first | rfl | (ext w; simp [coord_apply]; ring)

theorem gradient_deriv (x : ℝ) {p : V} (ht : 0 < p 2) :
    HasFDerivAt (logDensity x) (∑ i : Fin 3, scoreCoord x p i • Face.StudentT.coordCLM i) p := by
  have hnorm := (analytic_normalizer ht).differentiableAt.hasDerivAt.comp_hasFDerivAt p
    (coord_deriv 2 p)
  have hinv := (hasDerivAt_inv ht.ne').comp_hasFDerivAt p (coord_deriv 2 p)
  have hcoef := ((hinv.add_const 1).const_mul (1/2:ℝ))
  have hlog := (denominator_deriv x p).log (denominator_pos x ht).ne'
  have h := (hnorm.sub (coord_deriv 1 p)).sub (hcoef.mul hlog)
  have h' : HasFDerivAt (finiteLogDensity x)
      (∑ i : Fin 3, scoreCoord x p i • Face.StudentT.coordCLM i) p := by
    convert h using 1
    · funext q
      simp only [finiteLogDensity,denominator,residual,Function.comp_apply,Pi.sub_apply,Pi.mul_apply]
      ring
    · ext w
      simp only [Fin.sum_univ_three,smul_apply,smul_eq_mul,coord_apply,scoreCoord,
        Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
        Matrix.head_cons,Matrix.tail_cons,add_apply,sub_apply,neg_apply,Pi.mul_apply,
        Function.comp_apply]
      field_simp [ht.ne', (denominator_pos x ht).ne']
      ring
  apply h'.congr_of_eventuallyEq
  filter_upwards [(PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt
    (Ioi_mem_nhds ht)] with q hq
  exact (finiteLogDensity_eq x hq).symm

noncomputable def hessEntry (x : ℝ) (p : V) (i j : Fin 3) : ℝ :=
  let z := residual x p
  let D := denominator x p
  let t := p 2
  let e := exp (-p 1)
  ![![(1+t)*e^2*(t*z^2-1)/D^2,
      -2*(1+t)*e*z/D^2,
      e*z*(1-z^2)/D^2],
    ![-2*(1+t)*e*z/D^2,
      -2*(1+t)*z^2/D^2,
      z^2*(1-z^2)/D^2],
    ![e*z*(1-z^2)/D^2,
      z^2*(1-z^2)/D^2,
      deriv (deriv normalizer) t - log D/t^3 + z^2/(t^2*D) +
        (1+t)/(2*t)*z^4/D^2]] i j

theorem hessEntry_symmetric (x : ℝ) (p : V) (i j : Fin 3) :
    hessEntry x p i j = hessEntry x p j i := by
  fin_cases i <;> fin_cases j <;> rfl

theorem scoreCoord_deriv (x : ℝ) {p : V} (ht : 0 < p 2) (i : Fin 3) :
    HasFDerivAt (fun q ↦ scoreCoord x q i)
      (∑ j : Fin 3, hessEntry x p i j • Face.StudentT.coordCLM j) p := by
  have hz := residual_deriv x p
  have hD := denominator_deriv x p
  have hDP := denominator_pos x ht
  have hDi := (hasDerivAt_inv hDP.ne').comp_hasFDerivAt p hD
  have htD := coord_deriv 2 p
  have hti := (hasDerivAt_inv ht.ne').comp_hasFDerivAt p htD
  have hE := (coord_deriv 1 p).neg.exp
  have hN := (analytic_normalizer ht).deriv.differentiableAt.hasDerivAt.comp_hasFDerivAt p htD
  have hL := hD.log hDP.ne'
  have h0 := (((htD.const_add 1).mul hz).mul hE).mul hDi
  have h1 := (((htD.const_add 1).mul (hz.pow 2)).mul hDi).add_const (-1)
  have h2 := (hN.add ((hL.mul (hti.pow 2)).const_mul (1/2:ℝ))).sub
    (((((htD.const_add 1).mul hti).const_mul (1/2:ℝ)).mul (hz.pow 2)).mul hDi)
  fin_cases i
  · change HasFDerivAt (fun q ↦ scoreCoord x q 0)
      (∑ j : Fin 3, hessEntry x p 0 j • Face.StudentT.coordCLM j) p
    convert h0 using 1
    · funext q
      simp only [scoreCoord,Fin.isValue,Matrix.cons_val_zero,Function.comp_apply,Pi.mul_apply,Pi.neg_apply]
      ring
    · ext w
      simp only [hessEntry,Fin.sum_univ_three,smul_apply,smul_eq_mul,coord_apply,
        Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,
        add_apply,sub_apply,neg_apply,Function.comp_apply,Pi.neg_apply,Pi.pow_apply,Pi.add_apply,Pi.mul_apply]
      field_simp [hDP.ne',ht.ne']
      unfold denominator
      field_simp [ht.ne']
      ring
  · change HasFDerivAt (fun q ↦ scoreCoord x q 1)
      (∑ j : Fin 3, hessEntry x p 1 j • Face.StudentT.coordCLM j) p
    convert h1 using 1
    · funext q
      simp only [scoreCoord,Fin.isValue,Matrix.cons_val_one,Matrix.cons_val_zero,Matrix.head_cons,Matrix.tail_cons,Function.comp_apply,Pi.mul_apply,Pi.neg_apply]
      ring
    · ext w
      simp only [hessEntry,Fin.sum_univ_three,smul_apply,smul_eq_mul,coord_apply,
        Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,
        add_apply,sub_apply,neg_apply,Function.comp_apply,Pi.neg_apply,Pi.pow_apply,Pi.add_apply,Pi.mul_apply]
      field_simp [hDP.ne',ht.ne']
      unfold denominator
      field_simp [ht.ne']
      ring
  · change HasFDerivAt (fun q ↦ scoreCoord x q 2)
      (∑ j : Fin 3, hessEntry x p 2 j • Face.StudentT.coordCLM j) p
    convert h2 using 1
    · funext q
      simp only [scoreCoord,Fin.isValue,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,
        Function.comp_apply,Pi.mul_apply,Pi.sub_apply,Pi.add_apply,Pi.pow_apply,Pi.neg_apply]
      ring
    · ext w
      simp only [hessEntry,Fin.sum_univ_three,smul_apply,smul_eq_mul,coord_apply,
        Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,
        add_apply,sub_apply,neg_apply,Function.comp_apply,Pi.mul_apply,Pi.pow_apply]
      field_simp [hDP.ne',ht.ne']
      unfold denominator
      field_simp [ht.ne']
      ring_nf
      field_simp [ht.ne']
      ring

/-- All Hessian entries admit an envelope growing at most quadratically
in the standardized residual on any compact positive inverse-df range.
The rational location and scale entries are bounded even in the tails. -/
theorem hessEntry_bound_log (x : ℝ) {p : V} (ht : 0 < p 2)
    {K : ℝ} (hK : 1 ≤ K) (hT : p 2 ≤ K) (hTi : (p 2)⁻¹ ≤ K)
    (hE : exp (-p 1) ≤ K) (hN : |deriv (deriv normalizer) (p 2)| ≤ K)
    {W : ℝ} (hW : 0 ≤ W) (hlogW : |log (denominator x p)| ≤ (K+1)*W)
    (i j : Fin 3) :
    |hessEntry x p i j| ≤ 16*(K+1)^8*(1+W) := by
  let z := residual x p
  let D := denominator x p
  let t := p 2
  let e := exp (-p 1)
  let A := K+1
  have hA : 1 ≤ A := by dsimp [A]; linarith
  have hA0 : 0 ≤ A := by linarith
  have ht0 : 0 < t := ht
  have hD : 0 < D := denominator_pos x ht
  have hD1 : 1 ≤ D := by dsimp [D,denominator]; nlinarith [mul_nonneg ht.le (sq_nonneg (residual x p))]
  have hDz : t*z^2 ≤ D := by dsimp [D,t,z,denominator]; linarith
  let u := z^2/D
  let v := z/D
  let w := D⁻¹
  have hu0 : 0 ≤ u := div_nonneg (sq_nonneg _) hD.le
  have hu : u ≤ K := by
    have hh : u ≤ t⁻¹ := by
      apply (div_le_iff₀ hD).2
      have h := mul_le_mul_of_nonneg_left hDz (inv_nonneg.mpr ht0.le)
      rw [← mul_assoc,inv_mul_cancel₀ ht0.ne',one_mul] at h
      exact h
    exact hh.trans hTi
  have hw0 : 0 ≤ w := inv_nonneg.mpr hD.le
  have hw : w ≤ 1 := inv_le_one_of_one_le₀ hD1
  have hv : |v| ≤ A := by
    have hh : |z| ≤ 1+z^2 := by nlinarith [sq_nonneg (|z|-1),sq_abs z]
    rw [show v = z/D from rfl,abs_div,abs_of_pos hD]
    have hh' := div_le_div_of_nonneg_right hh hD.le
    rw [add_div,one_div] at hh'
    change |z|/D ≤ w+u at hh'
    dsimp [A]
    linarith
  have he0 : 0 ≤ e := (exp_pos _).le
  have he : |e| ≤ A := by rw [abs_of_nonneg he0]; dsimp [A]; linarith
  have hta : |t| ≤ A := by rw [abs_of_pos ht0]; dsimp [A]; linarith
  have hta' : |1+t| ≤ A := by rw [abs_of_nonneg (by linarith)]; dsimp [A]; linarith
  have hti' : |t⁻¹| ≤ A := by rw [abs_of_pos (inv_pos.mpr ht0)]; dsimp [A]; linarith
  have huw : |u| ≤ A := by rw [abs_of_nonneg hu0]; dsimp [A]; linarith
  have hww : |w| ≤ A := by rw [abs_of_nonneg hw0]; linarith
  have hdiff : |w-u| ≤ 2*A := (abs_sub _ _).trans (by linarith)
  have htu : |t*u-w| ≤ 2*A^2 := by
    refine (abs_sub _ _).trans ?_
    rw [abs_mul]
    have hh := mul_le_mul hta huw (abs_nonneg _) hA0
    nlinarith [mul_nonneg (sub_nonneg.mpr hA) hA0]
  have hlog : |log D| ≤ A*W := hlogW
  have hpow (k : ℕ) (hk : k ≤ 8) : A^k ≤ A^8 := pow_le_pow_right₀ hA hk
  have hdom : 0 ≤ W := hW
  have hnorm (c : ℝ) (hc : 0 ≤ c) {k : ℕ} (hk : k ≤ 8) (hc' : c ≤ 16) :
      c*A^k ≤ 16*A^8*(1+W) := by
    have hh := mul_le_mul hc' (hpow k hk) (pow_nonneg hA0 _) (by norm_num : (0:ℝ) ≤ 16)
    exact hh.trans (le_mul_of_one_le_right (by positivity) (by linarith))
  have h00 : |(1+t)*e^2*(t*u-w)*w| ≤ 2*A^6 := by
    rw [abs_mul,abs_mul,abs_mul,abs_pow]
    calc
      _ ≤ A*A^2*(2*A^2)*A := by
        gcongr
      _ = _ := by ring
  have h01 : |-2*(1+t)*e*v*w| ≤ 2*A^4 := by
    simp only [abs_mul,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
    calc
      _ ≤ 2*A*A*A*A := by gcongr
      _ = _ := by ring
  have h02 : |e*v*(w-u)| ≤ 2*A^3 := by
    rw [abs_mul,abs_mul]
    calc
      _ ≤ A*A*(2*A) := by gcongr
      _ = _ := by ring
  have h11 : |-2*(1+t)*u*w| ≤ 2*A^3 := by
    simp only [abs_mul,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
    calc
      _ ≤ 2*A*A*A := by gcongr
      _ = _ := by ring
  have h12 : |u*(w-u)| ≤ 2*A^2 := by
    rw [abs_mul]
    calc
      _ ≤ A*(2*A) := by gcongr
      _ = _ := by ring
  have h22 : |deriv (deriv normalizer) t - log D*t⁻¹^3 +
      u*t⁻¹^2 + (1+t)/2*t⁻¹*u^2| ≤ 4*A^4*(1+W) := by
    have hN' : |deriv (deriv normalizer) t| ≤ A := by dsimp [A]; linarith
    have h1 : |log D*t⁻¹^3| ≤ A^4*W := by
      rw [abs_mul,abs_pow]
      calc
        _ ≤ (A*W)*A^3 := by gcongr
        _ = _ := by ring
    have h2 : |u*t⁻¹^2| ≤ A^3 := by
      rw [abs_mul,abs_pow]
      calc
        _ ≤ A*A^2 := by gcongr
        _ = _ := by ring
    have h3 : |(1+t)/2*t⁻¹*u^2| ≤ A^4 := by
      rw [abs_mul,abs_mul,abs_div,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
      calc
        _ ≤ A/2*A*A^2 := by gcongr
        _ ≤ _ := by nlinarith [pow_nonneg hA0 4]
    have h : |deriv (deriv normalizer) t - log D*t⁻¹^3 +
        u*t⁻¹^2 + (1+t)/2*t⁻¹*u^2| ≤
      |deriv (deriv normalizer) t| + |log D*t⁻¹^3| +
        |u*t⁻¹^2| + |(1+t)/2*t⁻¹*u^2| :=
      by
        refine (abs_add_le _ _).trans (add_le_add ?_ le_rfl)
        refine (abs_add_le _ _).trans (add_le_add ?_ le_rfl)
        exact abs_sub _ _
    have hA1 := pow_le_pow_right₀ hA (show 1 ≤ 4 by decide)
    have hA3 := pow_le_pow_right₀ hA (show 3 ≤ 4 by decide)
    simp only [pow_one] at hA1
    nlinarith only [h,hN',h1,h2,h3,hA1,hA3,mul_nonneg (pow_nonneg hA0 4) hdom]
  have e00 : hessEntry x p 0 0 = (1+t)*e^2*(t*u-w)*w := by
    simp only [hessEntry,Matrix.cons_val_zero]
    dsimp [t,e,u,w,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne'] <;> ring
  have e01 : hessEntry x p 0 1 = -2*(1+t)*e*v*w := by
    simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons,Matrix.tail_cons]
    dsimp [t,e,v,w,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne']
  have e02 : hessEntry x p 0 2 = e*v*(w-u) := by
    simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons]
    dsimp [e,v,w,u,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne']
  have e11 : hessEntry x p 1 1 = -2*(1+t)*u*w := by
    simp only [hessEntry,Matrix.cons_val_one,Matrix.cons_val_zero,Matrix.head_cons,Matrix.tail_cons]
    dsimp [t,u,w,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne']
  have e12 : hessEntry x p 1 2 = u*(w-u) := by
    simp only [hessEntry,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.cons_val_zero,Matrix.head_cons,Matrix.tail_cons]
    dsimp [u,w,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne']
  have e22 : hessEntry x p 2 2 = deriv (deriv normalizer) t - log D*t⁻¹^3 +
      u*t⁻¹^2 + (1+t)/2*t⁻¹*u^2 := by
    simp only [hessEntry,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons]
    dsimp [t,u,z,D]
    field_simp [show denominator x p ≠ 0 from hD.ne',ht.ne'] <;> ring
  have h22' : 4*A^4*(1+W) ≤ 16*A^8*(1+W) := by
    apply mul_le_mul_of_nonneg_right _ (by positivity)
    have hh := hpow 4 (by decide)
    linarith only [hh,pow_nonneg hA0 8]
  fin_cases i <;> fin_cases j
  all_goals first
    | change |hessEntry x p 0 0| ≤ _; rw [e00]; exact h00.trans (hnorm 2 (by norm_num) (k := 6) (by decide) (by norm_num))
    | change |hessEntry x p 0 1| ≤ _; rw [e01]; exact h01.trans (hnorm 2 (by norm_num) (k := 4) (by decide) (by norm_num))
    | change |hessEntry x p 1 0| ≤ _; rw [hessEntry_symmetric x p 1 0,e01]; exact h01.trans (hnorm 2 (by norm_num) (k := 4) (by decide) (by norm_num))
    | change |hessEntry x p 0 2| ≤ _; rw [e02]; exact h02.trans (hnorm 2 (by norm_num) (k := 3) (by decide) (by norm_num))
    | change |hessEntry x p 2 0| ≤ _; rw [hessEntry_symmetric x p 2 0,e02]; exact h02.trans (hnorm 2 (by norm_num) (k := 3) (by decide) (by norm_num))
    | change |hessEntry x p 1 1| ≤ _; rw [e11]; exact h11.trans (hnorm 2 (by norm_num) (k := 3) (by decide) (by norm_num))
    | change |hessEntry x p 1 2| ≤ _; rw [e12]; exact h12.trans (hnorm 2 (by norm_num) (k := 2) (by decide) (by norm_num))
    | change |hessEntry x p 2 1| ≤ _; rw [hessEntry_symmetric x p 2 1,e12]; exact h12.trans (hnorm 2 (by norm_num) (k := 2) (by decide) (by norm_num))
    | change |hessEntry x p 2 2| ≤ _; rw [e22]; exact h22.trans h22'

theorem hessEntry_bound (x : ℝ) {p : V} (ht : 0 < p 2)
    {K : ℝ} (hK : 1 ≤ K) (hT : p 2 ≤ K) (hTi : (p 2)⁻¹ ≤ K)
    (hE : exp (-p 1) ≤ K) (hN : |deriv (deriv normalizer) (p 2)| ≤ K)
    (i j : Fin 3) :
    |hessEntry x p i j| ≤ 16*(K+1)^8*(1+(residual x p)^2) := by
  have hD := denominator_pos x ht
  have hD1 : 1 ≤ denominator x p := by unfold denominator; exact le_add_of_nonneg_right (mul_nonneg ht.le (sq_nonneg _))
  have hh : |log (denominator x p)| ≤ (K+1)*(residual x p)^2 := by
    rw [abs_of_nonneg (log_nonneg hD1)]
    have h := log_le_sub_one_of_pos hD
    have hle : log (denominator x p) ≤ p 2*(residual x p)^2 := by
      unfold denominator at h ⊢; linarith only [h]
    exact hle.trans (mul_le_mul_of_nonneg_right (by linarith) (sq_nonneg _))
  exact hessEntry_bound_log x ht hK hT hTi hE hN (sq_nonneg _) hh i j

/-- Logarithmic growth bounded by a square-root residual, so the square
of the shape score needs only a first absolute moment. -/
theorem log_denominator_sqrt_bound (x : ℝ) {p : V} (ht : 0 < p 2)
    {K : ℝ} (hK : 1 ≤ K) (hT : p 2 ≤ K) :
    |log (denominator x p)| ≤ 4*(K+1)*sqrt |residual x p| := by
  let z := residual x p
  let t := p 2
  let A := K+1
  let u := sqrt (sqrt t*|z|)
  have hu : 0 ≤ u := sqrt_nonneg _
  have hu4 : u^4 = t*z^2 := by
    change (sqrt (sqrt t*|z|))^4 = _
    rw [show (sqrt (sqrt t*|z|))^4 = ((sqrt (sqrt t*|z|))^2)^2 by ring,
      sq_sqrt (by positivity),mul_pow,sq_sqrt ht.le,sq_abs]
  have hD : denominator x p = 1+u^4 := by
    unfold denominator
    change 1+t*z^2 = _
    rw [hu4]
  have hD1 : 1 ≤ denominator x p := by rw [hD]; exact le_add_of_nonneg_right (pow_nonneg hu 4)
  have hpoly : 1+u^4 ≤ (1+u)^4 := by
    nlinarith only [hu,pow_nonneg hu 2,pow_nonneg hu 3]
  have hDpos := denominator_pos x ht
  have hdu : denominator x p ≤ (1+u)^4 := by rw [hD]; exact hpoly
  have hl := log_le_log hDpos hdu
  rw [log_pow] at hl
  have hl' := log_le_sub_one_of_pos (show 0 < 1+u by linarith)
  have ha : 1 ≤ A := by dsimp [A]; linarith
  have hroot : sqrt (sqrt t) ≤ A := by
    apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
    rw [sq_sqrt (sqrt_nonneg _)]
    apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
    rw [sq_sqrt ht.le]
    dsimp [A,t]
    nlinarith only [hK,hT,pow_nonneg (show 0 ≤ K by linarith) 2,
      pow_nonneg (show 0 ≤ K by linarith) 3,pow_nonneg (show 0 ≤ K by linarith) 4]
  have hu' : u ≤ A*sqrt |z| := by
    dsimp [u]
    rw [sqrt_mul (sqrt_nonneg t)]
    exact mul_le_mul_of_nonneg_right hroot (sqrt_nonneg _)
  rw [abs_of_nonneg (log_nonneg hD1)]
  change log (denominator x p) ≤ 4*A*sqrt |z|
  norm_num at hl
  linarith only [hl,hl',hu']

/-- Finite first absolute moment for every df>1, even below the
finite-variance threshold. -/
theorem abs_integrable {p : V} (ht : 0 < p 2) (ht1 : p 2 < 1) :
    Integrable (fun x : ℝ ↦ |x|) (law p) := by
  let a := ((p 2)⁻¹+1)/2
  let t := p 2*exp (-p 1)^2
  let C := exp (-p 1-log (2*Real.pi)/2+log (Gamma (((p 2)⁻¹+1)/2))-
    log (Gamma ((p 2)⁻¹/2))-log ((p 2)⁻¹/2)/2)
  have ht' : 0 < t := by dsimp [t]; positivity
  have hν : 1 < (p 2)⁻¹ := by
    rw [← one_div]; exact (lt_div_iff₀ ht).mpr (by simpa using ht1)
  have ha : 1/2 < a-1/2 := by dsimp [a]; linarith
  let B := sqrt (2*(t⁻¹+(p 0)^2))
  have hB : 0 ≤ B := sqrt_nonneg _
  have hB2 : B^2 = 2*(t⁻¹+(p 0)^2) := sq_sqrt (by positivity)
  have hi := (kernel_integrable_shift (m := p 0) ha ht').const_mul (C*B)
  rw [integrable_law_iff]
  apply hi.mono' ((measurable_density p).mul continuous_abs.measurable).aestronglyMeasurable
  filter_upwards [] with x
  let u := 1+t*(x-p 0)^2
  have hu : 0 < u := by dsimp [u]; positivity
  have hu1 : 1 ≤ u := by dsimp [u]; exact le_add_of_nonneg_right (mul_nonneg ht'.le (sq_nonneg _))
  have hxs : x^2 ≤ B^2*u := by
    rw [hB2]
    have h1 : (x-p 0)^2 ≤ t⁻¹*u := by dsimp [u]; field_simp; nlinarith
    have h2 := mul_le_mul_of_nonneg_left hu1 (sq_nonneg (p 0))
    nlinarith only [h1,h2,sq_nonneg (x-2*p 0)]
  have hxabs : |x| ≤ B*sqrt u := by
    apply (sq_le_sq₀ (abs_nonneg _) (by positivity)).mp
    rw [sq_abs,mul_pow,sq_sqrt hu.le]
    exact hxs
  rw [density_eq_kernel ht]
  simp only [Pi.mul_apply]
  change ‖C*u^(-a)*|x|‖ ≤ C*B*u^(-(a-1/2))
  have hC : 0 ≤ C := (exp_pos _).le
  rw [Real.norm_of_nonneg (mul_nonneg (mul_nonneg hC (rpow_nonneg hu.le _)) (abs_nonneg _))]
  have he : u^(-(a-1/2)) = u^(-a)*sqrt u := by
    rw [sqrt_eq_rpow,← rpow_add hu]
    congr 1
    ring
  rw [he]
  calc
    _ ≤ C*u^(-a)*(B*sqrt u) :=
      mul_le_mul_of_nonneg_left hxabs (mul_nonneg hC (rpow_nonneg hu.le _))
    _ = _ := by ring

theorem sqrt_density_integrable {p : V} (ht : 0 < p 2) (ht1 : p 2 < 1) :
    Integrable (fun x ↦ sqrt (density p x)) := by
  let a := ((p 2)⁻¹+1)/2
  let t := p 2*exp (-p 1)^2
  let C := exp (-p 1-log (2*Real.pi)/2+log (Gamma (((p 2)⁻¹+1)/2))-
    log (Gamma ((p 2)⁻¹/2))-log ((p 2)⁻¹/2)/2)
  have ht' : 0 < t := by dsimp [t]; positivity
  have hν : 1 < (p 2)⁻¹ := by
    rw [← one_div]; exact (lt_div_iff₀ ht).mpr (by simpa using ht1)
  have ha : 1/2 < a/2 := by dsimp [a]; linarith
  apply ((kernel_integrable_shift (m := p 0) ha ht').const_mul (sqrt C)).congr
  filter_upwards [] with x
  rw [density_eq_kernel ht]
  change sqrt C * (1+t*(x-p 0)^2)^(-(a/2)) =
    sqrt (C*(1+t*(x-p 0)^2)^(-a))
  have hC : 0 ≤ C := (exp_pos _).le
  rw [sqrt_mul hC,sqrt_eq_rpow ((1+t*(x-p 0)^2)^(-a)),← rpow_mul (by positivity)]
  congr 2
  ring

theorem logarithm_integrable_truth_first {p : V} (ht : 0 < p 2) (ht1 : p 2 < 1) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  have hp : p ∈ domain := ⟨ht.le,ht1.le⟩
  letI := law_isProbabilityMeasure hp
  let K := max 1 (p 2)
  have hK : 1 ≤ K := le_max_left _ _
  have htK : p 2 ≤ K := le_max_right _ _
  let A := 4*(K+1)
  have hA : 0 ≤ A := by dsimp [A]; linarith
  have hi : Integrable (fun x : ℝ ↦ 1+exp (-p 1)*(|x|+|p 0|)) (law p) :=
    (integrable_const 1).add (((abs_integrable ht ht1).add (integrable_const _)).const_mul _)
  have hil : Integrable (fun x ↦ log (denominator x p)) (law p) := by
    apply (hi.const_mul A).mono' (by
      exact (measurable_log.comp (by unfold denominator residual; fun_prop)).aestronglyMeasurable)
    filter_upwards [] with x
    rw [Real.norm_eq_abs]
    have h := log_denominator_sqrt_bound x ht hK htK
    have hz : sqrt |residual x p| ≤ 1+|residual x p| := by
      apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
      rw [sq_sqrt (abs_nonneg _)]
      nlinarith [abs_nonneg (residual x p)]
    have hz' : |residual x p| ≤ exp (-p 1)*(|x|+|p 0|) := by
      unfold residual
      rw [abs_mul,abs_of_pos (exp_pos _),mul_comm]
      exact mul_le_mul_of_nonneg_left (abs_sub _ _) (exp_pos _).le
    exact h.trans (mul_le_mul_of_nonneg_left (by linarith) hA)
  have h := (integrable_const (normalizer (p 2)-p 1)).sub
    (hil.const_mul (((p 2)⁻¹+1)/2))
  apply h.congr
  filter_upwards [] with x
  rw [← finiteLogDensity_eq x ht]
  rfl

private theorem bulkWeight_mean_first {p : V} (ht : 0 < p 2) (ht1 : p 2 < 1) :
    ∃ M > (0:ℝ), (3/4:ℝ) ≤ ∫ x, bulkWeight M x ∂law p := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨ht.le,ht1.le⟩)
  let E := ∫ x : ℝ, |x| ∂law p
  have hE : 0 ≤ E := integral_nonneg fun _ ↦ abs_nonneg _
  let M := 4*(E+1)
  have hM : 0 < M := by dsimp [M]; linarith
  refine ⟨M,hM,?_⟩
  have hi := (integrable_const (1:ℝ)).sub ((abs_integrable ht ht1).div_const M)
  have hb (x : ℝ) : 1-|x|/M ≤ bulkWeight M x := by
    by_cases hx : |x| ≤ M
    · have hq : 0 ≤ |x|/M := div_nonneg (abs_nonneg _) hM.le
      have hq' : |x|/M ≤ 1 := (div_le_one hM).mpr hx
      have hh : (|x|/M)^2 ≤ |x|/M := by nlinarith
      rw [div_pow,sq_abs] at hh
      unfold bulkWeight
      exact (show 1-|x|/M ≤ 1-x^2/M^2 by linarith).trans (le_max_right _ _)
    · have hq : 1 ≤ |x|/M := (le_div_iff₀ hM).mpr (by simpa using (le_of_not_ge hx))
      exact (show 1-|x|/M ≤ 0 by linarith).trans (bulkWeight_bounds M x).1
  have h := integral_mono hi (bulkWeight_integrable M) hb
  simp only [Pi.sub_apply] at h
  have he : (∫ x, 1-|x|/M ∂law p) = 1-E/M := by
    rw [integral_sub (integrable_const _) ((abs_integrable ht ht1).div_const _),integral_div]
    simp [E]
  rw [he] at h
  have hquot : E/M ≤ 1/4 := (div_le_iff₀ hM).mpr (by dsimp [M]; linarith)
  linarith

theorem compact_exclusion_first {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (ht : 0 < p 2) (ht1 : p 2 < 1)
    (sample : IIDSample P (law p)) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall 0 R) 1 := by
  have hp : p ∈ domain := ⟨ht.le,ht1.le⟩
  letI := law_isProbabilityMeasure hp
  obtain ⟨M,hM,hbulk⟩ := bulkWeight_mean_first ht ht1
  obtain ⟨d,hd,haway⟩ := awayWeight_mean hp
  exact compact_exclusion sample p (logarithm_integrable_truth_first ht ht1) hM hd hbulk haway

end Asymptotics.StudentCommon
