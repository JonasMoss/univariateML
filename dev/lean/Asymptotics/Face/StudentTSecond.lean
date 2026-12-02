module

public import Asymptotics.Face.StudentT

set_option linter.style.header false

/-! # Second directional derivative at the normal face -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)

-- The value, first and second derivatives at zero, with differentiability
-- in a neighborhood (needed to identify the derivative as a function).
private structure Jet2 (f : ℝ → ℝ) (a b c : ℝ) : Prop where
  value : f 0 = a
  first : HasDerivAt f b 0
  second : HasDerivAt (deriv f) c 0
  localDiff : ∀ᶠ t in 𝓝 (0 : ℝ), DifferentiableAt ℝ f t

private theorem Jet2.const (a : ℝ) : Jet2 (fun _ ↦ a) a 0 0 :=
  ⟨rfl, hasDerivAt_const _ _, by simpa only [deriv_const'] using (hasDerivAt_const (0 : ℝ) (0 : ℝ)), Eventually.of_forall fun _ ↦ differentiableAt_const _⟩

private theorem Jet2.linear (a : ℝ) : Jet2 (fun t ↦ a*t) 0 a 0 := by
  refine ⟨by simp, ?_, ?_, Eventually.of_forall fun t ↦ ?_⟩
  · simpa using (hasDerivAt_id (0 : ℝ)).const_mul a
  · rw [show deriv (fun t : ℝ ↦ a*t) = fun _ ↦ a by
      funext t; simpa using ((hasDerivAt_id t).const_mul a).deriv]
    exact hasDerivAt_const _ _
  · exact (differentiableAt_id.const_mul a)

private theorem Jet2.add {f g : ℝ → ℝ} {a b c d e k : ℝ}
    (hf : Jet2 f a b c) (hg : Jet2 g d e k) :
    Jet2 (fun t ↦ f t+g t) (a+d) (b+e) (c+k) := by
  refine ⟨by rw [hf.value,hg.value], hf.first.add hg.first, ?_, ?_⟩
  · have he : deriv (fun t ↦ f t+g t) =ᶠ[𝓝 (0 : ℝ)] fun t ↦ deriv f t+deriv g t := by
      filter_upwards [hf.localDiff,hg.localDiff] with t hft hgt
      exact (hft.hasDerivAt.add hgt.hasDerivAt).deriv
    exact (hf.second.add hg.second).congr_of_eventuallyEq he
  · filter_upwards [hf.localDiff,hg.localDiff] with t hft hgt
    exact hft.add hgt

private theorem Jet2.neg {f : ℝ → ℝ} {a b c : ℝ} (hf : Jet2 f a b c) :
    Jet2 (fun t ↦ -f t) (-a) (-b) (-c) := by
  refine ⟨by rw [hf.value], hf.first.neg, ?_, hf.localDiff.mono fun _ h ↦ h.neg⟩
  have he : deriv (fun t ↦ -f t) = fun t ↦ -deriv f t := deriv.neg'
  rw [he]
  exact hf.second.neg

private theorem Jet2.sub {f g : ℝ → ℝ} {a b c d e k : ℝ}
    (hf : Jet2 f a b c) (hg : Jet2 g d e k) :
    Jet2 (fun t ↦ f t-g t) (a-d) (b-e) (c-k) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem Jet2.mul {f g : ℝ → ℝ} {a b c d e k : ℝ}
    (hf : Jet2 f a b c) (hg : Jet2 g d e k) :
    Jet2 (fun t ↦ f t*g t) (a*d) (b*d+a*e) (c*d+2*b*e+a*k) := by
  refine ⟨by rw [hf.value,hg.value], ?_, ?_, ?_⟩
  · have h := hf.first.mul hg.first
    convert h using 1 <;> first | rfl | (rw [hf.value,hg.value] <;> ring)
  · have he : deriv (fun t ↦ f t*g t) =ᶠ[𝓝 (0 : ℝ)]
        fun t ↦ deriv f t*g t+f t*deriv g t := by
      filter_upwards [hf.localDiff,hg.localDiff] with t hft hgt
      convert (hft.hasDerivAt.mul hgt.hasDerivAt).deriv using 1 <;> try ring
    have h := (hf.second.mul hg.first).add (hf.first.mul hg.second)
    apply h.congr_of_eventuallyEq he |>.congr_deriv
    rw [hf.value,hg.value,hf.first.deriv,hg.first.deriv]
    ring
  · filter_upwards [hf.localDiff,hg.localDiff] with t hft hgt
    exact hft.mul hgt

private theorem Jet2.comp_zero {f g : ℝ → ℝ} {b c d e k : ℝ}
    (hf : Jet2 f 0 b c) (hg : Jet2 g d e k) :
    Jet2 (fun t ↦ g (f t)) d (e*b) (k*b^2+e*c) := by
  have h₁ : HasDerivAt g e (f 0) := by rw [hf.value]; exact hg.first
  have h₂ : HasDerivAt (deriv g) k (f 0) := by rw [hf.value]; exact hg.second
  have hnear : ∀ᶠ t in 𝓝 (0 : ℝ), DifferentiableAt ℝ g (f t) := by
    have h := hf.first.continuousAt.tendsto
    rw [hf.value] at h
    exact h.eventually hg.localDiff
  refine ⟨by rw [hf.value,hg.value], ?_, ?_, ?_⟩
  · exact HasDerivAt.comp (h := f) 0 h₁ hf.first
  · have he : deriv (fun t ↦ g (f t)) =ᶠ[𝓝 (0 : ℝ)]
        fun t ↦ deriv g (f t)*deriv f t := by
      filter_upwards [hf.localDiff,hnear] with t hft hgt
      exact (HasDerivAt.comp (h := f) t hgt.hasDerivAt hft.hasDerivAt).deriv
    have h := (HasDerivAt.comp (h := f) 0 h₂ hf.first).mul hf.second
    apply h.congr_of_eventuallyEq he |>.congr_deriv
    simp only [Function.comp_def,hf.value,hf.first.deriv,hg.first.deriv]
    ring
  · filter_upwards [hf.localDiff,hnear] with t hft hgt
    exact hgt.comp t hft

private theorem exp_jet : Jet2 Real.exp 1 1 1 :=
  ⟨Real.exp_zero, by simpa using Real.hasDerivAt_exp 0,
    by rw [Real.deriv_exp]; simpa using Real.hasDerivAt_exp 0,
    Eventually.of_forall fun t ↦ (Real.hasDerivAt_exp t).differentiableAt⟩

private theorem logQuot_jet : Jet2 Binet.logQuot 1 (-1/2) (2/3) :=
  ⟨Binet.logQuot_zero, Binet.logQuot_first, Binet.logQuot_second, by
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1 : ℝ) < 0)] with t ht
    exact (Binet.logQuot_analytic ht).differentiableAt⟩

private theorem tRatio_jet : Jet2 Binet.tRatioExt 0 (-1/4) 0 :=
  ⟨Binet.tRatioExt_zero, Binet.tRatioExt_first, Binet.tRatioExt_second, by
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1 : ℝ) < 0)] with t ht
    exact (Binet.tRatioExt_hasDeriv ht).differentiableAt⟩

/-- Hessian quadratic form at the standard normal truth, evaluated at an
observation x and a direction h. This is a polynomial of degree six in x. -/
@[expose] noncomputable def hessianQuadratic (x : ℝ) (h : V) : ℝ :=
  -(h 0)^2-4*x*h 0*h 1-2*x^2*(h 1)^2+
    2*h 2*(x*h 0+x^2*h 1)*(1-x^2)+(h 2)^2*x^4/2-(h 2)^2*x^6/3

theorem logDensityExt_second_directional (x : ℝ) (h : V) :
    HasDerivAt (deriv (fun t : ℝ ↦ logDensityExt x (t • h)))
      (hessianQuadratic x h) 0 := by
  let m := Jet2.linear (h 0)
  let l := Jet2.linear (h 1)
  let τ := Jet2.linear (h 2)
  have lneg : Jet2 (fun t ↦ -(h 1*t)) 0 (-h 1) 0 := by simpa using l.neg
  let z := ((Jet2.const x).sub m).mul (lneg.comp_zero exp_jet)
  let zz := z.mul z
  have harg : Jet2 (fun t : ℝ ↦ (h 2*t)*
      ((x-h 0*t)*Real.exp (-(h 1*t)))*((x-h 0*t)*Real.exp (-(h 1*t)))) 0
      (h 2*x^2) (2*h 2*(-2*x*h 0-2*x^2*h 1)) := by
    have hh := τ.mul zz
    convert hh using 1 <;> first | rfl | (funext t; ring) | ring
  let q := harg.comp_zero logQuot_jet
  let base := l.neg.sub (Jet2.const (Real.log (2*Real.pi)/2))
  let rat := τ.comp_zero tRatio_jet
  let k := ((((Jet2.const 1).add τ).mul zz).mul q).mul (Jet2.const (1/2))
  have hh := ((base.add rat).sub k).second
  convert hh using 1
  · congr 1
    funext t
    unfold logDensityExt
    simp only [PiLp.smul_apply, smul_eq_mul]
    rw [mul_comm t (h 0), mul_comm t (h 1), mul_comm t (h 2)]
    rw [show h 2*t*((x-h 0*t)*Real.exp (-(h 1*t)))^2 =
      h 2*t*((x-h 0*t)*Real.exp (-(h 1*t)))*((x-h 0*t)*Real.exp (-(h 1*t))) by ring]
    ring
  · unfold hessianQuadratic
    ring

private noncomputable def hessianCoeffs (h : V) : Fin 7 → ℝ :=
  ![-(h 0)^2, -4*h 0*h 1+2*h 2*h 0, -2*(h 1)^2+2*h 2*h 1,
    -2*h 2*h 0, -2*h 2*h 1+(h 2)^2/2,0,-(h 2)^2/3]

private theorem hessian_sum (x : ℝ) (h : V) :
    hessianQuadratic x h = ∑ i : Fin 7, hessianCoeffs h i*x^(i.val) := by
  simp [hessianQuadratic, hessianCoeffs, Fin.sum_univ_succ]
  ring

private theorem gaussian_odd_moment (n : ℕ) (hn : Odd n) :
    (∫ x : ℝ, x^n ∂gaussianReal 0 1) = 0 := by
  have he := gaussianReal_map_neg (μ := 0) (v := 1)
  simp only [neg_zero] at he
  have h := integral_map (μ := gaussianReal 0 1) (φ := fun x : ℝ ↦ -x)
    (by fun_prop) (f := fun x : ℝ ↦ x^n) (by fun_prop)
  rw [he] at h
  have he' : (fun x : ℝ ↦ (-x)^n) = fun x ↦ -(x^n) := by
    funext x
    exact hn.neg_pow x
  change (∫ x : ℝ, x^n ∂gaussianReal 0 1) = ∫ x : ℝ, (-x)^n ∂gaussianReal 0 1 at h
  rw [he', integral_neg] at h
  linarith

theorem hessian_integrable (h : V) :
    Integrable (fun x ↦ hessianQuadratic x h) (gaussianReal 0 1) := by
  simp only [hessian_sum]
  exact integrable_finsetSum _ fun i _ ↦ (gaussian_power_integrable i.val).const_mul _

/-- The expected second directional derivative agrees with minus the
score covariance quadratic form. -/
theorem hessian_mean (h : V) :
    (∫ x, hessianQuadratic x h ∂gaussianReal 0 1) = -⟪information h,h⟫ := by
  simp only [hessian_sum]
  rw [integral_finsetSum _ (fun i _ ↦ (gaussian_power_integrable i.val).const_mul _)]
  simp only [integral_const_mul, Fin.sum_univ_succ, Fin.val_zero, Fin.val_succ]
  have h2 := gaussian_even_moments.1
  have h4 := gaussian_even_moments.2.1
  have h6 := gaussian_even_moments.2.2.1
  rw [gaussian_odd_moment 1 (by decide), gaussian_odd_moment 3 (by decide),
    gaussian_odd_moment 5 (by decide)]
  simp [hessianCoeffs, information_inner, h2,h4,h6]
  ring

/-- The Student kernel after the removable log quotient, with its exact
quadratic approximation in inverse degrees of freedom (fixed standardized
observation). The bound is global in the observation. -/
theorem kernel_shape_remainder (z : ℝ) {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    |-(1+t)*z^2*Binet.logQuot (t*z^2)/2 -
      (-z^2/2+t*(z^4/4-z^2/2)+t^2*(z^4/4-z^6/6))| ≤
      t^3*(z^8/4+z^6/6) := by
  let u := t*z^2
  have hu : 0 ≤ u := mul_nonneg ht.1 (sq_nonneg _)
  have hq := Binet.logQuot_remainder_bound hu
  have he : -(1+t)*z^2*Binet.logQuot (t*z^2)/2 -
      (-z^2/2+t*(z^4/4-z^2/2)+t^2*(z^4/4-z^6/6)) =
      -(1+t)*z^2/2*(Binet.logQuot u-(1-u/2+u^2/3))-t^3*z^6/6 := by
    dsimp [u]
    ring
  rw [he]
  calc
    _ ≤ |-(1+t)*z^2/2*(Binet.logQuot u-(1-u/2+u^2/3))|+|t^3*z^6/6| := abs_sub _ _
    _ = ((1+t)*z^2/2)*|Binet.logQuot u-(1-u/2+u^2/3)|+t^3*z^6/6 := by
      rw [abs_mul, abs_of_nonpos (by exact div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonpos_of_nonneg (by linarith [ht.1]) (sq_nonneg _)) (by norm_num) : -(1+t)*z^2/2 ≤ 0),
        abs_of_nonneg (by positivity [ht.1] : 0 ≤ t^3*z^6/6)]
      ring
    _ ≤ ((1+t)*z^2/2)*(u^3/4)+t^3*z^6/6 :=
      add_le_add_left (mul_le_mul_of_nonneg_left hq (by positivity [ht.1])) _
    _ ≤ t^3*(z^8/4+z^6/6) := by
      dsimp [u]
      have h := mul_le_mul_of_nonneg_right ht.2 (mul_nonneg (pow_nonneg ht.1 3) (by positivity : 0 ≤ z^8))
      nlinarith

/-- A uniform-in-observation polynomial remainder at fixed nuisance
coordinates. This is a deterministic shape Taylor estimate, not yet a
joint stochastic LAN estimate. -/
theorem logDensity_shape_remainder :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ (x : ℝ) (p : V), p ∈ domain →
      let z := (x-p 0)*Real.exp (-p 1)
      let t := p 2
      |logDensity x p -
        (-p 1-Real.log (2*Real.pi)/2-z^2/2+
          t*(z^4/4-z^2/2-1/4)+t^2*(z^4/4-z^6/6))| ≤
        t^3*(C+z^8/4+z^6/6) := by
  obtain ⟨C,hC,hbound⟩ := Binet.tRatioExt_cubic_bound
  refine ⟨C,hC,fun x p hp ↦ ?_⟩
  dsimp only
  let z := (x-p 0)*Real.exp (-p 1)
  let t := p 2
  have ht : t ∈ Icc (0 : ℝ) 1 := hp
  have h₁ := hbound t ht
  have h₂ := kernel_shape_remainder z ht
  have he : logDensity x p -
        (-p 1-Real.log (2*Real.pi)/2-z^2/2+
          t*(z^4/4-z^2/2-1/4)+t^2*(z^4/4-z^6/6)) =
      (Binet.tRatioExt t+t/4) +
      (-(1+t)*z^2*Binet.logQuot (t*z^2)/2 -
        (-z^2/2+t*(z^4/4-z^2/2)+t^2*(z^4/4-z^6/6))) := by
    rw [← logDensityExt_eq x hp]
    unfold logDensityExt z t
    ring
  change |logDensity x p - (-p 1-Real.log (2*Real.pi)/2-z^2/2+
      t*(z^4/4-z^2/2-1/4)+t^2*(z^4/4-z^6/6))| ≤ t^3*(C+z^8/4+z^6/6)
  rw [he]
  calc
    _ ≤ _ := abs_add_le _ _
    _ ≤ C*t^3+t^3*(z^8/4+z^6/6) := add_le_add h₁ h₂
    _ = _ := by ring

end Asymptotics.Face.StudentT
