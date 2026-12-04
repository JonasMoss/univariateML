module

public import Asymptotics.Families.InvGauss
public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
import Asymptotics.Face.NBinomUnconditional
public import UnivariateML.Family.Discrete3PIG
import all UnivariateML.Family.Discrete3PIG
import all Asymptotics.Families.InvGauss
import Mathlib.Probability.Distributions.Poisson.Basic
import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.ContDiff.Polynomial
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Polynomial
open scoped ENNReal NNReal Polynomial Gradient InnerProductSpace
open InnerProductSpace RealInnerProductSpace Matrix

namespace Asymptotics.PIGRegular

open UnivariateML.Discrete3PIG

private theorem bessel_order_coeff (k j : ℕ) (hk : 0 < k) :
    besselCoeff (k+1) (j+1) = besselCoeff k (j+1) + ((k:ℝ)+j)*besselCoeff k j := by
  induction j with
  | zero =>
    simp only [besselCoeff,Nat.cast_zero,zero_add,zero_mul,sub_zero,mul_one,Nat.cast_succ]
    ring
  | succ j ih =>
    have step (a b : ℕ) : besselCoeff a (b+1) =
        (((a:ℝ)*((a:ℝ)-1)-(b:ℝ)*((b:ℝ)+1))/(2*((b:ℝ)+1)))*besselCoeff a b := rfl
    rw [step (k+1) (j+1),ih,step k (j+1)]
    rw [show besselCoeff k (j+1) =
      (((k:ℝ)*((k:ℝ)-1)-(j:ℝ)*((j:ℝ)+1))/(2*((j:ℝ)+1)))*besselCoeff k j from rfl]
    push_cast
    field_simp
    ring

theorem bessel_order_rec (k : ℕ) (hk : 0 < k) :
    besselPolynomial (k+1) = (1+C (k:ℝ)*X)*besselPolynomial k +
      X^2*(besselPolynomial k).derivative := by
  ext j
  rcases j with _ | j
  · simp [coeff_besselPolynomial hk, coeff_besselPolynomial (Nat.succ_pos k),besselCoeff]
  · have he := bessel_order_coeff k j hk
    simp only [add_mul,one_mul,mul_assoc,coeff_add,coeff_C_mul,coeff_X_mul,
      coeff_besselPolynomial hk,coeff_besselPolynomial (Nat.succ_pos k)]
    cases j with
    | zero =>
      simp [coeff_X_pow_mul',besselCoeff] at he ⊢
      linarith
    | succ j =>
      rw [coeff_X_pow_mul',coeff_derivative,
        coeff_besselPolynomial hk]
      push_cast at he ⊢
      convert he using 1 <;> ring

noncomputable def Z (t l s : ℝ) := Real.sqrt (t^2-2*l*s)
noncomputable def F (t l s : ℝ) := Real.exp (t-Z t l s)

theorem Z_deriv {t l s : ℝ} (hs : 0 < t^2-2*l*s) :
    HasDerivAt (Z t l) (-l/Z t l s) s := by
  have hz := Real.sqrt_pos.mpr hs
  have h := ((hasDerivAt_const s (t^2)).sub ((hasDerivAt_id s).const_mul (2*l))).sqrt hs.ne'
  convert h using 1
  · rfl
  · unfold Z
    simp [id_eq]
    field_simp [hz.ne']

theorem F_deriv {t l s : ℝ} (hs : 0 < t^2-2*l*s) :
    HasDerivAt (F t l) (F t l s * (l/Z t l s)) s := by
  have h := ((hasDerivAt_const s t).sub (Z_deriv hs)).exp
  convert h using 1
  · rfl
  · unfold F
    simp
    ring

noncomputable def FderivTerm (t l : ℝ) (k : ℕ) (s : ℝ) :=
  F t l s*(l/Z t l s)^k*(besselPolynomial (max k 1)).eval (1/Z t l s)

theorem FderivTerm_zero (t l s : ℝ) : FderivTerm t l 0 s = F t l s := by
  simp [FderivTerm,besselPolynomial_one]

theorem FderivTerm_deriv {t l s : ℝ} (hs : 0 < t^2-2*l*s) (k : ℕ) :
    HasDerivAt (FderivTerm t l k) (FderivTerm t l (k+1) s) s := by
  have hz := Real.sqrt_pos.mpr hs
  by_cases hk : k=0
  · subst k
    have he : FderivTerm t l 0 = F t l := funext (FderivTerm_zero t l)
    rw [he]
    simpa [FderivTerm,besselPolynomial_one] using F_deriv hs
  have hkpos : 0 < k := Nat.pos_of_ne_zero hk
  have hk1 : max k 1 = k := max_eq_left (by omega)
  have hk2 : max (k+1) 1 = k+1 := max_eq_left (by omega)
  have hZ := Z_deriv hs
  have hI := hZ.inv (show Z t l s ≠ 0 from hz.ne')
  have hq := ((besselPolynomial k).hasDerivAt ((Z t l s)⁻¹)).comp s hI
  have hl := hI.const_mul l
  have h := ((F_deriv hs).mul (hl.pow k)).mul hq
  unfold FderivTerm
  rw [hk1,hk2,bessel_order_rec k hkpos]
  convert h using 1
  · funext v
    simp [one_div,div_eq_mul_inv]
  · simp only [eval_add,eval_mul,eval_one,eval_C,eval_X,eval_pow]
    simp [one_div,div_eq_mul_inv]
    have hpow : (l*(Z t l s)⁻¹)^k = (l*(Z t l s)⁻¹)^(k-1)*(l*(Z t l s)⁻¹) := by
      rw [← pow_succ,Nat.sub_add_cancel (by omega)]
    rw [pow_succ,hpow]
    field_simp [show Z t l s ≠ 0 from hz.ne']

theorem iteratedDeriv_F {t l s : ℝ} (hs : 0 < t^2-2*l*s) (k : ℕ) :
    iteratedDeriv k (F t l) s = FderivTerm t l k s := by
  induction k generalizing s with
  | zero => simp [FderivTerm_zero]
  | succ k ih =>
    have he : iteratedDeriv k (F t l) =ᶠ[𝓝 s] FderivTerm t l k := by
      have hpos : ∀ᶠ x : ℝ in 𝓝 s, 0 < t^2-2*l*x :=
        (show ContinuousAt (fun x : ℝ ↦ t^2-2*l*x) s by fun_prop).eventually (Ioi_mem_nhds hs)
      exact hpos.mono fun x hx ↦ ih hx
    rw [iteratedDeriv_succ,he.deriv_eq,(FderivTerm_deriv hs k).deriv]

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

noncomputable def mixLaw (p : Parameter) : Measure ℝ := InvGauss.measure p

theorem mix_probability {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (mixLaw p) := InvGauss.isProbabilityMeasure_measure hp

theorem mix_ae_pos (p : Parameter) : ∀ᵐ x ∂mixLaw p, 0 < x :=
  InvGauss.naturalMeasure_ae_pos (InvGauss.toNatural p)

theorem mix_mgf {p : Parameter} (hp : p ∈ domain) {s : ℝ}
    (hs : 0 < (p 1/p 0)^2-2*p 1*s) :
    s ∈ integrableExpSet id (mixLaw p) ∧
      mgf id (mixLaw p) s = F (p 1/p 0) (p 1) s := by
  let h : Parameter := WithLp.toLp 2 ![-2,0]
  let a := InvGauss.toNatural p
  have ha : a+s•h ∈ InvGauss.positiveQuadrant := by
    constructor
    · change 0 < p 1/(p 0)^2+s*(-2)
      have hh : 0 < ((p 1/p 0)^2-2*p 1*s)/(p 1) := div_pos hs hp.2
      have he : ((p 1/p 0)^2-2*p 1*s)/(p 1) = p 1/(p 0)^2+s*(-2) := by
        field_simp [hp.1.ne',hp.2.ne']
        ring
      rwa [he] at hh
    · change 0 < p 1+s*0
      simpa using hp.2
  have he := InvGauss.exponential_tilt ha
  have hstat (x : ℝ) : InvGauss.directionStatistic h x = x := by
    unfold InvGauss.directionStatistic h
    simp
  simp_rw [hstat] at he
  refine ⟨he.1,?_⟩
  change (∫ x, Real.exp (s*x) ∂InvGauss.naturalMeasure a) = _
  rw [he.2]
  unfold InvGauss.logPartition F Z
  change Real.exp (Real.log (2*Real.pi)/2-Real.log (p 1+s*0)/2-
      Real.sqrt ((p 1/(p 0)^2+s*(-2))*(p 1+s*0)) -
      (Real.log (2*Real.pi)/2-Real.log (p 1)/2-Real.sqrt ((p 1/(p 0)^2)*(p 1)))) = _
  simp only [mul_zero,add_zero]
  have he1 : (p 1/(p 0)^2+s*(-2))*p 1 = (p 1/p 0)^2-2*p 1*s := by
    field_simp [hp.1.ne']; ring
  have he2 : (p 1/(p 0)^2)*p 1 = (p 1/p 0)^2 := by ring
  rw [he1,he2,Real.sqrt_sq (div_nonneg hp.2.le hp.1.le)]
  congr 1
  ring

theorem mix_mgf_interior {p : Parameter} (hp : p ∈ domain) {s : ℝ}
    (hs : 0 < (p 1/p 0)^2-2*p 1*s) :
    s ∈ interior (integrableExpSet id (mixLaw p)) := by
  apply mem_interior_iff_mem_nhds.mpr
  have he : ∀ᶠ y : ℝ in 𝓝 s, 0 < (p 1/p 0)^2-2*p 1*y :=
    (show ContinuousAt (fun y : ℝ ↦ (p 1/p 0)^2-2*p 1*y) s by fun_prop).eventually (Ioi_mem_nhds hs)
  exact he.mono fun _ hy ↦ (mix_mgf hp hy).1

noncomputable def mass (p : Parameter) (k : ℕ) :=
  FderivTerm (p 1/p 0) (p 1) k (-1)/(k.factorial:ℝ)

theorem mass_pos {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    0 < mass p k := by
  have hz : 0 < Z (p 1/p 0) (p 1) (-1) := by
    unfold Z
    apply Real.sqrt_pos.mpr
    nlinarith [sq_nonneg (p 1/p 0),hp.2]
  have hpoly : 0 < (besselPolynomial (max k 1)).eval (1/Z (p 1/p 0) (p 1) (-1)) :=
    bessel_eval_pos (by omega) (by positivity)
  unfold mass FderivTerm F
  exact div_pos (mul_pos (mul_pos (Real.exp_pos _) (pow_pos (div_pos hp.2 hz) _)) hpoly) (by positivity)

theorem mass_eq_mixture {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    mass p k = ∫ x, Real.exp (-x)*x^k/(k.factorial:ℝ) ∂mixLaw p := by
  have hpos : 0 < (p 1/p 0)^2-2*p 1*(-1) := by nlinarith [sq_nonneg (p 1/p 0),hp.2]
  have he : mgf id (mixLaw p) =ᶠ[𝓝 (-1:ℝ)] F (p 1/p 0) (p 1) := by
    have h : ∀ᶠ y : ℝ in 𝓝 (-1:ℝ), 0 < (p 1/p 0)^2-2*p 1*y :=
      (show ContinuousAt (fun y : ℝ ↦ (p 1/p 0)^2-2*p 1*y) (-1) by fun_prop).eventually
        (Ioi_mem_nhds hpos)
    exact h.mono fun y hy ↦ (mix_mgf hp hy).2
  have h := iteratedDeriv_mgf (mix_mgf_interior hp hpos) k
  rw [he.iteratedDeriv_eq k,iteratedDeriv_F hpos k] at h
  unfold mass
  rw [h,← integral_div]
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by simp [id_eq]; ring

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1 := by
  let μ := mixLaw p
  letI : IsProbabilityMeasure μ := mix_probability hp
  let g (k : ℕ) (x : ℝ) := Real.exp (-x)*x^k/(k.factorial:ℝ)
  have hsum : ∀ᵐ x ∂μ, HasSum (fun k ↦ g k x) 1 := by
    filter_upwards [mix_ae_pos p] with x hx
    have h := hasSum_one_poissonMeasure (Real.toNNReal x)
    simpa [g,Real.coe_toNNReal _ hx.le] using h
  have hint : Integrable (fun x ↦ ∑' k, g k x) μ :=
    (integrable_const (1:ℝ)).congr (hsum.mono fun x h ↦ h.tsum_eq.symm)
  have h := hasSum_integral_of_dominated_convergence (μ := μ) (F := g) (f := fun _ ↦ (1:ℝ))
    g (fun k ↦ by unfold g; fun_prop)
    (fun k ↦ (mix_ae_pos p).mono fun x hx ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ g k x by unfold g; positivity)])
    (hsum.mono fun x h ↦ h.summable) hint hsum
  have he : (fun k ↦ ∫ x, g k x ∂μ) = mass p := funext fun k ↦ (mass_eq_mixture hp k).symm
  rw [he] at h
  simpa using h

noncomputable def law (p : Parameter) : Measure ℕ := by
  classical
  exact if p ∈ domain then Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k)
    else Measure.dirac 0

theorem law_eq {p : Parameter} (hp : p ∈ domain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by
  simp [law,hp]

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ domain
  · rw [law_eq hp]
    exact (mass_normalized hp).isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)
  · simp [law,hp]
    infer_instance

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos hp k).le]

theorem count_memLp {p : Parameter} (hp : p ∈ domain) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (law p) := by
  let μ := mixLaw p
  letI : IsProbabilityMeasure μ := mix_probability hp
  have hm : MemLp id 2 μ := memLp_of_mem_interior_integrableExpSet
    (mix_mgf_interior hp (s := 0) (by nlinarith [div_pos hp.2 hp.1])) 2
  let g (k : ℕ) (x : ℝ) := (k:ℝ)^2 * (Real.exp (-x)*x^k/(k.factorial:ℝ))
  have hsum : ∀ᵐ x ∂μ, HasSum (fun k ↦ g k x) (x^2+x) := by
    filter_upwards [mix_ae_pos p] with x hx
    have h := DiscreteCommon.hasSum_integral_mass _
      (poissonMeasure_real_singleton (Real.toNNReal x))
      (Face.NBinom.integrable_power (Real.toNNReal x) 2)
    rw [(Face.NBinom.poisson_raw_moments (Real.toNNReal x)).2.1] at h
    simpa [g,Real.coe_toNNReal _ hx.le,mul_comm] using h
  have hint : Integrable (fun x : ℝ ↦ x^2+x) μ :=
    hm.integrable_sq.add (hm.integrable (by norm_num))
  have hi : Integrable (fun x ↦ ∑' k, g k x) μ :=
    hint.congr (hsum.mono fun x h ↦ h.tsum_eq.symm)
  have h := hasSum_integral_of_dominated_convergence (μ := μ) (F := g) (f := fun x ↦ x^2+x)
    g (fun k ↦ by unfold g; fun_prop)
    (fun k ↦ (mix_ae_pos p).mono fun x hx ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ g k x by unfold g; positivity)])
    (hsum.mono fun x h ↦ h.summable) hi hsum
  have he : (fun k ↦ ∫ x, g k x ∂μ) = fun k : ℕ ↦ (k:ℝ)^2 * mass p k := by
    funext k
    unfold g
    rw [integral_const_mul, ← mass_eq_mixture hp k]
  rw [he] at h
  apply (memLp_two_iff_integrable_sq (by exact Measurable.of_discrete.aestronglyMeasurable)).mpr
  rw [law_eq hp,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  convert h.summable using 1
  ext k
  rw [ENNReal.toReal_ofReal (mass_pos hp k).le,Real.norm_of_nonneg (sq_nonneg _),mul_comm]

noncomputable def logDensity (k : ℕ) (p : Parameter) := Real.log (mass p k)

theorem exp_logDensity {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Real.exp (logDensity k p) = mass p k := Real.exp_log (mass_pos hp k)

theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law p) := by
  rw [law_eq hp,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simp_rw [ENNReal.toReal_ofReal (mass_pos hp _).le]
  have h1 := DiscreteCommon.hasSum_integral_mass _ (singleton hp)
    ((count_memLp hp).integrable (by norm_num))
  have h2 : Summable (fun k : ℕ ↦ Real.exp (-(k:ℝ))) := by
    simp_rw [show ∀ k : ℕ, -(k:ℝ) = (k:ℝ)*(-1) by intro k; ring, Real.exp_nat_mul]
    exact summable_geometric_of_lt_one (Real.exp_pos _).le (Real.exp_lt_one_iff.mpr (by norm_num))
  refine Summable.of_nonneg_of_le (fun k ↦ mul_nonneg (mass_pos hp k).le (norm_nonneg _))
    (fun k ↦ ?_) (h1.summable.add h2)
  have hq := mass_pos hp k
  have hle : mass p k ≤ 1 := by
    rw [← (mass_normalized hp).tsum_eq]
    simpa using (mass_normalized hp).summable.sum_le_tsum ({k} : Finset ℕ) (fun j _ ↦ (mass_pos hp j).le)
  have hh := Real.log_le_sub_one_of_pos (div_pos (Real.exp_pos (-(k:ℝ))) hq)
  rw [Real.log_div (Real.exp_pos _).ne' hq.ne', Real.log_exp] at hh
  have hh' := mul_le_mul_of_nonneg_right hh hq.le
  have he : Real.exp (-(k:ℝ))/mass p k*mass p k = Real.exp (-(k:ℝ)) := by field_simp
  unfold logDensity
  rw [Real.norm_of_nonpos (Real.log_nonpos hq.le hle)]
  rw [sub_mul,sub_mul,he,one_mul] at hh'
  nlinarith

noncomputable def t (p : Parameter) := p 1 / p 0
noncomputable def z (p : Parameter) := Z (t p) (p 1) (-1)

theorem t_pos {p : Parameter} (hp : p ∈ domain) : 0 < t p := div_pos hp.2 hp.1
theorem z_pos {p : Parameter} (hp : p ∈ domain) : 0 < z p := by
  unfold z Z
  apply Real.sqrt_pos.mpr
  nlinarith [sq_nonneg (t p),hp.2]
theorem z_sq {p : Parameter} (hp : p ∈ domain) : z p^2 = t p^2+2*p 1 := by
  unfold z Z
  rw [Real.sq_sqrt (by nlinarith [sq_nonneg (t p),hp.2])]
  ring

theorem mass_zero (p : Parameter) : mass p 0 = Real.exp (t p-z p) := by
  simp [mass,FderivTerm,F,t,z,besselPolynomial_one]

theorem mass_one (p : Parameter) : mass p 1 = Real.exp (t p-z p)*(p 1/z p) := by
  simp [mass,FderivTerm,F,t,z,besselPolynomial_one]

noncomputable def firstMasses (p : Parameter) : ℝ × ℝ := (mass p 0,mass p 1)

noncomputable def recover (q : ℝ × ℝ) : Parameter :=
  let d := -Real.log q.1
  let u := q.2/q.1
  let zz := d^2/(2*(d-u))
  let tt := zz-d
  WithLp.toLp 2 ![u*zz/tt,u*zz]

theorem z_recover {p : Parameter} (hp : p ∈ domain) :
    (z p-t p)^2/(2*(z p-t p-p 1/z p)) = z p := by
  have hz := z_pos hp
  have ht := t_pos hp
  have hsq := z_sq hp
  have hzt : t p < z p := by
    by_contra! h
    nlinarith [hp.2, mul_nonneg (sub_nonneg.mpr h) (add_nonneg hz.le ht.le)]
  have hd : 0 < z p-t p-p 1/z p := by
    have h : (z p-t p-p 1/z p)*z p = (z p-t p)^2/2 := by
      field_simp [hz.ne']
      nlinarith
    exact pos_of_mul_pos_left (h ▸ by positivity) hz.le
  apply (div_eq_iff (mul_ne_zero (by norm_num) hd.ne')).mpr
  field_simp [hz.ne']
  nlinarith

theorem mass_ratio_one (p : Parameter) : mass p 1 / mass p 0 = p 1/z p := by
  rw [mass_one,mass_zero]
  field_simp [Real.exp_ne_zero]

theorem recover_mass {p : Parameter} (hp : p ∈ domain) : recover (firstMasses p) = p := by
  unfold recover firstMasses
  dsimp only
  rw [mass_ratio_one,mass_zero, Real.log_exp]
  rw [show -(t p-z p) = z p-t p by ring,z_recover hp]
  ext i
  fin_cases i
  · change p 1/z p*z p/(z p-(z p-t p)) = p 0
    rw [show z p-(z p-t p)=t p by ring]
    unfold t
    field_simp [(z_pos hp).ne',hp.1.ne',hp.2.ne']
  · change p 1/z p*z p = p 1
    field_simp [(z_pos hp).ne']

theorem recover_continuousAt {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt recover (firstMasses p) := by
  have h0 : (firstMasses p).1 ≠ 0 := (mass_pos hp 0).ne'
  let d : ℝ × ℝ → ℝ := fun q ↦ -Real.log q.1
  let u : ℝ × ℝ → ℝ := fun q ↦ q.2/q.1
  have hd : ContinuousAt d (firstMasses p) := (continuous_fst.continuousAt.log h0).neg
  have hu : ContinuousAt u (firstMasses p) := continuous_snd.continuousAt.div continuous_fst.continuousAt h0
  have hdu : 2*(d (firstMasses p)-u (firstMasses p)) ≠ 0 := by
    change 2*(-Real.log (mass p 0)-mass p 1/mass p 0) ≠ 0
    rw [mass_ratio_one,mass_zero,Real.log_exp,show -(t p-z p) = z p-t p by ring]
    intro he
    have h := z_recover hp
    rw [he,div_zero] at h
    exact (z_pos hp).ne' h.symm
  let zz : ℝ × ℝ → ℝ := fun q ↦ (d q)^2/(2*(d q-u q))
  have hz : ContinuousAt zz (firstMasses p) := (hd.pow 2).div ((hd.sub hu).const_mul 2) hdu
  have htt : zz (firstMasses p)-d (firstMasses p) ≠ 0 := by
    simp only [zz,d,u,firstMasses]
    rw [mass_ratio_one,mass_zero,Real.log_exp,show -(t p-z p)=z p-t p by ring,z_recover hp]
    rw [show z p-(z p-t p)=t p by ring]
    exact (t_pos hp).ne'
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact (hu.mul hz).div (hz.sub hd) htt
  · exact hu.mul hz

theorem mass_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p →
      ∃ j ∈ Finset.range 2, δ ≤ |mass q j-mass p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have h0 := hn 0 (by decide)
  have h1 := hn 1 (by decide)
  have hh : dist (firstMasses q) (firstMasses p) < δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨h0,h1⟩
  have hr := h hh
  rw [recover_mass hp,recover_mass hq] at hr
  exact (not_lt_of_ge hdist) hr

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation hp hε
  apply DiscreteCommon.excludes_of_count_law sample
    (fun q hq ↦ by rw [show DiscreteCommon.mass logDensity q = mass q from funext (exp_logDensity hq)]; exact mass_normalized hq)
    hp (integrable_logDensity hp) (fun k ↦ by rw [DiscreteCommon.mass,exp_logDensity hp,singleton hp])
    (Finset.range 2) hd
  intro q hq
  obtain ⟨j,hj,hj'⟩ := h q hq.1 hq.2
  exact ⟨hq.1,j,hj,by simpa only [DiscreteCommon.mass,exp_logDensity hq.1,exp_logDensity hp] using hj'⟩

theorem logDensity_formula {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p = t p-z p+(k:ℝ)*Real.log (p 1/z p)
      +Real.log ((besselPolynomial (max k 1)).eval (1/z p))-Real.log (k.factorial:ℝ) := by
  have hz := z_pos hp
  have hQ := bessel_eval_pos (k := max k 1) (by omega) (by positivity : 0 ≤ 1/z p)
  change Real.log (Real.exp (t p-z p)*(p 1/z p)^k*
      (besselPolynomial (max k 1)).eval (1/z p)/(k.factorial:ℝ)) = _
  have ha := div_pos hp.2 hz
  rw [Real.log_div (mul_ne_zero (mul_ne_zero (Real.exp_ne_zero _) (pow_ne_zero _ ha.ne')) hQ.ne') (by positivity),Real.log_mul (mul_ne_zero (Real.exp_ne_zero _) (pow_ne_zero _ ha.ne')) hQ.ne',
    Real.log_mul (Real.exp_pos _).ne' (pow_ne_zero _ ha.ne'),Real.log_exp,Real.log_pow]

theorem isOpen_domain : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1))

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,isOpen_domain,p,hp⟩

noncomputable def radius (p : Parameter) : ℝ := min (p 0/2) (p 1/2)

theorem radius_pos {p : Parameter} (hp : p ∈ domain) : 0 < radius p :=
  lt_min (half_pos hp.1) (half_pos hp.2)

theorem ball_subset {p : Parameter} (hp : p ∈ domain) :
    Metric.closedBall p (radius p) ⊆ domain := by
  intro q hq
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans (min_le_right _ _ : radius p ≤ p 1/2))
  exact ⟨by linarith [h0.1,hp.1],by linarith [h1.1,hp.2]⟩

theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p (radius p)) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample (radius p) (radius_pos hp)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro q hq
  exact ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p (radius p) ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample ε hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨ball_subset hp hq.1,hq.2⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := Metric.closedBall p (radius p))
    (slack := fun _ _ ↦ 0) (confined hp sample) (compact_separation hp sample)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))

noncomputable def A (p : Parameter) := t p-z p
noncomputable def B (p : Parameter) := Real.log (p 1/z p)
noncomputable def Carg (p : Parameter) := -Real.log (z p)
noncomputable def G (k : ℕ) (c : ℝ) := Real.log ((besselPolynomial (max k 1)).eval (Real.exp c))

theorem G_deriv (k : ℕ) (c : ℝ) :
    HasDerivAt (G k) (degreeMean (max k 1) (Real.exp c)) c := by
  have hQ := bessel_eval_pos (k := max k 1) (by omega) (Real.exp_pos c).le
  have h := ((besselPolynomial (max k 1)).hasDerivAt (Real.exp c)).comp c (Real.hasDerivAt_exp c)
  have h' := h.log hQ.ne'
  convert h' using 1 <;> first | rfl | (unfold degreeMean; simp only [Function.comp_apply]; ring)

theorem E_deriv (k : ℕ) (c : ℝ) :
    HasDerivAt (fun u ↦ degreeMean (max k 1) (Real.exp u))
      (degreeVariance (max k 1) (Real.exp c)) c := by
  have h := (degreeMean_deriv (k := max k 1) (by omega) (Real.exp_pos c)).comp c (Real.hasDerivAt_exp c)
  convert h using 1 <;> first | rfl | field_simp [Real.exp_ne_zero]

theorem E_bound (k : ℕ) (c : ℝ) :
    0 ≤ degreeMean (max k 1) (Real.exp c) ∧ degreeMean (max k 1) (Real.exp c) ≤ k := by
  by_cases hk : 2 ≤ k
  · rw [max_eq_left (by omega : 1 ≤ k)]
    exact ⟨(degreeMean_bounds hk (Real.exp_pos c)).1.le,(degreeMean_bounds hk (Real.exp_pos c)).2.le⟩
  · have he : max k 1 = 1 := by omega
    simp [he,degreeMean,besselPolynomial_one,Nat.cast_nonneg]

theorem V_formula (k : ℕ) (c : ℝ) (hk : 0 < k) :
    degreeVariance k (Real.exp c) = (k:ℝ)*(k-1) -
      (2/Real.exp c+1)*degreeMean k (Real.exp c) - (degreeMean k (Real.exp c))^2 := by
  let u := Real.exp c
  let Q := besselPolynomial k
  have h := congrArg (fun p : ℝ[X] ↦ p.eval u) (bessel_ode hk)
  simp only [eval_add,eval_mul,eval_pow,eval_X,eval_C] at h
  have hne := (bessel_eval_pos hk (Real.exp_pos c).le).ne'
  change u^2*Q.derivative.derivative.eval u + 2*u*Q.derivative.eval u +
      2*Q.derivative.eval u = (k:ℝ)*((k:ℝ)-1)*Q.eval u at h
  have hneQ : Q.eval u ≠ 0 := hne
  have hEq : u^2*(Q.derivative.derivative.eval u/Q.eval u) +
      (2*u+2)*(Q.derivative.eval u/Q.eval u) = (k : ℝ)*((k : ℝ)-1) := by
    field_simp [hneQ]
    linear_combination h
  have hh : (2/u+1)*(u*(Q.derivative.eval u/Q.eval u)) =
      (2+u)*(Q.derivative.eval u/Q.eval u) := by
    field_simp [show u ≠ 0 from Real.exp_ne_zero c,hneQ]
  change u*(Q.derivative.eval u/Q.eval u) + u^2*
      (Q.derivative.derivative.eval u/Q.eval u-(Q.derivative.eval u/Q.eval u)^2) =
      (k : ℝ)*((k : ℝ)-1)-(2/u+1)*(u*(Q.derivative.eval u/Q.eval u))-
        (u*(Q.derivative.eval u/Q.eval u))^2
  rw [hh]
  linear_combination hEq

theorem V_bound (k : ℕ) (c : ℝ) :
    |degreeVariance (max k 1) (Real.exp c)| ≤ 2*(k:ℝ)^2+(2/Real.exp c+1)*k := by
  by_cases hk : 2 ≤ k
  · have he : max k 1 = k := max_eq_left (by omega)
    have ⟨h0,h1⟩ := E_bound k c
    rw [he] at h0 h1 ⊢
    rw [V_formula k c (by omega)]
    have hcoef : 0 ≤ 2/Real.exp c+1 := by positivity
    have hsq := pow_le_pow_left₀ h0 h1 2
    have hmul := mul_le_mul_of_nonneg_left h1 hcoef
    have hkR : (1:ℝ) ≤ k := by exact_mod_cast (show 1 ≤ k by omega)
    have hkn := mul_nonneg (Nat.cast_nonneg (α := ℝ) k) (sub_nonneg.mpr hkR)
    rw [abs_le]
    constructor <;> nlinarith [mul_nonneg h0 hcoef,sq_nonneg (degreeMean k (Real.exp c)),Nat.cast_nonneg (α := ℝ) k]
  · have he : max k 1 = 1 := by omega
    rw [he]
    simp [degreeVariance,degreeMean,besselPolynomial_one]
    positivity

theorem scalar_contDiff : ContDiffOn ℝ 2 A domain ∧ ContDiffOn ℝ 2 B domain ∧ ContDiffOn ℝ 2 Carg domain := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have h0 : ContDiffOn ℝ 2 (fun p : Parameter ↦ p 0) domain := (pr 0).contDiff.contDiffOn
  have h1 : ContDiffOn ℝ 2 (fun p : Parameter ↦ p 1) domain := (pr 1).contDiff.contDiffOn
  have ht : ContDiffOn ℝ 2 t domain := h1.div h0 (fun p hp ↦ hp.1.ne')
  have hz : ContDiffOn ℝ 2 z domain := by
    unfold z Z
    apply ((ht.pow 2).sub (((contDiffOn_const (c := (2:ℝ))).mul h1).mul (contDiffOn_const (c := (-1:ℝ))))).sqrt
    intro p hp
    nlinarith [sq_nonneg (t p),hp.2]
  exact ⟨ht.sub hz, (h1.div hz (fun p hp ↦ (z_pos hp).ne')).log (fun p hp ↦ (div_pos hp.2 (z_pos hp)).ne'),
    (hz.log (fun p hp ↦ (z_pos hp).ne')).neg⟩

theorem log_eq_components {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p = A p+(k:ℝ)*B p+G k (Carg p)-Real.log (k.factorial:ℝ) := by
  rw [logDensity_formula hp]
  unfold A B G Carg
  rw [Real.exp_neg,Real.exp_log (z_pos hp),one_div]

noncomputable def scalarGrad (f : Parameter → ℝ) : Parameter → Parameter := fun p ↦ (toDual ℝ Parameter).symm (fderiv ℝ f p)
noncomputable def hess (f : Parameter → ℝ) (p : Parameter) := fderiv ℝ (scalarGrad f) p

theorem grad_contDiff {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) :
    ContDiffOn ℝ 1 (scalarGrad f) domain := by
  have h := hf.fderiv_of_isOpen isOpen_domain (m := 1) (by norm_num)
  unfold scalarGrad
  exact ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.toContinuousLinearMap.contDiff.contDiffOn
    (s := Set.univ)).comp h (fun _ _ ↦ Set.mem_univ _)

theorem grad_deriv {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) {p : Parameter} (hp : p ∈ domain) :
    HasFDerivAt f (innerSL ℝ (scalarGrad f p)) p := by
  have h := (hf.differentiableOn (by norm_num) |>.differentiableAt (isOpen_domain.mem_nhds hp)).hasFDerivAt
  refine h.congr_fderiv ?_
  ext v
  rw [show (innerSL ℝ (scalarGrad f p)) v = ⟪scalarGrad f p,v⟫_ℝ from rfl]
  unfold scalarGrad
  rw [toDual_symm_apply]

theorem hess_deriv {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) {p : Parameter} (hp : p ∈ domain) :
    HasFDerivAt (scalarGrad f) (hess f p) p :=
  ((grad_contDiff hf).differentiableOn (by norm_num) |>.differentiableAt (isOpen_domain.mem_nhds hp)).hasFDerivAt

theorem hess_continuous {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) :
    ContinuousOn (hess f) domain :=
  (grad_contDiff hf).continuousOn_fderiv_of_isOpen isOpen_domain (by norm_num)

noncomputable def score (k : ℕ) (p : Parameter) : Parameter :=
  scalarGrad A p+(k:ℝ) • scalarGrad B p+degreeMean (max k 1) (Real.exp (Carg p)) • scalarGrad Carg p

noncomputable def hessian (k : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  hess A p+(k:ℝ) • hess B p+
    degreeMean (max k 1) (Real.exp (Carg p)) • hess Carg p+
      (degreeVariance (max k 1) (Real.exp (Carg p)) • innerSL ℝ (scalarGrad Carg p)).smulRight (scalarGrad Carg p)

theorem logDensity_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (logDensity k) (innerSL ℝ (score k p)) p := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have h := ((grad_deriv ha hp).add ((grad_deriv hb hp).const_mul (k:ℝ))).add
    ((G_deriv k (Carg p)).comp_hasFDerivAt p (grad_deriv hc hp)) |>.sub_const (Real.log (k.factorial:ℝ))
  refine (h.congr_of_eventuallyEq (Filter.Eventually.mono (isOpen_domain.mem_nhds hp) (fun q hq ↦ (log_eq_components hq k)))).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score,inner_add_left,inner_smul_left,smul_apply]

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (score k) (hessian k p) p := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have h := ((hess_deriv ha hp).add ((hess_deriv hb hp).const_smul (k:ℝ))).add
    (((E_deriv k (Carg p)).comp_hasFDerivAt p (grad_deriv hc hp)).smul (hess_deriv hc hp))
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [hessian,smul_apply,add_assoc]

theorem hessian_continuousOn (k : ℕ) : ContinuousOn (hessian k) domain := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have he : Continuous (fun u ↦ degreeMean (max k 1) (Real.exp u)) :=
    continuous_iff_continuousAt.mpr fun u ↦ (E_deriv k u).continuousAt
  have hv : Continuous (fun u ↦ degreeVariance (max k 1) (Real.exp u)) := by
    simp_rw [V_formula (max k 1) _ (by omega)]
    exact continuous_const.sub ((continuous_const.div Real.continuous_exp (fun _ ↦ Real.exp_ne_zero _)
      |>.add continuous_const).mul he) |>.sub (he.pow 2)
  have hEd : ContDiff ℝ 1 (fun u ↦ degreeMean (max k 1) (Real.exp u)) := by
    apply contDiff_one_iff_deriv.mpr
    exact ⟨fun u ↦ (E_deriv k u).differentiableAt, hv.congr fun u ↦ (E_deriv k u).deriv.symm⟩
  have hE : ContDiffOn ℝ 1 (fun p : Parameter ↦ degreeMean (max k 1) (Real.exp (Carg p))) domain :=
    hEd.comp_contDiffOn (hc.of_le (by norm_num))
  have hs : ContDiffOn ℝ 1 (score k) domain := by
    unfold score
    have hh : ContDiffOn ℝ 1 (fun p : Parameter ↦ (k:ℝ) • scalarGrad B p) domain :=
      (contDiffOn_const (c := (k:ℝ))).smul (grad_contDiff hb)
    have hj : ContDiffOn ℝ 1 (fun p : Parameter ↦ degreeMean (max k 1) (Real.exp (Carg p)) • scalarGrad Carg p) domain :=
      hE.smul (grad_contDiff hc)
    exact ((grad_contDiff ha).add hh).add hj
  have hh := hs.continuousOn_fderiv_of_isOpen isOpen_domain (by norm_num)
  exact hh.congr (fun p hp ↦ (score_deriv hp k).fderiv.symm)

noncomputable def sizeBound (p : Parameter) :=
  1+‖scalarGrad A p‖+‖scalarGrad B p‖+‖scalarGrad Carg p‖+
    ‖hess A p‖+‖hess B p‖+‖hess Carg p‖+|2/Real.exp (Carg p)+1|

theorem sizeBound_continuous : ContinuousOn sizeBound domain := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have h : ContinuousOn (fun p ↦ 2/Real.exp (Carg p)+1) domain :=
    (continuousOn_const.div (Real.continuous_exp.comp_continuousOn hc.continuousOn)
      (fun _ _ ↦ Real.exp_ne_zero _)).add continuousOn_const
  exact ((((((continuousOn_const.add (grad_contDiff ha).continuousOn.norm).add
    (grad_contDiff hb).continuousOn.norm).add (grad_contDiff hc).continuousOn.norm).add
    (hess_continuous ha).norm).add (hess_continuous hb).norm).add (hess_continuous hc).norm).add h.abs

theorem exists_sizeBound (p : Parameter) (hp : p ∈ domain) :
    ∃ M : ℝ, 1 ≤ M ∧ ∀ q ∈ Metric.closedBall p (radius p), sizeBound q ≤ M := by
  obtain ⟨M,hM⟩ := (isCompact_closedBall p (radius p)).bddAbove_image
    (sizeBound_continuous.mono (ball_subset hp))
  exact ⟨max M 1,le_max_right _ _,fun q hq ↦ (hM ⟨q,hq,rfl⟩).trans (le_max_left _ _)⟩

noncomputable def M (p : Parameter) : ℝ := by
  classical
  exact if hp : p ∈ domain then (exists_sizeBound p hp).choose else 1

theorem M_spec {p : Parameter} (hp : p ∈ domain) :
    1 ≤ M p ∧ ∀ q ∈ Metric.closedBall p (radius p), sizeBound q ≤ M p := by
  unfold M
  rw [dif_pos hp]
  exact (exists_sizeBound p hp).choose_spec

noncomputable def S (p : Parameter) (k : ℕ) := M p*(1+2*(k:ℝ))
noncomputable def H (p : Parameter) (k : ℕ) :=
  S p k+(2*(k:ℝ)^2+M p*k)*M p^2

theorem norm_score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖score k q‖ ≤ S p k := by
  have h := (M_spec hp).2 q hq
  unfold sizeBound at h
  have ha : ‖scalarGrad A q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad B q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess A q),norm_nonneg (hess B q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hb : ‖scalarGrad B q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess A q),norm_nonneg (hess B q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hc : ‖scalarGrad Carg q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q), norm_nonneg (hess A q),norm_nonneg (hess B q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  obtain ⟨he0,he1⟩ := E_bound k (Carg q)
  unfold score S
  refine (norm_add_le _ _).trans ?_
  have hab := norm_add_le (scalarGrad A q) ((k:ℝ) • scalarGrad B q)
  rw [norm_smul,Real.norm_of_nonneg (Nat.cast_nonneg _)] at hab
  rw [norm_smul,Real.norm_of_nonneg he0]
  have h1 := mul_le_mul_of_nonneg_left hb (Nat.cast_nonneg (α := ℝ) k)
  have h2 := mul_le_mul he1 hc (norm_nonneg _) (by linarith [(M_spec hp).1])
  linarith

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖hessian k q‖ ≤ H p k := by
  have h := (M_spec hp).2 q hq
  unfold sizeBound at h
  have hM : 0 ≤ M p := by linarith [(M_spec hp).1]
  have ha : ‖hess A q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess B q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hb : ‖hess B q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess A q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hc : ‖hess Carg q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess A q),norm_nonneg (hess B q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hg : ‖scalarGrad Carg q‖ ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q), norm_nonneg (hess A q),norm_nonneg (hess B q),norm_nonneg (hess Carg q),abs_nonneg (2/Real.exp (Carg q)+1)]
  have hv : 2/Real.exp (Carg q)+1 ≤ M p := by linarith [norm_nonneg (scalarGrad A q),norm_nonneg (scalarGrad B q),norm_nonneg (scalarGrad Carg q), norm_nonneg (hess A q),norm_nonneg (hess B q),norm_nonneg (hess Carg q),le_abs_self (2/Real.exp (Carg q)+1)]
  obtain ⟨he0,he1⟩ := E_bound k (Carg q)
  have hv' := (V_bound k (Carg q)).trans (add_le_add_right (mul_le_mul_of_nonneg_right hv (Nat.cast_nonneg (α := ℝ) k)) _)
  unfold hessian H S
  refine (norm_add_le _ _).trans ?_
  have h1 := norm_add_le (hess A q) ((k:ℝ) • hess B q)
  have h2 := norm_add_le (hess A q+(k:ℝ) • hess B q)
    (degreeMean (max k 1) (Real.exp (Carg q)) • hess Carg q)
  rw [norm_smul,Real.norm_of_nonneg (Nat.cast_nonneg _)] at h1
  rw [norm_smul,Real.norm_of_nonneg he0] at h2
  rw [ContinuousLinearMap.norm_smulRight_apply,norm_smul,innerSL_apply_norm]
  have h3 := mul_le_mul_of_nonneg_left hb (Nat.cast_nonneg (α := ℝ) k)
  have h4 := mul_le_mul he1 hc (norm_nonneg _) (Nat.cast_nonneg _)
  have hh : ‖degreeVariance (max k 1) (Real.exp (Carg q))‖*‖scalarGrad Carg q‖*‖scalarGrad Carg q‖ ≤
      (2*(k:ℝ)^2+M p*k)*M p^2 := by
    exact (mul_le_mul (mul_le_mul hv' hg (norm_nonneg _) (by positivity)) hg (norm_nonneg _) (by positivity)).trans_eq (by ring)
  linarith

theorem S_memLp (p u : Parameter) (hu : u ∈ domain) : MemLp (S p) 2 (law u) := by
  unfold S
  exact ((memLp_const (1:ℝ)).add ((count_memLp hu).const_mul 2)).const_mul _

theorem H_integrable (p u : Parameter) (hu : u ∈ domain) : Integrable (H p) (law u) := by
  unfold H
  exact ((S_memLp p u hu).integrable (by norm_num)).add
    ((((count_memLp hu).integrable_sq.const_mul 2).add ((count_memLp hu).integrable (by norm_num) |>.const_mul (M p))).mul_const _)

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  ⟨radius p,radius_pos hp,ball_subset hp,fun k q hq ↦ logDensity_deriv (ball_subset hp hq) k,
    fun k q hq ↦ score_deriv (ball_subset hp hq) k,
    fun k ↦ (hessian_continuousOn k).mono (ball_subset hp),
    fun _ _ ↦ Measurable.of_discrete,H p,H_integrable p p hp,
    fun k q hq ↦ norm_hessian_bound hp hq k⟩

noncomputable def ref (p : Parameter) : Parameter := WithLp.toLp 2 ![p 0,p 1/10]

theorem ref_mem {p : Parameter} (hp : p ∈ domain) : ref p ∈ domain :=
  ⟨hp.1,by change 0 < p 1/10; exact div_pos hp.2 (by norm_num)⟩

theorem ref_natural_le {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (i : Fin 2) :
    InvGauss.toNatural (ref p) i ≤ InvGauss.toNatural q i := by
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans (min_le_right _ _ : radius p ≤ p 1/2))
  have hq' := ball_subset hp hq
  fin_cases i
  · change (p 1/10)/(p 0)^2 ≤ q 1/(q 0)^2
    apply (div_le_div_iff₀ (sq_pos_of_pos hp.1) (sq_pos_of_pos hq'.1)).mpr
    have hh : (q 0)^2 ≤ (2*p 0)^2 := pow_le_pow_left₀ hq'.1.le (by linarith [h0.2,hp.1]) 2
    have hhh := mul_le_mul_of_nonneg_left hh (show 0 ≤ p 1/10 from div_nonneg hp.2.le (by norm_num))
    have hhhhh := mul_le_mul_of_nonneg_right (show p 1/2 ≤ q 1 by linarith [h1.1]) (sq_nonneg (p 0))
    nlinarith [mul_nonneg hp.2.le (sq_nonneg (p 0))]
  · change p 1/10 ≤ q 1
    linarith [h1.1,hp.2]

theorem partition_continuous : ContinuousOn (InvGauss.logPartition ∘ InvGauss.toNatural) domain := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have h0 := (pr 0).continuous.continuousOn (s := domain)
  have h1 := (pr 1).continuous.continuousOn (s := domain)
  have h := h1.div (h0.pow 2) (fun q hq ↦ pow_ne_zero _ hq.1.ne')
  change ContinuousOn (fun q : Parameter ↦ Real.log (2*Real.pi)/2-Real.log (q 1)/2-
    Real.sqrt (q 1/(q 0)^2*q 1)) domain
  exact (continuousOn_const.sub ((h1.log (fun q hq ↦ hq.2.ne')).div_const 2)).sub
    (Real.continuous_sqrt.comp_continuousOn (h.mul h1))

theorem exists_Rconst {p : Parameter} (hp : p ∈ domain) :
    ∃ R : ℝ, 0 < R ∧ ∀ q ∈ Metric.closedBall p (radius p),
      Real.exp (InvGauss.logPartition (InvGauss.toNatural (ref p))-
        InvGauss.logPartition (InvGauss.toNatural q)) ≤ R := by
  have h : ContinuousOn (fun q ↦ Real.exp (InvGauss.logPartition (InvGauss.toNatural (ref p))-
      InvGauss.logPartition (InvGauss.toNatural q))) domain :=
    Real.continuous_exp.comp_continuousOn (continuousOn_const.sub partition_continuous)
  obtain ⟨R,hR⟩ := (isCompact_closedBall p (radius p)).bddAbove_image (h.mono (ball_subset hp))
  exact ⟨max R 1,lt_of_lt_of_le zero_lt_one (le_max_right _ _),fun q hq ↦
    (hR ⟨q,hq,rfl⟩).trans (le_max_left _ _)⟩

noncomputable def Rconst (p : Parameter) : ℝ := by
  classical
  exact if hp : p ∈ domain then (exists_Rconst hp).choose else 1

theorem Rconst_spec {p : Parameter} (hp : p ∈ domain) :
    0 < Rconst p ∧ ∀ q ∈ Metric.closedBall p (radius p),
      Real.exp (InvGauss.logPartition (InvGauss.toNatural (ref p))-
        InvGauss.logPartition (InvGauss.toNatural q)) ≤ Rconst p := by
  unfold Rconst
  rw [dif_pos hp]
  exact (exists_Rconst hp).choose_spec

theorem mix_domination {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) :
    mixLaw q ≤ ENNReal.ofReal (Rconst p) • mixLaw (ref p) := by
  unfold mixLaw InvGauss.measure InvGauss.naturalMeasure
  rw [← withDensity_smul' _ _ ENNReal.ofReal_ne_top]
  apply withDensity_mono
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with x hx
  change 0 < x at hx
  change ENNReal.ofReal (Real.exp (InvGauss.naturalLogDensity x (InvGauss.toNatural q))) ≤
    ENNReal.ofReal (Rconst p)*ENNReal.ofReal (Real.exp (InvGauss.naturalLogDensity x (InvGauss.toNatural (ref p))))
  rw [← ENNReal.ofReal_mul (Rconst_spec hp).1.le]
  apply ENNReal.ofReal_le_ofReal
  have he : InvGauss.naturalLogDensity x (InvGauss.toNatural q) ≤
      InvGauss.logPartition (InvGauss.toNatural (ref p))-InvGauss.logPartition (InvGauss.toNatural q)+
      InvGauss.naturalLogDensity x (InvGauss.toNatural (ref p)) := by
    unfold InvGauss.naturalLogDensity
    have h0 := mul_le_mul_of_nonneg_right (ref_natural_le hp hq 0) hx.le
    have h1 := mul_le_mul_of_nonneg_right (ref_natural_le hp hq 1) (inv_nonneg.mpr hx.le)
    linarith
  refine (Real.exp_le_exp.mpr he).trans ?_
  rw [Real.exp_add]
  exact mul_le_mul_of_nonneg_right ((Rconst_spec hp).2 q hq) (Real.exp_pos _).le

theorem mixture_integrable {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun x ↦ Real.exp (-x)*x^k/(k.factorial:ℝ)) (mixLaw p) := by
  letI : IsProbabilityMeasure (mixLaw p) := mix_probability hp
  apply (integrable_const (1:ℝ)).mono' (by fun_prop)
  filter_upwards [mix_ae_pos p] with x hx
  rw [Real.norm_of_nonneg (by positivity)]
  have h := (hasSum_one_poissonMeasure (Real.toNNReal x)).summable.sum_le_tsum ({k} : Finset ℕ)
    (fun j _ ↦ by positivity)
  rw [(hasSum_one_poissonMeasure (Real.toNNReal x)).tsum_eq] at h
  simpa [Real.coe_toNNReal _ hx.le] using h

theorem mass_domination {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    mass q k ≤ Rconst p * mass (ref p) k := by
  have hr := ref_mem hp
  have hq' := ball_subset hp hq
  let g : ℝ → ℝ := fun x ↦ Real.exp (-x)*x^k/(k.factorial:ℝ)
  have hle := lintegral_mono' (mix_domination hp hq) (le_refl (fun x ↦ ENNReal.ofReal (g x)))
  rw [lintegral_smul_measure,smul_eq_mul,← ofReal_integral_eq_lintegral_ofReal
    (mixture_integrable hq' k) ((mix_ae_pos q).mono fun x hx ↦ by positivity),
    ← ofReal_integral_eq_lintegral_ofReal (mixture_integrable hr k)
      ((mix_ae_pos (ref p)).mono fun x hx ↦ by positivity),
    ← ENNReal.ofReal_mul (Rconst_spec hp).1.le] at hle
  change ENNReal.ofReal (∫ x, g x ∂mixLaw q) ≤ ENNReal.ofReal (Rconst p*(∫ x, g x ∂mixLaw (ref p))) at hle
  rw [← mass_eq_mixture hq' k,← mass_eq_mixture hr k] at hle
  exact (ENNReal.ofReal_le_ofReal_iff (mul_nonneg (Rconst_spec hp).1.le (mass_pos hr k).le)).mp hle

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

noncomputable def LR (u w : Parameter) (k : ℕ) : ℝ :=
  Real.exp (logDensity k w-logDensity k u)

theorem LR_eq {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) (k : ℕ) :
    LR u w k = mass w k/mass u k := by
  rw [LR,Real.exp_sub,exp_logDensity hu,exp_logDensity hw]

theorem law_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    law w = (law u).withDensity (fun k ↦ ENNReal.ofReal (LR u w k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_eq hw,law_eq hu,withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,Measure.sum_smul_dirac_singleton,Measure.sum_smul_dirac_singleton,
    ← ENNReal.ofReal_mul (show 0 ≤ LR u w k from (Real.exp_pos _).le),LR_eq hu hw]
  congr 1
  field_simp [(mass_pos hu k).ne']

theorem ratio_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    LR (ref p) q k ≤ Rconst p := by
  rw [LR_eq (ref_mem hp) (ball_subset hp hq)]
  exact (div_le_iff₀ (mass_pos (ref_mem hp) k)).mpr (mass_domination hp hq k)

theorem coord_score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 2) :
    ‖score k q i‖ ≤ S p k :=
  (PiLp.norm_apply_le _ _).trans (norm_score_bound hp hq k)

theorem integral_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) (f : ℕ → ℝ) :
    (∫ k, f k ∂law w) = ∫ k, LR u w k * f k ∂law u := by
  rw [law_ratio hu hw,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ LR u w k from (Real.exp_pos _).le),smul_eq_mul]

theorem ratio_integral_one {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    (∫ k, LR u w k ∂law u) = 1 := by
  have h := integral_ratio hu hw (fun _ ↦ (1:ℝ))
  simpa using h.symm

noncomputable def ratioDeriv (u w : Parameter) (k : ℕ) : Parameter →L[ℝ] ℝ :=
  LR u w k • innerSL ℝ (score k w)

theorem ratio_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) :
    HasFDerivAt (fun q ↦ LR u q k) (ratioDeriv u w k) w :=
  ((logDensity_deriv hw k).sub_const (logDensity k u)).exp

noncomputable def weightedDeriv (u w : Parameter) (k : ℕ) (i : Fin 2) : Parameter →L[ℝ] ℝ :=
  LR u w k • (score k w i • innerSL ℝ (score k w) + (pr i).comp (hessian k w))

theorem weighted_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) (i : Fin 2) :
    HasFDerivAt (fun q ↦ LR u q k * score k q i) (weightedDeriv u w k i) w := by
  have h := (ratio_deriv (u := u) hw k).mul ((pr i).hasFDerivAt.comp w (score_deriv hw k))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [ratioDeriv,weightedDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem ratioDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖ratioDeriv (ref p) q k‖ ≤ Rconst p * (S p k) := by
  unfold ratioDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le),innerSL_apply_norm]
  exact mul_le_mul (ratio_bound hp hq k) (norm_score_bound hp hq k) (norm_nonneg _) (Rconst_spec hp).1.le

theorem weightedDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 2) :
    ‖weightedDeriv (ref p) q k i‖ ≤ Rconst p*((S p k)^2+H p k) := by
  have hS := coord_score_bound hp hq k i
  change ‖score k q i‖ ≤ S p k at hS
  have hN := norm_score_bound hp hq k
  have hH := norm_hessian_bound hp hq k
  have hprod := mul_le_mul hS hN (norm_nonneg _) (le_trans (norm_nonneg _) hS)
  have hproj : ‖pr i‖ ≤ 1 := by
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro v
    simpa using PiLp.norm_apply_le v i
  have hc : ‖(pr i).comp (hessian k q)‖ ≤ H p k :=
    (ContinuousLinearMap.opNorm_comp_le _ _).trans (by
      simpa using mul_le_mul hproj hH (norm_nonneg _) zero_le_one)
  have hsum : ‖score k q i • innerSL ℝ (score k q) + (pr i).comp (hessian k q)‖ ≤
      (S p k)^2+H p k := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    nlinarith only [hprod,hc]
  unfold weightedDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le)]
  exact mul_le_mul (ratio_bound hp hq k) hsum (norm_nonneg _) (Rconst_spec hp).1.le

theorem ratioDeriv_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (ratioDeriv (ref p) p) (law (ref p)) := by
  have h := (((S_memLp p (ref p) (ref_mem hp)).integrable (by norm_num))).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ ratioDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)

theorem weightedDeriv_integrable {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    Integrable (fun k ↦ weightedDeriv (ref p) p k i) (law (ref p)) := by
  have h := (((S_memLp p (ref p) (ref_mem hp)).integrable_sq).add
    (H_integrable p (ref p) (ref_mem hp))).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ weightedDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem ratioDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ k, ratioDeriv (ref p) p k ∂law (ref p)) = 0 := by
  let K := Metric.closedBall p (radius p)
  have hS : K ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (LR (ref p) p) (law (ref p)) := by
    apply (integrable_const (Rconst p)).mono' Measurable.of_discrete.aestronglyMeasurable
    exact ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
      exact ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k) (F' := fun q k ↦ ratioDeriv (ref p) q k)
    (bound := fun k ↦ Rconst p*(S p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ ratioDeriv_bound hp hq k)
    ((((S_memLp p (ref p) (ref_mem hp)).integrable (by norm_num))).const_mul _)
    (ae_of_all _ fun k q hq ↦ ratio_deriv (ball_subset hp hq) k)
  have he : (fun q ↦ ∫ k, LR (ref p) q k ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with q hq
    exact ratio_integral_one (ref_mem hp) (ball_subset hp hq)
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

def axis (i : Fin 2) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)

theorem inner_axis (v : Parameter) (i : Fin 2) : ⟪v,axis i⟫_ℝ = v i := by
  simp [PiLp.inner_apply,axis,Finset.sum_ite_eq]

theorem score_mean_coord {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ k, score k p i ∂law p) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (ratioDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (ratioDeriv_integrable hp)] at h
  have he : (∫ k, score k p i ∂law p) = ∫ k, LR (ref p) p k * score k p i ∂law (ref p) :=
    integral_ratio (ref_mem hp) hp _
  rw [he]
  simpa [ratioDeriv,smul_apply,inner_axis] using h

theorem weightedDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ k, weightedDeriv (ref p) p k i ∂law (ref p)) = 0 := by
  let K := Metric.closedBall p (radius p)
  have hS : K ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (fun k ↦ LR (ref p) p k * score k p i) (law (ref p)) := by
    have h := ((S_memLp p (ref p) (ref_mem hp)).integrable (by norm_num)).const_mul (Rconst p)
    apply h.mono' Measurable.of_discrete.aestronglyMeasurable
    refine ae_of_all _ fun k ↦ ?_
    rw [norm_mul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
    exact mul_le_mul (ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
      (coord_score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)
      (norm_nonneg _) (Rconst_spec hp).1.le
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k * score k q i)
    (F' := fun q k ↦ weightedDeriv (ref p) q k i)
    (bound := fun k ↦ Rconst p*((S p k)^2+H p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ weightedDeriv_bound hp hq k i)
    ((((S_memLp p (ref p) (ref_mem hp)).integrable_sq).add
        (H_integrable p (ref p) (ref_mem hp))).const_mul _)
    (ae_of_all _ fun k q hq ↦ weighted_deriv (ball_subset hp hq) k i)
  have he : (fun q ↦ ∫ k, LR (ref p) q k * score k q i ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hS] with q hq
    rw [← integral_ratio (ref_mem hp) (ball_subset hp hq),score_mean_coord (ball_subset hp hq) i]
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun k ↦ score k p i) 2 (law p) :=
  (S_memLp p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ coord_score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun k ↦ ⟪score k p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ score k p i,fun k ↦ score k p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem recover_differentiableAt {p : Parameter} (hp : p ∈ domain) :
    DifferentiableAt ℝ recover (firstMasses p) := by
  have h0 : (firstMasses p).1 ≠ 0 := (mass_pos hp 0).ne'
  let d : ℝ × ℝ → ℝ := fun q ↦ -Real.log q.1
  let u : ℝ × ℝ → ℝ := fun q ↦ q.2/q.1
  have hfst : DifferentiableAt ℝ (Prod.fst : ℝ × ℝ → ℝ) (firstMasses p) := differentiable_fst.differentiableAt
  have hsnd : DifferentiableAt ℝ (Prod.snd : ℝ × ℝ → ℝ) (firstMasses p) := differentiable_snd.differentiableAt
  have hd : DifferentiableAt ℝ d (firstMasses p) := (hfst.log h0).neg
  have hu : DifferentiableAt ℝ u (firstMasses p) := by
    rw [show u = Prod.snd * Prod.fst⁻¹ by funext q; exact div_eq_mul_inv _ _]
    exact hsnd.mul (hfst.inv h0)
  have hdu : 2*(d (firstMasses p)-u (firstMasses p)) ≠ 0 := by
    change 2*(-Real.log (mass p 0)-mass p 1/mass p 0) ≠ 0
    rw [mass_ratio_one,mass_zero,Real.log_exp,show -(t p-z p) = z p-t p by ring]
    intro he
    have h := z_recover hp
    rw [he,div_zero] at h
    exact (z_pos hp).ne' h.symm
  let zz : ℝ × ℝ → ℝ := fun q ↦ (d q)^2/(2*(d q-u q))
  have hz : DifferentiableAt ℝ zz (firstMasses p) := by
    rw [show zz = d^2*(fun q ↦ 2*(d q-u q))⁻¹ by funext q; exact div_eq_mul_inv _ _]
    exact (hd.pow 2).mul (((hd.sub hu).const_mul 2).inv hdu)
  have htt : zz (firstMasses p)-d (firstMasses p) ≠ 0 := by
    simp only [zz,d,u,firstMasses]
    rw [mass_ratio_one,mass_zero,Real.log_exp,show -(t p-z p)=z p-t p by ring,z_recover hp]
    rw [show z p-(z p-t p)=t p by ring]
    exact (t_pos hp).ne'
  unfold recover
  rw [← differentiableWithinAt_univ,differentiableWithinAt_piLp]
  intro i
  apply DifferentiableAt.differentiableWithinAt
  fin_cases i
  · change DifferentiableAt ℝ (fun q ↦ u q*zz q/(zz q-d q)) (firstMasses p)
    rw [show (fun q ↦ u q*zz q/(zz q-d q)) = u*zz*(zz-d)⁻¹ by funext q; exact div_eq_mul_inv _ _]
    exact (hu.mul hz).mul ((hz.sub hd).inv htt)
  · exact hu.mul hz

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ k, ⟪score k p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply]
  rw [integral_add (((score_memLp hp 0).integrable (by norm_num)).mul_const _)
    (((score_memLp hp 1).integrable (by norm_num)).mul_const _),
    integral_mul_const,integral_mul_const,score_mean_coord hp 0,score_mean_coord hp 1]
  simp

theorem score_projection_constant {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ k : ℕ, ⟪score k p,v⟫_ℝ = c) : v = 0 := by
  have hc : c = 0 := by
    have hm := score_mean hp v
    simp_rw [h,integral_const,probReal_univ,one_smul] at hm
    exact hm
  have h0 (k : ℕ) : HasFDerivAt (fun q ↦ mass q k)
      (mass p k • innerSL ℝ (score k p)) p := by
    have hh := (logDensity_deriv hp k).exp
    rw [exp_logDensity hp] at hh
    exact hh.congr_of_eventuallyEq (Filter.Eventually.mono (isOpen_domain.mem_nhds hp)
      (fun q hq ↦ (exp_logDensity hq k).symm))
  have hm := (h0 0).prodMk (h0 1)
  have hd := (recover_differentiableAt hp).hasFDerivAt.comp p hm
  have hh : (fun q ↦ recover (firstMasses q)) =ᶠ[𝓝 p] fun q ↦ q :=
    Filter.Eventually.mono (isOpen_domain.mem_nhds hp) (fun q hq ↦ recover_mass hq)
  have he := (hd.congr_of_eventuallyEq hh.symm).unique (hasFDerivAt_id p)
  have hv := congrArg (fun f : Parameter →L[ℝ] Parameter ↦ f v) he
  simp [ContinuousLinearMap.comp_apply,ContinuousLinearMap.prod_apply,smul_apply,h,hc] at hv
  simpa only [show ((0:ℝ), (0:ℝ)) = (0 : ℝ × ℝ) from rfl,map_zero] using hv.symm
theorem information_posDef {p : Parameter} (hp : p ∈ domain) : (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score k p,v⟫_ℝ = ∫ x, ⟪score x p,v⟫_ℝ ∂law p := by
    apply he
    intro hz
    have hh := singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos hp k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp h))

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,score_projection_memLp hp,score_mean hp,score_variance hp⟩

noncomputable def hessianMatrix (k : ℕ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ hessian k p (axis j) i

theorem hessian_axis (p : Parameter) (k : ℕ) (i j : Fin 2) :
    hessian k p (axis j) i = hessianMatrix k p i j := rfl

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ domain) (i j : Fin 2) :
    Integrable (fun k ↦ hessianMatrix k p i j) (law p) := by
  apply (H_integrable p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun k ↦ ?_
  have hn : ‖axis j‖ = 1 := by fin_cases j <;> simp [axis,EuclideanSpace.norm_eq]
  exact (PiLp.norm_apply_le _ _).trans ((ContinuousLinearMap.le_opNorm _ _).trans
    (by rw [hn,mul_one]; exact norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k))

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ domain) (i j : Fin 2) :
    (∫ k, hessianMatrix k p i j ∂law p) = -(information p i j) := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedDeriv_integrable hp i)] at h
  have he (k : ℕ) : weightedDeriv (ref p) p k i (axis j) =
      LR (ref p) p k*(score k p i*score k p j+hessianMatrix k p i j) := by
    change LR (ref p) p k * (score k p i * ⟪score k p,axis j⟫_ℝ +
      hessian k p (axis j) i) = _
    rw [inner_axis,hessian_axis]
  simp_rw [he] at h
  have he' := integral_ratio (ref_mem hp) hp (fun k ↦ score k p i*score k p j+hessianMatrix k p i j)
  rw [← he'] at h
  have hc := covariance_eq_sub (score_memLp hp i) (score_memLp hp j)
  rw [score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero] at hc
  change information p i j = (∫ k, score k p i * score k p j ∂law p) at hc
  have hsum : (∫ k, score k p i * score k p j + hessianMatrix k p i j ∂law p) =
      (∫ k, score k p i * score k p j ∂law p) + ∫ k, hessianMatrix k p i j ∂law p :=
    integral_add ((score_memLp hp i).integrable_mul (score_memLp hp j))
      (hessian_entry_integrable hp i j)
  rw [hsum,← hc] at h
  change information p i j + (∫ k, hessianMatrix k p i j ∂law p) = 0 at h
  linarith


theorem hessian_coord (p : Parameter) (k : ℕ) (v : Parameter) (i : Fin 2) :
    hessian k p v i = hessianMatrix k p i 0*v 0+hessianMatrix k p i 1*v 1 := by
  have hv : v = v 0 • axis 0+v 1 • axis 1 := by ext j; fin_cases j <;> simp [axis]
  conv_lhs => rw [hv]
  simp [hessianMatrix,mul_comm]

theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0*v 0+A i 1*v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ k, hessian k p ∂law p) = -op (information p) := by
  have hi : Integrable (fun k ↦ hessian k p) (law p) :=
    (H_integrable p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ k, hessian k p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ k, (hessian k p v) i ∂law p) = _
  simp_rw [hessian_coord]
  rw [integral_add ((hessian_entry_integrable hp i 0).mul_const _)
    ((hessian_entry_integrable hp i 1).mul_const _),integral_mul_const,integral_mul_const,
    hessian_entry_mean hp i 0,hessian_entry_mean hp i 1]
  simp [op_apply]
  ring

/-- All-free PIG in finite positive mean and shape coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent hp sample m hm
  have hs := scoreMoments hp
  have h := (localLikelihood hp).efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  Held.coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    (confined hp sample) (compact_separation hp sample) e m hm


theorem logDensity_eq_atlas {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p = chartLogLik (fun _ : Fin 1 ↦ k) (z p,t p)-Real.log (k.factorial:ℝ) := by
  rw [logDensity_formula hp]
  unfold chartLogLik fixedArgument sampleSum
  simp only [Nat.cast_one,Fin.sum_univ_one]
  rw [show (z p^2-t p^2)/2 = p 1 by linarith [z_sq hp],
    Real.log_div hp.2.ne' (z_pos hp).ne']
  ring

def fullDomain : Set Parameter := {p | 0 < p 0 ∧ 0 ≤ p 1}

noncomputable def fullMass (p : Parameter) (k : ℕ) : ℝ := by
  classical
  exact if p ∈ domain then mass p k else if k=0 then 1 else 0

theorem domain_subset_full : domain ⊆ fullDomain := fun _ hp ↦ ⟨hp.1,hp.2.le⟩

theorem fullMass_interior {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    fullMass p k = mass p k := by
  unfold fullMass
  simp [hp]


theorem zero_sample_vanishes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ∀ i < n, sample.obs i ω = 0}) atTop (𝓝 0) := by
  have hprob (n : ℕ) : P {ω | ∀ i < n, sample.obs i ω = 0} =
      (ENNReal.ofReal (mass p 0))^n := by
    have h := sample.independent.measure_inter_preimage_eq_mul (Finset.range n)
      (sets := fun _ ↦ ({0} : Set ℕ)) (fun _ _ ↦ measurableSet_singleton 0)
    have he : {ω | ∀ i < n, sample.obs i ω = 0} =
        ⋂ i ∈ Finset.range n, sample.obs i ⁻¹' ({0} : Set ℕ) := by ext ω; simp
    rw [he,h]
    have hm (i : ℕ) : P (sample.obs i ⁻¹' ({0} : Set ℕ)) =
        ENNReal.ofReal (mass p 0) := by
      have hh := (sample.law i).measure_eq (p := fun k ↦ k=0) (measurableSet_singleton 0)
      change P (sample.obs i ⁻¹' ({0} : Set ℕ)) = law p {0} at hh
      rw [hh,law_eq hp,Measure.sum_smul_dirac_singleton]
    simp_rw [hm]
    simp
  simp_rw [hprob]
  apply ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one
  rw [← ENNReal.ofReal_one]
  apply (ENNReal.ofReal_lt_ofReal_iff (by norm_num)).mpr
  rw [mass_zero,Real.exp_lt_one_iff]
  have hz := z_pos hp
  have ht := t_pos hp
  have hsq := z_sq hp
  by_contra! he
  nlinarith [hp.2, mul_nonneg he (add_nonneg hz.le ht.le)]

/-- The physical domain includes the atom at zero. Its zero likelihood on
a sample with a positive count excludes both boundary parameterizations
without ever taking a real logarithm of zero. -/
theorem full_fit_to_interior {Ω F : Type*} [MeasurableSpace Ω] [MeasurableSpace F]
    {P : Measure Ω} {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (f : F → Parameter) (t : F) (ht : f t = p)
    (m : EstimatorSequence Ω F)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability sample (fun k z ↦ logDensity k (f z)) (f ⁻¹' domain) m := by
  have hz := zero_sample_vanishes hp sample
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hz) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))} ∪ {ω | ∀ i < n, sample.obs i ω = 0}) ?_).trans
      (measure_union_le _ _)
  intro ω hbad
  by_contra! hgood
  simp only [mem_union,mem_setOf_eq,not_or,not_not,not_forall] at hgood
  obtain ⟨hfit,⟨i,hi,hne⟩⟩ := hgood
  let w := f (m.estimate n ω)
  have hw : w ∈ domain := by
    by_contra hw
    have hzero : (∏ j ∈ Finset.range n, fullMass w (sample.obs j ω)) = 0 := by
      apply Finset.prod_eq_zero (Finset.mem_range.mpr hi)
      unfold fullMass
      simp [hw,hne]
    have hpos : 0 < ∏ j ∈ Finset.range n, fullMass (f t) (sample.obs j ω) :=
      Finset.prod_pos fun j _ ↦ by rw [ht,fullMass_interior hp]; exact mass_pos hp _
    have hmax := hfit.2 (show t ∈ f ⁻¹' fullDomain by change f t ∈ fullDomain; rw [ht]; exact domain_subset_full hp)
    change _ ≤ ∏ j ∈ Finset.range n, fullMass w (sample.obs j ω) at hmax
    rw [hzero] at hmax
    exact hpos.not_ge hmax
  apply hbad
  refine ⟨hw,?_⟩
  intro z hz
  have h := hfit.2 (domain_subset_full hz)
  change (∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω)) ≤
    ∏ i ∈ Finset.range n, fullMass w (sample.obs i ω) at h
  simp_rw [fullMass_interior hz,fullMass_interior hw,← exp_logDensity hz,← exp_logDensity hw,← Real.exp_sum] at h
  exact Real.exp_le_exp.mp h

theorem full_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass z (sample.obs i ω))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  mle_limit hp sample m (full_fit_to_interior hp sample id p rfl m hm)

theorem held_full_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        fullMass (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) (sample.obs i ω))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  held_mle_limit hp sample e m
    (full_fit_to_interior hp sample _ (Held.freeTruth e p) (by simp [Held.chart]) m hm)

end Asymptotics.PIGRegular
end
