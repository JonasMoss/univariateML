module

public import Asymptotics.Families.TukeyLambdaDifferential
import Mathlib.Analysis.Calculus.ParametricIntervalIntegral
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

/-!
# Tukey quantile shape derivatives through zero

Integrating powers over the oriented probability interval gives the
logistic quantile and its derivatives without division by shape.
The same logarithmic bounds cover every nonnegative shape. Allowing
a small negative shape costs one additional power of the shorter tail.

## Deviations

Probability arguments are interior. These are derivatives of the
quantile at fixed probability, before differentiating its inverse.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {u l B : ℝ}

/-- The shape derivative of order j, including order zero. -/
noncomputable def jet (j : ℕ) (l u : ℝ) :=
  ∫ w in (1-u)..u, w^(l-1) * (log w)^j

private theorem interval_mem (hu : u ∈ Ioo (0 : ℝ) 1) :
    uIcc (1-u) u ⊆ Ioo (0 : ℝ) 1 := by
  intro w hw
  rcases mem_uIcc.mp hw with h | h
  · exact ⟨(sub_pos.mpr hu.2).trans_le h.1, h.2.trans_lt hu.2⟩
  exact ⟨hu.1.trans_le h.1, h.2.trans_lt (sub_lt_self _ hu.1)⟩

theorem jet_zero (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) : jet 0 l u = Q l u := by
  have hu' := sub_pos.mpr hu.2
  simp only [jet, pow_zero, mul_one, Q, UnivariateML.LocScaleTukeyLambda.quantile]
  split_ifs with hl
  · simp only [hl, zero_sub, rpow_neg_one, integral_inv_of_pos hu' hu.1,
      log_div hu.1.ne' hu'.ne']
  rw [integral_rpow (Or.inr ⟨by intro he; apply hl; linarith,
      fun h ↦ lt_irrefl _ (interval_mem hu h).1⟩),
    sub_add_cancel]

private theorem jet_integrable (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) (l : ℝ) :
    IntervalIntegrable (fun w ↦ w^(l-1) * (log w)^j) volume (1-u) u := by
  apply ContinuousOn.intervalIntegrable
  intro w hw
  have hw' : 0 < w := (interval_mem hu hw).1
  exact (continuousWithinAt_id.rpow_const (Or.inl hw'.ne')).mul
    ((continuousWithinAt_id.log hw'.ne').pow j)

theorem jet_deriv (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) (l : ℝ) :
    HasDerivAt (fun x ↦ jet j x u) (jet (j+1) l u) l := by
  refine (intervalIntegral.hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := fun x w ↦ w^(x-1) * (log w)^j)
    (F' := fun x w ↦ w^(x-1) * (log w)^(j+1))
    (bound := fun w ↦ ‖w^((l-1)-1) * (log w)^(j+1)‖)
    (Ioi_mem_nhds (sub_lt_self l one_pos))
    (Eventually.of_forall fun x ↦ (show Measurable (fun w : ℝ ↦
      w^(x-1) * (log w)^j) by fun_prop).aestronglyMeasurable)
    (jet_integrable hu j l) (by fun_prop) ?_ (jet_integrable hu (j+1) (l-1)).norm ?_).2
  · filter_upwards with w hw x hx
    have hw' := interval_mem hu (uIoc_subset_uIcc hw)
    have h := rpow_le_rpow_of_exponent_ge hw'.1 hw'.2.le
      (sub_le_sub_right (show l-1 ≤ x from le_of_lt hx) 1)
    simp only [norm_mul, Real.norm_eq_abs, abs_of_pos (rpow_pos_of_pos hw'.1 _)]
    exact mul_le_mul_of_nonneg_right h (abs_nonneg _)
  filter_upwards with w hw x _
  have hw' := (interval_mem hu (uIoc_subset_uIcc hw)).1
  convert ((((hasDerivAt_id' x).sub_const 1).const_rpow hw').mul_const
    ((log w)^j)) using 1
  rw [pow_succ]
  ring

theorem quantile_deriv (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    HasDerivAt (fun x ↦ Q x u) (jet 1 l u) l := by
  simpa only [jet_zero hu] using jet_deriv hu 0 l

theorem jet_one_eq (hu : u ∈ Ioo (0 : ℝ) 1) (hl : l ≠ 0) : jet 1 l u = quantL l u :=
  (quantile_deriv hu l).unique (quantile_shape_deriv hl hu)

/-- At shape zero the order-j derivative has a polynomial expression in the tail logs. -/
theorem jet_logistic (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) :
    jet j 0 u = ((log u)^(j+1) - (log (1-u))^(j+1)) / (j+1 : ℝ) := by
  rw [sub_div]
  refine intervalIntegral.integral_eq_sub_of_hasDerivAt
    (f := fun x ↦ (log x)^(j+1) / (j+1 : ℝ)) ?_ (jet_integrable hu j 0)
  intro w hw
  have hp := (interval_mem hu hw).1
  convert (((hasDerivAt_log hp.ne').pow (j+1)).div_const (j+1 : ℝ)) using 1
  simp only [zero_sub, rpow_neg_one, Nat.cast_add, Nat.cast_one, Nat.add_sub_cancel]
  have hj : (j : ℝ)+1 ≠ 0 := by positivity
  field_simp

theorem jet_prob_deriv (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) (l : ℝ) :
    HasDerivAt (jet j l) (u^(l-1) * (log u)^j + (1-u)^(l-1) * (log (1-u))^j) u := by
  have hf : StronglyMeasurable (fun x : ℝ ↦ x^(l-1) * (log x)^j) := by fun_prop
  have hc {x : ℝ} (hx : 0 < x) :
      ContinuousAt (fun t : ℝ ↦ t^(l-1) * (log t)^j) x :=
    (continuousAt_id.rpow_const (Or.inl hx.ne')).mul ((continuousAt_id.log hx.ne').pow j)
  have hd := intervalIntegral.integral_hasFDerivAt (jet_integrable hu j l)
    hf.stronglyMeasurableAtFilter hf.stronglyMeasurableAtFilter (hc (sub_pos.mpr hu.2)) (hc hu.1)
  have hpath : HasDerivAt (fun x : ℝ ↦ (1-x,x)) ((-1,1) : ℝ × ℝ) u :=
    ((hasDerivAt_id' u).const_sub 1).prodMk (hasDerivAt_id' u)
  unfold jet
  simpa [Function.comp_def] using hd.comp_hasDerivAt_of_eq u hpath rfl

theorem jet_analytic (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) (l : ℝ) :
    AnalyticAt ℝ (fun x : ℝ × ℝ ↦ jet j x.1 x.2) (l,u) := by
  induction j generalizing u l with
  | zero =>
    have h : AnalyticAt ℝ (fun w : ℝ × ℝ ↦ Q w.1 w.2) (l,u) :=
      UnivariateML.AE4TukeyLambda.quantileExtended_analytic _ _ hu
    apply h.congr
    filter_upwards [continuousAt_snd.eventually (isOpen_Ioo.mem_nhds hu)] with x hx
    exact (jet_zero hx _).symm
  | succ j ih =>
    let f := fun x : ℝ × ℝ ↦ jet j x.1 x.2
    let A := ContinuousLinearMap.apply ℝ ℝ ((1,0) : ℝ × ℝ)
    have h : AnalyticAt ℝ (fun x ↦ A (fderiv ℝ f x)) (l,u) :=
      (A.analyticAt _).comp (x := (l,u)) (ih hu l).fderiv
    apply h.congr
    filter_upwards [continuousAt_snd.eventually (isOpen_Ioo.mem_nhds hu)] with x hx
    have hpath : HasDerivAt (fun z : ℝ ↦ (z,x.2)) ((1,0) : ℝ × ℝ) x.1 :=
      (hasDerivAt_id x.1).prodMk (hasDerivAt_const x.1 x.2)
    have hd : HasFDerivAt f (fderiv ℝ f x) x := (ih hx x.1).differentiableAt.hasFDerivAt
    exact (hd.comp_hasDerivAt_of_eq x.1 hpath rfl).unique (jet_deriv hx j x.1)

theorem jet_fderiv (hu : u ∈ Ioo (0 : ℝ) 1) (j : ℕ) (l : ℝ) (v : ℝ × ℝ) :
    fderiv ℝ (fun x : ℝ × ℝ ↦ jet j x.1 x.2) (l,u) v =
      jet (j+1) l u * v.1 + (u^(l-1) * (log u)^j + (1-u)^(l-1) * (log (1-u))^j) * v.2 := by
  let D := fderiv ℝ (fun x : ℝ × ℝ ↦ jet j x.1 x.2) (l,u)
  have hd := (jet_analytic hu j l).differentiableAt.hasFDerivAt
  have h₁ : D (1,0) = jet (j+1) l u := by
    have hpath : HasDerivAt (fun z : ℝ ↦ (z,u)) ((1,0) : ℝ × ℝ) l :=
      (hasDerivAt_id l).prodMk (hasDerivAt_const l u)
    exact (hd.comp_hasDerivAt_of_eq l hpath rfl).unique (jet_deriv hu j l)
  have h₂ : D (0,1) = u^(l-1) * (log u)^j + (1-u)^(l-1) * (log (1-u))^j := by
    have hpath : HasDerivAt (fun z : ℝ ↦ (l,z)) ((0,1) : ℝ × ℝ) u :=
      (hasDerivAt_const u l).prodMk (hasDerivAt_id u)
    exact (hd.comp_hasDerivAt_of_eq u hpath rfl).unique (jet_prob_deriv hu j l)
  change D v = _
  rw [show v = v.1 • ((1,0) : ℝ × ℝ) + v.2 • ((0,1) : ℝ × ℝ) by ext <;> simp,
    map_add, map_smul, map_smul, h₁, h₂]
  simp [smul_eq_mul, mul_comm]

theorem quantile_fderiv (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) (v : ℝ × ℝ) :
    fderiv ℝ (fun x : ℝ × ℝ ↦ Q x.1 x.2) (l,u) v = jet 1 l u * v.1 + jac l u * v.2 := by
  have he : (fun x : ℝ × ℝ ↦ Q x.1 x.2) =ᶠ[𝓝 (l,u)] fun x ↦ jet 0 x.1 x.2 := by
    filter_upwards [continuousAt_snd.eventually (isOpen_Ioo.mem_nhds hu)] with x hx
    exact (jet_zero hx _).symm
  rw [he.fderiv_eq, jet_fderiv hu]
  simp [jac]

theorem jet_bound (hu : u ∈ Ioo (0 : ℝ) 1) (hB : 0 ≤ B) (hl : -B ≤ l) (j : ℕ) :
    |jet j l u| ≤ (min u (1-u))^(-B) * (|log u| + |log (1-u)|)^(j+1) := by
  let v := min u (1-u)
  let L := |log u| + |log (1-u)|
  have hv : 0 < v := lt_min hu.1 (sub_pos.mpr hu.2)
  have hL : 0 ≤ L := by unfold L; positivity
  have hlog : -log v ≤ L := by
    unfold v L
    rcases le_total u (1-u) with h | h
    · rw [min_eq_left h]
      exact (neg_le_abs _).trans (le_add_of_nonneg_right (abs_nonneg _))
    rw [min_eq_right h]
    exact (neg_le_abs _).trans (le_add_of_nonneg_left (abs_nonneg _))
  have hi : IntervalIntegrable (fun w : ℝ ↦ v^(-B) * L^j * w⁻¹) volume (1-u) u := by
    apply ContinuousOn.intervalIntegrable
    intro w hw
    have hw' := (interval_mem hu hw).1
    apply ContinuousAt.continuousWithinAt
    fun_prop (disch := positivity)
  rw [jet, ← Real.norm_eq_abs]
  refine (intervalIntegral.norm_integral_le_abs_of_norm_le ?_ hi).trans ?_
  · filter_upwards [ae_restrict_mem measurableSet_uIoc] with w hw
    have hw' := interval_mem hu (uIoc_subset_uIcc hw)
    have hvw : v ≤ w := by
      rw [show v = min (1-u) u from min_comm _ _]
      exact hw.1.le
    have hwL : |log w| ≤ L := by
      rw [abs_of_nonpos (log_nonpos hw'.1.le hw'.2.le)]
      exact (neg_le_neg (log_le_log hv hvw)).trans hlog
    have hpow := (rpow_le_rpow_of_exponent_ge hw'.1 hw'.2.le hl).trans
      (rpow_le_rpow_of_nonpos hv hvw (neg_nonpos.mpr hB))
    rw [Real.norm_eq_abs, abs_mul, abs_pow, abs_of_pos (rpow_pos_of_pos hw'.1 _),
      rpow_sub_one hw'.1.ne', div_eq_mul_inv, mul_right_comm]
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul hpow (pow_le_pow_left₀ (abs_nonneg _) hwL _) (by positivity)
        (rpow_pos_of_pos hv _).le) (inv_nonneg.mpr hw'.1.le)
  rw [intervalIntegral.integral_const_mul, integral_inv_of_pos (sub_pos.mpr hu.2) hu.1,
    log_div hu.1.ne' (sub_pos.mpr hu.2).ne', abs_mul,
    abs_of_nonneg (show 0 ≤ v^(-B) * L^j by positivity), pow_succ, ← mul_assoc]
  exact mul_le_mul_of_nonneg_left (abs_sub _ _) (by positivity)

theorem jet_bound_nonneg (hu : u ∈ Ioo (0 : ℝ) 1) (hl : 0 ≤ l) (j : ℕ) :
    |jet j l u| ≤ (|log u| + |log (1-u)|)^(j+1) := by
  simpa using jet_bound hu le_rfl (by simpa using hl : -(0 : ℝ) ≤ l) j

end Asymptotics.TukeyLambdaRegular.Seam

end
